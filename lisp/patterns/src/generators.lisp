;;;; Stateful generators: patterns whose next value depends on the last.
;;;;
;;;; An unfold steps a state through the onsets of a structure pattern, in
;;;; onset order, from the start of its region (region-start, or the loop
;;;; start under a loop). Each event's output is computed at its onset; every
;;;; fragment of the event carries it. An event with no onset in the region
;;;; (it starts before the region, or the structure never gives its onset
;;;; fragment) has no output and yields nothing.
;;;;
;;;; The grid: the region start, then each cycle start after it (with a :free
;;;; cycle, each multiple of 16 beats after it). Segment K runs from grid
;;;; point K to grid point K + 1, cut at the loop end under a loop. When a
;;;; segment is stepped through, its outputs (a vector of onsets and outputs)
;;;; and the state after it (the next checkpoint) are cached together, keyed
;;;; by (pass, K). Completed segments of a pass always form a prefix of its
;;;; grid. A query fills any missing segments forward from the last completed
;;;; one, then queries the structure for its span and looks each fragment's
;;;; output up in its segment's vector: a warm query makes no step calls. The
;;;; cache never changes a result: it holds only what the replay would
;;;; compute.
;;;;
;;;; The cache is bounded (design doc, "Generators"; bound approved
;;;; 2026-12-06). Within a pass, the 64 most recent segments (behind the
;;;; highest one completed, which follows the queries) keep their outputs and
;;;; checkpoints: the dense window, held in vectors from index BASE. Before
;;;; it only every 64th checkpoint is kept: the sparse vector, whose entry J
;;;; is the state at grid point 64J. Eviction runs when a fill is about to
;;;; add segments and the dense window has grown 16 past its 64 (amortised:
;;;; a shift every 16 segments). It never runs inside a fill, so a single
;;;; cold query far ahead keeps its whole window until the next fill that
;;;; adds segments. A query that needs an evicted segment replays it from the
;;;; nearest sparse checkpoint, at most 63 segments before it, into a
;;;; per-query memo; the memo the query found is restored when it ends.
;;;;
;;;; Under a loop (ls . le) (spec note 7) the region is [ls, le), every
;;;; queried position must lie inside it, and passes run in order: pass p
;;;; starts from the state at the end of pass p - 1, and replays with pass p's
;;;; context. With repeat-each-pass every pass is pass 0, starting from init.
;;;; The highest pass queried and the one before it stay in full, as does the
;;;; pass of the latest query; every other pass is trimmed to its start
;;;; state. Only the starts of the 64 most recent passes (those above H - 64,
;;;; H the highest pass queried or completed) and of every 64th pass (pass
;;;; numbers divisible by 64) are kept; every other pass is dropped from the
;;;; table, amortised: once the table holds 16 passes more than that. A pass
;;;; queried again is recomputed with its own context: from its start if
;;;; kept, else by completing the passes in order from the nearest kept start
;;;; before it (at most 63 passes back).

(in-package #:nami-patterns)

;;; Checkpoint spacing, in beats, for a :free cycle.
(defconstant +free-grid-beats+ 16)

;;; Entries per onset in a segment's output vector: ws, we, value, output.
(defconstant +entry-size+ 4)

;;; The dense window: the most recent segments kept in full.
(defconstant +dense-segments+ 64)

;;; Before the dense window, only every +sparse-every+th checkpoint is kept.
(defconstant +sparse-every+ 64)

;;; How far the dense window may grow past +dense-segments+ before eviction.
(defconstant +evict-slack+ 16)

(defstruct (unfold-pass (:constructor %make-unfold-pass (ctx)))
  "The cache of one pass. A full pass has STATES, the state at each grid
point from index BASE (the dense window), OUTPUTS, each completed segment's
output vector from index BASE, and SPARSE (nil until the first eviction), the
state at every 64th grid point before BASE. END is the state at the loop end,
once known. START is the state at the region start, once known (START-P). A
trimmed pass keeps only START: STATES, OUTPUTS, SPARSE and CTX are nil. CTX
is the pass's context. REPLAY is the memo of the query running, for evicted
segments: nil, or (next-k state-at-next-k . ((k . outputs) ...))."
  (states nil)
  (outputs nil)
  (base 0)
  (sparse nil)
  (start nil)
  (start-p nil)
  (end nil)
  (end-p nil)
  (ctx nil)
  (replay nil))

(defun pass-fill (pd ctx)
  "Give PD (new or trimmed) empty dense vectors and the context CTX."
  (setf (unfold-pass-states pd) (make-array 8 :adjustable t :fill-pointer 0)
        (unfold-pass-outputs pd) (make-array 8 :adjustable t :fill-pointer 0)
        (unfold-pass-base pd) 0
        (unfold-pass-ctx pd) ctx)
  pd)

(defun make-unfold-pass (ctx)
  (pass-fill (%make-unfold-pass ctx) ctx))

(defun trim-pass (pd)
  "Drop everything PD caches but its start state."
  (setf (unfold-pass-states pd) nil
        (unfold-pass-outputs pd) nil
        (unfold-pass-base pd) 0
        (unfold-pass-sparse pd) nil
        (unfold-pass-end pd) nil
        (unfold-pass-end-p pd) nil
        (unfold-pass-ctx pd) nil
        (unfold-pass-replay pd) nil))

(defstruct (unfold-run (:constructor make-unfold-run (ctx r le last)))
  "Everything cached for one (seed, cycle, loop): CTX, a context with those
slots; the region start R; the loop end LE (or nil); LAST, the index of the
final segment under a loop; PASSES, a table from pass to unfold-pass; DONE,
the highest pass whose end state was ever known (-1 for none); TOP, the
highest pass queried (-1 for none); FULL, the passes not trimmed. No pass
above the larger of DONE and TOP is in PASSES. A pass is computed from the
end of the nearest pass before it whose start is in PASSES."
  (ctx nil :read-only t)
  (r 0 :read-only t)
  (le nil :read-only t)
  (last nil :read-only t)
  (passes (make-hash-table) :read-only t)
  (done -1)
  (top -1)
  (full '()))

(defstruct (unfolding (:constructor make-unfolding
                          (structure init step salt region-start repeat)))
  "What an unfold pattern closes over: its arguments, its cache and the mutex
guarding the cache. RUNS maps (seed cycle loop salt timeline) to an unfold-run;
LAST-RUN is the run used most recently, checked first. DEPTH counts the queries of
this unfolding running in this thread (a nested query re-enters the lock);
passes are trimmed only at depth 1, so no outer query loses its pass."
  (structure nil :read-only t)
  (init nil :read-only t)
  (step nil :read-only t)
  (salt 0 :read-only t)
  (region-start 0 :read-only t)
  (repeat nil :read-only t)
  (lock (sb-thread:make-mutex :name "unfold checkpoints") :read-only t)
  (runs (make-hash-table :test 'equal) :read-only t)
  (last-run nil)
  (depth 0 :type fixnum))

;;; Every live unfolding, weakly held, so %GENERATOR-CACHE-SIZE can measure
;;; what the checkpoint caches hold.
(defvar *unfoldings* (make-hash-table :test 'eq :weakness :key :synchronized t))

(defun pass-cache-size (pd)
  "The states PD holds: its dense and sparse checkpoints, or its start alone
when trimmed."
  (let ((states (unfold-pass-states pd))
        (sparse (unfold-pass-sparse pd)))
    (cond (states (+ (length states) (if sparse (length sparse) 0)))
          ((unfold-pass-start-p pd) 1)
          (t 0))))

(defun %generator-cache-size ()
  "Internal, for the measurement harness: the number of states stored in the
checkpoint caches of every live generator (unfold, counter, walk, markov),
summed over their runs and passes, after eviction: the dense and sparse
checkpoints of each full pass, and the start state of each trimmed pass."
  (let ((total 0) (all '()))
    (maphash (lambda (u v) (declare (ignore v)) (push u all)) *unfoldings*)
    (dolist (u all total)
      (sb-thread:with-recursive-lock ((unfolding-lock u))
        (maphash (lambda (key run)
                   (declare (ignore key))
                   (maphash (lambda (pass pd)
                              (declare (ignore pass))
                              (incf total (pass-cache-size pd)))
                            (unfold-run-passes run)))
                 (unfolding-runs u))))))

;;; The grid

(defun grid-index (ctx r time)
  "The index of the grid segment containing TIME (>= R)."
  (if (eq (context-cycle ctx) :free)
      (- (floor time +free-grid-beats+) (floor r +free-grid-beats+))
      (- (cycle-of ctx time) (cycle-of ctx r))))

(defun grid-point (ctx r k)
  "The start of grid segment K: R for 0, else the start of the Kth cycle (or
16-beat block) after R's."
  (cond ((zerop k) r)
        ((eq (context-cycle ctx) :free)
         (* +free-grid-beats+ (+ (floor r +free-grid-beats+) k)))
        (t (cycle-start ctx (+ (cycle-of ctx r) k)))))

;;; Runs and passes

(defun same-timeline-p (a b)
  (cond
    ((and (null a) (null b)) t)
    ((or (null a) (null b)) nil)
    (t (and (eql (timeline-snapshot-id a) (timeline-snapshot-id b))
            (eql (timeline-snapshot-version a) (timeline-snapshot-version b))
            (same-timeline-p (timeline-snapshot-parent-snapshot a)
                             (timeline-snapshot-parent-snapshot b))))))

(defun timeline-key (snap)
  (when snap
    (list* (timeline-snapshot-id snap)
           (timeline-snapshot-version snap)
           (timeline-key (timeline-snapshot-parent-snapshot snap)))))

(defun same-run-p (run ctx)
  (let ((rc (unfold-run-ctx run))
        (loop (context-loop ctx)))
    (and (eql (context-seed rc) (context-seed ctx))
         (eql (context-cycle rc) (context-cycle ctx))
         (eql (context-salt rc) (context-salt ctx))
         (same-timeline-p (context-timeline rc) (context-timeline ctx))
         (let ((rl (context-loop rc)))
           (if rl
               (and loop (eql (car rl) (car loop)) (eql (cdr rl) (cdr loop)))
               (null loop))))))

(defconstant +max-timeline-versions-per-run+ 4
  "Maximum distinct snapshot versions retained per (seed cycle loop salt
timeline-id) so concurrent players holding different versions of the same
timeline do not thrash each other's cached generator runs.")

(defun timeline-key< (a b)
  "Compare two TIMELINE-KEYs lexicographically across all version slots
(child-to-root) so derived timelines whose parent version advances evict oldest
versions first."
  (loop for ta = a then (cddr ta)
        for tb = b then (cddr tb)
        while (and (consp ta) (consp (cdr ta))
                   (consp tb) (consp (cdr tb)))
        for va = (second ta)
        for vb = (second tb)
        do (cond ((< va vb) (return t))
                 ((> va vb) (return nil)))
        finally (return nil)))

(defun evict-stale-timeline-runs (runs seed cycle loop salt snap)
  "When RUNS already holds at least +MAX-TIMELINE-VERSIONS-PER-RUN+ cached runs
for the same SEED/CYCLE/LOOP/SALT and timeline ID with keys differing from SNAP,
evict the oldest versions to keep the cache bounded without thrashing when
multiple players hold different snapshots of the same timeline."
  (when snap
    (let ((id (timeline-snapshot-id snap))
          (cur-key (timeline-key snap))
          (others '()))
      (maphash (lambda (k v)
                 (declare (ignore v))
                 (when (and (eql (first k) seed)
                            (eql (second k) cycle)
                            (equal (third k) loop)
                            (eql (fourth k) salt)
                            (consp (fifth k))
                            (eql (car (fifth k)) id)
                            (not (equal (fifth k) cur-key)))
                   (push k others)))
               runs)
      (when (>= (length others) +max-timeline-versions-per-run+)
        (setf others (sort others #'timeline-key< :key #'fifth))
        (let ((to-drop (1+ (- (length others) +max-timeline-versions-per-run+))))
          (loop repeat to-drop
                for k in others
                do (remhash k runs)))))))

(defun find-run (u ctx)
  "The run for CTX's seed, cycle, loop, salt and timeline. The last run is
checked slot by slot first, so a warm query conses no key."
  (let ((last (unfolding-last-run u)))
    (if (and last (same-run-p last ctx))
        last
        (let* ((snap (context-timeline ctx))
               (runs (unfolding-runs u))
               (key (list (context-seed ctx) (context-cycle ctx)
                          (context-loop ctx) (context-salt ctx)
                          (timeline-key snap)))
               (run (or (gethash key runs)
                        (progn
                          (evict-stale-timeline-runs
                           runs (context-seed ctx) (context-cycle ctx)
                           (context-loop ctx) (context-salt ctx) snap)
                          (setf (gethash key runs) (new-run u ctx))))))
          (setf (unfolding-last-run u) run)))))

(defun new-run (u ctx)
  (let* ((loop (context-loop ctx))
         (r (if loop (car loop) (unfolding-region-start u)))
         (le (cdr loop)))
    (make-unfold-run ctx r le
                     (when le
                       ;; the largest K whose grid point is < LE
                       (loop for k from 0
                             while (< (grid-point ctx r (1+ k)) le)
                             finally (return k))))))

(defun pass-context (run pass)
  (let ((ctx (unfold-run-ctx run)))
    (if (= pass (context-pass ctx)) ctx (context-with ctx :pass pass))))

(defun run-pass (run pass)
  "The unfold-pass of PASS in RUN, made with its context on first use, and
refilled (from its start state) if it was trimmed."
  (let* ((passes (unfold-run-passes run))
         (pd (gethash pass passes)))
    (cond ((null pd)
           (push pass (unfold-run-full run))
           (setf (gethash pass passes) (make-unfold-pass (pass-context run pass))))
          ((null (unfold-pass-states pd))
           (push pass (unfold-run-full run))
           (pass-fill pd (pass-context run pass)))
          (t pd))))

(defun trim-old-pass (u run q)
  "Trim pass Q of RUN, if it is full, unless a nested query is running."
  (when (= (unfolding-depth u) 1)
    (let ((pd (gethash q (unfold-run-passes run))))
      (when (and pd (unfold-pass-states pd))
        (trim-pass pd)
        (setf (unfold-run-full run) (delete q (unfold-run-full run)))))))

(defun trim-passes (u run pass)
  "After a query of PASS: note PASS as the top if it is the highest, and
trim every full pass but the top, the one before it and PASS."
  (let ((top (setf (unfold-run-top run) (max pass (unfold-run-top run)))))
    (when (and (= (unfolding-depth u) 1)
               (loop for q in (unfold-run-full run)
                     thereis (not (or (= q top) (= q (1- top)) (= q pass)))))
      (dolist (q (copy-list (unfold-run-full run)))
        (unless (or (= q top) (= q (1- top)) (= q pass))
          (trim-old-pass u run q))))
    (drop-old-passes u run)))

(defun drop-old-passes (u run)
  "Once RUN's table holds +evict-slack+ passes more than the bound, drop
every pass but the full ones, the 64 most recent (above H - 64, H the larger
of DONE and TOP) and those whose number is divisible by 64. Not while a
nested query is running."
  (let* ((passes (unfold-run-passes run))
         (h (max (unfold-run-done run) (unfold-run-top run)))
         (bound (+ +dense-segments+ 3 (floor (max h 0) +sparse-every+) 1)))
    (when (and (= (unfolding-depth u) 1)
               (> (hash-table-count passes) (+ bound +evict-slack+)))
      (let ((full (unfold-run-full run)))
        (maphash (lambda (q pd)
                   (declare (ignore pd))
                   (unless (or (> q (- h +dense-segments+))
                               (zerop (mod q +sparse-every+))
                               (member q full))
                     (remhash q passes)))
                 passes)))))

(defun nearest-kept-pass (run pass)
  "The highest pass below PASS whose start state RUN holds, or nil."
  (let ((passes (unfold-run-passes run)))
    (loop for q from (min (1- pass) (max (unfold-run-done run) (unfold-run-top run)))
            downto 0
          for pd = (gethash q passes)
          when (and pd (unfold-pass-start-p pd))
            return q)))

;;; Stepping

(defvar *step-context* nil
  "The context of the segment being stepped, for errors raised by a step.")
(defvar *step-onset* nil
  "The onset of the event being stepped, for errors raised by a step.")

(defun continuous-structure-error (u start end ctx)
  (error 'pattern-error
         :pattern (unfolding-structure u) :start start :end end :context ctx
         :detail "a generator's structure must be discrete: a continuous event has no onset"))

(defun segment-onsets (u a b ctx)
  "The onsets of the structure in [A, B), as (ws we value) lists, sorted
stably by whole start. Only an event's onset fragment (part start = whole
start) counts, so an event split across segments is taken once."
  (let ((onsets '()))
    (%query (unfolding-structure u) a b ctx
            (lambda (ws we ps pe v)
              (declare (ignore pe))
              (unless ws (continuous-structure-error u a b ctx))
              (when (and (= ps ws) (<= a ws) (< ws b))
                (push (list ws we v) onsets))))
    (stable-sort (nreverse onsets) #'< :key #'first)))

(defun step-segment (u run pd k state)
  "Step STATE through the onsets of segment K with PD's context. Return the
segment's output vector and the state after it."
  (let* ((ctx (unfold-pass-ctx pd))
         (r (unfold-run-r run))
         (le (unfold-run-le run))
         (a (grid-point ctx r k))
         (b (grid-point ctx r (1+ k)))
         (b (if (and le (> b le)) le b))
         (onsets (segment-onsets u a b ctx))
         (out (make-array (* +entry-size+ (length onsets))))
         (step (unfolding-step u))
         (seed (context-seed ctx))
         (pass (context-pass ctx))
         (csalt (context-salt ctx))
         (salt (unfolding-salt u))
         (*step-context* ctx)
         (*step-onset* nil))
    (loop for (ws we v) in onsets
          for i from 0 by +entry-size+
          do (setf *step-onset* ws)
             (multiple-value-bind (output new)
                 (funcall step state v (rand-at seed pass ws salt csalt))
               (setf (svref out i) ws
                     (svref out (+ i 1)) we
                     (svref out (+ i 2)) v
                     (svref out (+ i 3)) (check-value output)
                     state new)))
    (values out state)))

(defun evict-segments (pd)
  "If PD's dense window holds +dense-segments+ + +evict-slack+ segments or
more, keep only the +dense-segments+ most recent: move each dropped
checkpoint at a multiple of +sparse-every+ to the sparse vector, shift the
rest down in place and advance BASE."
  (let* ((outputs (unfold-pass-outputs pd))
         (n (fill-pointer outputs)))
    (when (>= n (+ +dense-segments+ +evict-slack+))
      (let* ((states (unfold-pass-states pd))
             (ns (fill-pointer states))
             (base (unfold-pass-base pd))
             (drop (- n +dense-segments+)))
        (loop for i from 0 below drop
              when (zerop (mod (+ base i) +sparse-every+))
                do (vector-push-extend
                    (aref states i)
                    (or (unfold-pass-sparse pd)
                        (setf (unfold-pass-sparse pd)
                              (make-array 4 :adjustable t :fill-pointer 0)))))
        (replace outputs outputs :start2 drop)
        (fill outputs nil :start (- n drop))
        (setf (fill-pointer outputs) (- n drop))
        (replace states states :start2 drop)
        (fill states nil :start (- ns drop))
        (setf (fill-pointer states) (- ns drop)
              (unfold-pass-base pd) (+ base drop))))))

(defun fill-segments (u run pass k)
  "Complete the segments of PASS up to K, from the last completed one. A
segment's outputs and the checkpoint after it are stored only once the whole
segment has been stepped. Before adding segments, evict old ones."
  (let* ((pd (run-pass run pass))
         (states (unfold-pass-states pd))
         (outputs (unfold-pass-outputs pd))
         (last (unfold-run-last run)))
    (when (zerop (fill-pointer states))
      (let ((start (if (unfold-pass-start-p pd)
                       (unfold-pass-start pd)
                       (pass-start-state u run pass))))
        (setf (unfold-pass-start pd) start
              (unfold-pass-start-p pd) t)
        (vector-push-extend start states)))
    (when (<= (+ (unfold-pass-base pd) (fill-pointer outputs)) k)
      (evict-segments pd)
      (let ((base (unfold-pass-base pd)))
        (loop for i = (+ base (fill-pointer outputs))
              while (<= i k)
              do (multiple-value-bind (out state)
                     (step-segment u run pd i (aref states (- i base)))
                   (if (and last (= i last))
                       (setf (unfold-pass-end pd) state
                             (unfold-pass-end-p pd) t
                             (unfold-run-done run) (max pass (unfold-run-done run)))
                       (vector-push-extend state states))
                   (vector-push-extend out outputs)))))
    pd))

(defun pass-end-state (u run pass)
  "The state of PASS at the loop end."
  (unfold-pass-end (fill-segments u run pass (unfold-run-last run))))

(defun pass-start-state (u run pass)
  "The state at the start of PASS: init, or under a loop the end state of
the pass before. The passes before PASS are completed in order from the
nearest one whose start is kept (pass 0 if none), each finding its
predecessor's end cached, so the stack depth does not grow with PASS. Each
pass so completed trims the one before it (its end is now the next pass's
start), and old passes are dropped as the table grows, so a cold query of a
high pass keeps two passes in full and a bounded number of starts."
  (if (or (null (unfold-run-le run)) (zerop pass))
      (unfolding-init u)
      (loop for q from (or (nearest-kept-pass run pass) 0) below pass
            do (pass-end-state u run q)
               (when (> q 0) (trim-old-pass u run (1- q)))
               (drop-old-passes u run)
            finally (return (pass-end-state u run (1- pass))))))

;;; Querying

(defun segment-entry (out ws we v nth)
  "The index in the output vector OUT of the NTH (from 0) entry with whole
WS..WE and value V, or nil."
  (loop for i from 0 below (length out) by +entry-size+
        for ews = (svref out i)
        until (> ews ws)
        when (and (eql ews ws) (eql (svref out (+ i 1)) we)
                  (value= (svref out (+ i 2)) v))
          do (if (zerop nth) (return i) (decf nth))))

(defun evicted-segment-output (u run pd k)
  "The output vector of segment K of PD, evicted from its dense window:
from the query's memo, else replayed from the memo's next state when that
lies between the nearest sparse checkpoint and K, else from that checkpoint
(at most 63 segments back)."
  (let ((memo (unfold-pass-replay pd)))
    (or (cdr (assoc k (cddr memo)))
        (let* ((j (floor k +sparse-every+))
               (from (* j +sparse-every+))
               (state (aref (unfold-pass-sparse pd) j))
               (out nil))
          (when (and memo (<= from (first memo) k))
            (setf from (first memo) state (second memo)))
          (loop for i from from to k
                do (multiple-value-setq (out state) (step-segment u run pd i state)))
          (setf (unfold-pass-replay pd)
                (list* (1+ k) state (acons k out (cddr memo))))
          out))))

(defun segment-output (u run pd k)
  "The output vector of segment K of PD (completed): from the dense window,
or replayed if evicted."
  (let ((base (unfold-pass-base pd)))
    (if (>= k base)
        (aref (unfold-pass-outputs pd) (- k base))
        (evicted-segment-output u run pd k))))

(defun unfold-query (u start end ctx emit)
  (let ((loop (context-loop ctx)))
    (when (and loop (or (< start (car loop)) (> end (cdr loop))))
      (error 'pattern-error
             :pattern (unfolding-structure u) :start start :end end :context ctx
             :value loop
             :detail "a generator under a loop needs every queried position inside the loop"))
    (let* ((run (find-run u ctx))
           (r (unfold-run-r run))
           (le (unfold-run-le run))
           (pass (if (unfolding-repeat u) 0 (context-pass ctx)))
           (pd (run-pass run pass))
           (qctx (if (= pass (context-pass ctx)) ctx (unfold-pass-ctx pd)))
           (memo (unfold-pass-replay pd))
           (dups '()))
      ;; Complete every segment an emitted event can start in: up to the one
      ;; holding the last instant before END.
      (when (> end r)
        (fill-segments u run pass
                       (let ((k (grid-index qctx r end)))
                         (cond ((and le (>= end le)) (unfold-run-last run))
                               ((= (grid-point qctx r k) end) (1- k))
                               (t k)))))
      (trim-passes u run pass)
      (unwind-protect
           (%query (unfolding-structure u) start end qctx
                   (lambda (ws we ps pe v)
                     (unless ws (continuous-structure-error u start end qctx))
                     (when (>= ws r)
                       (let* ((out (segment-output u run pd (grid-index qctx r ws)))
                              (i (segment-entry out ws we v 0)))
                         (when i
                           ;; Identical events (same whole and value) take their
                           ;; outputs in emission order: the Nth fragment at a
                           ;; part start gets the Nth entry. This bookkeeping runs
                           ;; only when the segment holds two or more such entries.
                           (when (segment-entry out ws we v 1)
                             (let ((seen (find-if (lambda (d)
                                                    (and (eql (first d) ws) (eql (second d) we)
                                                         (eql (third d) ps)
                                                         (value= (fourth d) v)))
                                                  dups)))
                               (if seen
                                   (setf i (segment-entry out ws we v (incf (fifth seen))))
                                   (push (list ws we ps v 0) dups))))
                           (when i
                             (funcall emit ws we ps pe (svref out (+ i 3)))))))))
        ;; Restore the memo this query found: nil, or an outer query's.
        (unless (eq (unfold-pass-replay pd) memo)
          (setf (unfold-pass-replay pd) memo))))))

(defun unfold (structure init step &key (region-start 0) (salt 0) repeat-each-pass)
  "Return a pattern that steps a state through the onsets of STRUCTURE, in
onset order from REGION-START, a rational in beats (the loop start under a
loop), starting from INIT. STEP is (lambda (state value r)) returning (values output new-state):
VALUE is the structure event's value and R is (rand-at seed pass onset SALT).
STEP must not mutate STATE: cached checkpoints share it. Each event's value
is the output at its onset, and every fragment of the event carries it;
simultaneous events are stepped in the structure's emission order, and
identical simultaneous events (same whole and value) are matched to their
outputs in that order. An event with no onset in the region (it starts before
it, or the structure never gives its onset fragment) yields nothing, except
that an onset-less fragment identical in whole and value to a real event
carries that event's output: the two can't be told apart. Renderers trigger
only on onsets, so this changes no sound.

Under a loop pass p continues from the end of pass p - 1; with
REPEAT-EACH-PASS every pass starts from INIT as pass 0. SALT must be an
integer. A continuous STRUCTURE, and under a loop a queried position outside
it, signal PATTERN-ERROR. A function as an output signals FIELDS-ERROR.
Results are cached, so querying again, or in another order, gives the same
events. The cache is bounded: within a pass it keeps a checkpoint at each
cycle for the 64 most recent cycles queried and at every 64th cycle before
them, so a query into older time replays at most 63 cycles within a pass.
Under a loop, passes before the previous one keep only their start state,
and only for the 64 most recent passes and every 64th pass before them; a
pass queried again is recomputed from the nearest kept start, at most 63
passes back.

Examples:
(mapcar #'event-value
        (query (unfold (seq :x :x :x) 0
                       (lambda (state v r)
                         (declare (ignore v r))
                         (values state (+ state 1))))
               0 4))
=> (0 1 2)
(mapcar #'event-value
        (query (unfold (seq :x :x) 1
                       (lambda (state v r)
                         (declare (ignore v r))
                         (values (* state 10) (* state 10))))
               0 8))
=> (10 100 1000 10000)
(mapcar #'event-value
        (query (unfold (seq :x :x) 0
                       (lambda (state v r)
                         (declare (ignore v state))
                         (values (floor (* r 100)) 0)))
               0 4))
=> (16 83)
(mapcar #'event-value
        (query (unfold (seq :x :x) 0
                       (lambda (state v r)
                         (declare (ignore v state))
                         (values (floor (* r 100)) 0))
                       :repeat-each-pass t)
               0 4 (make-context :pass 1)))
=> (16 83)
(mapcar #'event-value
        (query (unfold (seq :x :x) 0
                       (lambda (state v r)
                         (declare (ignore v r))
                         (values state (+ state 1)))
                       :region-start 4)
               0 12))
=> (0 1 2 3)"
  (let ((structure (to-pattern structure)))
    (check-time region-start)
    (unless (integerp salt)
      (error 'pattern-error :value salt :detail "salt must be an integer"))
    (let ((u (make-unfolding structure init (coerce step 'function) salt
                             region-start repeat-each-pass)))
      (setf (gethash u *unfoldings*) t)
      (%make-pattern
       (lambda (start end ctx emit)
         (unless (= start end)
           (sb-thread:with-recursive-lock ((unfolding-lock u))
             (incf (unfolding-depth u))
             (unwind-protect (unfold-query u start end ctx emit)
               (decf (unfolding-depth u))))))
       ;; The events are the structure's, so a phrase keeps its length.
       (preserve-meta structure) nil
       (pattern-has-land-on-sam structure)
       (pattern-may-contain-swing structure)))))

(defun counter (structure &key (from 0) (by 1) (region-start 0) (salt 0)
                            repeat-each-pass)
  "Return a pattern that counts the onsets of STRUCTURE: its events have the
values FROM, FROM + BY, ... in onset order. FROM and BY must be numbers, else
PATTERN-ERROR is signalled. REGION-START, SALT and REPEAT-EACH-PASS are as for
UNFOLD.

Examples:
(mapcar #'event-value (query (counter (seq :a :b :c)) 0 4))
=> (0 1 2)
(mapcar #'event-value (query (counter (seq :a :b :c) :from 10 :by 5) 0 8))
=> (10 15 20 25 30 35)
(mapcar #'event-value
        (query (counter (seq :a :b)) 0 4
               (make-context :pass 1 :loop '(0 . 4))))
=> (2 3)
(mapcar #'event-value
        (query (counter (seq :a :b) :repeat-each-pass t) 0 4
               (make-context :pass 1 :loop '(0 . 4))))
=> (0 1)"
  (unless (and (numberp from) (numberp by))
    (error 'pattern-error :value (list from by)
                          :detail "counter needs numbers for :from and :by"))
  (unfold structure from
          (lambda (state value r)
            (declare (ignore value r))
            (values state (+ state by)))
          :region-start region-start :salt salt
          :repeat-each-pass repeat-each-pass))

(defun walk (structure &key (start 0) (max-step 1) low high (region-start 0)
                         (salt 0) repeat-each-pass)
  "Return a random walk over the onsets of STRUCTURE: the first event has the
value START, and each later one differs from the one before by a random
integer in [-MAX-STEP, MAX-STEP], clamped to [LOW, HIGH] where given. START
must be a number, MAX-STEP a non-negative integer and LOW and HIGH real
numbers or nil, else PATTERN-ERROR is signalled. REGION-START, SALT and
REPEAT-EACH-PASS are as for UNFOLD.

Examples:
(mapcar #'event-value (query (walk (seq 1 2 3 4)) 0 8))
=> (0 -1 -2 -1 0 -1 -2 -3)
(mapcar #'event-value
        (query (walk (seq 1 2 3 4) :start 60 :max-step 2 :low 58 :high 62) 0 8))
=> (60 58 58 60 62 60 59 58)"
  (unless (numberp start)
    (error 'pattern-error :value start :detail "walk needs a number for :start"))
  (unless (and (integerp max-step) (>= max-step 0))
    (error 'pattern-error :value max-step
                          :detail "walk needs an integer :max-step >= 0"))
  (unless (and (or (null low) (realp low)) (or (null high) (realp high)))
    (error 'pattern-error :value (list low high)
                          :detail "walk needs real numbers or nil for :low and :high"))
  (unfold structure start
          (lambda (state value r)
            (declare (ignore value))
            (let ((next (+ state (- (floor (* r (1+ (* 2 max-step)))) max-step))))
              (when low (setf next (max low next)))
              (when high (setf next (min high next)))
              (values state next)))
          :region-start region-start :salt salt
          :repeat-each-pass repeat-each-pass))

(defun markov (structure table &key start (region-start 0) (salt 0)
                                 repeat-each-pass)
  "Return a Markov chain over the onsets of STRUCTURE: the first event has
the state START as its value, and the state after each is chosen at random
from the current state's choices. TABLE is an alist (state . choices) with
non-empty choice lists; states are compared with VALUE=. START defaults to the
first key of TABLE. A TABLE that is not such an alist signals PATTERN-ERROR,
and so does a state missing from TABLE, when the pattern is queried.
REGION-START, SALT and REPEAT-EACH-PASS are as for UNFOLD.

Examples:
(mapcar #'event-value
        (query (markov (seq 1 2 3 4) '((:a :b) (:b :a :c) (:c :a))) 0 8))
=> (:A :B :A :B :C :A :B :A)
(mapcar #'event-value
        (query (markov (seq 1 2 3 4) '((:a :b) (:b :a :c) (:c :a)) :start :b)
               0 8))
=> (:B :A :B :C :A :B :A :B)
(handler-case (query (markov (seq 1 2) '((:a :z))) 0 4)
  (pattern-error () :signalled))
=> :SIGNALLED"
  (unless (and table (listp table)
               (every (lambda (e) (and (consp e) (consp (cdr e)))) table))
    (error 'pattern-error :value table
                          :detail "markov needs an alist of (state . non-empty choices)"))
  (unfold structure (if (null start) (car (first table)) start)
          (lambda (state value r)
            (declare (ignore value))
            (let ((choices (cdr (assoc state table :test #'value=))))
              (unless choices
                (error 'pattern-error
                       :value state :context *step-context*
                       :start *step-onset* :end *step-onset*
                       :detail "markov: a state is missing from the table (see the condition's value)"))
              (values state (nth (floor (* r (length choices))) choices))))
          :region-start region-start :salt salt
          :repeat-each-pass repeat-each-pass))
