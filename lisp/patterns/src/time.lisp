;;;; Exact time, the context and the cycle API.

(in-package #:nami-patterns)

(defun check-time (x)
  "Return X when it is an exact rational, else signal TIME-NOT-RATIONAL.
A float, infinity, NaN or non-number is not a time; for a finite float the
detail names the rational to write instead.

Examples:
(check-time 3/2)
=> 3/2
(handler-case (check-time 0.5) (time-not-rational () :signalled))
=> :SIGNALLED"
  (cond ((typep x 'rational) x)
        ((and (floatp x) (or (sb-ext:float-infinity-p x) (sb-ext:float-nan-p x)))
         (error 'time-not-rational
                :value x
                :detail (format nil "time must be an exact rational, got ~S" x)))
        ((floatp x)
         (error 'time-not-rational
                :value x
                :detail (format nil "time must be an exact rational: use ~A, not ~A"
                                (rationalize x) x)))
        (t (error 'time-not-rational
                  :value x
                  :detail (format nil "time must be an exact rational, got ~S" x)))))

(defstruct (context (:constructor %make-context
                        (cycle seed pass loop salt timeline
                         &optional cycle-explicit swing part (swap-beats 0) swing-pending))
                    (:copier nil))
  (cycle 4 :read-only t)
  (seed 0 :read-only t)
  (pass 0 :read-only t)
  (loop nil :read-only t)
  (salt 0 :read-only t)
  (timeline nil :read-only t)
  (cycle-explicit nil :read-only t)
  (swing nil :read-only t)
  (part nil :read-only t)
  (swap-beats 0 :read-only t)
  (swing-pending nil :read-only t))

(setf (documentation 'context-cycle 'function)
      "The context's cycle length in beats (a positive rational), :bar, or :free.

Examples:
(context-cycle (make-context))
=> 4
(context-cycle (make-context :cycle :free))
=> :FREE"
      (documentation 'context-seed 'function)
      "The context's random seed, an integer; 0 for a context made without one.

Examples:
(context-seed (make-context))
=> 0
(context-seed (make-context :seed 7))
=> 7"
      (documentation 'context-pass 'function)
      "The context's pass number, an integer >= 0; 0 for a context made without
one.

Examples:
(context-pass (make-context))
=> 0
(context-pass (make-context :pass 2))
=> 2"
      (documentation 'context-loop 'function)
      "The context's loop region, nil or a cons (start . end) of beats.

Examples:
(context-loop (make-context :loop '(0 . 8)))
=> (0 . 8)
(context-loop (make-context))
=> NIL"
      (documentation 'context-salt 'function)
      "The context's integer salt (for example a player's :salt); 0 by default.

Examples:
(context-salt (make-context))
=> 0
(context-salt (make-context :salt 3))
=> 3"
      (documentation 'context-timeline 'function)
      "The immutable TIMELINE-SNAPSHOT bound to CTX, or NIL.

Examples:
(context-timeline (make-context))
=> NIL
(timeline-snapshot-p (context-timeline (make-context :timeline (make-timeline))))
=> T"
      (documentation 'context-swing 'function)
      "The player-level swing spec bound to CTX, or NIL.

Examples:
(context-swing (make-context))
=> NIL
(context-swing (make-context :swing 1/3))
=> 1/3"
      (documentation 'context-part 'function)
      "The optional keyword part name bound to CTX for Level 3 timeline :SWING
lane lookup, or NIL.

Examples:
(context-part (make-context))
=> NIL
(context-part (make-context :part :drums))
=> :DRUMS"
      (documentation 'context-swap-beats 'function)
      "The exact rational beat position where a phrase starts playing (0 offline,
the swap point live). Used by (land-on :sam ...).

Examples:
(context-swap-beats (make-context))
=> 0
(context-swap-beats (make-context :swap-beats 8))
=> 8")

(declaim (notinline parse-swing-level))

(defun make-context (&key (cycle 4 cycle-p) (seed 0) (pass 0) loop (salt 0) timeline
                          swing part (swap-beats 0))
  "Return a query context. CYCLE is a positive rational number of beats, :BAR
(default when TIMELINE is given), or :FREE; SEED an integer; PASS an integer
>= 0; LOOP nil or a cons of rationals (start . end) with start < end; SALT an
integer (default 0); TIMELINE a TIMELINE or TIMELINE-SNAPSHOT (captured as
an immutable snapshot); SWING an optional player-level swing spec; PART an
optional keyword naming the part for timeline :SWING lookup; and SWAP-BEATS an
exact rational beat position (default 0) where a phrase starts playing.
Defaults without TIMELINE are a 4-beat cycle, seed 0, pass 0, no loop, salt 0,
no timeline, no swing, no part, and swap-beats 0.

Examples:
(context-cycle (make-context :cycle 2))
=> 2
(context-cycle (make-context :timeline (make-timeline)))
=> :BAR
(handler-case (make-context :cycle 0) (bad-span () :signalled))
=> :SIGNALLED"
  (let* ((snap (and timeline (timeline-snapshot timeline)))
         (cycle (if (and snap (not cycle-p)) :bar cycle)))
    (cond
      ((eq cycle :free) nil)
      ((eq cycle :bar)
       (unless snap
         (error 'pattern-error :value cycle
                               :detail "cycle :bar requires a :timeline")))
      (t
       (check-time cycle)
       (unless (plusp cycle)
         (error 'bad-span :value cycle
                          :detail "cycle length must be a positive rational, :bar, or :free"))))
    (unless (integerp seed)
      (error 'pattern-error :value seed :detail "seed must be an integer"))
    (unless (and (integerp pass) (>= pass 0))
      (error 'pattern-error :value pass :detail "pass must be an integer >= 0"))
    (unless (integerp salt)
      (error 'pattern-error :value salt :detail "salt must be an integer"))
    (when loop
      (unless (consp loop)
        (error 'pattern-error :value loop
                              :detail "loop must be nil or a cons (start . end)"))
      (check-time (car loop))
      (check-time (cdr loop))
      (unless (< (car loop) (cdr loop))
        (error 'bad-span :start (car loop) :end (cdr loop) :value loop
                         :detail "loop start must be before loop end")))
    (when swing
      (parse-swing-level swing))
    (unless (or (null part) (keywordp part))
      (error 'pattern-error :value part
                            :detail (format nil "context :part must be nil or a keyword, got ~S" part)))
    (check-time swap-beats)
    (%make-context cycle seed pass loop salt snap cycle-p swing part swap-beats nil)))

(defun context-with (ctx &key (cycle (context-cycle ctx) cycle-p) (seed (context-seed ctx))
                           (pass (context-pass ctx)) (loop (context-loop ctx))
                           (salt (context-salt ctx)) (timeline (context-timeline ctx))
                           (swing (context-swing ctx)) (part (context-part ctx))
                           (swap-beats (context-swap-beats ctx)))
  "Return a copy of CTX with the given slots changed. Slots not given keep
their value in CTX; the new values are checked as by MAKE-CONTEXT.

Examples:
(context-cycle (context-with (make-context) :cycle 2))
=> 2
(context-seed (context-with (make-context :seed 5) :cycle 2))
=> 5"
  (let ((nctx (make-context :cycle cycle :seed seed :pass pass :loop loop :salt salt
                            :timeline timeline :swing swing :part part :swap-beats swap-beats))
        (explicit (if cycle-p t (context-cycle-explicit ctx))))
    (%make-context (context-cycle nctx) (context-seed nctx) (context-pass nctx)
                   (context-loop nctx) (context-salt nctx) (context-timeline nctx)
                   explicit (context-swing nctx) (context-part nctx)
                   (context-swap-beats nctx) (context-swing-pending ctx))))

(defstruct (swing-pending (:constructor %make-swing-pending (pattern-swing part scale offset))
                          (:copier nil))
  "Internal state carried while delegating context/with-swing warp through
mixed/dynamic combinators. SCALE and OFFSET encode the affine map
t_inner = SCALE * t_outer + OFFSET."
  (pattern-swing nil :read-only t)
  (part nil :read-only t)
  (scale 1 :type rational :read-only t)
  (offset 0 :type rational :read-only t))

(sb-ext:define-load-time-global +default-swing-pending+
    (%make-swing-pending nil nil 1 0))

(defun context-with-swing-pending (ctx pending)
  "Return CTX with SWING-PENDING set to PENDING (returning CTX unchanged if already equal)."
  (if (eq (context-swing-pending ctx) pending)
      ctx
      (%make-context (context-cycle ctx) (context-seed ctx) (context-pass ctx)
                     (context-loop ctx) (context-salt ctx) (context-timeline ctx)
                     (context-cycle-explicit ctx) (context-swing ctx) (context-part ctx)
                     (context-swap-beats ctx) pending)))

(defun compose-swing-pending (ctx a b)
  "Compose child affine map t_child = A * t_inner + B onto CTX's SWING-PENDING.
Returns CTX unchanged when no swing is pending or when A = 1 and B = 0."
  (let ((sp (context-swing-pending ctx)))
    (if (or (null sp) (and (= a 1) (zerop b)))
        ctx
        (context-with-swing-pending
         ctx
         (%make-swing-pending (swing-pending-pattern-swing sp)
                              (swing-pending-part sp)
                              (* a (swing-pending-scale sp))
                              (+ (* a (swing-pending-offset sp)) b))))))

(defun cycle-length (ctx)
  (let ((c (context-cycle ctx)))
    (when (eq c :free)
      (error 'no-cycle :context ctx
                       :detail "this context has a free cycle (:free): there is no cycle to measure"))
    c))

(declaim (notinline timeline-snapshot-meter-segments
                    timeline-snapshot-has-swing
                    timeline-snapshot-bar-cache-1
                    timeline-snapshot-bar-cache-2
                    (setf timeline-snapshot-bar-cache-1)
                    (setf timeline-snapshot-bar-cache-2)))

(declaim (inline context-has-swing-p))
(defun context-has-swing-p (ctx)
  "True when CTX has either a player-level :SWING or a timeline with a :SWING lane."
  (or (not (null (context-swing ctx)))
      (let ((tl (context-timeline ctx)))
        (and tl (timeline-snapshot-has-swing tl)))))

(defun bar-index->beats (snap bar-num)
  "Convert any integer BAR-NUM (1-based, including <= 0 for negative cycles)
to its start in beats on SNAP."
  (let* ((segs (timeline-snapshot-meter-segments snap))
         (chosen (first segs)))
    (when (> bar-num 1)
      (dolist (seg segs)
        (when (<= (first seg) bar-num)
          (setf chosen seg))))
    (let ((sbar (first chosen))
          (sbeat (second chosen))
          (blen (third chosen)))
      (+ sbeat (* (- bar-num sbar) blen)))))

(defun store-bar-cache (snap n cs ce blen)
  "Publish an immutable #(n cs ce blen) vector into SNAP's 2-slot cache."
  (let ((entry (vector n cs ce blen))
        (prev (timeline-snapshot-bar-cache-1 snap)))
    (sb-thread:barrier (:write))
    (setf (timeline-snapshot-bar-cache-2 snap) prev
          (timeline-snapshot-bar-cache-1 snap) entry)
    entry))

(defun cached-bar-bounds (snap n)
  "Return (values cs ce blen) for 0-based cycle N (= bar N + 1) on SNAP,
using SNAP's 2-slot lock-free cache of immutable #(n cs ce blen) vectors."
  (let ((e1 (timeline-snapshot-bar-cache-1 snap)))
    (when (and e1 (eql (svref e1 0) n))
      (return-from cached-bar-bounds
        (values (svref e1 1) (svref e1 2) (svref e1 3)))))
  (let ((e2 (timeline-snapshot-bar-cache-2 snap)))
    (when (and e2 (eql (svref e2 0) n))
      (return-from cached-bar-bounds
        (values (svref e2 1) (svref e2 2) (svref e2 3)))))
  (let* ((bar-num (1+ n))
         (segs (timeline-snapshot-meter-segments snap))
         (chosen (first segs)))
    (when (> bar-num 1)
      (dolist (seg segs)
        (when (<= (first seg) bar-num)
          (setf chosen seg))))
    (let* ((sbar (first chosen))
           (sbeat (second chosen))
           (blen (third chosen))
           (cs (+ sbeat (* (- bar-num sbar) blen)))
           (ce (+ cs blen)))
      (store-bar-cache snap n cs ce blen)
      (values cs ce blen))))

(defun cached-bar-for-beat (snap beat)
  "Return (values n cs ce blen) for BEAT on SNAP (0-based cycle N = bar - 1),
using SNAP's 2-slot lock-free cache of immutable #(n cs ce blen) vectors."
  (let ((e1 (timeline-snapshot-bar-cache-1 snap)))
    (when (and e1 (<= (svref e1 1) beat) (< beat (svref e1 2)))
      (return-from cached-bar-for-beat
        (values (svref e1 0) (svref e1 1) (svref e1 2) (svref e1 3)))))
  (let ((e2 (timeline-snapshot-bar-cache-2 snap)))
    (when (and e2 (<= (svref e2 1) beat) (< beat (svref e2 2)))
      (return-from cached-bar-for-beat
        (values (svref e2 0) (svref e2 1) (svref e2 2) (svref e2 3)))))
  (let* ((segs (timeline-snapshot-meter-segments snap))
         (seg (if (< beat 0)
                  (first segs)
                  (let ((chosen (first segs)))
                    (dolist (s segs chosen)
                      (when (<= (second s) beat)
                        (setf chosen s))))))
         (sbar (first seg))
         (sbeat (second seg))
         (blen (third seg))
         (q (floor (- beat sbeat) blen))
         (n (+ sbar q -1))
         (cs (+ sbeat (* q blen)))
         (ce (+ cs blen)))
    (store-bar-cache snap n cs ce blen)
    (values n cs ce blen)))

(defun cycle-of (ctx time)
  "Return the integer index of the cycle of CTX containing TIME, a rational.
Cycles are numbered from 0. Signal NO-CYCLE when the cycle of CTX is :free.

Examples:
(cycle-of (make-context) 9)
=> 2
(cycle-of (make-context :cycle 1) -1/2)
=> -1"
  (let ((c (cycle-length ctx)))
    (if (eq c :bar)
        (values (cached-bar-for-beat (context-timeline ctx) (check-time time)))
        (values (floor (check-time time) c)))))

(defun check-cycle-index (n)
  (unless (integerp n)
    (error 'pattern-error :value n
                          :detail (format nil "a cycle index must be an integer, got ~S" n)))
  n)

(defun cycle-start (ctx n)
  "Return the start, in beats, of cycle N, an integer (numbered from 0), in CTX.

Examples:
(cycle-start (make-context) 2)
=> 8
(cycle-start (make-context :cycle 3/2) 2)
=> 3"
  (let ((c (cycle-length ctx))
        (idx (check-cycle-index n)))
    (if (eq c :bar)
        (values (cached-bar-bounds (context-timeline ctx) idx))
        (* idx c))))

(defun cycle-end (ctx n)
  "Return the end, in beats, of cycle N, an integer (numbered from 0), in CTX.

Examples:
(cycle-end (make-context) 2)
=> 12"
  (let ((c (cycle-length ctx))
        (idx (check-cycle-index n)))
    (if (eq c :bar)
        (nth-value 1 (cached-bar-bounds (context-timeline ctx) idx))
        (* (1+ idx) c))))

(defun cycle-length-of (ctx n)
  "The length in beats of cycle N, found through cycle-start and cycle-end."
  (let ((c (cycle-length ctx)))
    (if (eq c :bar)
        (nth-value 2 (cached-bar-bounds (context-timeline ctx) (check-cycle-index n)))
        c)))

(defun map-cycles (fn ctx start end)
  "Call (FN n s e) for each cycle piece of [START, END) in CTX, in order. N is
the cycle's index (numbered from 0); S and E are the piece's bounds, the part
of the cycle inside the span. START and END must be rationals. Return nil.

Examples:
(let ((pieces '()))
  (map-cycles (lambda (n s e) (push (list n s e) pieces)) (make-context) 2 9)
  (nreverse pieces))
=> ((0 2 4) (1 4 8) (2 8 9))"
  (check-time start)
  (check-time end)
  (let ((len (cycle-length ctx)))
    (if (eq len :bar)
        (let ((tl (context-timeline ctx)))
          (multiple-value-bind (n cs ce) (cached-bar-for-beat tl start)
            (loop while (< cs end)
                  do (funcall fn n (max start cs) (min end ce))
                     (incf n)
                     (if (< ce end)
                         (multiple-value-setq (cs ce) (cached-bar-bounds tl n))
                         (setf cs ce)))))
        (loop with n = (floor start len)
              for cs = (* n len)
              while (< cs end)
              do (funcall fn n (max start cs) (min end (+ cs len)))
                 (incf n)))))
