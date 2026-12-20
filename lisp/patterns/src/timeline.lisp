;;;; Timelines, immutable snapshots, bar positions, meter maps, and tempo maps.

(in-package #:nami-patterns)

;;; Positions

(defstruct (bar-pos (:constructor %make-bar-pos (bar beat))
                    (:copier nil))
  (bar 1 :type (integer 1) :read-only t)
  (beat 1 :type rational :read-only t))

(setf (documentation 'bar-pos-p 'function)
      "Return T when OBJECT is a BAR-POS created by BAR, else NIL.

Examples:
(bar-pos-p (bar 5))
=> T"
      (documentation 'bar-pos-bar 'function)
      "The 1-based bar number of BAR-POS.

Examples:
(bar-pos-bar (bar 5 3/2))
=> 5"
      (documentation 'bar-pos-beat 'function)
      "The 1-based beat within the bar of BAR-POS, an exact rational.

Examples:
(bar-pos-beat (bar 5 3/2))
=> 3/2")

(defun bar (n &optional (beat 1))
  "Return a 1-based bar position for bar N (integer >= 1) and 1-based BEAT
within the bar (exact rational >= 1, default 1). For example, (bar 5 1) is the
downbeat of bar 5, and (bar 5 3/2) is \"the and of 1\".

Examples:
(bar-pos-bar (bar 5 1))
=> 5
(bar-pos-beat (bar 5 3/2))
=> 3/2"
  (unless (integerp n)
    (error 'pattern-error :value n
                          :detail (format nil "bar number must be an integer >= 1, got ~S" n)))
  (unless (>= n 1)
    (error 'bad-span :value n
                     :detail (format nil "bar number must be >= 1, got ~S" n)))
  (check-time beat)
  (unless (>= beat 1)
    (error 'bad-span :value beat
                     :detail (format nil "beat within bar must be >= 1, got ~S" beat)))
  (%make-bar-pos n beat))

(defun beats (n)
  "Validate and return N as an exact rational number of beats. A float signals
TIME-NOT-RATIONAL.

Examples:
(beats 5)
=> 5
(beats 3/2)
=> 3/2"
  (check-time n))

;;; Lane entries and timeline snapshots

(defstruct (lane-entry (:constructor make-lane-entry (pos value kind curve))
                       (:copier nil))
  (pos 0 :read-only t)
  (value nil :read-only t)
  (kind :held :read-only t)
  (curve :linear :read-only t))

(defstruct (timeline-snapshot
            (:constructor %make-timeline-snapshot
                (id name beat-unit ratio parent-snapshot version lanes resolved-lanes
                    loop-spec loop meter-segments tempo-segments has-swing))
            (:copier nil))
  (id nil :read-only t)
  (name nil :read-only t)
  (beat-unit 1/4 :type rational :read-only t)
  (ratio 1 :type rational :read-only t)
  (parent-snapshot nil :read-only t)
  (version 0 :type integer :read-only t)
  (lanes nil :type list :read-only t)
  (resolved-lanes nil :type list :read-only t)
  (loop-spec nil :read-only t)
  (loop nil :read-only t)
  (meter-segments nil :type list :read-only t)
  (tempo-segments nil :type list :read-only t)
  (has-swing nil :read-only t)
  ;; 2-slot lock-free cache of immutable #(cycle-n cs ce blen) vectors.
  (bar-cache-1 nil)
  (bar-cache-2 nil))

(defstruct (timeline (:constructor %make-timeline (id lock parent snapshot))
                     (:conc-name %timeline-)
                     (:copier nil))
  (id 0 :read-only t)
  (lock (sb-thread:make-mutex :name "timeline") :read-only t)
  (parent nil :read-only t)
  (snapshot nil))

(defun written-pos-equal-p (a b)
  "True when two as-written positions (BAR-POS or rational beats) are identical."
  (cond
    ((and (bar-pos-p a) (bar-pos-p b))
     (and (= (bar-pos-bar a) (bar-pos-bar b))
          (= (bar-pos-beat a) (bar-pos-beat b))))
    ((or (bar-pos-p a) (bar-pos-p b)) nil)
    (t (eql a b))))

(defun resolve-pos-with-segs (segs pos &key strict)
  "Resolve POS (BAR-POS or rational beats) to exact rational beats using SEGS."
  (if (bar-pos-p pos)
      (let ((bar-num (bar-pos-bar pos))
            (beat-in (bar-pos-beat pos))
            (chosen (first segs)))
        (dolist (seg segs)
          (when (<= (first seg) bar-num)
            (setf chosen seg)))
        (destructuring-bind (sbar sbeat blen m) chosen
          (declare (ignore m))
          (when (and strict (>= (- beat-in 1) blen))
            (error 'bad-span :value pos
                             :detail (format nil "beat ~A is past end of bar ~A (length ~A)"
                                             beat-in bar-num blen)))
          (+ sbeat (* (- bar-num sbar) blen) (- beat-in 1))))
      pos))

(defun scale-meter-by-ratio (m ratio)
  "Return M with its BEAT-UNIT divided by RATIO so METER-BAR-LENGTH,
METER-ANGA-AT, and METER-METRIC-WEIGHT operate in the derived timeline's beats."
  (if (= ratio 1)
      m
      (%make-meter (meter-numerator m) (meter-denominator m)
                   (meter-grouping m) (meter-angas m) (meter-name m)
                   (/ (meter-beat-unit m) ratio))))

(defun build-merged-meter-segments (ratio parent-snap local-meter-entries)
  "Inherit PARENT-SNAP's meter segments (scaled by RATIO) only up to the first
bar in LOCAL-METER-ENTRIES; from that bar onward only LOCAL-METER-ENTRIES apply."
  (let ((cutoff (and local-meter-entries
                     (reduce #'min local-meter-entries :key #'lane-entry-pos)))
        (items '()))
    (when parent-snap
      (dolist (seg (timeline-snapshot-meter-segments parent-snap))
        (destructuring-bind (sbar sbeat pblen pm) seg
          (declare (ignore sbeat))
          (when (or (null cutoff) (< sbar cutoff))
            (push (list sbar (* pblen ratio) (scale-meter-by-ratio pm ratio)) items)))))
    (dolist (e local-meter-entries)
      (let ((b (lane-entry-pos e))
            (m (lane-entry-value e)))
        (push (list b (meter-bar-length m) m) items)))
    (setf items (sort items #'< :key #'first))
    (let ((segs '())
          (cur-bar 1)
          (cur-beat 0)
          (cur-len (second (first items)))
          (cur-meter (third (first items))))
      (dolist (it (rest items))
        (destructuring-bind (b len m) it
          (let ((end-beat (+ cur-beat (* (- b cur-bar) cur-len))))
            (push (list cur-bar cur-beat cur-len cur-meter) segs)
            (setf cur-bar b
                  cur-beat end-beat
                  cur-len len
                  cur-meter m))))
      (push (list cur-bar cur-beat cur-len cur-meter) segs)
      (nreverse segs))))

(defun validate-bar-entries-against-meter (tl-name lanes loop-spec meter-segs)
  "Verify every as-written (bar n beat) entry in LANES and LOOP-SPEC fits within
its bar under METER-SEGS; signal TIMELINE-ERROR naming the entry otherwise."
  (flet ((check-pos (lane pos)
           (when (bar-pos-p pos)
             (let ((bar-num (bar-pos-bar pos))
                   (beat-in (bar-pos-beat pos))
                   (chosen (first meter-segs)))
               (dolist (seg meter-segs)
                 (when (<= (first seg) bar-num)
                   (setf chosen seg)))
               (let ((blen (third chosen)))
                 (when (>= (- beat-in 1) blen)
                   (error 'timeline-error
                          :timeline tl-name
                          :lane lane
                          :bar bar-num
                          :beat beat-in
                          :detail (format nil "meter change leaves ~S entry at (bar ~D ~A) past end of bar ~D (length ~A)"
                                          lane bar-num beat-in bar-num blen))))))))
    (dolist (cell lanes)
      (unless (eq (car cell) :meter)
        (dolist (e (cdr cell))
          (check-pos (car cell) (lane-entry-pos e)))))
    (when (and (consp loop-spec) (not (eq (car loop-spec) :bars)))
      (check-pos :loop (car loop-spec))
      (check-pos :loop (cdr loop-spec)))))

(defun resolve-lane-entries (segs entries)
  "Resolve as-written ENTRIES against SEGS and return a list sorted by beat.
If two as-written entries resolve to the same beat, the later (more recently
set) entry wins so ramps target the active value."
  (let ((resolved '()))
    (dolist (e entries)
      (let ((b (resolve-pos-with-segs segs (lane-entry-pos e))))
        (setf resolved (remove b resolved :key #'lane-entry-pos :test #'eql))
        (push (make-lane-entry b (lane-entry-value e) (lane-entry-kind e) (lane-entry-curve e))
              resolved)))
    (sort resolved #'< :key #'lane-entry-pos)))

(defun build-merged-tempo-segments (ratio parent-snap local-resolved-tempo)
  "Inherit PARENT-SNAP's tempo segments (scaled by RATIO) only up to the first
beat in LOCAL-RESOLVED-TEMPO; from that beat onward only LOCAL-RESOLVED-TEMPO applies."
  (let ((cutoff (and local-resolved-tempo
                     (reduce #'min local-resolved-tempo :key #'lane-entry-pos)))
        (entries '()))
    (when parent-snap
      (dolist (seg (timeline-snapshot-tempo-segments parent-snap))
        (destructuring-bind (b0 b1 s0 s1 bpm0 bpm1 kind curve) seg
          (declare (ignore b1 s0 s1 bpm1))
          (let ((scaled-b (* b0 ratio)))
            (when (or (null cutoff) (< scaled-b cutoff))
              (push (make-lane-entry scaled-b (* bpm0 ratio) kind curve) entries))))))
    (dolist (e local-resolved-tempo)
      (push e entries))
    (setf entries (stable-sort entries #'< :key #'lane-entry-pos))
    (build-tempo-segments entries)))

(defun resolve-loop-spec (segs loop-spec)
  "Resolve as-written LOOP-SPEC against SEGS into (START-BEATS . END-BEATS) or NIL."
  (cond
    ((null loop-spec) nil)
    ((eq (car loop-spec) :bars)
     (cons (resolve-pos-with-segs segs (bar 1))
           (resolve-pos-with-segs segs (bar (1+ (cdr loop-spec))))))
    (t
     (let ((ls (resolve-pos-with-segs segs (car loop-spec)))
           (le (resolve-pos-with-segs segs (cdr loop-spec))))
       (when (< ls le)
         (cons ls le))))))

(defun build-snapshot (id name beat-unit ratio parent-snap version lanes loop-spec)
  "Construct an immutable TIMELINE-SNAPSHOT with merged meter/tempo segments
and pre-resolved lane entries and loop bounds."
  (let* ((meter-segs (build-merged-meter-segments
                      ratio parent-snap (cdr (assoc :meter lanes))))
         (_ (validate-bar-entries-against-meter name lanes loop-spec meter-segs))
         (resolved-lanes
           (loop for (lane . entries) in lanes
                 unless (eq lane :meter)
                   collect (cons lane (resolve-lane-entries meter-segs entries))))
         (tempo-segs (build-merged-tempo-segments
                      ratio parent-snap (cdr (assoc :tempo resolved-lanes))))
         (loop-beats (resolve-loop-spec meter-segs loop-spec))
         (has-swing (or (not (null (cdr (assoc :swing resolved-lanes))))
                        (and parent-snap (timeline-snapshot-has-swing parent-snap)))))
    (declare (ignore _))
    (%make-timeline-snapshot
     id name beat-unit ratio parent-snap version
     lanes resolved-lanes loop-spec loop-beats
     meter-segs tempo-segs has-swing)))

(defun snapshot-with-lanes (snap lanes &key (loop-spec (timeline-snapshot-loop-spec snap) loop-p)
                                         (parent-snapshot (timeline-snapshot-parent-snapshot snap) parent-p)
                                         (version (1+ (timeline-snapshot-version snap))))
  (build-snapshot
   (timeline-snapshot-id snap)
   (timeline-snapshot-name snap)
   (timeline-snapshot-beat-unit snap)
   (timeline-snapshot-ratio snap)
   (if parent-p parent-snapshot (timeline-snapshot-parent-snapshot snap))
   version
   lanes
   (if loop-p loop-spec (timeline-snapshot-loop-spec snap))))

(setf (documentation 'timeline-snapshot 'type)
      "An immutable snapshot of a TIMELINE at a specific version.

Examples:
(timeline-snapshot-p (timeline-snapshot (make-timeline)))
=> T"
      (documentation 'timeline-p 'function)
      "Return T when OBJECT is a TIMELINE, else NIL.

Examples:
(timeline-p (make-timeline))
=> T"
      (documentation 'timeline-snapshot-p 'function)
      "Return T when OBJECT is an immutable TIMELINE-SNAPSHOT, else NIL.

Examples:
(timeline-snapshot-p (timeline-snapshot (make-timeline)))
=> T"
      (documentation 'timeline-snapshot-version 'function)
      "The monotonic integer version of TIMELINE-SNAPSHOT.

Examples:
(integerp (timeline-snapshot-version (timeline-snapshot (make-timeline))))
=> T")

(defun timeline-snapshot (tl-or-snap)
  "Return an immutable TIMELINE-SNAPSHOT for TL-OR-SNAP. If TL-OR-SNAP is
already a snapshot, return it directly; if it is a TIMELINE, capture its
current snapshot (along with its parent's snapshot, if derived).

Examples:
(timeline-snapshot-p (timeline-snapshot (make-timeline)))
=> T"
  (cond
    ((timeline-snapshot-p tl-or-snap) tl-or-snap)
    ((timeline-p tl-or-snap)
     (let* ((snap (sb-thread:with-mutex ((%timeline-lock tl-or-snap))
                    (%timeline-snapshot tl-or-snap)))
            (parent (%timeline-parent tl-or-snap)))
       (if parent
           ;; Ensure parent snapshot is fresh and frozen alongside this snapshot.
           (let ((psnap (timeline-snapshot parent)))
             (if (eq psnap (timeline-snapshot-parent-snapshot snap))
                 snap
                 (sb-thread:with-mutex ((%timeline-lock tl-or-snap))
                   (let ((cur (%timeline-snapshot tl-or-snap)))
                     (cond
                       ((eq psnap (timeline-snapshot-parent-snapshot cur)) cur)
                       ;; Only overwrite if no other thread already refreshed with a newer parent snapshot.
                       ((eq (timeline-snapshot-parent-snapshot cur)
                            (timeline-snapshot-parent-snapshot snap))
                        (let ((rebuilt (snapshot-with-lanes
                                        cur (timeline-snapshot-lanes cur)
                                        :parent-snapshot psnap
                                        :version (timeline-snapshot-version cur))))
                          (setf (%timeline-snapshot tl-or-snap) rebuilt)
                          rebuilt))
                       (t cur))))))
           snap)))
    (t (error 'pattern-error :value tl-or-snap
                             :detail (format nil "expected a timeline or timeline-snapshot, got ~S" tl-or-snap)))))

(defvar *query-snapshots* nil
  "Per-query alist cell (NIL . ((id . snapshot) ...)) freezing timeline snapshots across subqueries.")

(defun query-timeline-snapshot (tl-or-snap ctx)
  "Return the frozen TIMELINE-SNAPSHOT for TL-OR-SNAP within the current query,
reusing CTX's snapshot when it is for the same timeline or the per-query cache."
  (cond
    ((timeline-snapshot-p tl-or-snap) tl-or-snap)
    ((timeline-p tl-or-snap)
     (let* ((ctx-snap (and ctx (context-timeline ctx)))
            (id (%timeline-id tl-or-snap)))
       (cond
         ((and ctx-snap (eql (timeline-snapshot-id ctx-snap) id))
          ctx-snap)
         (*query-snapshots*
          (or (cdr (assoc id (cdr *query-snapshots*) :test #'eql))
              (let ((snap (timeline-snapshot tl-or-snap)))
                (push (cons id snap) (cdr *query-snapshots*))
                snap)))
         (t (timeline-snapshot tl-or-snap)))))
    (t (timeline-snapshot tl-or-snap))))

(defun timeline-parent (tl)
  "Return the parent TIMELINE of TL, or NIL if TL is independent.

Examples:
(timeline-parent (make-timeline))
=> NIL"
  (if (timeline-p tl) (%timeline-parent tl) nil))

(defun timeline-name (tl)
  "Return the name of TL (a TIMELINE or TIMELINE-SNAPSHOT), or NIL.

Examples:
(timeline-name (make-timeline :name :main))
=> :MAIN"
  (timeline-snapshot-name (timeline-snapshot tl)))

(defun timeline-beat-unit (tl)
  "Return the beat unit (note value of 1 beat, default 1/4) of TL.

Examples:
(timeline-beat-unit (make-timeline))
=> 1/4"
  (timeline-snapshot-beat-unit (timeline-snapshot tl)))

(defun timeline-ratio (tl)
  "Return the speed ratio of TL relative to its parent (1 if independent).

Examples:
(timeline-ratio (make-timeline))
=> 1"
  (timeline-snapshot-ratio (timeline-snapshot tl)))

(defun timeline-version (tl)
  "Return the monotonic version integer of TL.

Examples:
(integerp (timeline-version (make-timeline)))
=> T"
  (timeline-snapshot-version (timeline-snapshot tl)))

;;; Meter map

(defun build-meter-segments (entries)
  "Build a list of (start-bar start-beat bar-length meter) from sorted :meter entries."
  (let ((segs '())
        (cur-bar 1)
        (cur-beat 0)
        (cur-meter (lane-entry-value (first entries))))
    (dolist (e (rest entries))
      (let* ((b (lane-entry-pos e))
             (len (meter-bar-length cur-meter))
             (end-beat (+ cur-beat (* (- b cur-bar) len))))
        (push (list cur-bar cur-beat len cur-meter) segs)
        (setf cur-bar b
              cur-beat end-beat
              cur-meter (lane-entry-value e))))
    (push (list cur-bar cur-beat (meter-bar-length cur-meter) cur-meter) segs)
    (nreverse segs)))

;;; Tempo map & integration

(defun eval-curve-u (u curve)
  "Map normalized u in [0, 1] along CURVE (:linear, :sine, :smoothstep, or real > 0)."
  (let ((uf (coerce u 'double-float)))
    (cond
      ((or (eq curve :linear) (null curve)) uf)
      ((eq curve :sine)
       (/ (- 1d0 (cos (* pi uf))) 2d0))
      ((eq curve :smoothstep)
       (* uf uf (- 3d0 (* 2d0 uf))))
      ((realp curve)
       (expt uf (coerce curve 'double-float)))
      (t (error 'pattern-error :value curve
                               :detail (format nil "unknown ramp curve ~S" curve))))))

(defun eval-tempo-segment (b0 b1 bpm0 bpm1 kind curve beat)
  "Evaluate tempo (bpm) at BEAT within [b0, b1]."
  (cond
    ((or (eq kind :held) (null b1) (= b0 b1) (= bpm0 bpm1))
     bpm0)
    ((= beat b0) bpm0)
    ((= beat b1) bpm1)
    ((or (eq curve :linear) (null curve))
     (+ bpm0 (* (- bpm1 bpm0) (/ (- beat b0) (- b1 b0)))))
    ((eq curve :exp)
     (let ((u (coerce (/ (- beat b0) (- b1 b0)) 'double-float)))
       (* (coerce bpm0 'double-float)
          (expt (/ (coerce bpm1 'double-float) (coerce bpm0 'double-float)) u))))
    (t
     (let* ((u (/ (- beat b0) (- b1 b0)))
            (w (eval-curve-u u curve)))
       (+ (coerce bpm0 'double-float)
          (* (- (coerce bpm1 'double-float) (coerce bpm0 'double-float)) w))))))

(defun simpson-seconds (b0 b1 bpm0 bpm1 kind curve target-beat)
  "Composite Simpson's rule for integral of 60 / T(b) from b0 to target-beat."
  (let* ((n 64)
         (a (coerce b0 'double-float))
         (b (coerce target-beat 'double-float))
         (h (/ (- b a) n))
         (sum (+ (/ 60d0 (coerce (eval-tempo-segment b0 b1 bpm0 bpm1 kind curve b0) 'double-float))
                 (/ 60d0 (coerce (eval-tempo-segment b0 b1 bpm0 bpm1 kind curve target-beat) 'double-float)))))
    (loop for i from 1 below n
          for x = (+ a (* i h))
          for tb = (coerce (eval-tempo-segment b0 b1 bpm0 bpm1 kind curve x) 'double-float)
          do (incf sum (* (if (oddp i) 4d0 2d0) (/ 60d0 tb))))
    (* (/ h 3d0) sum)))

(defun segment-dt (b0 b1 bpm0 bpm1 kind curve target-beat)
  "Seconds elapsed from b0 to target-beat within segment [b0, b1]."
  (let ((db (- target-beat b0)))
    (cond
      ((zerop db) 0)
      ((or (eq kind :held) (null b1) (= b0 b1) (= bpm0 bpm1))
       (* db (/ 60 bpm0)))
      ((eq curve :linear)
       (let* ((span (coerce (- b1 b0) 'double-float))
              (t0 (coerce bpm0 'double-float))
              (t1 (coerce bpm1 'double-float))
              (tb (+ t0 (* (- t1 t0) (/ (coerce db 'double-float) span)))))
         (* (/ (* 60d0 span) (- t1 t0)) (log (/ tb t0)))))
    ((eq curve :exp)
       (let* ((span (coerce (- b1 b0) 'double-float))
              (t0 (coerce bpm0 'double-float))
              (t1 (coerce bpm1 'double-float))
              (tb (* t0 (expt (/ t1 t0) (/ (coerce db 'double-float) span)))))
         (* (/ (* 60d0 span) (log (/ t1 t0))) (- (/ 1d0 t0) (/ 1d0 tb)))))
      (t
       (simpson-seconds b0 b1 bpm0 bpm1 kind curve target-beat)))))

(defun segment-db (b0 b1 bpm0 bpm1 kind curve dt)
  "Beats elapsed from b0 for DT seconds within segment [b0, b1]."
  (cond
    ((zerop dt) 0)
    ((or (eq kind :held) (null b1) (= b0 b1) (= bpm0 bpm1))
     (* dt (/ bpm0 60)))
    ((eq curve :linear)
     (let* ((span (coerce (- b1 b0) 'double-float))
            (t0 (coerce bpm0 'double-float))
            (t1 (coerce bpm1 'double-float))
            (dtf (coerce dt 'double-float))
            (tb (* t0 (exp (/ (* dtf (- t1 t0)) (* 60d0 span))))))
       (* span (/ (- tb t0) (- t1 t0)))))
    ((eq curve :exp)
     (let* ((span (coerce (- b1 b0) 'double-float))
            (t0 (coerce bpm0 'double-float))
            (t1 (coerce bpm1 'double-float))
            (dtf (coerce dt 'double-float))
            (inv-tb (- (/ 1d0 t0) (/ (* dtf (log (/ t1 t0))) (* 60d0 span))))
            (tb (/ 1d0 inv-tb)))
       (* span (/ (log (/ tb t0)) (log (/ t1 t0))))))
    (t
     ;; Bisection on [b0, b1]
     (let ((lo (coerce b0 'double-float))
           (hi (coerce b1 'double-float))
           (dtf (coerce dt 'double-float)))
       (dotimes (i 60)
         (let* ((mid (* 0.5d0 (+ lo hi)))
                (s (simpson-seconds b0 b1 bpm0 bpm1 kind curve mid)))
           (if (< s dtf) (setf lo mid) (setf hi mid))))
       (- (* 0.5d0 (+ lo hi)) (coerce b0 'double-float))))))

(defun build-tempo-segments (entries)
  "Build a list of (b0 b1 s0 s1 bpm0 bpm1 kind curve) from sorted :tempo entries,
anchored so 0 beats falls at 0 seconds."
  (let ((segs '())
        (s0 0))
    (loop for tail on entries
          for e = (first tail)
          for next = (second tail)
          for b0 = (lane-entry-pos e)
          for bpm0 = (lane-entry-value e)
          for kind = (lane-entry-kind e)
          for curve = (lane-entry-curve e)
          do (if next
                 (let* ((b1 (lane-entry-pos next))
                        (bpm1 (lane-entry-value next))
                        (s1 (+ s0 (segment-dt b0 b1 bpm0 bpm1 kind curve b1))))
                   (push (list b0 b1 s0 s1 bpm0 bpm1 kind curve) segs)
                   (setf s0 s1))
                 (push (list b0 nil s0 nil bpm0 bpm0 kind curve) segs)))
    (setf segs (nreverse segs))
    ;; Anchor 0 beats at 0 seconds.
    (let* ((zero-seg (let ((chosen (first segs)))
                       (dolist (seg segs chosen)
                         (when (<= (first seg) 0)
                           (setf chosen seg)))))
           (offset (destructuring-bind (b0 b1 s0 s1 bpm0 bpm1 kind curve) zero-seg
                     (declare (ignore s1))
                     (if (< 0 b0)
                         (+ s0 (* (- 0 b0) (/ 60 bpm0)))
                         (+ s0 (segment-dt b0 b1 bpm0 bpm1 kind curve 0))))))
      (if (zerop offset)
          segs
          (mapcar (lambda (seg)
                    (destructuring-bind (b0 b1 s0 s1 bpm0 bpm1 kind curve) seg
                      (list b0 b1 (- s0 offset) (and s1 (- s1 offset))
                            bpm0 bpm1 kind curve)))
                  segs)))))

;;; Timeline construction

(defun check-bpm-val (bpm)
  (check-time bpm)
  (unless (plusp bpm)
    (error 'pattern-error :value bpm
                          :detail (format nil "tempo bpm must be positive, got ~S" bpm)))
  bpm)

(defvar *timeline-id-counter* (cons 0 nil))

(defun make-timeline (&key name (meter '(4 4) meter-p) (tempo 120 tempo-p) (beat-unit 1/4 beat-unit-p) parent (ratio 1))
  "Return a new TIMELINE with optional NAME. Defaults: METER 4/4, TEMPO 120 bpm,
BEAT-UNIT 1/4 (quarter note), no parent (RATIO 1), no swing, no loop, and no
default :HARMONY or :SCALE. When PARENT is given, :METER, :TEMPO, and :BEAT-UNIT
inherit from PARENT unless explicitly provided.

Examples:
(tempo-at (make-timeline) 0)
=> 120
(meter-bar-length (meter-at (make-timeline :meter '(7 8)) 0))
=> 7/2"
  (check-time beat-unit)
  (unless (plusp beat-unit)
    (error 'bad-span :value beat-unit :detail "beat-unit must be positive"))
  (check-time ratio)
  (unless (plusp ratio)
    (error 'bad-span :value ratio :detail "timeline ratio must be positive"))
  (when (and parent (not (timeline-p parent)))
    (error 'pattern-error :value parent :detail "timeline parent must be a timeline or nil"))
  (let* ((psnap (and parent (timeline-snapshot parent)))
         (eff-beat-unit (if (and parent (not beat-unit-p))
                            (timeline-snapshot-beat-unit psnap)
                            beat-unit))
         (local-meter-p (or (null parent) meter-p))
         (local-tempo-p (or (null parent) tempo-p))
         (lanes '()))
    (when local-tempo-p
      (let* ((bpm (check-bpm-val tempo))
             (tempo-entries (list (make-lane-entry 0 bpm :held nil))))
        (push (cons :tempo tempo-entries) lanes)))
    (when local-meter-p
      (let* ((m (meter meter :beat-unit eff-beat-unit))
             (meter-entries (list (make-lane-entry 1 m :held nil))))
        (push (cons :meter meter-entries) lanes)))
    (let ((snap (build-snapshot
                 (sb-ext:atomic-incf (car *timeline-id-counter*))
                 name eff-beat-unit ratio
                 psnap
                 0 lanes nil)))
      (%make-timeline (timeline-snapshot-id snap)
                      (sb-thread:make-mutex :name (if name (format nil "timeline ~A" name) "timeline"))
                      parent snap))))

;;; Position & meter queries

(defun effective-meter-segments (snap)
  "Return SNAP's pre-built effective meter segments."
  (timeline-snapshot-meter-segments snap))

(defun snap-bar->beats (snap pos)
  "Convert POS (a BAR-POS or exact rational beats) to an exact rational number of beats on SNAP."
  (if (bar-pos-p pos)
      (resolve-pos-with-segs (timeline-snapshot-meter-segments snap) pos :strict t)
      (check-time pos)))

(defun segment-for-meter-beats (segs beat)
  (if (< beat 0)
      (first segs)
      (let ((chosen (first segs)))
        (dolist (seg segs chosen)
          (when (<= (second seg) beat)
            (setf chosen seg))))))

(defun segment-for-tempo-beats (segs beat)
  (let ((chosen (first segs)))
    (dolist (seg segs chosen)
      (when (<= (first seg) beat)
        (setf chosen seg)))))

(defun snap-beats->bar-info (snap beat)
  "Return (values bar-num beat-in-bar bar-length meter) for BEAT on SNAP."
  (check-time beat)
  (let ((seg (segment-for-meter-beats (effective-meter-segments snap) beat)))
    (destructuring-bind (sbar sbeat blen m) seg
      (multiple-value-bind (q rem) (floor (- beat sbeat) blen)
        (values (+ sbar q) (+ 1 rem) blen m)))))

(defun bar->beats (tl pos)
  "Convert POS (a BAR-POS from BAR, or an exact rational beat count) to an
exact rational number of beats from the start of TL. (bar 1 1) is 0 beats in.

Examples:
(bar->beats (make-timeline) (bar 5 3/2))
=> 33/2"
  (snap-bar->beats (timeline-snapshot tl) pos))

(defun bar-at (tl pos)
  "Return the 1-based integer bar number containing POS (beats or BAR-POS) on TL.
For negative beats before bar 1, returns 0, -1, ... (for example (bar-at tl -1) => 0).

Examples:
(bar-at (make-timeline) 16)
=> 5
(bar-at (make-timeline) -1)
=> 0"
  (let ((snap (timeline-snapshot tl)))
    (values (snap-beats->bar-info snap (snap-bar->beats snap pos)))))

(defun beat-in-bar (tl pos)
  "Return the 1-based exact rational beat within the bar for POS on TL.

Examples:
(beat-in-bar (make-timeline) 33/2)
=> 3/2"
  (let ((snap (timeline-snapshot tl)))
    (nth-value 1 (snap-beats->bar-info snap (snap-bar->beats snap pos)))))

(defun bar-fraction (tl pos)
  "Return the exact rational fraction in [0, 1) of POS within its bar on TL.

Examples:
(bar-fraction (make-timeline) 17)
=> 1/4"
  (let ((snap (timeline-snapshot tl)))
    (multiple-value-bind (b bin blen)
        (snap-beats->bar-info snap (snap-bar->beats snap pos))
      (declare (ignore b))
      (/ (- bin 1) blen))))

(defun meter-at (tl pos)
  "Return the METER active at POS on TL.

Examples:
(meter-bar-length (meter-at (make-timeline) (bar 1)))
=> 4"
  (let ((snap (timeline-snapshot tl)))
    (nth-value 3 (snap-beats->bar-info snap (snap-bar->beats snap pos)))))

(defun anga-at (tl pos)
  "Return (values ANGA-INDEX BEAT-IN-ANGA ANGA-KIND) at POS on TL.

Examples:
(multiple-value-list (anga-at (make-timeline :meter :adi) (bar 1 5)))
=> (2 1 :DRUTAM)"
  (let ((snap (timeline-snapshot tl)))
    (multiple-value-bind (b bin blen m)
        (snap-beats->bar-info snap (snap-bar->beats snap pos))
      (declare (ignore b blen))
      (meter-anga-at m bin))))

(defun tempo-at (tl pos)
  "Return the tempo in BPM at POS on TL.

Examples:
(tempo-at (make-timeline :tempo 96) 0)
=> 96"
  (let* ((snap (timeline-snapshot tl))
         (beat (snap-bar->beats snap pos))
         (segs (timeline-snapshot-tempo-segments snap)))
    (if segs
        (let ((seg (segment-for-tempo-beats segs beat)))
          (destructuring-bind (b0 b1 s0 s1 bpm0 bpm1 kind curve) seg
            (declare (ignore s0 s1))
            (if (< beat b0)
                bpm0
                (eval-tempo-segment b0 b1 bpm0 bpm1 kind curve beat))))
        (let ((psnap (timeline-snapshot-parent-snapshot snap))
              (r (timeline-snapshot-ratio snap)))
          (* (tempo-at psnap (/ beat r)) r)))))

;;; Generic beat <-> seconds

(defgeneric beats->seconds (object beats)
  (:documentation "Convert BEATS (an exact rational count of beats from the
start) to seconds on OBJECT (a TIMELINE, TIMELINE-SNAPSHOT, or TRANSPORT).

Examples:
(beats->seconds (make-timeline :tempo 120) 2)
=> 1"))

(defgeneric seconds->beats (object seconds)
  (:documentation "Convert SECONDS (an exact rational or real) to beats from the
start on OBJECT (a TIMELINE, TIMELINE-SNAPSHOT, or TRANSPORT).

Examples:
(seconds->beats (make-timeline :tempo 120) 1)
=> 2"))

(defmethod beats->seconds ((snap timeline-snapshot) beats)
  (check-time beats)
  (let ((segs (timeline-snapshot-tempo-segments snap)))
    (if segs
        (let ((seg (segment-for-tempo-beats segs beats)))
          (destructuring-bind (b0 b1 s0 s1 bpm0 bpm1 kind curve) seg
            (declare (ignore s1))
            (if (< beats b0)
                (+ s0 (* (- beats b0) (/ 60 bpm0)))
                (+ s0 (segment-dt b0 b1 bpm0 bpm1 kind curve beats)))))
        (beats->seconds (timeline-snapshot-parent-snapshot snap)
                       (/ beats (timeline-snapshot-ratio snap))))))

(defmethod beats->seconds ((tl timeline) beats)
  (beats->seconds (timeline-snapshot tl) beats))

(defmethod seconds->beats ((snap timeline-snapshot) seconds)
  (unless (realp seconds)
    (check-time seconds))
  (let ((segs (timeline-snapshot-tempo-segments snap)))
    (if segs
        (let ((chosen (first segs)))
          (dolist (seg segs)
            (when (<= (third seg) seconds)
              (setf chosen seg)))
          (destructuring-bind (b0 b1 s0 s1 bpm0 bpm1 kind curve) chosen
            (declare (ignore s1))
            (if (< seconds s0)
                (+ b0 (* (- seconds s0) (/ bpm0 60)))
                (+ b0 (segment-db b0 b1 bpm0 bpm1 kind curve (- seconds s0))))))
        (* (seconds->beats (timeline-snapshot-parent-snapshot snap) seconds)
           (timeline-snapshot-ratio snap)))))

(defmethod seconds->beats ((tl timeline) seconds)
  (seconds->beats (timeline-snapshot tl) seconds))

;;; Internal entry setter (extended and exported by lanes.lisp in Task 6)

(defun insert-written-entry (entries pos value kind curve)
  "Insert or replace an as-written lane entry in ENTRIES (preserving recency order)."
  (let* ((new (make-lane-entry pos value kind curve))
         (filtered (remove-if (lambda (e) (written-pos-equal-p (lane-entry-pos e) pos)) entries)))
    (append filtered (list new))))

(defun insert-meter-entry (entries bar-num meter)
  (let* ((new (make-lane-entry bar-num meter :held nil))
         (filtered (remove-if (lambda (e) (eql (lane-entry-pos e) bar-num)) entries)))
    (sort (cons new (copy-list filtered)) #'< :key #'lane-entry-pos)))

(defun %timeline-set (tl lane pos value &key (kind :held) (curve :linear))
  (unless (keywordp lane)
    (error 'pattern-error :value lane :detail (format nil "lane name must be a keyword, got ~S" lane)))
  (unless (member kind '(:held :ramp :computed :pattern) :test #'eq)
    (error 'pattern-error :value kind :detail (format nil "unknown lane entry kind ~S" kind)))
  (let ((psnap (and (%timeline-parent tl)
                    (timeline-snapshot (%timeline-parent tl)))))
    (sb-thread:with-mutex ((%timeline-lock tl))
      (let* ((snap (%timeline-snapshot tl))
             (lanes (copy-alist (timeline-snapshot-lanes snap)))
             (eff-segs (if (and psnap (not (eq psnap (timeline-snapshot-parent-snapshot snap))))
                           (build-merged-meter-segments
                            (timeline-snapshot-ratio snap)
                            psnap
                            (cdr (assoc :meter lanes)))
                           (timeline-snapshot-meter-segments snap))))
        (cond
          ((eq lane :meter)
           (unless (and (bar-pos-p pos) (= (bar-pos-beat pos) 1))
             (error 'pattern-error :value pos
                                   :detail "meter changes must occur on a bar boundary (bar n 1)"))
           (let* ((bar-num (bar-pos-bar pos))
                  (m (meter value :beat-unit (timeline-snapshot-beat-unit snap)))
                  (cell (assoc :meter lanes))
                  (entries (insert-meter-entry (cdr cell) bar-num m)))
             (if cell
                 (setf (cdr cell) entries)
                 (push (cons :meter entries) lanes))))
          ((eq lane :tempo)
           ;; Validate pos (bar-pos or exact rational) against effective meter map.
           (if (bar-pos-p pos)
               (resolve-pos-with-segs eff-segs pos :strict t)
               (check-time pos))
           (let* ((bpm (check-bpm-val value))
                  (cell (assoc :tempo lanes))
                  (entries (insert-written-entry (cdr cell) pos bpm kind curve)))
             (if cell
                 (setf (cdr cell) entries)
                 (push (cons :tempo entries) lanes))))
          (t
           (if (bar-pos-p pos)
               (resolve-pos-with-segs eff-segs pos :strict t)
               (check-time pos))
           (when (and (eq kind :ramp) (not (realp value)))
             (error 'pattern-error :value value :detail "ramped lane entry requires a numeric value"))
           (let* ((cell (assoc lane lanes))
                  (entries (insert-written-entry (cdr cell) pos value kind curve)))
             (if cell
                 (setf (cdr cell) entries)
                 (push (cons lane entries) lanes)))))
        (setf (%timeline-snapshot tl)
              (if (%timeline-parent tl)
                  (snapshot-with-lanes snap lanes :parent-snapshot psnap)
                  (snapshot-with-lanes snap lanes))))))
  tl)
