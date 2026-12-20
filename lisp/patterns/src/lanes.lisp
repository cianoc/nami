;;;; Generalized timeline lanes, copy-on-write mutations, and derived timelines.

(in-package #:nami-patterns)

(defun timeline-set (tl lane pos value &key (kind :held) (curve :linear))
  "Set LANE on TL at POS (a BAR-POS or exact rational beats) to VALUE and
return TL. KIND is :HELD (default), :RAMP (numeric; CURVE is :LINEAR, :EXP,
:SINE, :SMOOTHSTEP, or a positive real exponent), :COMPUTED (pure function
(lambda (snap beats pass) ...)), or :PATTERN (a pattern queried at beats).
Entries are stored as written (bar or beat), so a later :METER change keeps
(bar n) positions; a :METER change that would leave an existing (bar n beat)
entry past its bar's end signals TIMELINE-ERROR naming the entry without
applying the change. On a derived timeline, :METER and :TEMPO inherit the
parent's scaled entries only up to the child's first own entry for that lane,
and from that entry onward only the child's entries apply.

Examples:
(let ((tl (make-timeline)))
  (timeline-set tl :section (bar 1) :intro)
  (lane-at tl :section 0))
=> :INTRO"
  (when (eq kind :pattern)
    (setf value (to-pattern value)))
  (when (and (eq kind :computed) (not (functionp value)))
    (error 'pattern-error :value value
                          :detail "computed lane entry requires a function"))
  (when (and (eq kind :ramp)
             (not (or (null curve)
                      (member curve '(:linear :exp :sine :smoothstep) :test #'eq)
                      (and (realp curve) (plusp curve)))))
    (error 'pattern-error :value curve
                          :detail (format nil "unknown or non-positive ramp curve ~S" curve)))
  (%timeline-set tl lane pos value :kind kind :curve curve))

(defun timeline-remove (tl lane pos)
  "Remove the entry at POS in LANE on TL and return TL. Removing the anchor
entry at bar 1 of :METER or 0 beats of :TEMPO signals PATTERN-ERROR. Removing a
:METER entry that would leave an existing (bar n beat) entry past its bar's end
signals TIMELINE-ERROR naming the entry without applying the change.

Examples:
(let ((tl (make-timeline)))
  (timeline-set tl :section (bar 1) :a)
  (timeline-set tl :section (bar 2) :b)
  (timeline-remove tl :section (bar 2))
  (lane-at tl :section (bar 2)))
=> :A"
  (unless (keywordp lane)
    (error 'pattern-error :value lane :detail (format nil "lane name must be a keyword, got ~S" lane)))
  (let* ((has-parent (not (null (%timeline-parent tl))))
         (psnap (and has-parent (timeline-snapshot (%timeline-parent tl)))))
    (sb-thread:with-mutex ((%timeline-lock tl))
      (let* ((snap (%timeline-snapshot tl))
             (lanes (copy-alist (timeline-snapshot-lanes snap)))
             (cell (assoc lane lanes)))
        (when cell
          (cond
            ((eq lane :meter)
             (unless (and (bar-pos-p pos) (= (bar-pos-beat pos) 1))
               (error 'pattern-error :value pos :detail "meter entries are keyed by (bar n 1)"))
             (let ((bar-num (bar-pos-bar pos)))
               (when (and (not has-parent) (= bar-num 1))
                 (error 'pattern-error :value pos :detail "cannot remove bar 1 anchor from :meter lane"))
               (let ((entries (remove bar-num (cdr cell) :key #'lane-entry-pos :test #'eql)))
                 (if entries
                     (setf (cdr cell) entries)
                     (setf lanes (remove lane lanes :key #'car :test #'eq))))))
            ((eq lane :tempo)
             (unless (bar-pos-p pos) (check-time pos))
             (let* ((segs (timeline-snapshot-meter-segments snap))
                    (beat (resolve-pos-with-segs segs pos))
                    (exact (remove-if (lambda (e) (written-pos-equal-p (lane-entry-pos e) pos)) (cdr cell)))
                    (entries (if (= (length exact) (length (cdr cell)))
                                 (remove-if (lambda (e) (eql (resolve-pos-with-segs segs (lane-entry-pos e)) beat))
                                            (cdr cell))
                                 exact)))
               (when (and (not has-parent) (zerop beat)
                          (not (some (lambda (e) (zerop (resolve-pos-with-segs segs (lane-entry-pos e))))
                                     entries)))
                 (error 'pattern-error :value pos :detail "cannot remove 0-beats anchor from :tempo lane"))
               (if entries
                   (setf (cdr cell) entries)
                   (setf lanes (remove lane lanes :key #'car :test #'eq)))))
            (t
             (unless (bar-pos-p pos) (check-time pos))
             (let* ((segs (timeline-snapshot-meter-segments snap))
                    (exact (remove-if (lambda (e) (written-pos-equal-p (lane-entry-pos e) pos)) (cdr cell)))
                    (entries (if (= (length exact) (length (cdr cell)))
                                 (let ((beat (resolve-pos-with-segs segs pos)))
                                   (remove-if (lambda (e) (eql (resolve-pos-with-segs segs (lane-entry-pos e)) beat))
                                              (cdr cell)))
                                 exact)))
               (if entries
                   (setf (cdr cell) entries)
                   (setf lanes (remove lane lanes :key #'car :test #'eq)))))))
        (setf (%timeline-snapshot tl)
              (if has-parent
                  (snapshot-with-lanes snap lanes :parent-snapshot psnap)
                  (snapshot-with-lanes snap lanes))))))
  tl)

(defun timeline-clear (tl lane)
  "Remove all entries in LANE on TL (keeping the bar 1 / 0-beats anchor for
:METER and :TEMPO on an independent timeline) and return TL. Clearing :METER
when it would leave an existing (bar n beat) entry past its bar's end signals
TIMELINE-ERROR naming the entry without applying the change.

Examples:
(let ((tl (make-timeline)))
  (timeline-set tl :section (bar 1) :a)
  (timeline-clear tl :section)
  (lane-at tl :section (bar 1) :default :none))
=> :NONE"
  (unless (keywordp lane)
    (error 'pattern-error :value lane :detail (format nil "lane name must be a keyword, got ~S" lane)))
  (let* ((has-parent (not (null (%timeline-parent tl))))
         (psnap (and has-parent (timeline-snapshot (%timeline-parent tl)))))
    (sb-thread:with-mutex ((%timeline-lock tl))
      (let* ((snap (%timeline-snapshot tl))
             (lanes (copy-alist (timeline-snapshot-lanes snap)))
             (cell (assoc lane lanes)))
        (when cell
          (cond
            ((and (eq lane :meter) (not has-parent))
             (setf (cdr cell) (list (first (cdr cell)))))
            ((and (eq lane :tempo) (not has-parent))
             (let ((anchor (or (find-if (lambda (e)
                                          (zerop (resolve-pos-with-segs (timeline-snapshot-meter-segments snap)
                                                                        (lane-entry-pos e))))
                                        (cdr cell) :from-end t)
                               (first (cdr cell)))))
               (setf (cdr cell) (list anchor))))
            (t
             (setf lanes (remove lane lanes :key #'car :test #'eq)))))
        (setf (%timeline-snapshot tl)
              (if has-parent
                  (snapshot-with-lanes snap lanes :parent-snapshot psnap)
                  (snapshot-with-lanes snap lanes))))))
  tl)

;;; Lane evaluation

(defun eval-ramp-value (v0 v1 b0 b1 beat curve)
  (unless (and (realp v0) (realp v1))
    (error 'pattern-error :value (list v0 v1)
                          :detail "ramped lane requires numeric endpoints"))
  (cond
    ((= v0 v1) v0)
    ((or (eq curve :linear) (null curve))
     (+ v0 (* (- v1 v0) (/ (- beat b0) (- b1 b0)))))
    ((eq curve :exp)
     (unless (and (plusp v0) (plusp v1))
       (error 'pattern-error :value (list v0 v1)
                             :detail "exponential ramp requires positive endpoints"))
     (let ((u (coerce (/ (- beat b0) (- b1 b0)) 'double-float)))
       (* (coerce v0 'double-float)
          (expt (/ (coerce v1 'double-float) (coerce v0 'double-float)) u))))
    (t
     (let* ((u (/ (- beat b0) (- b1 b0)))
            (w (eval-curve-u u curve)))
       (+ (coerce v0 'double-float)
          (* (- (coerce v1 'double-float) (coerce v0 'double-float)) w))))))

(defun sample-pattern-at (snap pattern beat pass &optional (seed 0) (salt 0))
  (let ((ctx (make-context :timeline snap :cycle :bar :pass pass :seed seed :salt salt))
        (*query-snapshots* (or *query-snapshots* (list nil)))
        (found nil)
        (hit nil))
    (%query pattern beat beat ctx
            (lambda (ws we ps pe v)
              (declare (ignore we ps pe))
              (when (and (null ws) (not hit))
                (setf found v hit t))))
    (unless hit
      (%query pattern beat (+ beat 1/1024) ctx
              (lambda (ws we ps pe v)
                (declare (ignore we))
                (when (and (not hit) (or (null ws) (and (<= ps beat) (< beat pe))))
                  (setf found v hit t)))))
    found))

(defun check-computed-value (v)
  "Validate a :COMPUTED lane or cue result: reject functions and improper lists
with FIELDS-ERROR, while keeping proper lists as lists."
  (cond
    ((functionp v)
     (error 'fields-error :value v :detail "events never contain functions"))
    ((consp v)
     (loop for tail on v
           do (check-computed-value (car tail))
              (when (and (cdr tail) (not (consp (cdr tail))))
                (error 'fields-error :value v
                                     :detail (format nil "computed lane values must be proper lists, got ~S" v))))
     v)
    ((and (vectorp v) (not (stringp v)))
     (loop for x across v do (check-computed-value x))
     v)
    (t v)))

(defun eval-lane-entries (snap lane entries beat pass &optional (seed 0) (salt 0))
  "Evaluate ENTRIES of LANE at BEAT on SNAP. Returns (values val found-p)."
  (declare (ignore lane))
  (when (null entries)
    (return-from eval-lane-entries (values nil nil)))
  (let ((active nil)
        (next nil))
    (loop for tail on entries
          for e = (first tail)
          do (when (<= (lane-entry-pos e) beat)
               (setf active e
                     next (second tail))))
    (unless active
      (return-from eval-lane-entries (values nil nil)))
    (ecase (lane-entry-kind active)
      (:held
       (values (lane-entry-value active) t))
      (:ramp
       (if (null next)
           (values (lane-entry-value active) t)
           (values (eval-ramp-value (lane-entry-value active)
                                    (lane-entry-value next)
                                    (lane-entry-pos active)
                                    (lane-entry-pos next)
                                    beat
                                    (lane-entry-curve active))
                   t)))
      (:computed
       (values (check-computed-value (funcall (lane-entry-value active) snap beat pass)) t))
      (:pattern
       (values (sample-pattern-at snap (lane-entry-value active) beat pass seed salt) t)))))

(defun snap-lane-at (snap lane beat pass &optional (seed 0) (salt 0))
  "Search SNAP and its parent chain (scaling BEAT by ratio) for LANE."
  (cond
    ((eq lane :meter)
     (values (nth-value 3 (snap-beats->bar-info snap beat)) t))
    ((eq lane :tempo)
     (values (tempo-at snap beat) t))
    (t
     (let ((entries (cdr (assoc lane (timeline-snapshot-resolved-lanes snap)))))
       (multiple-value-bind (val found-p)
           (eval-lane-entries snap lane entries beat pass seed salt)
         (if found-p
             (values val t)
             (let ((psnap (timeline-snapshot-parent-snapshot snap)))
               (if psnap
                   (snap-lane-at psnap lane (/ beat (timeline-snapshot-ratio snap)) pass seed salt)
                   (values nil nil)))))))))

(defun lane-at (tl lane pos &key (pass 0) (seed 0) (salt 0) (default nil default-p))
  "Read LANE at POS (BAR-POS or exact rational beats) on TL (a TIMELINE or
TIMELINE-SNAPSHOT). PASS is the loop pass number (default 0). SEED and SALT
are passed to :PATTERN lane queries. Walks derived parents if unset locally.
If still unset, returns DEFAULT when provided, else signals TIMELINE-ERROR
naming timeline, lane, bar and beat.

Examples:
(let ((tl (make-timeline)))
  (timeline-set tl :section (bar 1) :verse)
  (lane-at tl :section (bar 1)))
=> :VERSE"
  (unless (keywordp lane)
    (error 'pattern-error :value lane :detail (format nil "lane name must be a keyword, got ~S" lane)))
  (let* ((snap (timeline-snapshot tl))
         (beat (snap-bar->beats snap pos)))
    (multiple-value-bind (val found-p)
        (snap-lane-at snap lane beat pass seed salt)
      (cond
        (found-p val)
        (default-p default)
        (t
         (multiple-value-bind (bar-num beat-in)
             (snap-beats->bar-info snap beat)
           (error 'timeline-error
                  :timeline (timeline-snapshot-name snap)
                  :lane lane
                  :bar bar-num
                  :beat beat-in
                  :detail (format nil "no ~S entry on timeline ~S at bar ~A, beat ~A"
                                  lane (timeline-snapshot-name snap) bar-num beat-in))))))))

;;; Derived timelines & position conversion

(defun derive-timeline (parent &key name (ratio 1) (meter nil meter-p) (tempo nil tempo-p) (beat-unit nil beat-unit-p))
  "Create a new TIMELINE derived from PARENT with speed RATIO (exact positive
rational; child-beats = parent-beats * RATIO). Unset lanes (including :METER,
:TEMPO, and :BEAT-UNIT unless explicitly passed) inherit from PARENT; for :METER
and :TEMPO, the child inherits the parent's scaled entries only up to its first
own entry for that lane (whether set at creation or later), and from that entry
onward only the child's entries apply. As-written (bar n) entries resolve
against the resulting merged map.

Examples:
(let* ((p (make-timeline :name :main))
       (c (derive-timeline p :name :poly :ratio 3/2)))
  (convert-position p c 2))
=> 3"
  (apply #'make-timeline :name name :parent parent :ratio ratio
         (append (when meter-p (list :meter meter))
                 (when tempo-p (list :tempo tempo))
                 (when beat-unit-p (list :beat-unit beat-unit)))))

(defun timeline-root-and-ratio (tl)
  (loop with cur = (timeline-snapshot tl)
        with acc = 1
        while (timeline-snapshot-parent-snapshot cur)
        do (setf acc (* acc (timeline-snapshot-ratio cur))
                 cur (timeline-snapshot-parent-snapshot cur))
        finally (return (values (timeline-snapshot-id cur) acc))))

(defun timeline-has-local-tempo-below-root-p (snap)
  (loop for cur = snap then (timeline-snapshot-parent-snapshot cur)
        while (timeline-snapshot-parent-snapshot cur)
        thereis (not (null (cdr (assoc :tempo (timeline-snapshot-lanes cur)))))))

(defun convert-position (from-tl to-tl pos)
  "Convert POS (a BAR-POS or exact rational beats) on FROM-TL to the exact
corresponding beats on TO-TL. Derived timelines sharing an ancestor convert by
exact rational ratio unless either has a local :TEMPO override; independent
timelines (and locally-temped derived timelines) convert via seconds.

Examples:
(let ((a (make-timeline :tempo 120))
      (b (make-timeline :tempo 60)))
  (convert-position a b 4))
=> 2"
  (let* ((from-snap (timeline-snapshot from-tl))
         (to-snap (timeline-snapshot to-tl))
         (from-beat (snap-bar->beats from-snap pos)))
    (multiple-value-bind (r1 k1) (timeline-root-and-ratio from-snap)
      (multiple-value-bind (r2 k2) (timeline-root-and-ratio to-snap)
        (if (and (eql r1 r2)
                 (not (timeline-has-local-tempo-below-root-p from-snap))
                 (not (timeline-has-local-tempo-below-root-p to-snap)))
            (* from-beat (/ k2 k1))
            (seconds->beats to-snap (beats->seconds from-snap from-beat)))))))

;;; Built-in lane accessors

(defun harmony-at (tl pos &key (pass 0))
  "Return the harmony value at POS on TL. Signals TIMELINE-ERROR if unset.

Examples:
(let ((tl (make-timeline)))
  (timeline-set tl :harmony (bar 1) :cmaj)
  (harmony-at tl (bar 1)))
=> :CMAJ"
  (lane-at tl :harmony pos :pass pass))

(defun scale-at (tl pos &key (pass 0))
  "Return the scale (or mode) value at POS on TL. Signals TIMELINE-ERROR if unset.

Examples:
(let ((tl (make-timeline)))
  (timeline-set tl :scale (bar 1) :ionian)
  (scale-at tl (bar 1)))
=> :IONIAN"
  (lane-at tl :scale pos :pass pass))

(defun nadai-at (tl pos &key (pass 0) (default 4))
  "Return the integer nadai (gati) subdivision at POS on TL (default 4).

Examples:
(let ((tl (make-timeline)))
  (timeline-set tl :nadai (bar 1) :tisra)
  (nadai-at tl (bar 1)))
=> 3"
  (nadai-subdivision (lane-at tl :nadai pos :pass pass :default default)))

;;; Loops

(defun set-loop (tl start &optional (end nil end-p))
  "Set the loop region on TL and return TL. Loop bounds are stored as written
(bar or beat), so a later :METER change keeps (bar n) bounds.
- (set-loop tl nil): clear the loop.
- (set-loop tl n): loop bars 1 through N (i.e. [bar 1, bar N+1)).
- (set-loop tl start end): loop [START, END) where START and END are BAR-POS
  or exact rational beats with START < END.

Examples:
(let ((tl (make-timeline)))
  (set-loop tl 4)
  (timeline-loop tl))
=> (0 . 16)"
  (when (%timeline-parent tl)
    (timeline-snapshot tl))
  (sb-thread:with-mutex ((%timeline-lock tl))
    (let* ((snap (%timeline-snapshot tl))
           (new-spec
             (cond
               ((null start) nil)
               ((not end-p)
                (check-time start)
                (unless (and (integerp start) (plusp start))
                  (error 'bad-span :value start
                                   :detail (format nil "loop bar count must be a positive integer, got ~S" start)))
                (cons :bars start))
               (t
                (let ((ls (snap-bar->beats snap start))
                      (le (snap-bar->beats snap end)))
                  (unless (< ls le)
                    (error 'bad-span :start ls :end le :value (cons start end)
                                     :detail "loop start must be before loop end"))
                  (cons start end))))))
      (setf (%timeline-snapshot tl)
            (snapshot-with-lanes snap (timeline-snapshot-lanes snap) :loop-spec new-spec))))
  tl)

(defun timeline-loop (tl)
  "Return the loop region of TL (a TIMELINE or TIMELINE-SNAPSHOT) as
(START-BEATS . END-BEATS), or NIL when no loop is active.

Examples:
(timeline-loop (make-timeline))
=> NIL"
  (timeline-snapshot-loop (timeline-snapshot tl)))

(defun elapsed->position (tl elapsed)
  "Convert monotonic ELAPSED beats on TL to (values POSITION-BEATS PASS).
When a loop (LS . LE) is active and ELAPSED >= LS, wraps POSITION-BEATS into
[LS, LE) and increments PASS from 0; otherwise returns (values ELAPSED 0).

Examples:
(let ((tl (make-timeline)))
  (set-loop tl 4)
  (multiple-value-list (elapsed->position tl 20)))
=> (4 1)"
  (check-time elapsed)
  (let ((lp (timeline-loop tl)))
    (if (and lp (>= elapsed (car lp)))
        (let ((ls (car lp))
              (len (- (cdr lp) (car lp))))
          (multiple-value-bind (pass rem) (floor (- elapsed ls) len)
            (values (+ ls rem) pass)))
        (values elapsed 0))))

(defun position->next-elapsed (tl target from)
  "Return the smallest elapsed beats >= FROM on TL that lands at TARGET
(a BAR-POS or exact rational beats), or NIL if TARGET is unreachable (past FROM
with no loop wrapping it).

Examples:
(let ((tl (make-timeline)))
  (set-loop tl 4)
  (position->next-elapsed tl 4 10))
=> 20"
  (let* ((snap (timeline-snapshot tl))
         (target-beat (snap-bar->beats snap target))
         (from-beat (snap-bar->beats snap from))
         (lp (timeline-snapshot-loop snap)))
    (cond
      ((and lp (>= target-beat (cdr lp))) nil)
      ((and lp (<= (car lp) target-beat) (< target-beat (cdr lp)))
       (if (<= from-beat target-beat)
           target-beat
           (let ((len (- (cdr lp) (car lp))))
             (+ target-beat (* (ceiling (- from-beat target-beat) len) len)))))
      (t
       (when (>= target-beat from-beat)
         target-beat)))))

;;; 4-level swing resolution

(defun swing-plist-p (spec)
  (and (consp spec)
       (keywordp (first spec))
       (not (member (first spec) '(:amount :every :scale) :test #'eq))))

(defun parse-swing-level (spec)
  "Parse a single swing setting SPEC. Returns (values kind value every) where
KIND is :AMOUNT, :SCALE, or NIL."
  (cond
    ((null spec) (values nil nil nil))
    ((realp spec)
     (check-swing-amount spec)
     (values :amount spec nil))
    ((and (consp spec) (keywordp (first spec)))
     (let ((amt (getf spec :amount))
           (scale (getf spec :scale))
           (every (getf spec :every)))
       (when (and amt scale)
         (error 'pattern-error :value spec
                               :detail "swing spec cannot specify both :amount and :scale"))
       (when amt (check-swing-amount amt))
       (when scale
         (check-time scale)
         (when (minusp scale)
           (error 'bad-span :value scale :detail "swing :scale factor must not be negative")))
       (when every (check-swing-subdivision every))
       (cond
         (amt (values :amount amt every))
         (scale (values :scale scale every))
         (t (values nil nil every)))))
    (t (error 'pattern-error :value spec :detail (format nil "invalid swing spec ~S" spec)))))

(defun apply-swing-level (amt every spec)
  (multiple-value-bind (kind val ev) (parse-swing-level spec)
    (ecase kind
      ((nil) (values amt (or ev every)))
      (:amount (values val (or ev every)))
      (:scale
       (let ((scaled (* amt val)))
         (check-swing-amount scaled)
         (values scaled (or ev every)))))))

(defun swing-at (tl pos &key part (pass 0))
  "Return (values AMOUNT EVERY) from TL's :SWING lane at POS (for PART when
given), or (values 0 NIL) when unset.

Examples:
(let ((tl (make-timeline)))
  (timeline-set tl :swing (bar 1) '(:amount 1/3 :every 1/2))
  (multiple-value-list (swing-at tl 0)))
=> (1/3 1/2)"
  (resolve-swing tl pos :part part :pass pass))

(defun resolve-swing (tl pos &key part pattern-swing player-swing (pass 0))
  "Resolve swing across the 4-level hierarchy at POS on TL:
1. PATTERN-SWING, 2. PLAYER-SWING, 3. timeline PART entry, 4. timeline overall.
Any level may be a rational amount in [0, 1), (:AMOUNT s [:EVERY sub]),
(:SCALE factor [:EVERY sub]) scaling the level below it, or (:EVERY sub)
replacing the subdivision only. Returns (values AMOUNT EVERY).

Examples:
(let ((tl (make-timeline)))
  (timeline-set tl :swing (bar 1) '(:amount 1/3 :every 1/2))
  (multiple-value-list (resolve-swing tl 0 :player-swing '(:scale 1/2))))
=> (1/6 1/2)"
  (let* ((raw (and tl (lane-at tl :swing pos :pass pass :default nil)))
         (overall-spec (cond
                         ((null raw) nil)
                         ((swing-plist-p raw) (getf raw :default))
                         (t raw)))
         (part-spec (when (and part (swing-plist-p raw))
                      (getf raw part)))
         (amt 0)
         (every nil))
    (dolist (spec (list overall-spec part-spec player-swing pattern-swing))
      (when spec
        (multiple-value-setq (amt every) (apply-swing-level amt every spec))))
    (values amt every)))

(defun swing-bar-bounds (snap ctx pt)
  "Return (values cs ce) for the bar (when SNAP is present) or cycle (when
CTX's cycle is numeric) containing PT, or (values nil nil) for :FREE without
a timeline."
  (cond
    (snap
     (multiple-value-bind (n cs ce) (cached-bar-for-beat snap pt)
       (declare (ignore n))
       (values cs ce)))
    ((not (eq (context-cycle ctx) :free))
     (let* ((c (context-cycle ctx))
            (n (floor pt c))
            (cs (* n c)))
       (values cs (+ cs c))))
    (t (values nil nil))))

(defun bar-swing-warp (amt sub cs ce pt)
  "Warp PT within its bar/cycle [CS, CE) on a SUB-beat grid starting at CS.
A partial subdivision at the end of the bar (sub-end > CE) stays straight."
  (cond
    ((zerop amt) pt)
    ((null cs) (swing-warp amt sub pt))
    (t (let* ((k (floor (- pt cs) sub))
              (sub-start (+ cs (* k sub)))
              (sub-end (+ sub-start sub)))
         (if (and ce (> sub-end ce))
             pt
             (+ sub-start (swing-warp amt sub (- pt sub-start))))))))

(defun bar-swing-unwarp (amt sub cs ce pt)
  "Unwarp PT within its bar/cycle [CS, CE) on a SUB-beat grid starting at CS.
A partial subdivision at the end of the bar (sub-end > CE) stays straight."
  (cond
    ((zerop amt) pt)
    ((null cs) (swing-unwarp amt sub pt))
    (t (let* ((k (floor (- pt cs) sub))
              (sub-start (+ cs (* k sub)))
              (sub-end (+ sub-start sub)))
         (if (and ce (> sub-end ce))
             pt
             (+ sub-start (swing-unwarp amt sub (- pt sub-start))))))))

(defun warp-point-for-swing (pt snap ctx player-swing pattern-swing part pass amt sub)
  (multiple-value-bind (cs ce) (swing-bar-bounds snap ctx pt)
    (if snap
        (multiple-value-bind (p-amt p-every)
            (resolve-swing snap pt :part part :player-swing player-swing
                                   :pattern-swing pattern-swing :pass pass)
          (bar-swing-warp p-amt (or p-every 1) cs ce pt))
        (bar-swing-warp amt sub cs ce pt))))

(defun unwarp-point-for-swing (pt snap ctx player-swing pattern-swing part pass amt sub)
  (multiple-value-bind (cs ce) (swing-bar-bounds snap ctx pt)
    (if snap
        (multiple-value-bind (p-amt p-every)
            (resolve-swing snap pt :part part :player-swing player-swing
                                   :pattern-swing pattern-swing :pass pass)
          (bar-swing-unwarp p-amt (or p-every 1) cs ce pt))
        (bar-swing-unwarp amt sub cs ce pt))))

(defun next-swing-change-after (snap pos limit)
  "Return the smallest :SWING lane entry position on SNAP (including inherited
parent entries scaled by ratio) strictly greater than POS and < LIMIT, or LIMIT."
  (let ((best limit))
    (when snap
      (let ((entries (cdr (assoc :swing (timeline-snapshot-resolved-lanes snap)))))
        (dolist (e entries)
          (let ((ep (lane-entry-pos e)))
            (when (and (> ep pos) (< ep best))
              (setf best ep)
              (return))))
        (let ((psnap (timeline-snapshot-parent-snapshot snap)))
          (when (and psnap (or (null entries) (< pos (lane-entry-pos (first entries)))))
            (let* ((r (timeline-snapshot-ratio snap))
                   (p-next (next-swing-change-after psnap (/ pos r) (/ best r))))
              (setf best (min best (* p-next r))))))))
    best))

(defun query-swung (p start end ctx emit &optional pattern-swing part)
  "Query P over [START, END) with exact 4-level swing resolved from CTX's
timeline, (or PART (context-part ctx)), (context-swing ctx), and PATTERN-SWING.
Subdivisions start at each bar (or cycle) start, and a partial subdivision at
the end of a bar stays straight. Runs each query piece backwards through
BAR-SWING-UNWARP and warps emitted events through BAR-SWING-WARP."
  (let* ((tl (context-timeline ctx))
         (snap (and tl (timeline-snapshot tl)))
         (pass (context-pass ctx))
         (eff-part (or part (context-part ctx)))
         (player-swing (context-swing ctx)))
    (multiple-value-bind (amt every)
        (resolve-swing snap start :part eff-part :player-swing player-swing
                                  :pattern-swing pattern-swing :pass pass)
      (let ((sub (or every 1)))
        (flet ((run-piece (s-amt s-sub cs ce os oe)
                 (let ((us (bar-swing-unwarp s-amt s-sub cs ce os))
                       (ue (bar-swing-unwarp s-amt s-sub cs ce oe)))
                   (%query p us ue ctx
                           (lambda (ws we ps pe v)
                             (funcall emit
                                      (and ws (warp-point-for-swing ws snap ctx player-swing pattern-swing eff-part pass amt sub))
                                      (and we (warp-point-for-swing we snap ctx player-swing pattern-swing eff-part pass amt sub))
                                      (bar-swing-warp s-amt s-sub cs ce ps)
                                      (bar-swing-warp s-amt s-sub cs ce pe)
                                      v))))))
          (if (= start end)
              (multiple-value-bind (cs ce) (swing-bar-bounds snap ctx start)
                (let* ((partial-p (and cs ce
                                       (let* ((k (floor (- start cs) sub))
                                              (sub-end (+ cs (* (1+ k) sub))))
                                         (> sub-end ce))))
                       (eff-amt (if partial-p 0 amt)))
                  (run-piece eff-amt sub cs ce start end)))
              (loop with pos = start
                    while (< pos end)
                    do (multiple-value-bind (s-amt s-every)
                           (if snap
                               (resolve-swing snap pos :part eff-part :player-swing player-swing
                                                       :pattern-swing pattern-swing :pass pass)
                               (values amt every))
                         (let ((s-sub (or s-every 1)))
                           (multiple-value-bind (cs ce) (swing-bar-bounds snap ctx pos)
                             (let* ((partial-p nil)
                                    (grid-end
                                      (if cs
                                          (let* ((k (floor (- pos cs) s-sub))
                                                 (sub-end (+ cs (* (1+ k) s-sub))))
                                            (if (and ce (> sub-end ce))
                                                (progn (setf partial-p t) ce)
                                                sub-end))
                                          (* (1+ (floor pos s-sub)) s-sub)))
                                    (eff-amt (if partial-p 0 s-amt))
                                    (change-end (next-swing-change-after snap pos end))
                                    (piece-end (min end grid-end change-end)))
                               (run-piece eff-amt s-sub cs ce pos piece-end)
                               (setf pos piece-end))))))))))))

(defun run-two-pass-swing (p start end ctx emit &optional pattern-swing part)
  "Execute two-pass swing over a :DELEGATE pattern P:
Pass A warps all unswung subtrees once on the outer grid (silencing with-swing).
Pass B runs all with-swing subtrees unwarped (silencing unswung subtrees)."
  (let ((*pending-pattern-swing* pattern-swing)
        (*pending-part* part))
    ;; Pass A: unswung material warped once on the outer grid
    (let ((*swing-pass* :unswung-only)
          (*in-with-swing* nil))
      (query-swung p start end ctx emit pattern-swing part))
    ;; Pass B: with-swing material unwarped
    (let ((*swing-pass* :swung-only)
          (*in-with-swing* nil))
      (flet ((emit-if-swung (ws we ps pe v)
               (when *in-with-swing*
                 (funcall emit ws we ps pe v))))
        (declare (dynamic-extent #'emit-if-swung))
        (%query p start end ctx #'emit-if-swung)))))

(defun query-in-unswung-space (p start end ctx emit)
  "Query child P during Pass A (*SWING-PASS* = :UNSWUNG-ONLY) so all events are
emitted in the outer unswung coordinate space:
- Unswung P (mode NIL): queried directly (outer QUERY-SWUNG will warp it).
- Swung P (mode :SWUNG): queried over [warp(START), warp(END)) with
  *SWING-PASS* = NIL and emitted events unwarped back via UNWARP-POINT-FOR-SWING,
  so the outer QUERY-SWUNG warp restores them to their own swung positions.
- Mixed P (mode :DELEGATE): runs both its unswung branches directly (Pass A)
  and its swung branches over [warp(START), warp(END)) (Pass B, unwarped)."
  (ecase (pattern-swing-mode p)
    ((nil)
     (%query p start end ctx emit))
    (:swung
     (let* ((tl (context-timeline ctx))
            (snap (and tl (timeline-snapshot tl)))
            (pass (context-pass ctx))
            (eff-part (or *pending-part* (context-part ctx)))
            (player-swing (context-swing ctx))
            (pattern-swing *pending-pattern-swing*))
       (multiple-value-bind (amt every)
           (resolve-swing snap start :part eff-part :player-swing player-swing
                                     :pattern-swing pattern-swing :pass pass)
         (let* ((sub (or every 1))
                (ws-q (warp-point-for-swing start snap ctx player-swing pattern-swing eff-part pass amt sub))
                (we-q (warp-point-for-swing end snap ctx player-swing pattern-swing eff-part pass amt sub))
                (*swing-pass* nil)
                (*in-with-swing* nil))
           (flet ((unwarp-emit (ws we ps pe v)
                    (funcall emit
                             (and ws (unwarp-point-for-swing ws snap ctx player-swing pattern-swing eff-part pass amt sub))
                             (and we (unwarp-point-for-swing we snap ctx player-swing pattern-swing eff-part pass amt sub))
                             (unwarp-point-for-swing ps snap ctx player-swing pattern-swing eff-part pass amt sub)
                             (unwarp-point-for-swing pe snap ctx player-swing pattern-swing eff-part pass amt sub)
                             v)))
             (declare (dynamic-extent #'unwarp-emit))
             (%query p ws-q we-q ctx #'unwarp-emit))))))
    (:delegate
     (%query p start end ctx emit)
     (let* ((tl (context-timeline ctx))
            (snap (and tl (timeline-snapshot tl)))
            (pass (context-pass ctx))
            (eff-part (or *pending-part* (context-part ctx)))
            (player-swing (context-swing ctx))
            (pattern-swing *pending-pattern-swing*))
       (multiple-value-bind (amt every)
           (resolve-swing snap start :part eff-part :player-swing player-swing
                                     :pattern-swing pattern-swing :pass pass)
         (let* ((sub (or every 1))
                (ws-q (warp-point-for-swing start snap ctx player-swing pattern-swing eff-part pass amt sub))
                (we-q (warp-point-for-swing end snap ctx player-swing pattern-swing eff-part pass amt sub))
                (*swing-pass* :swung-only)
                (*in-with-swing* nil))
           (flet ((unwarp-emit-swung (ws we ps pe v)
                    (when *in-with-swing*
                      (funcall emit
                               (and ws (unwarp-point-for-swing ws snap ctx player-swing pattern-swing eff-part pass amt sub))
                               (and we (unwarp-point-for-swing we snap ctx player-swing pattern-swing eff-part pass amt sub))
                               (unwarp-point-for-swing ps snap ctx player-swing pattern-swing eff-part pass amt sub)
                               (unwarp-point-for-swing pe snap ctx player-swing pattern-swing eff-part pass amt sub)
                               v))))
             (declare (dynamic-extent #'unwarp-emit-swung))
             (%query p ws-q we-q ctx #'unwarp-emit-swung))))))))

(defun %apply-context-swing-unclipped (p start end ctx emit)
  (if (and (not (context-has-swing-p ctx))
           (null *pending-pattern-swing*))
      (%query p start end ctx emit)
      (ecase (pattern-swing-mode p)
        (:swung
         (%query p start end ctx emit))
        (:delegate
         (run-two-pass-swing p start end ctx emit *pending-pattern-swing* *pending-part*))
        ((nil)
         (query-swung p start end ctx emit *pending-pattern-swing* *pending-part*)))))

(defun apply-context-swing (p start end ctx emit)
  "Query P over [START, END) in CTX, applying context-level swing exactly once
to unswung patterns, skipping already-swung patterns, and running two-pass
swing over mixed/dynamic (:DELEGATE) combinators. Phrases are clipped to
[0, length) matching WITH-SWING, unless P is already entirely :SWUNG."
  (let ((len (pattern-length p))
        (mode (pattern-swing-mode p)))
    (if (and len (not (eq mode :swung)))
        (let ((qs (max start 0))
              (qe (min end len)))
          (when (or (< qs qe)
                    (and (= start end) (<= 0 start) (< start len)))
            (flet ((clip-emit (ws we ps pe v)
                     (funcall emit
                              (and ws (max ws 0)) (and we (min we len))
                              ps pe v)))
              (declare (dynamic-extent #'clip-emit))
              (%apply-context-swing-unclipped p qs qe ctx #'clip-emit))))
        (%apply-context-swing-unclipped p start end ctx emit))))

(defun with-swing (swing-spec p &key part)
  "Apply swing SWING-SPEC (resolved across the 4-level hierarchy against the
context's timeline, optional PART / context-part, and context-swing) to P using
SWING-WARP/SWING-UNWARP on each bar's grid (partial subdivisions at the end of
a bar stay straight). Marks the returned pattern as already warped so outer
context swing or nested WITH-SWING never double-warps it. When swing changes
partway through a held event, each end of its whole is warped with the swing
active at that end. A phrase keeps its length.

Examples:
(mapcar #'event-whole-end
        (query (with-swing '(:amount 1/3 :every 1) (seq :a :b)) 0 1 (make-context :cycle 1)))
=> (2/3 1)"
  (when swing-spec
    (parse-swing-level swing-spec))
  (unless (or (null part) (keywordp part))
    (error 'pattern-error :value part
                          :detail (format nil "with-swing :part must be nil or a keyword, got ~S" part)))
  (let ((p (to-pattern p)))
    (when (eq (pattern-swing-mode p) :swung)
      (return-from with-swing p))
    (keep-length
     (%make-pattern
      (lambda (start end ctx emit)
        (unless (eq *swing-pass* :unswung-only)
          (flet ((emit-swung (ws we ps pe v)
                   (let ((*in-with-swing* t))
                     (funcall emit ws we ps pe v))))
            (declare (dynamic-extent #'emit-swung))
            (if (eq (pattern-swing-mode p) :delegate)
                (run-two-pass-swing p start end ctx #'emit-swung swing-spec part)
                (let ((*swing-pass* nil)
                      (*in-with-swing* nil))
                  (query-swung p start end ctx #'emit-swung swing-spec part))))))
      (preserve-meta p nil) nil :swung (pattern-has-land-on-sam p))
     p)))

;;; Suggested standard lanes

(defun section-at (tl pos &key (pass 0) (default nil default-p))
  "Return the section label at POS on TL. Signals TIMELINE-ERROR unless
DEFAULT is given when unset.

Examples:
(let ((tl (make-timeline)))
  (timeline-set tl :section (bar 1) :intro)
  (section-at tl (bar 1)))
=> :INTRO"
  (if default-p
      (lane-at tl :section pos :pass pass :default default)
      (lane-at tl :section pos :pass pass)))

(defun intensity-at (tl pos &key (pass 0) (default nil default-p))
  "Return the intensity value at POS on TL. Signals TIMELINE-ERROR unless
DEFAULT is given when unset.

Examples:
(let ((tl (make-timeline)))
  (timeline-set tl :intensity 0 1/2)
  (intensity-at tl 0))
=> 1/2"
  (if default-p
      (lane-at tl :intensity pos :pass pass :default default)
      (lane-at tl :intensity pos :pass pass)))

(defun metric-weight-at (tl pos &key (pass 0))
  "Return the metric weight at POS on TL: the :METRIC-WEIGHT lane entry when
set, else derived from the active meter's grouping via METER-METRIC-WEIGHT.

Examples:
(metric-weight-at (make-timeline) (bar 1 1))
=> 1"
  (let* ((snap (timeline-snapshot tl))
         (beat (snap-bar->beats snap pos)))
    (multiple-value-bind (val found-p)
        (snap-lane-at snap :metric-weight beat pass)
      (if found-p
          val
          (multiple-value-bind (b bin blen m)
              (snap-beats->bar-info snap beat)
            (declare (ignore b blen))
            (meter-metric-weight m bin))))))

(defun density-at (tl pos &key (pass 0) (default nil default-p))
  "Return the density value at POS on TL. Signals TIMELINE-ERROR unless
DEFAULT is given when unset.

Examples:
(let ((tl (make-timeline)))
  (timeline-set tl :density (bar 1) 1/2)
  (density-at tl (bar 1)))
=> 1/2"
  (if default-p
      (lane-at tl :density pos :pass pass :default default)
      (lane-at tl :density pos :pass pass)))

(defun transpose-at (tl pos &key (pass 0) (default 0))
  "Return the global transposition at POS on TL (default 0).

Examples:
(transpose-at (make-timeline) (bar 1))
=> 0"
  (lane-at tl :transpose pos :pass pass :default default))

(defun register-at (tl pos &key part (pass 0) (default nil default-p))
  "Return the register range at POS on TL (for PART if given and the lane holds
a plist). Signals TIMELINE-ERROR unless DEFAULT is given when unset.

Examples:
(let ((tl (make-timeline)))
  (timeline-set tl :register (bar 1) '(:bass (36 60)))
  (register-at tl (bar 1) :part :bass))
=> (36 60)"
  (let ((val (if default-p
                 (lane-at tl :register pos :pass pass :default default)
                 (lane-at tl :register pos :pass pass))))
    (if (and part (consp val) (keywordp (first val)))
        (getf val part (if default-p default nil))
        val)))

(defun derive-diatonic-key-signature (mode)
  "Return signed fifths (-7..7) for a 7-note diatonic mode on 12-EDO, or NIL."
  (when (nami-scales:mode-p mode)
    (let* ((scale (nami-scales:mode-scale mode))
           (edo (nami-scales:tuning-edo (nami-scales:scale-tuning scale))))
      (when (and (eql edo 12) (= (nami-scales:mode-size mode) 7))
        (let* ((root (nami-scales:mode-root-step mode))
               (degs (nami-scales:mode-degrees mode))
               (pcs (sort (loop for i below 7
                                collect (mod (+ root (svref degs i)) 12))
                          #'<))
               (cmaj '(0 2 4 5 7 9 11))
               (matches (loop for k in '(0 1 -1 2 -2 3 -3 4 -4 5 -5 6 -6 7 -7)
                              for target = (sort (mapcar (lambda (p) (mod (+ p (* 7 k)) 12)) cmaj) #'<)
                              when (equal pcs target) collect k)))
          (cond
            ((null matches) nil)
            ((null (rest matches)) (first matches))
            (t (let* ((rnote (nami-scales:mode-root-note mode))
                      (rname (and (keywordp rnote) (symbol-name rnote))))
                 (cond
                   ((and rname (find #\+ rname)) (or (find-if #'plusp matches) (first matches)))
                   ((and rname (find #\- rname)) (or (find-if #'minusp matches) (first matches)))
                   (t (first matches)))))))))))

(defun key-signature-at (tl pos &key (pass 0))
  "Return the key signature (signed number of sharps/flats) at POS on TL from
the :KEY-SIGNATURE lane if set, else derived from a 7-note diatonic 12-EDO
mode on :MODE or :SCALE, else NIL.

Examples:
(let ((tl (make-timeline)))
  (timeline-set tl :mode (bar 1) (nami-scales:mode :major :g4))
  (key-signature-at tl (bar 1)))
=> 1"
  (let* ((snap (timeline-snapshot tl))
         (beat (snap-bar->beats snap pos)))
    (multiple-value-bind (explicit found-p)
        (snap-lane-at snap :key-signature beat pass)
      (if found-p
          explicit
          (let ((m (or (lane-at snap :mode beat :pass pass :default nil)
                       (let ((s (lane-at snap :scale beat :pass pass :default nil)))
                         (and (nami-scales:mode-p s) s)))))
            (and m (derive-diatonic-key-signature m)))))))

;;; Groove

(defstruct (groove (:constructor %make-groove (subdivision offsets velocities))
                   (:copier nil))
  (subdivision 1/2 :type rational :read-only t)
  (offsets #() :type simple-vector :read-only t)
  (velocities nil :read-only t))

(setf (documentation 'groove-p 'function)
      "Return T when OBJECT is a GROOVE template, else NIL.

Examples:
(groove-p (make-groove 1/2 '(0 1/16)))
=> T"
      (documentation 'groove-subdivision 'function)
      "The subdivision duration in beats of GROOVE.

Examples:
(groove-subdivision (make-groove 1/2 '(0 1/16)))
=> 1/2"
      (documentation 'groove-offsets 'function)
      "The simple-vector of rational microtiming offsets in beats for GROOVE.

Examples:
(groove-offsets (make-groove 1/2 '(0 1/16)))
=> #(0 1/16)"
      (documentation 'groove-velocities 'function)
      "The simple-vector of velocity multipliers for GROOVE, or NIL.

Examples:
(groove-velocities (make-groove 1/2 '(0 1/16) '(1 3/4)))
=> #(1 3/4)")

(defun make-groove (subdivision offsets &optional velocities)
  "Create a GROOVE template with SUBDIVISION (positive rational beats),
OFFSETS (non-empty sequence of rational beat offsets), and optional VELOCITIES
(sequence of real multipliers matching OFFSETS in length).

Examples:
(groove-subdivision (make-groove 1/4 '(0 1/32)))
=> 1/4"
  (check-swing-subdivision subdivision)
  (let ((offs (coerce offsets 'simple-vector)))
    (when (zerop (length offs))
      (error 'pattern-error :value offsets :detail "groove offsets must not be empty"))
    (dotimes (i (length offs))
      (check-time (svref offs i)))
    (let ((vels (when velocities
                  (let ((vv (coerce velocities 'simple-vector)))
                    (unless (= (length vv) (length offs))
                      (error 'pattern-error :value velocities
                                            :detail "groove velocities must match offsets length"))
                    (dotimes (i (length vv))
                      (unless (realp (svref vv i))
                        (error 'pattern-error :value (svref vv i)
                                              :detail "groove velocity must be a real number")))
                    vv))))
      (%make-groove subdivision offs vels))))

(defun groove-at (tl pos &key (pass 0) (default nil))
  "Return the GROOVE template at POS on TL, or DEFAULT (nil) when unset.

Examples:
(groove-at (make-timeline) (bar 1))
=> NIL"
  (lane-at tl :groove pos :pass pass :default default))

(defun groove-offset-bounds (src)
  "Return (values MIN-OFF MAX-OFF) of microtiming offsets for SRC (a GROOVE or
TIMELINE-SNAPSHOT), always bracketing 0."
  (let ((lo 0) (hi 0))
    (labels ((scan-groove (gr)
               (when (groove-p gr)
                 (loop for o across (groove-offsets gr)
                       do (when (< o lo) (setf lo o))
                          (when (> o hi) (setf hi o)))))
             (scan-snap (snap)
               (when snap
                 (dolist (e (cdr (assoc :groove (timeline-snapshot-resolved-lanes snap))))
                   (scan-groove (lane-entry-value e)))
                 (scan-snap (timeline-snapshot-parent-snapshot snap)))))
      (if (groove-p src)
          (scan-groove src)
          (scan-snap src)))
    (values lo hi)))

(defun apply-groove (tl-or-groove p)
  "Apply a GROOVE template (from TL-OR-GROOVE, either a GROOVE or a TIMELINE
whose :GROOVE lane is read at each event's onset) to pattern P, shifting wholes
and parts by the step offset and scaling :VELOCITY on fields maps. Widens the
query window and clips shifted parts to [START, END) for split consistency.
A phrase keeps its length.

Examples:
(event-whole-start
 (third (query (apply-groove (make-groove 1/2 '(0 1/16)) (seq :a :b)) 0 1 (make-context :cycle 1))))
=> 9/16"
  (let ((p (to-pattern p)))
    (keep-length
     (%make-pattern
      (lambda (start end ctx emit)
        (let* ((src (if (groove-p tl-or-groove)
                        tl-or-groove
                        (query-timeline-snapshot tl-or-groove ctx)))
               (tl-snap (or (context-timeline ctx)
                            (and (timeline-snapshot-p src) src))))
          (multiple-value-bind (min-off max-off) (groove-offset-bounds src)
            (let* ((qstart (- start max-off))
                   (qend (- end min-off))
                   (zero-p (= start end)))
              (%query p qstart qend ctx
                      (lambda (ws we ps pe v)
                        (let* ((t0 (or ws ps))
                               (gr (if (groove-p src)
                                       src
                                       (groove-at src t0 :pass (context-pass ctx)))))
                          (if (null gr)
                              (if zero-p
                                  (when (or (and (null ws) (= ps start))
                                            (and (<= ps start) (< start pe)))
                                    (funcall emit ws we start start v))
                                  (let ((cs (max start ps))
                                        (ce (min end pe)))
                                    (when (< cs ce)
                                      (funcall emit ws we cs ce v))))
                              (let* ((sub (groove-subdivision gr))
                                     (offs (groove-offsets gr))
                                     (vels (groove-velocities gr))
                                     (pos-in-bar (if tl-snap
                                                     (1- (nth-value 1 (snap-beats->bar-info tl-snap t0)))
                                                     t0))
                                     (idx (mod (floor pos-in-bar sub) (length offs)))
                                     (dt (svref offs idx))
                                     (vscale (and vels (svref vels idx)))
                                     (nv (if (and vscale (fields-p v))
                                             (let ((cur (field v :velocity 1)))
                                               (merge-fields v (fields :velocity (* cur vscale))))
                                             v))
                                     (nws (and ws (+ ws dt)))
                                     (nwe (and we (+ we dt)))
                                     (nps (+ ps dt))
                                     (npe (+ pe dt)))
                                (if zero-p
                                    (when (or (and (null ws) (= nps start))
                                              (and (<= nps start) (< start npe)))
                                      (funcall emit nws nwe start start nv))
                                    (let ((cs (max start nps))
                                          (ce (min end npe)))
                                      (when (< cs ce)
                                        (funcall emit nws nwe cs ce nv)))))))))))))
      (preserve-meta p nil) nil (pattern-swing-mode p) (pattern-has-land-on-sam p))
     p)))

;;; Cues (pure data only)

(defstruct (cue (:constructor %make-cue (name action data))
                (:copier nil))
  (name nil :read-only t)
  (action nil :read-only t)
  (data nil :read-only t))

(setf (documentation 'cue-p 'function)
      "Return T when OBJECT is a CUE, else NIL.

Examples:
(cue-p (make-cue :intro :start))
=> T"
      (documentation 'cue-name 'function)
      "The name of CUE.

Examples:
(cue-name (make-cue :intro :start))
=> :INTRO"
      (documentation 'cue-action 'function)
      "The pure-data action descriptor of CUE.

Examples:
(cue-action (make-cue :intro :start))
=> :START"
      (documentation 'cue-data 'function)
      "The pure-data payload of CUE, or NIL.

Examples:
(cue-data (make-cue :intro :start :data '(:bar 1)))
=> (:BAR 1)")

(defun make-cue (name action &key data)
  "Create a pure-data CUE with NAME, ACTION, and optional DATA. Functions are
rejected via CHECK-VALUE so timeline queries stay pure.

Examples:
(cue-name (make-cue :drop :scene :data :b))
=> :DROP"
  (check-value name)
  (check-value action)
  (check-value data)
  (%make-cue name action data))

(defun cue-at (tl pos &key (pass 0) (default nil))
  "Return the CUE at POS on TL, or DEFAULT (nil) when unset. Never executes
any action.

Examples:
(cue-at (make-timeline) (bar 1))
=> NIL"
  (lane-at tl :cue pos :pass pass :default default))

(defun snap-cues-in (snap s e &optional (pass 0) local-only)
  (let ((entries (cdr (assoc :cue (timeline-snapshot-resolved-lanes snap)))))
    (cond
      (entries
       (loop for entry in entries
             for b = (lane-entry-pos entry)
             when (and (<= s b) (< b e))
               collect (cons b (if (eq (lane-entry-kind entry) :computed)
                                   (check-computed-value (funcall (lane-entry-value entry) snap b pass))
                                   (lane-entry-value entry)))))
      (local-only nil)
      (t
       (let ((psnap (timeline-snapshot-parent-snapshot snap))
             (ratio (timeline-snapshot-ratio snap)))
         (when psnap
           (mapcar (lambda (pair) (cons (* (car pair) ratio) (cdr pair)))
                   (snap-cues-in psnap (/ s ratio) (/ e ratio) pass))))))))

(defun cues-in (tl start end &key (pass 0) local-only)
  "Return a list of (BEATS . CUE) pairs for all :CUE entries on TL whose
position in beats lies in [START, END). PASS (default 0) is passed to
:COMPUTED cue functions. When LOCAL-ONLY is true, only TL's own :CUE entries
are returned without inheriting from parent timelines. Never executes any
action.

Examples:
(let ((tl (make-timeline)))
  (timeline-set tl :cue 4 (make-cue :a :go))
  (length (cues-in tl 0 8)))
=> 1"
  (unless (and (integerp pass) (>= pass 0))
    (error 'pattern-error :value pass :detail "pass must be an integer >= 0"))
  (let* ((snap (timeline-snapshot tl))
         (s (snap-bar->beats snap start))
         (e (snap-bar->beats snap end)))
    (snap-cues-in snap s e pass local-only)))

;;; Timeline pitch resolution

(defun pitch-env-at (tl pos &key (pass 0))
  "Build a NAMI-SCALES:PITCH-ENV from TL's :SCALE, :MODE (falling back to
:SCALE when :SCALE holds a NAMI-SCALES:MODE), :HARMONY, and :TRANSPOSE lanes at
POS. Musical lanes have no silent default.

Examples:
(let ((tl (make-timeline)))
  (timeline-set tl :scale (bar 1) (nami-scales:mode :major :c4))
  (nami-scales:pitch-env-p (pitch-env-at tl (bar 1))))
=> T"
  (let* ((snap (timeline-snapshot tl))
         (beat (snap-bar->beats snap pos))
         (scale-or-mode (lane-at snap :scale beat :pass pass :default nil))
         (explicit-mode (lane-at snap :mode beat :pass pass :default nil))
         (mode (or explicit-mode (and (nami-scales:mode-p scale-or-mode) scale-or-mode)))
         (scale (if (nami-scales:mode-p scale-or-mode)
                    (nami-scales:mode-scale scale-or-mode)
                    scale-or-mode))
         (harmony (lane-at snap :harmony beat :pass pass :default nil))
         (transpose (lane-at snap :transpose beat :pass pass :default 0)))
    (nami-scales:make-pitch-env :scale scale :mode mode :harmony harmony :transpose transpose)))

(defun resolve-pitch-at (tl pos pitch &key (pass 0))
  "Resolve symbolic PITCH (Hz, MIDI, note keyword, DEGREE, CHORD-TONE, etc.)
against TL at POS via PITCH-ENV-AT. Signals TIMELINE-ERROR (naming timeline,
lane, bar, and beat) when a required :MODE, :HARMONY, or :SCALE is missing.

Examples:
(resolve-pitch-at (make-timeline) (bar 1) :a4)
=> 440.0d0"
  (handler-case
      (nami-scales:resolve-pitch pitch (pitch-env-at tl pos :pass pass))
    (nami-scales:pitch-error (c)
      (let ((missing (nami-scales:pitch-error-missing c)))
        (if (member missing '(:harmony :mode :scale) :test #'eq)
            (let* ((snap (timeline-snapshot tl))
                   (beat (snap-bar->beats snap pos)))
              (multiple-value-bind (bar-num beat-in) (snap-beats->bar-info snap beat)
                (error 'timeline-error
                       :timeline (timeline-snapshot-name snap)
                       :lane missing
                       :bar bar-num
                       :beat beat-in
                       :detail (princ-to-string c))))
            (error c))))))

;;; Context integration: with-timeline & lane

(defun with-timeline (tl p &key (cycle :bar cycle-p))
  "Return P queried with TL's immutable TIMELINE-SNAPSHOT bound in the query
context. Each query captures a fresh snapshot at query start. CYCLE defaults
to :BAR unless an outer context already has :FREE or an explicit :CYCLE. A
phrase keeps its length.

Examples:
(let ((tl (make-timeline)))
  (timeline-set tl :meter (bar 2) (meter '(7 8)))
  (mapcar #'event-whole-end (query (with-timeline tl (per-cycle :x)) 0 15/2)))
=> (4 15/2)"
  (let* ((p (to-pattern p))
         (pmode (pattern-swing-mode p)))
    (%make-pattern
     (lambda (start end ctx emit)
       (let* ((snap (query-timeline-snapshot tl ctx))
              (c (cond
                   (cycle-p cycle)
                   ((or (eq (context-cycle ctx) :free)
                        (context-cycle-explicit ctx))
                    (context-cycle ctx))
                   (t :bar)))
              (nctx (context-with ctx :timeline snap :cycle c)))
         (cond
           ((and (timeline-snapshot-has-swing snap)
                 (not (eq pmode :swung))
                 (eq *swing-pass* :swung-only))
            nil)
           ((and (timeline-snapshot-has-swing snap)
                 (not (eq pmode :swung))
                 (eq *swing-pass* :unswung-only))
            (let* ((outer-tl (context-timeline ctx))
                   (outer-snap (and outer-tl (timeline-snapshot outer-tl)))
                   (pass (context-pass ctx))
                   (eff-part (or *pending-part* (context-part ctx)))
                   (player-swing (context-swing ctx))
                   (pattern-swing *pending-pattern-swing*))
              (multiple-value-bind (amt every)
                  (resolve-swing outer-snap start :part eff-part :player-swing player-swing
                                                  :pattern-swing pattern-swing :pass pass)
                (let* ((sub (or every 1))
                       (ws-q (warp-point-for-swing start outer-snap ctx player-swing pattern-swing eff-part pass amt sub))
                       (we-q (warp-point-for-swing end outer-snap ctx player-swing pattern-swing eff-part pass amt sub))
                       (*swing-pass* nil)
                       (*in-with-swing* nil))
                  (flet ((unwarp-emit (ws we ps pe v)
                           (funcall emit
                                    (and ws (unwarp-point-for-swing ws outer-snap ctx player-swing pattern-swing eff-part pass amt sub))
                                    (and we (unwarp-point-for-swing we outer-snap ctx player-swing pattern-swing eff-part pass amt sub))
                                    (unwarp-point-for-swing ps outer-snap ctx player-swing pattern-swing eff-part pass amt sub)
                                    (unwarp-point-for-swing pe outer-snap ctx player-swing pattern-swing eff-part pass amt sub)
                                    v)))
                    (declare (dynamic-extent #'unwarp-emit))
                    (apply-context-swing p ws-q we-q nctx #'unwarp-emit))))))
           ((and (null *swing-pass*)
                 (not (context-has-swing-p ctx))
                 (timeline-snapshot-has-swing snap))
            (apply-context-swing p start end nctx emit))
           (t
            (%query p start end nctx emit)))))
     (preserve-meta p) (pattern-ordered p)
     (if (eq pmode :swung) :swung :delegate)
     (pattern-has-land-on-sam p))))

(defun lane (name &key (default nil default-p))
  "Return a continuous pattern reading lane NAME from the query context's
timeline at each sample time. Signals TIMELINE-ERROR when queried without a
timeline, or when NAME is unset and no DEFAULT is given.

Examples:
(let ((tl (make-timeline)))
  (timeline-set tl :intensity 0 0 :kind :ramp :curve :linear)
  (timeline-set tl :intensity 4 1)
  (mapcar #'event-value (query (with-timeline tl (segment 2 (lane :intensity))) 0 4)))
=> (1/4 3/4)"
  (unless (keywordp name)
    (error 'pattern-error :value name :detail (format nil "lane name must be a keyword, got ~S" name)))
  (continuous
   (lambda (ctx time)
     (let ((tl (context-timeline ctx)))
       (unless tl
         (error 'timeline-error
                :timeline nil
                :lane name
                :detail (format nil "lane ~S queried with no timeline in context" name)))
       (multiple-value-bind (val found-p)
           (snap-lane-at tl name time (context-pass ctx) (context-seed ctx) (context-salt ctx))
         (cond
           (found-p val)
           (default-p default)
           (t
            (multiple-value-bind (bar-num beat-in)
                (snap-beats->bar-info tl time)
              (error 'timeline-error
                     :timeline (timeline-snapshot-name tl)
                     :lane name
                     :bar bar-num
                     :beat beat-in
                     :detail (format nil "no ~S entry on timeline ~S at bar ~A, beat ~A"
                                     name (timeline-snapshot-name tl) bar-num beat-in))))))))))
