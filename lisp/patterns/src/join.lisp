;;;; Joins and patterned arguments.
;;;;
;;;; pflatmap maps each event value of a pattern to a pattern and joins the
;;;; results, with Tidal's four joins: innerJoin, outerJoin, squeezeJoin and
;;;; unwrap. fast, slow and shift take a pattern of rationals through an inner
;;;; pflatmap (Tidal's tParam). Every join emits out of order, so its patterns are
;;;; unordered and do-events sorts them.

(in-package #:nami-patterns)

(defun sect-whole (a-start a-end b-start b-end)
  "The intersection of two wholes as (values start end), or nil nil when
either is continuous. The caller checks start < end."
  (if (and a-start b-start)
      (values (max a-start b-start) (min a-end b-end))
      (values nil nil)))

(defun pflatmap-inner (outer fn &optional extra-sam)
  "Wholes from the inner patterns: each inner pattern is queried over its
outer event's part, and its events are kept as they are."
  (%make-pattern
   (lambda (start end ctx emit)
     (%query outer start end ctx
             (lambda (ows owe ops ope ov)
               (declare (ignore ows owe))
               (let ((outer-swung *emit-swung*))
                 (flet ((on-inner (iws iwe ips ipe iv)
                          (let ((*emit-swung* (or outer-swung *emit-swung*)))
                            (funcall emit iws iwe ips ipe iv))))
                   (declare (dynamic-extent #'on-inner))
                   (let ((*emit-swung* nil))
                     (%query (to-pattern (funcall fn ov)) ops ope ctx #'on-inner)))))))
   nil nil (or (pattern-has-land-on-sam outer) extra-sam) t))

(defun pflatmap-outer (outer fn &optional extra-sam)
  "Wholes from the outer events: each inner pattern is sampled where its
outer whole starts (where its part starts, for a continuous outer event). Each
discrete inner event active there gives an event with the outer whole and
part. A continuous inner event is sampled by a zero-width query at that point,
so a signal gives its value at the start, not over the whole."
  (%make-pattern
   (lambda (start end ctx emit)
     (%query outer start end ctx
             (lambda (ows owe ops ope ov)
               (let ((at (or ows ops))
                     (outer-swung *emit-swung*)
                     (inner (to-pattern (funcall fn ov))))
                 (flet ((on-disc (iws iwe ips ipe iv)
                          (declare (ignore iwe ipe))
                          (when (and iws (= ips at))
                            (let ((*emit-swung* (or outer-swung *emit-swung*)))
                              (funcall emit ows owe ops ope iv))))
                        (on-cont (iws iwe ips ipe iv)
                          (declare (ignore iwe ips ipe))
                          (unless iws
                            (let ((*emit-swung* (or outer-swung *emit-swung*)))
                              (funcall emit ows owe ops ope iv)))))
                   (declare (dynamic-extent #'on-disc #'on-cont))
                   (let ((*emit-swung* nil))
                     (%query inner at (or owe ope) ctx #'on-disc)
                     (%query inner at at ctx #'on-cont)))))))
   nil nil (or (pattern-has-land-on-sam outer) extra-sam) t))

(defun pflatmap-mix (outer fn &optional extra-sam)
  "Tidal's unwrap: the whole is the intersection of the outer and inner
wholes (continuous when either is), the part the intersection of the parts."
  (%make-pattern
   (lambda (start end ctx emit)
     (%query outer start end ctx
             (lambda (ows owe ops ope ov)
               (let ((outer-swung *emit-swung*)
                     (inner (to-pattern (funcall fn ov))))
                 (let ((*emit-swung* nil))
                   (%query inner ops ope ctx
                           (lambda (iws iwe ips ipe iv)
                             (multiple-value-bind (ws we) (sect-whole ows owe iws iwe)
                               (when (or (null ws) (< ws we))
                                 (let ((*emit-swung* (or outer-swung *emit-swung*)))
                                   (funcall emit ws we ips ipe iv)))))))))))
   nil nil (or (pattern-has-land-on-sam outer) extra-sam) t))

(defun squeeze-query-inner (ows owe ops ope inner ctx emit outer-swung)
  (let* ((from (or ows ops))
         (to (or owe ope))
         (cn (cycle-of ctx from))
         (len (cycle-length-of ctx cn))
         (base (cycle-start ctx cn))
         (scale (/ len (- to from)))) ; inner beats per outer beat
    (flet ((in (time) (+ base (* (- time from) scale)))
           (out (time) (+ from (/ (- time base) scale))))
      (flet ((on-inner (iws iwe ips ipe iv)
               (multiple-value-bind (ws we)
                   (if (and ows iws)
                       (sect-whole ows owe (out iws) (out iwe))
                       (values nil nil))
                 (when (or (null ws) (< ws we))
                   (let ((*emit-swung* (or outer-swung *emit-swung*)))
                     (funcall emit ws we (out ips) (out ipe) iv))))))
        (let ((*emit-swung* nil))
          (%query inner (in ops) (in ope) ctx #'on-inner))))))

(defun pflatmap-squeeze (outer fn &optional extra-sam)
  "Each inner pattern's cycle (the cycle containing the outer whole's start) is
compressed into the outer whole. An inner whole that leaves its cycle is cut
to the outer whole."
  (%make-pattern
   (lambda (start end ctx emit)
     (%query outer start end ctx
             (lambda (ows owe ops ope ov)
               (squeeze-query-inner ows owe ops ope (to-pattern (funcall fn ov))
                                    ctx emit *emit-swung*))))
   nil nil (or (pattern-has-land-on-sam outer) extra-sam) t))

(defun pflatmap (p fn &key (mode :inner))
  "The events of P with each value v replaced by the events of the pattern
(FN v) (a plain value is (per-cycle v); a function signals fields-error), joined as
in Tidal. MODE says whose wholes the result has:
  :inner   the inner patterns' (innerJoin);
  :outer   the outer events' (outerJoin); the inner pattern is sampled at the
           start of each outer whole;
  :squeeze each inner pattern's cycle is compressed into its outer event's
           whole (squeezeJoin);
  :mix     the intersection of the outer and inner wholes (unwrap).
Return a pattern. FN is called with each value of P; it returns a pattern or a
plain value. An unknown MODE signals an error.

Examples:
(mapcar #'event-value (query (pflatmap (seq 1 2) (lambda (v) (seq v 10))) 0 4))
=> (1 10)
(mapcar #'event-value
        (query (pflatmap (seq 1 2) (lambda (v) (seq v 10)) :mode :squeeze) 0 4))
=> (1 10 2 10)
(mapcar #'event-part-end
        (query (pflatmap (seq 1 2) (lambda (v) (seq v 10)) :mode :squeeze) 0 4))
=> (1 2 3 4)"
  (let ((p (to-pattern p))
        (fn (coerce fn 'function)))
    (ecase mode
      (:inner (pflatmap-inner p fn))
      (:outer (pflatmap-outer p fn))
      (:squeeze (pflatmap-squeeze p fn))
      (:mix (pflatmap-mix p fn)))))

(defun join (pp &key (mode :inner))
  "Return the pattern of patterns PP flattened: PFLATMAP with the identity
function, so MODE is as for PFLATMAP (:inner, :outer, :squeeze or :mix).

Examples:
(query (join (per-cycle (seq :a :b))) 0 4)
=> (#<EVENT :A whole [0, 2) part [0, 2)> #<EVENT :B whole [2, 4) part [2, 4)>)"
  (pflatmap pp #'identity :mode mode))

;;; Patterned arguments

(defun fast (factor p)
  "Return P sped up by FACTOR about 0 beats. FACTOR is a rational >= 0 (0 gives
silence) or a pattern of them, applied with an inner PFLATMAP. A negative FACTOR
signals BAD-SPAN, a float TIME-NOT-RATIONAL. By a number, a phrase's length is
divided by FACTOR; by a pattern, the result is endless.

Examples:
(mapcar #'event-part-start (query (fast 2 (seq :a :b)) 0 4))
=> (0 1 2 3)
(mapcar #'event-value (query (fast 2 (seq :a :b)) 0 4))
=> (:A :B :A :B)
(phrase-length (fast 2 (phrase (seq :a :b) 4)))
=> 2"
  (if (pattern-p factor)
      (let ((p (to-pattern p)))
        (pflatmap-inner (to-pattern factor) (lambda (f) (%fast f p))
                        (pattern-has-land-on-sam p)))
      (%fast factor p)))

(defun slow (factor p)
  "Return P slowed down by FACTOR about 0 beats. FACTOR is a rational >= 0 (0
gives silence) or a pattern of them, applied with an inner PFLATMAP. A negative
FACTOR signals BAD-SPAN, a float TIME-NOT-RATIONAL. By a number, a phrase's
length is multiplied by FACTOR; by a pattern, the result is endless.

Examples:
(query (slow 2 (seq :a :b)) 0 8)
=> (#<EVENT :A whole [0, 4) part [0, 4)> #<EVENT :B whole [4, 8) part [4, 8)>)
(phrase-length (slow 2 (phrase (seq :a :b) 4)))
=> 8"
  (if (pattern-p factor)
      (let ((p (to-pattern p)))
        (pflatmap-inner (to-pattern factor) (lambda (f) (%slow f p))
                        (pattern-has-land-on-sam p)))
      (%slow factor p)))

(defun shift (amount p)
  "Return P moved later by AMOUNT beats (earlier when negative). AMOUNT is a
rational or a pattern of them, applied with an inner PFLATMAP. A float AMOUNT
signals TIME-NOT-RATIONAL. By a number, a phrase's length changes by AMOUNT:
a negative AMOUNT cuts the phrase's start, and when no length remains the
result is silence. By a pattern, the result is endless.

Examples:
(query (shift 1 (per-cycle :a)) 0 4)
=> (#<EVENT :A whole [-3, 1) part [0, 1)> #<EVENT :A whole [1, 5) part [1, 4)>)
(mapcar #'event-part-start (query (shift -1 (seq :a :b)) 0 4))
=> (0 1 3)
(phrase-length (shift 1 (phrase (seq :a :b) 4)))
=> 5
(let ((p (shift -2 (phrase (seq :a :b) 4))))
  (list (phrase-length p) (query p 0 8)))
=> (2 (#<EVENT :B whole [0, 2) part [0, 2)>))"
  (if (pattern-p amount)
      (let ((p (to-pattern p)))
        (pflatmap-inner (to-pattern amount) (lambda (a) (%shift a p))
                        (pattern-has-land-on-sam p)))
      (%shift amount p)))
