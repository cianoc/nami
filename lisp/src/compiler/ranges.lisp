(in-package #:nami)

;;;; Range analysis (spec, "Compiler pipeline and IR", stage 3): an interval
;;;; for every node of a synthdef's graph IR, from its parameters' declared
;;;; or type ranges and its ugens' declared output ranges, for the loop
;;;; maxima and delay-line sizes of later stages. It is analysis only: it
;;;; changes no emitted code.
;;;;
;;;; A RANGE is [lo, hi], whether NaN can occur, and the reason it is
;;;; unbounded. A range is bounded when its UNBOUNDED-SOURCE is NIL: then lo
;;;; and hi are finite, every value lies in [lo, hi] and none is NaN (in a
;;;; body that uses the sample rate, at the supported ones, 8 to 192 kHz). The
;;;; bounds of an unbounded range are what the analysis derived and
;;;; guarantee nothing (a declared :output-range on an unbounded input keeps
;;;; its bounds, but the call may then give an infinity or NaN). An
;;;; unbounded range names its source, a plist:
;;;;
;;;;   (:param "name")          a parameter (or array element) with no range
;;;;   (:input k)               an audio input of an internal synthdef
;;;;   (:state ugen)            a state variable of a ugen call (the ugen
;;;;                            called in the synthdef body, which inlines the
;;;;                            ugens its own body calls)
;;;;   (:feedback form)         the variable of an fb form
;;;;   (:division form)         a division by a range holding 0
;;;;   (:function f form)       sqrt, log or tan outside the domain where they
;;;;                            are bounded (F is :sqrt, :log or :tan)
;;;;   (:overflow form)         arithmetic on bounded values that can overflow
;;;;   (:newton form)           a SOLVE-NEWTON, which may not have converged
;;;;
;;;; FORM is the source form that created the node, or the IR node when none
;;;; was recorded. An operation on an unbounded operand is unbounded with the
;;;; operand's source, except the comparisons (always [0, 1]), min, max,
;;;; sin, cos and exp, whose result is bounded when its interval is finite
;;;; and free of NaN.
;;;;
;;;; Rules: a constant is a point. A parameter takes its declared or type
;;;; range (or PARAM-RANGES'), one that uses the sample rate at its widest
;;;; (rate-ranges.lisp): the synth clamps it to that range, unless it is :clamp
;;;; nil, when a value outside it makes the ranges found here wrong for that
;;;; synth. The sample rate itself is any supported one, 8 to 192
;;;; kHz (outside them, delay lines and loops still clamp their times and counts
;;;; to the maxima found here); an array parameter's length is [0, max]. + - *
;;;; and / take the hull of their corners, / only when the divisor excludes
;;;; 0. Every computed bound is rounded outward. The corners of + - * and /
;;;; are computed exactly, in rationals, and rounded to the nearest double on
;;;; the safe side: an exact bound is kept, an inexact one is at most one ulp
;;;; outside the correctly rounded result. A sqrt bound is checked by
;;;; squaring and widened by one ulp when it is on the wrong side; exp, log
;;;; and tan (libm) are always widened by one ulp. The analysis does no
;;;; floating-point arithmetic that can trap, so it runs with SBCL's
;;;; default traps. (With the analysis inside sb-int:with-float-traps-masked,
;;;; SBCL 2.6.11 on Linux arm64 hit a memory fault after a full GC; there is
;;;; no standalone repro, so the analysis uses exact rational arithmetic
;;;; instead of masking traps.) Constants, declared ranges and the
;;;; fixed [-1, 1] and [0, 1] stay as given. sqrt and log are bounded only on
;;;; a non-negative (positive, for log) interval, tan only inside [-1.5, 1.5].
;;;; sin and cos give [-1, 1]; floor is monotone; SELECT is the union of its
;;;; two values; z1 is its input's range with 0. A ugen call with a declared
;;;; :output-range takes it; otherwise its inlined body's range follows from
;;;; these rules, and a state variable is unbounded. Integer operations are
;;;; computed exactly and take their type's limits when they can wrap; a
;;;; float converted to an integer type saturates (NaN 0), so it is within
;;;; the limits, and unbounded with its operand's source when the operand is.
;;;; A delay line (delays.lisp) gives its input's range with 0 (the line
;;;; starts at 0): exactly for delay-n, which copies samples; delay-l's
;;;; interpolation stays within its two samples, delay-c's 4-point Hermite
;;;; overshoots by at most an eighth of the width (its negative weights sum
;;;; to at most 1/8), and both are widened by M 2^-46, M the larger
;;;; magnitude, for rounding. TIME is clamped, so it does not matter.

(define-symbol-macro +inf+ sb-ext:double-float-positive-infinity)
(define-symbol-macro -inf+ sb-ext:double-float-negative-infinity)

(defstruct (range (:constructor %make-range (lo hi unbounded-source nan))
                  (:conc-name %range-) (:copier nil) (:predicate nil))
  "The values a graph IR node can take (see ranges.lisp)."
  (lo 0d0 :type double-float :read-only t)
  (hi 0d0 :type double-float :read-only t)
  (unbounded-source nil :read-only t)
  (nan nil :read-only t))

(declaim (inline range-lo range-hi range-unbounded-source))

(defun range-lo (r)
  "Returns the lower bound of the RANGE R, a double-float. When
RANGE-UNBOUNDED-SOURCE of R is NIL, every value of the node is at least
this (in a body that uses (SAMPLE-RATE), at a rate from +MIN-SAMPLE-RATE+ to
+MAX-SAMPLE-RATE+); otherwise it is only what the analysis derived (possibly
negative infinity) and guarantees nothing: the node may take smaller values, an
infinity or NaN.

Examples:
(defsynth doc-ranged ((amp :range (0 1))) (out 0 (* amp 3)))
(range-lo (aref (ir-ranges 'doc-ranged nil) 2))
=> 0.0d0"
  (%range-lo r))

(defun range-hi (r)
  "Returns the upper bound of the RANGE R, a double-float. When
RANGE-UNBOUNDED-SOURCE of R is NIL, every value of the node is at most
this (in a body that uses (SAMPLE-RATE), at a rate from +MIN-SAMPLE-RATE+ to
+MAX-SAMPLE-RATE+); otherwise it is only what the analysis derived (possibly
positive infinity) and guarantees nothing: the node may take larger values, an
infinity or NaN.

Examples:
(defsynth doc-ranged ((amp :range (0 1))) (out 0 (* amp 3)))
(range-hi (aref (ir-ranges 'doc-ranged nil) 2))
=> 3.0d0"
  (%range-hi r))

(defun range-unbounded-source (r)
  "Returns NIL when the RANGE R is bounded (its bounds are finite, every
value of the node lies within them and none is NaN; in a body that uses
(SAMPLE-RATE), at a rate from +MIN-SAMPLE-RATE+ to +MAX-SAMPLE-RATE+), else a
plist naming why it is not: (:param name) for a parameter with no range,
(:input k), (:state ugen) for a ugen's state, (:feedback form),
(:division form) for a division by a range holding 0, (:function f form)
for sqrt, log or tan outside their bounded domain, (:overflow form), or
(:newton form) for the value of a SOLVE-NEWTON.
FORM is the source form that made the node.

Examples:
(defsynth doc-ranged ((amp :range (0 1)) (time 1)) (out 0 (* amp time)))
(range-unbounded-source (aref (ir-ranges 'doc-ranged nil) 0))
=> NIL
(range-unbounded-source (aref (ir-ranges 'doc-ranged nil) 2))
=> (:PARAM \"time\")"
  (%range-unbounded-source r))

(defun nan-p (x) (/= x x))

(defun finite-p (x)
  (and (not (nan-p x)) (<= (abs x) most-positive-double-float)))

(defun make-range (lo hi &optional source nan)
  "A RANGE; a NaN bound becomes the infinity on its side, and -0 becomes 0."
  (flet ((clean (x inf)
           (cond ((nan-p x) inf)
                 ((zerop x) 0d0)
                 (t x))))
    (%make-range (clean lo -inf+) (clean hi +inf+) source nan)))

(defun point-range (x)
  (make-range x x))

(defun range-bounded-p (r)
  (null (range-unbounded-source r)))

;;; Rounding outward

(defun to-rational (x)
  ;; Out of line: inlined, SBCL 2.6.11's type derivation for RATIONAL of a
  ;; double known to be finite fails while compiling ROUND-DOWN.
  (rational x))

(defun next-down-positive (x)
  "The largest double below the positive finite X."
  (multiple-value-bind (m e) (integer-decode-float x)
    (if (and (= m (expt 2 52)) (> e -1074))
        (scale-float (coerce (1- (* 2 m)) 'double-float) (1- e))
        (scale-float (coerce (1- m) 'double-float) e))))

(defun next-up (x)
  "The smallest double above X (X itself when it is +inf or NaN)."
  (cond ((or (nan-p x) (= x +inf+)) x)
        ((= x -inf+) most-negative-double-float)
        ((zerop x) least-positive-double-float)
        ((plusp x)
         (if (= x most-positive-double-float)
             +inf+
             (multiple-value-bind (m e) (integer-decode-float x)
               (scale-float (coerce (1+ m) 'double-float) e))))
        (t (- (next-down-positive (- x))))))

(defun next-down (x)
  (- (next-up (- x))))

(defun round-down (d exact)
  "D as a lower bound of the real EXACT (a rational, or NIL when unknown):
D when it is at most EXACT, else the double below it."
  (cond ((nan-p d) -inf+)
        ((= d -inf+) d)
        ((and exact (finite-p d) (<= (to-rational d) exact)) d)
        (t (next-down d))))

(defun round-up (d exact)
  (cond ((nan-p d) +inf+)
        ((= d +inf+) d)
        ((and exact (finite-p d) (>= (to-rational d) exact)) d)
        (t (next-up d))))

(defun integer-down (n)
  "The largest double at most the integer N."
  (let ((d (coerce n 'double-float)))
    (if (> (to-rational d) n) (next-down d) d)))

(defun integer-up (n)
  (let ((d (coerce n 'double-float)))
    (if (< (to-rational d) n) (next-up d) d)))

;;; Float operations

(defun may-be-zero-p (r) (<= (range-lo r) 0 (range-hi r)))
(defun may-be-infinite-p (r) (or (= (range-lo r) -inf+) (= (range-hi r) +inf+)))

(defun extended (x)
  "The double X as an extended real: a rational, :+INF or :-INF."
  (cond ((= x +inf+) :+inf)
        ((= x -inf+) :-inf)
        (t (to-rational x))))

(defun extended-sign (e)
  (case e (:+inf 1) (:-inf -1) (t (signum e))))

(defun extended-op (op x y)
  "OP (:+ :- :* or :/) on the extended reals X and Y, exactly: a rational,
:+INF, :-INF, or :NAN where IEEE arithmetic gives NaN (inf - inf, 0 * inf,
inf / inf). Y is not 0 for :/."
  (let ((finite-x (rationalp x))
        (finite-y (rationalp y)))
    (ecase op
      (:+ (cond ((and finite-x finite-y) (+ x y))
                (finite-x y)
                (finite-y x)
                ((eq x y) x)
                (t :nan)))
      (:- (extended-op :+ x (if finite-y (- y) (if (eq y :+inf) :-inf :+inf))))
      (:* (cond ((and finite-x finite-y) (* x y))
                ((or (eql x 0) (eql y 0)) :nan)
                ((plusp (* (extended-sign x) (extended-sign y))) :+inf)
                (t :-inf)))
      (:/ (cond ((and finite-x finite-y) (/ x y))
                (finite-x 0)
                (finite-y (if (plusp (* (extended-sign x) (signum y))) :+inf :-inf))
                (t :nan))))))

(defparameter *max-double-rational* (rational most-positive-double-float))

(defun rational-down (q)
  "The largest double at most the rational Q (-inf below the doubles)."
  (cond ((> q *max-double-rational*) most-positive-double-float)
        ((< q (- *max-double-rational*)) -inf+)
        (t (let ((d (coerce q 'double-float)))
             (if (> (to-rational d) q) (next-down d) d)))))

(defun rational-up (q)
  "The smallest double at least the rational Q (+inf above the doubles)."
  (- (rational-down (- q))))

(defun extended-down (e)
  (case e (:+inf +inf+) (:-inf -inf+) (t (rational-down e))))

(defun extended-up (e)
  (case e (:+inf +inf+) (:-inf -inf+) (t (rational-up e))))

(defun corner-bounds (op a b)
  "(values lo hi): the hull of OP (:+ :- :* or :/) over the corners of the
ranges A and B, computed exactly and rounded outward to doubles (the
nearest double on the safe side), skipping the corners IEEE arithmetic
makes NaN. No floating-point arithmetic, so no trap can occur."
  (let ((lo nil) (hi nil))
    (dolist (x (list (range-lo a) (range-hi a)))
      (dolist (y (list (range-lo b) (range-hi b)))
        (let ((c (extended-op op (extended x) (extended y))))
          (unless (eq c :nan)
            (let ((down (extended-down c))
                  (up (extended-up c)))
              (setf lo (if lo (min lo down) down)
                    hi (if hi (max hi up) up)))))))
    (values (or lo -inf+) (or hi +inf+))))

(defun libm-exp (x)
  "exp(X) without a floating-point trap: 0 below the doubles' range, +inf
above it."
  (cond ((< x -746d0) 0d0)
        ((> x 709.78d0) +inf+)
        (t (exp x))))

(defun libm-log (x)
  (if (= x +inf+) x (log x)))

(defun sqrt-bound (x up)
  "The square root of X >= 0, rounded down (or up when UP)."
  (cond ((zerop x) 0d0)
        ((= x +inf+) x)
        (t (let* ((r (sqrt x))
                  (square (* (to-rational r) (to-rational r))))
             (cond ((= square (to-rational x)) r)
                   (up (if (> square (to-rational x)) r (next-up r)))
                   (t (if (< square (to-rational x)) r (next-down r))))))))

;;; Integer operations

(defun integer-bounds (r element)
  "(values lo hi): the integers the RANGE R allows, within ELEMENT's limits."
  (let ((min (element-min element))
        (max (element-max element)))
    (values (if (finite-p (range-lo r)) (max min (min max (ceiling (to-rational (range-lo r))))) min)
            (if (finite-p (range-hi r)) (min max (max min (floor (to-rational (range-hi r))))) max))))

(defun saturate (x element)
  "X, a double, converted to ELEMENT as the emitted code does: truncated
toward zero, saturated at the limits, NaN 0."
  (cond ((nan-p x) 0)
        ((>= x (element-max element)) (element-max element))
        ((<= x (element-min element)) (element-min element))
        (t (values (truncate x)))))

(defun delay-interpolation-bounds (kind lo hi)
  "(values lo hi): the bounds of a :delay node of KIND (:l or :c) whose
samples lie in [LO, HI] (finite doubles): widened by the Hermite's
overshoot for :c, and by M 2^-46 for rounding (see the file comment),
exactly, rounded outward."
  (let* ((l (to-rational lo))
         (h (to-rational hi))
         (over (if (eq kind :c) (/ (- h l) 8) 0))
         (slack (* (max (abs l) (abs h)) (expt 2 -46))))
    (values (rational-down (- l over slack)) (rational-up (+ h over slack)))))

(defun first-unbounded-source (ranges)
  (let ((r (find-if-not #'range-bounded-p ranges)))
    (and r (range-unbounded-source r))))

(defun integer-range (lo hi element operands)
  "The range of an integer node whose exact result lies in [LO, HI]
(integers): that, or ELEMENT's limits when it can wrap; unbounded with the
source of the first unbounded of OPERANDS (ranges)."
  (multiple-value-bind (lo hi)
      (if (<= (element-min element) lo hi (element-max element))
          (values lo hi)
          (values (element-min element) (element-max element)))
    (make-range (integer-down lo) (integer-up hi) (first-unbounded-source operands))))

(defun integer-op-range (op operands ranges element)
  "The range of the integer node (OP . OPERANDS) of type ELEMENT; RANGES
are its operands' ranges (NODE-OPERAND-IDS order)."
  (let ((min (element-min element))
        (max (element-max element))
        (a (first ranges))
        (b (second ranges)))
    (flet ((result (lo hi) (integer-range lo hi element ranges))
           (limits () (integer-range min max element ranges)))
      (case op
        ((:+ :- :*)
         (multiple-value-bind (alo ahi) (integer-bounds a element)
           (multiple-value-bind (blo bhi) (integer-bounds b element)
             (let ((corners (loop for x in (list alo ahi)
                                  nconc (loop for y in (list blo bhi)
                                              collect (funcall (ecase op (:+ #'+) (:- #'-) (:* #'*)) x y)))))
               (result (reduce #'min corners) (reduce #'max corners))))))
        (:neg (multiple-value-bind (alo ahi) (integer-bounds a element) (result (- ahi) (- alo))))
        (:abs (multiple-value-bind (alo ahi) (integer-bounds a element)
                (cond ((>= alo 0) (result alo ahi))
                      ((<= ahi 0) (result (- ahi) (- alo)))
                      (t (result 0 (max (- alo) ahi))))))
        ((:min :max)
         (multiple-value-bind (alo ahi) (integer-bounds a element)
           (multiple-value-bind (blo bhi) (integer-bounds b element)
             (if (eq op :min)
                 (result (min alo blo) (min ahi bhi))
                 (result (max alo blo) (max ahi bhi))))))
        ;; Truncating division; by 0 it gives 0, and MIN / -1 wraps to MIN.
        (:/ (multiple-value-bind (alo ahi) (integer-bounds a element)
              (let ((m (max (abs alo) (abs ahi))))
                (if (zerop min) (result 0 ahi) (result (- m) (min m max))))))
        ;; |mod a b| < |b|, with the sign of b; |rem a b| < |b| and <= |a|,
        ;; with the sign of a; both 0 by 0.
        ((:mod :rem)
         (multiple-value-bind (alo ahi) (integer-bounds a element)
           (multiple-value-bind (blo bhi) (integer-bounds b element)
             (let* ((mb (max (abs blo) (abs bhi)))
                    (k (if (eq op :mod)
                           (max 0 (1- mb))
                           (max 0 (min (max (abs alo) (abs ahi)) (1- mb)))))
                    (sign-lo (if (eq op :mod) blo alo))
                    (sign-hi (if (eq op :mod) bhi ahi)))
               (result (if (minusp sign-lo) (- k) 0) (if (plusp sign-hi) k 0))))))
        (:logand
         (multiple-value-bind (alo ahi) (integer-bounds a element)
           (multiple-value-bind (blo bhi) (integer-bounds b element)
             (if (and (>= alo 0) (>= blo 0))
                 (result 0 (min ahi bhi))
                 (limits)))))
        (:wrap-bits
         (let ((n (second operands)))
           (cond ((>= n (element-bits element)) (result min max))
                 ((element-signed-p element) (result (- (expt 2 (1- n))) (1- (expt 2 (1- n)))))
                 (t (result 0 (1- (expt 2 n)))))))
        ((:logior :logxor :lognot :ash) (limits))
        (t (error "Range analysis: no rule for the integer op ~S." op))))))

;;; The analysis

(defun compute-ranges (ir param-ranges notes)
  "A vector by node id of the RANGE of each node of IR (NIL for :out,
:param-range and :load-check), with the parameter ranges PARAM-RANGES (see
IR-RANGES) and the GRAPH-RANGE-NOTES NOTES (or NIL)."
  (let* ((n (length ir))
         (nodes (coerce ir 'vector))
         (ranges (make-array n :initial-element nil))
         (types (ir-value-types ir))
         (forms (getf notes :forms))
         (declared (getf notes :declared))
         (owners (getf notes :owners))
         (params (make-hash-table)))
    (labels ((r (id) (aref ranges id))
             (node (id) (aref nodes id))
             (loop-max (l) (fourth (node l)))
             (loop-reduce-range (id op term max)
               ;; Up to MAX terms folded by OP, or 0 when there are none.
               (if (or (not (eq op :+)) (integer-element-p (element id)))
                   (if (eq op :+)
                       (multiple-value-bind (lo hi) (integer-bounds term (element id))
                         (integer-range (min 0 (* max lo)) (max 0 (* max hi)) (element id) (list term)))
                       (hull id (list term (point-range 0d0))))
                   ;; An f64 sum lies within [min(0, max lo), max(0, max
                   ;; hi)], widened by the rounding of max additions: at
                   ;; most max^2 2^-52 times the largest magnitude.
                   (let ((lo (range-lo term))
                         (hi (range-hi term)))
                     (if (and (finite-p lo) (finite-p hi))
                         (let* ((m (max (abs (to-rational lo)) (abs (to-rational hi))))
                                (slack (* max max m (expt 2 -52))))
                           (finish id (rational-down (- (min 0 (* max (to-rational lo))) slack))
                                   (rational-up (+ (max 0 (* max (to-rational hi))) slack))
                                   (%range-nan term) (list term)))
                         (finish id -inf+ +inf+ (%range-nan term) (list term))))))
             (element (id) (value-type-element (aref types id)))
             (form-of (id)
               (multiple-value-bind (form found) (if forms (gethash id forms) (values nil nil))
                 (if found form (nth id ir))))
             (unbounded (source &optional (lo -inf+) (hi +inf+) (nan t))
               (make-range lo hi source nan))
             (finish (id lo hi nan operands &key reason absorbing)
               ;; A float op's range, from its interval and NaN flag.
               (let ((lo (if (nan-p lo) -inf+ lo))
                     (hi (if (nan-p hi) +inf+ hi)))
                 (if (and (finite-p lo) (finite-p hi) (not nan)
                          (or absorbing (every #'range-bounded-p operands)))
                     (make-range lo hi)
                     (make-range lo hi (or reason (first-unbounded-source operands)
                                           (list :overflow (form-of id)))
                                 nan))))
             (hull (id rs)
               (finish id (reduce #'min rs :key #'range-lo) (reduce #'max rs :key #'range-hi)
                       (some #'%range-nan rs) rs))
             (param-override (name)
               (let ((entry (find name param-ranges :key (lambda (e) (string (first e)))
                                                    :test #'string-equal)))
                 (and entry (list (real-to-double (second entry)) (real-to-double (third entry))))))
             (param-range (index)
               (destructuring-bind (name default &optional (lo -inf+) (hi +inf+) &rest more)
                   (rest (gethash index params))
                 (declare (ignore default more))
                 (let ((override (param-override name)))
                   (cond (override (make-range (first override) (second override)))
                         ((and (finite-p lo) (finite-p hi)) (make-range lo hi))
                         (t (unbounded (list :param name)))))))
             (float-op (id op operands)
               (let* ((rs (mapcar #'r (node-operand-ids op operands)))
                      (a (first rs))
                      (b (second rs))
                      (al (and a (range-lo a))) (ah (and a (range-hi a)))
                      (an (and a (%range-nan a))) (bn (and b (%range-nan b))))
                 (case op
                   ((:+ :-)
                    (multiple-value-bind (lo hi)
                        (corner-bounds op a b)
                      (finish id lo hi
                              (or an bn
                                  (if (eq op :+)
                                      (or (and (= ah +inf+) (= (range-lo b) -inf+))
                                          (and (= al -inf+) (= (range-hi b) +inf+)))
                                      (or (and (= ah +inf+) (= (range-hi b) +inf+))
                                          (and (= al -inf+) (= (range-lo b) -inf+)))))
                              rs)))
                   (:*
                    (multiple-value-bind (lo hi) (corner-bounds :* a b)
                      (finish id lo hi
                              (or an bn
                                  (and (may-be-zero-p a) (may-be-infinite-p b))
                                  (and (may-be-infinite-p a) (may-be-zero-p b)))
                              rs)))
                   (:/
                    (if (may-be-zero-p b)
                        (finish id -inf+ +inf+ t rs :reason (list :division (form-of id)))
                        (multiple-value-bind (lo hi)
                            (corner-bounds :/ a b)
                          (finish id lo hi
                                  (or an bn (and (may-be-infinite-p a) (may-be-infinite-p b)))
                                  rs))))
                   (:neg (finish id (- ah) (- al) an rs))
                   (:abs (cond ((>= al 0) (finish id al ah an rs))
                               ((<= ah 0) (finish id (- ah) (- al) an rs))
                               (t (finish id 0d0 (max (- al) ah) an rs))))
                   (:min (finish id (min al (range-lo b)) (min ah (range-hi b)) (or an bn) rs
                                 :absorbing t))
                   (:max (finish id (max al (range-lo b)) (max ah (range-hi b)) (or an bn) rs
                                 :absorbing t))
                   (:floor (flet ((fl (x) (if (finite-p x) (ffloor x) x)))
                             (finish id (fl al) (fl ah) an rs)))
                   ((:sin :cos) (finish id -1d0 1d0 (or an (may-be-infinite-p a)) rs :absorbing t))
                   (:exp (finish id (max 0d0 (round-down (libm-exp al) nil))
                                 (round-up (libm-exp ah) nil) an rs :absorbing t))
                   (:sqrt (if (>= al 0)
                              (finish id (sqrt-bound al nil) (sqrt-bound ah t) an rs)
                              (finish id -inf+ +inf+ t rs
                                      :reason (list :function :sqrt (form-of id)))))
                   (:log (if (> al 0)
                             (finish id (round-down (libm-log al) nil)
                                     (round-up (libm-log ah) nil) an rs)
                             (finish id -inf+ +inf+ t rs
                                     :reason (list :function :log (form-of id)))))
                   (:tan (if (<= -1.5d0 al ah 1.5d0)
                             (finish id (round-down (tan al) nil) (round-up (tan ah) nil) an rs)
                             (finish id -inf+ +inf+ t rs
                                     :reason (list :function :tan (form-of id)))))
                   ;; An integer converted to f64 rounds to nearest, which
                   ;; is monotone: the bounds, already doubles, hold.
                   (:convert (finish id al ah an rs))
                   (t (error "Range analysis: no rule for the op ~S." op)))))
             (integer-node (id op operands)
               (let ((element (element id)))
                 (if (eq op :convert)
                     (let* ((a-id (second operands))
                            (a (r a-id)))
                       (if (eq (element a-id) :f64)
                           (let ((lo (saturate (range-lo a) element))
                                 (hi (saturate (range-hi a) element)))
                             (when (%range-nan a)
                               (setf lo (min lo 0) hi (max hi 0)))
                             (integer-range lo hi element (list a)))
                           (multiple-value-bind (lo hi) (integer-bounds a (element a-id))
                             (integer-range lo hi element (list a)))))
                     (integer-op-range op operands (mapcar #'r (node-operand-ids op operands))
                                       element))))
             (node-range (id op operands)
               (case op
                 (:const (let ((v (first operands)))
                           (if (integerp v)
                               (make-range (integer-down v) (integer-up v))
                               (point-range v))))
                 (:param (if (eq (sixth operands) :array)
                             (unbounded (list :param (second operands)))
                             (param-range (first operands))))
                 (:param-elt (param-range (first operands)))
                 (:param-len (make-range 0d0 (integer-up (nth 6 (gethash (first operands) params)))))
                 (:input (unbounded (list :input (first operands))))
                 (:sample-rate (make-range (float +min-sample-rate+ 1d0) (float +max-sample-rate+ 1d0)))
                 ;; The sample counter, from 0; NODE-ELAPSED is a difference of
                 ;; two, less a fraction, and never negative.
                 ((:sample-time :node-elapsed) (make-range 0d0 (integer-up (element-max :i64))))
                 (:rng-seed (unbounded (list :seed) (integer-down 0) (integer-up (element-max :u64)) nil))
                 ((:< :<= :> :>= := :/=) (make-range 0d0 1d0))
                 (:if (hull id (list (r (second operands)) (r (third operands)))))
                 ;; Runtime loops (loops.lisp).
                 (:loop (make-range 0d0 (integer-up (max 0 (1- (second operands))))))
                 (:loop-reduce (loop-reduce-range id (first operands) (r (third operands))
                                                  (loop-max (second operands))))
                 ((:loop-collect :loop-do :loop-newton) (point-range 0d0))
                 (:loop-elt (let ((run (node (first operands))))
                              (hull id (list (r (fourth run)) (point-range 0d0)))))
                 (:loop-len (make-range 0d0 (integer-up (loop-max (third (node (first operands)))))))
                 ((:loop-carry :loop-final)
                  (let ((element (element id)))
                    (unbounded (list (if (and (eq op :loop-final)
                                              (eq (second (node (second operands))) :loop-newton))
                                         :newton
                                         :feedback)
                                     (form-of id))
                               (if (eq element :f64) -inf+ (integer-down (element-min element)))
                               (if (eq element :f64) +inf+ (integer-up (element-max element)))
                               (eq element :f64))))
                 (:loop-next (r (second operands)))
                 (:param-at (param-range (third (node (first operands)))))
                 (:array-at (hull id (mapcar #'r (rest operands))))
                 ;; A ugen's input, while its body is compiled.
                 (:arg (unbounded (list :arg (first operands))))
                 (:pack (hull id (mapcar #'r operands)))
                 (:chan (r (first operands)))
                 (:z1 (hull id (list (r (first operands)) (point-range 0d0))))
                 ((:fb :lfb) (r (second operands)))
                 (:delay
                  (let ((h (hull id (list (r (second operands)) (point-range 0d0)))))
                    (if (or (eq (first operands) :n) (not (range-bounded-p h)))
                        h
                        (multiple-value-bind (lo hi)
                            (delay-interpolation-bounds (first operands) (range-lo h) (range-hi h))
                          (make-range lo hi)))))
                 ((:fb-var :lfb-var)
                  (let ((owner (and owners (gethash id owners)))
                        (element (element id)))
                    (unbounded (if owner (list :state owner) (list :feedback (form-of id)))
                               (if (eq element :f64) -inf+ (integer-down (element-min element)))
                               (if (eq element :f64) +inf+ (integer-up (element-max element)))
                               (eq element :f64))))
                 (t (if (integer-element-p (element id))
                        (integer-node id op operands)
                        (float-op id op operands)))))
             (declared-range (id range)
               ;; A ugen call's declared output range, for finite inputs.
               (let ((d (and declared (gethash id declared))))
                 (if d
                     (destructuring-bind (lo hi args) d
                       (let ((source (first-unbounded-source (mapcar #'r args))))
                         (make-range lo hi source (and source t))))
                     range))))
      (dolist (node ir)
        (when (eq (second node) :param)
          (setf (gethash (third node) params) (cddr node))))
      (dolist (node ir)
        (destructuring-bind (id op &rest operands) node
          (unless (member op '(:out :param-range :param-default :load-check))
            (setf (aref ranges id) (declared-range id (node-range id op operands))))))
      ranges)))

(defun ir-ranges (ir param-ranges)
  "Returns the range of every node of IR, a vector by node id of RANGE
structures (NIL for an OUT node); read them with RANGE-LO, RANGE-HI and
RANGE-UNBOUNDED-SOURCE. IR is a graph IR (see SYNTHDEF-IR), or the name of
a synthdef, whose IR is analysed with what its compilation recorded: the
declared :OUTPUT-RANGE of each ugen call (see DEFUGEN), the ugen each state
variable belongs to and the source form of each node. A bare IR has none of
these, so a ugen's state is reported as (:feedback node). PARAM-RANGES is a
list of (name lo hi), NAME a symbol or string matched to a parameter's name
without regard to case, giving that parameter (or array parameter's
elements) the range [LO, HI] in place of its own; NIL uses the ranges
declared in the IR. Bounds are rounded outward (see ranges.lisp).

Examples:
(defsynth doc-ranged ((amp :range (0 1)) (time 1)) (out 0 (* amp time)))
(range-unbounded-source (aref (ir-ranges 'doc-ranged nil) 2))
=> (:PARAM \"time\")
(let ((r (aref (ir-ranges 'doc-ranged '((time 0 5))) 2)))
  (list (range-lo r) (range-hi r) (range-unbounded-source r)))
=> (0.0d0 5.0d0 NIL)"
  (multiple-value-bind (ir notes)
      (if (listp ir)
          (values ir nil)
          (let ((synthdef (find-synthdef ir)))
            (values (%synthdef-ir synthdef) (%synthdef-range-notes synthdef))))
    (compute-ranges ir param-ranges notes)))

(defun synthdef-value-range (name form)
  "Returns the range of FORM's value evaluated as in the body of synthdef
NAME, with its parameters, as three values: the lower and upper bounds
(double-floats, possibly infinite) and NIL when the value is bounded, else
the plist naming the source of its unboundedness (see
RANGE-UNBOUNDED-SOURCE). A value of several channels gives the hull of
its channels. FORM is compiled into a scratch graph, as a DEFSYNTH body
form other than OUT is; it signals SYNTH-COMPILE-ERROR as that would. The
synthdef is not changed.

Examples:
(defsynth doc-ranged ((a :range (0 10)) (time 1)) (out 0 a))
(multiple-value-list (synthdef-value-range 'doc-ranged '(* (+ a 1) 2)))
=> (2.0d0 22.0d0 NIL)
(multiple-value-list (synthdef-value-range 'doc-ranged '(lf-saw (* a 100))))
=> (-1.0d0 1.0d0 NIL)
(third (multiple-value-list (synthdef-value-range 'doc-ranged '(/ 1 a))))
=> (:DIVISION (/ 1 A))
(third (multiple-value-list (synthdef-value-range 'doc-ranged '(lpf (saw 220) 1000))))
=> (:STATE NAMI::LPF)"
  (let ((synthdef (find-synthdef name)))
    (destructuring-bind (params body &key param-ranges internal) (%synthdef-source synthdef)
      (declare (ignore body))
      (bt2:with-recursive-lock-held (*definition-lock*)
        (with-synth-compilation ((%synthdef-name synthdef) :internal internal)
          (let* ((graph (start-graph params (parse-params params) param-ranges))
                 (value (compile-expression graph form))
                 (ranges (compute-ranges (coerce (graph-nodes graph) 'list) nil
                                         (graph-range-notes graph)))
                 (channels (labels ((ids (v) (if (consp v) (mapcan #'ids v) (list v))))
                             (mapcar (lambda (id) (aref ranges id)) (ids value))))
                 (lo (reduce #'min channels :key #'range-lo))
                 (hi (reduce #'max channels :key #'range-hi)))
            (values lo hi (first-unbounded-source channels))))))))
