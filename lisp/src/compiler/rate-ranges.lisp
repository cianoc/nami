(in-package #:nami)

;;;; Ranges that follow the sample rate (spec, "Ranges that follow the sample
;;;; rate"). A bound of a range is a number, or an expression of numbers and
;;;; (sample-rate) with + - * / min and max; (:nyquist f) is short for
;;;; (* f 1/2 (sample-rate)). Operators are matched by name, as in a body.
;;;;
;;;; A bound is read into a tree (BOUND-TREE): a double, :SAMPLE-RATE, (:neg a)
;;;; or (op a b), OP one of :+ :- :* :/ :min :max. Everything else walks the tree,
;;;; so the emitted code, RANGE-AT and the widest bounds do the same operations
;;;; in the same order:
;;;;
;;;;   ADD-RANGE-NODES   the IR nodes of a parameter's bounds, computed in LOAD
;;;;   BOUND-AT          its value at a rate, in Lisp
;;;;   BOUND-WIDEST      its lowest and highest value over the supported rates
;;;;
;;;; Outside +MIN-SAMPLE-RATE+ to +MAX-SAMPLE-RATE+ a bound is that of the nearest
;;;; rate of these: the rate is clamped, so a bound is always finite and within
;;;; its widest values, and no computed number is in the emitted code.

(defconstant +min-sample-rate+ 8000
  "The lowest supported sample rate, in Hz: a bound of a range that uses the
sample rate is taken at its widest from here to +MAX-SAMPLE-RATE+.

Examples:
+min-sample-rate+
=> 8000")

(defconstant +max-sample-rate+ 192000
  "The highest supported sample rate, in Hz (see +MIN-SAMPLE-RATE+). The
compiler checks a delay line against the most samples one holds at this rate.

Examples:
+max-sample-rate+
=> 192000")

(defparameter *checked-sample-rates* '(8000 44100 48000 88200 96000 176400 192000)
  "The sample rates at which a range's low bound must not be above its high one,
and for which a default is checked against its range (DEFAULT-OUTSIDE).")

(defparameter *bound-operators*
  '(("+" . :+) ("-" . :-) ("*" . :*) ("/" . :/) ("MIN" . :min) ("MAX" . :max)))

(defun bound-tree (bound fail)
  "The tree of BOUND, a bound as written (see the file comment). An operator
of several arguments folds left; (- a) is (:neg a) and (/ a) is (:/ 1d0 a).
FAIL is called with a format control and arguments, and must not return, when
BOUND is none."
  (labels ((number (x)
             (flet ((bad () (funcall fail "~S in a range does not fit in a double-float." x)))
               (if (finite-number-p x)
                   (handler-case (real-to-double x) (arithmetic-error () (bad)))
                   (bad))))
           (walk (x)
             (let ((name (and (consp x) (proper-list-p x) (symbolp (first x)) (symbol-name (first x)))))
               (cond ((realp x) (number x))
                     ((and name (eq (first x) :nyquist) (= (length x) 2))
                      (list :* (list :* (walk (second x)) 0.5d0) :sample-rate))
                     ((and name (string= name "SAMPLE-RATE") (null (rest x))) :sample-rate)
                     ((and name (rest x) (assoc name *bound-operators* :test #'string=))
                      (let ((op (cdr (assoc name *bound-operators* :test #'string=)))
                            (args (mapcar #'walk (rest x))))
                        (cond ((rest args) (reduce (lambda (a b) (list op a b)) args))
                              ((eq op :-) (list :neg (first args)))
                              ((eq op :/) (list :/ 1d0 (first args)))
                              (t (first args)))))
                     (t (funcall fail "~S is no bound of a range. A bound is a number, or an ~
                                       expression of numbers and (SAMPLE-RATE), and no parameter ~
                                       or variable, with +, -, *, /, MIN and MAX; (:NYQUIST F) is ~
                                       short for (* F 1/2 (SAMPLE-RATE))." x))))))
    (walk bound)))

(defun bound-operation (op a b)
  "OP on the doubles A and B (B NIL for :neg), as the emitted code computes it,
or NIL when that divides by 0, overflows or is so small that the code, which
flushes to zero, may give 0."
  (flet ((checked (exact function)
           ;; Computed exactly first: no trap, whatever the traps enabled.
           (and (or (zerop exact)
                    (<= (rational least-positive-normalized-double-float) (abs exact)
                        (rational most-positive-double-float)))
                (funcall function a b))))
    (ecase op
      (:neg (- a))
      (:+ (checked (+ (rational a) (rational b)) #'+))
      (:- (checked (- (rational a) (rational b)) #'-))
      (:* (checked (* (rational a) (rational b)) #'*))
      (:/ (and (/= b 0) (checked (/ (rational a) (rational b)) #'/)))
      ;; ieee_min and ieee_max (emit.lisp): -0 is below 0.
      (:min (cond ((< a b) a) ((< b a) b) ((minusp (float-sign a)) a) (t b)))
      (:max (cond ((> a b) a) ((> b a) b) ((minusp (float-sign a)) b) (t a))))))

(defun bound-at (tree sample-rate)
  "The value of the bound TREE at SAMPLE-RATE, a double, or NIL (see
BOUND-OPERATION)."
  (cond ((eq tree :sample-rate) sample-rate)
        ((atom tree) tree)
        (t (destructuring-bind (op a &optional b) tree
             (let ((a (bound-at a sample-rate))
                   (b (and b (bound-at b sample-rate))))
               (and a (or b (eq op :neg)) (bound-operation op a b)))))))

(defun bound-widest (tree)
  "The lowest and highest value of the bound TREE from +MIN-SAMPLE-RATE+ to
+MAX-SAMPLE-RATE+: (values lo hi), or NIL when an operation of it may divide by
0, or overflows or underflows at an end of its operands' values. Each operation
is taken over every pair of values of its operands, so for one whose operands
move against each other, as in (* (sample-rate) (- 200000 (sample-rate))), they
may be wider than the bound gets, never narrower: rounding to nearest keeps the
order of the exact results, so the corners, computed as the code computes them,
hold the values between."
  (cond ((eq tree :sample-rate)
         (values (float +min-sample-rate+ 1d0) (float +max-sample-rate+ 1d0)))
        ((atom tree) (values tree tree))
        (t (destructuring-bind (op a &optional b) tree
             (multiple-value-bind (a-lo a-hi) (bound-widest a)
               (multiple-value-bind (b-lo b-hi) (if b (bound-widest b) (values nil nil))
                 (when (and a-lo (or b-lo (eq op :neg))
                            (not (and (eq op :/) (<= b-lo 0 b-hi))))
                   (let ((corners (loop for x in (list a-lo a-hi)
                                        append (loop for y in (list b-lo b-hi)
                                                     collect (bound-operation op x y)))))
                     (and (notany #'null corners)
                          (values (reduce #'min corners) (reduce #'max corners)))))))))))

(defun uses-sample-rate-p (tree)
  (if (consp tree) (some #'uses-sample-rate-p (rest tree)) (eq tree :sample-rate)))

(defun check-finite-bounds (range fail)
  "Calls FAIL when a bound of RANGE, as written, is an infinity or a NaN. (One
inside an expression is refused by BOUND-TREE.)"
  (when (and (proper-list-p range)
             (some (lambda (bound) (and (realp bound) (not (finite-number-p bound)))) range))
    (funcall fail "The range must be (lo hi) of finite numbers, not ~S." range)))

(defun check-rate-range (range fail)
  "RANGE, (lo hi) with an expression for a bound, checked: (values widest form),
WIDEST its bounds at their widest over the supported sample rates, two doubles,
and FORM is RANGE when it uses the rate, else NIL. FAIL as for BOUND-TREE."
  (let* ((trees (mapcar (lambda (bound) (bound-tree bound fail)) range))
         (rate (some #'uses-sample-rate-p trees)))
    (labels ((no-value (bound)
               (funcall fail "The bound ~S may divide by 0, overflow or underflow at a sample rate ~
                              from ~D to ~D Hz." bound +min-sample-rate+ +max-sample-rate+))
             (bounds-at (sample-rate)
               (loop for tree in trees
                     for bound in range
                     collect (or (bound-at tree (float sample-rate 1d0)) (no-value bound)))))
      (destructuring-bind ((lo-lo lo-hi) (hi-lo hi-hi))
          (loop for tree in trees
                for bound in range
                for widest = (multiple-value-list (bound-widest tree))
                collect (if (first widest) widest (no-value bound)))
        (declare (ignore hi-lo))
        (if rate
            (dolist (sample-rate *checked-sample-rates*)
              (destructuring-bind (lo hi) (bounds-at sample-rate)
                (when (> lo hi)
                  (funcall fail "The range ~S is empty at ~D Hz: its low bound is ~F there, and its ~
                                 high one ~F." range sample-rate lo hi))))
            (when (> lo-lo hi-hi)
              (funcall fail "The range must be (lo hi) with lo <= hi, not ~S." range)))
        ;; Where low is above high (at a rate between those checked), high is low.
        (values (list lo-lo (max hi-hi lo-hi)) (and rate range))))))

(defun range-at (range sample-rate)
  "Returns the bounds that RANGE, a parameter's or ugen input's range as
written, has at SAMPLE-RATE, as two values: the low and the high one, both
double-floats, the same to the last bit as the ones the synth computes when it
loads. RANGE is (lo hi), each a number, or an expression of numbers and
(SAMPLE-RATE) with +, -, *, /, MIN and MAX; (:NYQUIST F) is short for (* F 1/2
(SAMPLE-RATE)). Where the low bound is above the high one, the high one is the
low one. Below +MIN-SAMPLE-RATE+ or above +MAX-SAMPLE-RATE+, the bounds are the
ones at that rate. Signals an error when RANGE is no range, or a bound divides
by 0, overflows or underflows at that rate. SYNTHDEF-PARAM-INFO gives a
parameter's range as written, as :RANGE-FORM.

Examples:
(multiple-value-list (range-at '(20 (min 20000 (:nyquist 98/100))) 48000))
=> (20.0d0 20000.0d0)
(multiple-value-list (range-at '(20 (min 20000 (:nyquist 98/100))) 22050))
=> (20.0d0 10804.5d0)
(multiple-value-list (range-at '(0 (/ 480 (sample-rate))) 96000))
=> (0.0d0 0.005d0)"
  (check-type sample-rate real)
  (flet ((fail (control &rest args)
           (error "range-at: ~?" control args)))
    (unless (and (consp range) (proper-list-p range) (= (length range) 2))
      (fail "~S is no range (lo hi)." range))
    (let ((rate (coerce (max +min-sample-rate+ (min +max-sample-rate+ sample-rate)) 'double-float)))
      (destructuring-bind (lo hi)
          (mapcar (lambda (bound)
                    (or (bound-at (bound-tree bound #'fail) rate)
                        (fail "The bound ~S divides by 0, overflows or underflows at ~F Hz." bound rate)))
                  range)
        (values lo (bound-operation :max hi lo))))))

(defun add-range-nodes (graph index range &key default-only)
  "Adds to GRAPH the bounds of RANGE, the range as written of the parameter
INDEX, and the :param-range node that names them, for a clamped parameter, or, for
one whose default alone is held in its range (DEFAULT-ONLY), the :param-default
node (graph.lisp)."
  (multiple-value-bind (lo hi) (range-bound-nodes graph range)
    (add-node graph (if default-only :param-default :param-range) (list index lo hi))))

(defun range-bound-nodes (graph range)
  "Nodes of GRAPH for the bounds of RANGE, a range as written: (values lo hi),
constants, or, when RANGE uses the sample rate, init-rate nodes (a constant for
a low bound that doesn't)."
  (labels ((op (op &rest operands) (add-node graph op operands))
           (tree-node (tree)
             (cond ((eq tree :sample-rate)
                    (op :min (op :max (op :sample-rate) (const-node graph +min-sample-rate+))
                        (const-node graph +max-sample-rate+)))
                   ((atom tree) (const-node graph tree))
                   (t (apply #'op (first tree) (mapcar #'tree-node (rest tree)))))))
    (let ((trees (mapcar (lambda (bound) (bound-tree bound #'error)) range)))
      (destructuring-bind (lo hi) (mapcar #'tree-node trees)
        (values lo (if (some #'uses-sample-rate-p trees) (op :max hi lo) hi))))))

;;; Defaults outside their range (docs/spec.md, "Clamping"). One outside at every
;;; checked rate is a compile error. One outside only at some compiles, and Lisp
;;; warns when it loads the synthdef at a rate where the synth clamps it.

(defun default-outside (default range follows-rate)
  "Whether the number DEFAULT, as a double, is outside RANGE, a range as written:
:ALWAYS when it is at every one of *CHECKED-SAMPLE-RATES*, :SOMETIMES when at some,
NIL at none. When RANGE does not follow the rate (FOLLOWS-RATE false), it is the
same at every one. An infinity or a NaN is outside any range."
  (if (finite-number-p default)
      (let ((outside (loop with x = (real-to-double default)
                           for rate in (if follows-rate *checked-sample-rates* (list +min-sample-rate+))
                           collect (multiple-value-bind (lo hi) (range-at range rate)
                                     (not (<= lo x hi))))))
        (cond ((notany #'null outside) :always)
              ((some #'identity outside) :sometimes)))
      :always))

(defun default-held-p (default range)
  "Whether DEFAULT is held in RANGE, a range as written, in the synth: when it is
outside at some of the supported sample rates. (Outside at all is an error.)"
  (and (notevery #'realp range) (default-outside default range t) t))

(defstruct default-check
  "A declared default that the synth clamps, and Lisp warns of
(WARN-CLAMPED-DEFAULTS), at a sample rate where it is outside its range."
  (ugen nil :read-only t)               ; for a ugen's input, the ugen's name, a symbol
  (parameter nil :read-only t)          ; the parameter's or input's name, a symbol
  (default 0d0 :read-only t)            ; a double
  (range nil :read-only t))             ; as written

(defun input-default-check (ugen input)
  "The DEFAULT-CHECK of INPUT of UGEN when its declared default is held in its
range, else NIL."
  (let ((default (input-default input)))
    (and default (input-range input) (default-held-p default (input-range-form input))
         (make-default-check :ugen (ugen-name ugen) :parameter (input-name input)
                             :default default :range (input-range-form input)))))

(defun same-default-p (a b)
  "Whether the DEFAULT-CHECKs A and B are of the same default: of a ugen's input or a
parameter of the same name."
  (and (string= (default-check-ugen a) (default-check-ugen b))
       (string= (default-check-parameter a) (default-check-parameter b))))

(defun note-held-default (check)
  "Adds CHECK to *HELD-DEFAULTS*, once for each ugen's input. A call counts even when
nothing uses its value, so Lisp may warn of a default that the synth never reads."
  (pushnew check *held-defaults* :test #'same-default-p))

(define-condition default-clamped (warning)
  ((synthdef :initarg :synthdef :reader default-clamped-synthdef)
   (ugen :initarg :ugen :initform nil :reader default-clamped-ugen)
   (parameter :initarg :parameter :reader default-clamped-parameter)
   (sample-rate :initarg :sample-rate :reader default-clamped-sample-rate)
   (default :initarg :default :reader default-clamped-default)
   (value :initarg :value :reader default-clamped-value))
  (:documentation "Signalled (with WARN) when a synthdef is loaded, by PLAY, by a
redefinition or by the measurement harness, at a sample rate where the declared
default of a parameter, or of a ugen's input that a call leaves out, is outside its
range, which follows the rate: the synth uses the nearer end of the range. Once
for each such default and load. A default outside its range at every supported
rate is a compile error (see DEFSYNTH and DEFUGEN). DEFAULT-CLAMPED-SYNTHDEF,
-UGEN (NIL for a parameter of the synthdef), -PARAMETER, -SAMPLE-RATE, -DEFAULT
and -VALUE read the names, the rate, the default and the value used. The harness
opens a library by its path, and synthdefs with the same body share one: when it
can't tell which was meant, DEFAULT-CLAMPED-SYNTHDEF is NIL.

Examples:
(princ-to-string (make-condition 'default-clamped :synthdef 'voice :parameter 'cutoff
                                                  :sample-rate 8000 :default 5000d0 :value 3920d0))
=> \"Synthdef VOICE: the default of parameter CUTOFF, 5000.0, is outside its range at 8000 Hz; 3920.0 is used.\"")
  (:report (lambda (c s)
             (let ((*print-pretty* nil))
               (format s "~:[One of several synthdefs with the same library~;~:*Synthdef ~S~]: ~
                          the default of ~:[parameter~;~:*input ~S of the ugen~] ~S, ~
                          ~F, is outside its range at ~A Hz; ~F is used."
                       (default-clamped-synthdef c)
                       (and (default-clamped-ugen c) (default-clamped-parameter c))
                       (or (default-clamped-ugen c) (default-clamped-parameter c))
                       (default-clamped-default c) (sample-rate-text (default-clamped-sample-rate c))
                       (default-clamped-value c))))))

(defun sample-rate-text (rate)
  "RATE, a real, as 44100 or 11025.5."
  (multiple-value-bind (whole fraction) (round rate)
    (if (zerop fraction) (format nil "~D" whole) (format nil "~F" rate))))

(setf (documentation 'default-clamped-synthdef 'function)
      "Returns the name of the synthdef loaded, a symbol, or NIL when several share the
library and the harness can't tell which, from the DEFAULT-CLAMPED condition C.

Examples:
(default-clamped-synthdef (make-condition 'default-clamped :synthdef 'voice))
=> VOICE"
      (documentation 'default-clamped-ugen 'function)
      "Returns the name of the ugen whose input's default is clamped, a symbol, or
NIL when it is a parameter's, from the DEFAULT-CLAMPED condition C.

Examples:
(default-clamped-ugen (make-condition 'default-clamped :ugen 'hum :parameter 'freq))
=> HUM"
      (documentation 'default-clamped-parameter 'function)
      "Returns the name of the parameter, or ugen's input, whose default is clamped, a
symbol, from the DEFAULT-CLAMPED condition C.

Examples:
(default-clamped-parameter (make-condition 'default-clamped :parameter 'cutoff))
=> CUTOFF"
      (documentation 'default-clamped-sample-rate 'function)
      "Returns the sample rate the synthdef was loaded for, a real, from the
DEFAULT-CLAMPED condition C.

Examples:
(default-clamped-sample-rate (make-condition 'default-clamped :sample-rate 8000))
=> 8000"
      (documentation 'default-clamped-default 'function)
      "Returns the default as declared, a double-float, from the DEFAULT-CLAMPED
condition C.

Examples:
(default-clamped-default (make-condition 'default-clamped :default 5000d0))
=> 5000.0d0"
      (documentation 'default-clamped-value 'function)
      "Returns the value the synth uses in place of the default, a double-float, from
the DEFAULT-CLAMPED condition C.

Examples:
(default-clamped-value (make-condition 'default-clamped :value 3920d0))
=> 3920.0d0")

(defun warn-clamped-defaults (synthdef-name checks sample-rate)
  "Signals a DEFAULT-CLAMPED warning for each of CHECKS (DEFAULT-CHECKs of the
synthdef SYNTHDEF-NAME, NIL when it isn't known) whose default is outside its range
at SAMPLE-RATE."
  (dolist (check checks)
    (let ((default (default-check-default check)))
      (multiple-value-bind (lo hi) (range-at (default-check-range check) sample-rate)
        (unless (<= lo default hi)
          (warn 'default-clamped :synthdef synthdef-name :ugen (default-check-ugen check)
                                 :parameter (default-check-parameter check)
                                 :sample-rate sample-rate :default default
                                 :value (if (< default lo) lo hi)))))))
