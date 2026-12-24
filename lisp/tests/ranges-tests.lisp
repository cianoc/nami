(in-package #:nami-engine/tests)

;;;; Range analysis (lisp/src/compiler/ranges.lisp; docs/spec.md, "Compiler
;;;; pipeline and IR", stage 3): interval arithmetic over the graph IR,
;;;; rounded outward, with the reason a range is unbounded.

(defun define-range-synth ()
  (nami::define-synthdef 'range-a
    '((a :range (0 10)) (b :range (0 1)) (c :range (1/2 2)) (d :range (0 4)) (time 1)
      (f :type freq))
    '((out 0 a))))

(defun value-range (form)
  "(list lo hi source) of FORM in synthdef RANGE-A."
  (multiple-value-list (nami:synthdef-value-range 'range-a form)))

(defun near-below-p (lo x)
  "True when LO is at most X and within a relative 1e-12 of it."
  (<= (- x (* 1d-12 (max 1d0 (abs x)))) lo x))

(defun near-above-p (hi x)
  (<= x hi (+ x (* 1d-12 (max 1d0 (abs x))))))

(define-test range-arithmetic
  (define-range-synth)
  ;; Exact results are not widened.
  (is equal '(2d0 22d0 nil) (value-range '(* (+ a 1) 2)))
  (destructuring-bind (lo hi source) (value-range '(/ 1 b))
    (is = sb-ext:double-float-negative-infinity lo)
    (is = sb-ext:double-float-positive-infinity hi)
    (is eq :division (first source))
    (is equal '(/ 1 b) (second source)))
  (is equal '(0.5d0 2d0 nil) (value-range '(/ 1 c)))
  ;; An inexact bound is widened outward: 1/3 rounds to nearest, and the
  ;; bounds hold the exact values.
  (destructuring-bind (lo hi source) (value-range '(/ c 3))
    (false source)
    (true (< (rational lo) 1/6))
    (true (near-below-p lo (/ 0.5d0 3)))
    (true (> (rational hi) 2/3))
    (true (near-above-p hi (/ 2d0 3))))
  (destructuring-bind (lo hi source) (value-range '(sqrt (- d 1)))
    (declare (ignore lo hi))
    (is equal '(:function :sqrt (sqrt (- d 1))) source))
  (is equal '(0d0 2d0 nil) (value-range '(sqrt d)))
  (is equal '(:function :log (log d)) (third (value-range '(log d))))
  (is equal '(-1d0 1d0 nil) (value-range '(sin a)))
  (is equal '(-1d0 1d0 nil) (value-range '(cos (* a 1000))))
  (is equal '(0d0 1d0 nil) (value-range '(< a time)))
  (is equal '(-10d0 10d0 nil) (value-range '(select (< b 1/2) a (- a))))
  (is equal '(0d0 4d0 nil) (value-range '(min a d)))
  (is equal '(-1d0 3d0 nil) (value-range '(floor (- d 1/2))))
  (is equal '(0d0 10d0 nil) (value-range '(abs (- a))))
  ;; Overflow from bounded operands.
  (is eq :overflow (first (third (value-range '(* a 1d308 1d308))))))

(define-test range-integers
  (define-range-synth)
  ;; Within the type: exact.
  (is equal '(1d0 11d0 nil) (value-range '(+ (i32 a) 1)))
  ;; It can wrap: the type's limits.
  (is equal '(0d0 255d0 nil) (value-range '(+ (u8 a) 250)))
  (is equal '(-128d0 127d0 nil) (value-range '(* (i8 a) 100)))
  ;; Division by a range holding 0 gives 0 there (D2): still bounded.
  (is equal '(-10d0 10d0 nil) (value-range '(/ (i32 a) (i32 (- (* b 4) 2)))))
  (is equal '(0d0 3d0 nil) (value-range '(mod (i32 a) 4)))
  (is equal '(0d0 10d0 nil) (value-range '(logand (i32 a) 15)))
  (is equal '(-8d0 7d0 nil) (value-range '(wrap-bits (i32 a) 4)))
  ;; An unbounded float converted: the type's limits, still unbounded.
  (destructuring-bind (lo hi source) (value-range '(i16 time))
    (is = -32768d0 lo)
    (is = 32767d0 hi)
    (is equal '(:param "time") source))
  (is equal '(:param "time") (third (value-range '(f64 (+ (i16 time) 1))))))

(define-test range-sources
  (define-range-synth)
  (is equal '(:param "time") (third (value-range 'time)))
  (is equal '(:param "time") (third (value-range '(* 2 (+ time a)))))
  ;; A stateful ugen with no declared output range.
  (is equal '(:state nami::lpf) (third (value-range '(lpf (saw f) 1000 1))))
  (is equal '(:state nami::onepole) (third (value-range '(onepole a 100))))
  ;; Declared output ranges.
  (is equal '(-1d0 1d0 nil) (value-range '(lf-saw f)))
  (is equal '(-2.4d0 2.4d0 nil) (value-range '(saw f)))
  (is equal '(-1d0 1d0 nil) (value-range '(sin-osc f)))
  (is equal '(-1d0 1d0 nil) (value-range '(lf-pulse f 1/2)))
  (is equal '(-2.4d0 2.4d0 nil) (value-range '(pulse f 1/2)))
  (is equal '(-1d0 1d0 nil) (value-range '(list (lf-saw f) (lf-saw (* f 2)))))
  ;; A declared range holds for bounded inputs only.
  (is equal '(:param "time") (third (value-range '(saw time))))
  ;; Bounded through a stateless ugen's body.
  (nami:defugen range-tri (x) (abs (- x 1)))
  (is equal '(0d0 9d0 nil) (value-range '(range-tri a)))
  ;; Feedback, the sample rate, z1, array parameters.
  (is eq :feedback (first (third (value-range '(fb (y) (+ y a))))))
  (is equal '(0d0 10d0 nil) (value-range '(z1 a)))
  (is equal '(8000d0 192000d0 nil) (value-range '(sample-rate)))
  (nami::define-synthdef 'range-arr '((xs :type (array :max 4) :default #(1 2))) '((out 0 1)))
  (is equal '(:param "xs") (third (multiple-value-list
                                   (nami:synthdef-value-range 'range-arr '(aref xs 1)))))
  (is equal '(0d0 4d0 nil) (multiple-value-list
                            (nami:synthdef-value-range 'range-arr '(f64 (length xs)))))
  ;; Nested ugens keep their declared ranges.
  (nami:defugen range-half (x) (* 1/2 (lf-saw x)))
  (is equal '(-0.5d0 0.5d0 nil) (value-range '(range-half f)))
  ;; A declared range is taken as given.
  (nami:defugen range-claim (x) :output-range (0 3) (+ 1 (lf-saw x)))
  (is equal '(0d0 3d0 nil) (value-range '(range-claim f))))

(define-test range-ir
  (define-range-synth)
  ;; IR-RANGES over a synthdef by name, a range by node id (NIL for OUT).
  (let ((ranges (nami:ir-ranges 'range-a nil)))
    (is = 0d0 (nami:range-lo (aref ranges 0)))
    (is = 10d0 (nami:range-hi (aref ranges 0)))
    (is equal '(:param "time") (nami:range-unbounded-source (aref ranges 4)))
    (false (aref ranges (1- (length ranges)))))
  ;; PARAM-RANGES gives or overrides parameter ranges.
  (let ((ranges (nami:ir-ranges (nami:synthdef-ir 'range-a) '((time 0 5) ("a" -1 1)))))
    (is = 5d0 (nami:range-hi (aref ranges 4)))
    (is = -1d0 (nami:range-lo (aref ranges 0)))))

;;; Soundness: random expression trees, evaluated in double-float at random
;;; points inside the input ranges, never fall outside the analysed range,
;;; and a bounded result is never NaN. The trees mix f64 and integer (i32
;;; and u8) arithmetic: the reference follows D2 exactly (wrapping, division,
;;; mod and rem by 0 give 0, saturating float-to-int conversion, NaN 0).
;;; exp and tan use SBCL's libm, as the analysis does; the emitted code's
;;; libm may differ by an ulp, which the analysis's widening covers.

(defparameter *range-sound-inputs*
  '((a 0d0 10d0) (b -1d0 1d0) (c 0.5d0 2d0) (d -3d0 0.25d0)))

(defparameter *range-sound-ops*
  '((+ 2) (- 2) (* 2) (/ 2) (min 2) (max 2) (abs 1) (- 1) (sqrt 1) (log 1) (sin 1)
    (cos 1) (floor 1) (exp 1) (tan 1) (select 3) (< 2) (>= 2) (:integer 1) (:integer 1)
    (:integer 1)))

(defparameter *range-sound-integer-ops*
  '((+ 2) (- 2) (* 2) (/ 2) (mod 2) (rem 2) (min 2) (max 2) (logand 2) (abs 1) (- 1)
    (wrap-bits 1)))

(defparameter *range-sound-integer-literals*
  '((i32 1 2 3 7 -5 100000) (u8 1 2 3 7 200)))

(defun random-element (list state)
  (nth (random (length list) state) list))

(defun random-range-tree (depth state)
  "A random f64 expression of the inputs, DEPTH deep at most."
  (if (or (<= depth 0) (< (random 1d0 state) 0.2d0))
      (if (< (random 1d0 state) 0.75d0)
          (first (random-element *range-sound-inputs* state))
          (random-element '(0 1 2 -1/2 3/4 10) state))
      (destructuring-bind (op arity) (random-element *range-sound-ops* state)
        (if (eq op :integer)
            `(f64 ,(random-integer-tree (1- depth) state (random-element '(i32 u8) state)))
            (cons op (loop repeat arity collect (random-range-tree (1- depth) state)))))))

(defun random-integer-tree (depth state type)
  "A random expression of integer TYPE (I32 or U8). Its first operand is
never a literal, so every operation has TYPE."
  (if (or (<= depth 0) (< (random 1d0 state) 0.25d0))
      (list type (random-range-tree (1- depth) state))
      (destructuring-bind (op arity) (random-element *range-sound-integer-ops* state)
        (let ((first (random-integer-tree (1- depth) state type)))
          (cond ((eq op 'wrap-bits) (list op first (random-element '(3 4 8) state)))
                ((= arity 1) (list op first))
                ((< (random 1d0 state) 0.3d0)
                 (list op first (random-element (rest (assoc type *range-sound-integer-literals*))
                                                state)))
                (t (list op first (random-integer-tree (1- depth) state type))))))))

(defun nan-p (x) (/= x x))

(defun range-reference (tree env)
  "TREE evaluated as the emitted code does: f64 in double-float (NaN where
libm gives NaN, ieee_min and ieee_max propagating NaN), i32 and u8 by D2.
Float traps are masked only around each f64 operation (FLOAT-OP), never
around integer work: SATURATE tests NaN first, and comparing an infinity
with an integer does not trap."
  (let* ((inf sb-ext:double-float-positive-infinity)
         (nan (sb-kernel:make-double-float #x7FF80000 0)))
    (labels ((finite (p) (<= (abs p) most-positive-double-float))
             (limits (type) (if (eq type 'i32) (values (- (expt 2 31)) (1- (expt 2 31))) (values 0 255)))
             (wrap (n type)
               (if (eq type 'i32)
                   (- (mod (+ n (expt 2 31)) (expt 2 32)) (expt 2 31))
                   (mod n 256)))
             (saturate (x type)
               (multiple-value-bind (min max) (limits type)
                 (cond ((nan-p x) 0) ((>= x max) max) ((<= x min) min) (t (values (truncate x))))))
             (float-op (op p q r)
               ;; P, Q and R are doubles (or NIL) and so is the result:
               ;; no integer work in the masked region.
               (sb-int:with-float-traps-masked (:overflow :invalid :divide-by-zero :inexact :underflow)
                 (ecase op
                   (+ (+ p q))
                   (- (if q (- p q) (- p)))
                   (* (* p q))
                   (/ (/ p q))
                   (min (cond ((< p q) p) ((< q p) q) ((= p q) p) (t nan)))
                   (max (cond ((> p q) p) ((> q p) q) ((= p q) p) (t nan)))
                   (abs (abs p))
                   (sqrt (cond ((nan-p p) p) ((< p 0) nan) ((zerop p) p) (t (sqrt p))))
                   (log (cond ((nan-p p) p) ((< p 0) nan) ((zerop p) (- inf))
                              ((= p inf) p) (t (log p))))
                   (sin (if (finite p) (sin p) nan))
                   (cos (if (finite p) (cos p) nan))
                   (tan (if (finite p) (tan p) nan))
                   (exp (cond ((nan-p p) p) ((= p (- inf)) 0d0) ((= p inf) p) (t (exp p))))
                   (floor (if (finite p) (ffloor p) p))
                   (select (if (/= p 0) q r))
                   (< (if (< p q) 1d0 0d0))
                   (>= (if (>= p q) 1d0 0d0)))))
             (integer-op (op p q type)
               (ecase op
                 (+ (wrap (+ p q) type))
                 (- (wrap (if q (- p q) (- p)) type))
                 (* (wrap (* p q) type))
                 (/ (if (zerop q) 0 (wrap (truncate p q) type)))
                 (mod (if (zerop q) 0 (mod p q)))
                 (rem (if (zerop q) 0 (rem p q)))
                 (min (min p q))
                 (max (max p q))
                 (logand (logand p q))
                 (abs (wrap (abs p) type))))
             ;; (values value type): type F64, I32 or U8, or NIL for a
             ;; literal, which takes the type of what it meets.
             (ev (x)
               (cond ((symbolp x) (values (cdr (assoc x env)) 'f64))
                     ((realp x) (values x nil))
                     ((member (first x) '(i32 u8))
                      (values (saturate (coerce (ev (second x)) 'double-float) (first x)) (first x)))
                     ((eq (first x) 'f64) (values (coerce (ev (second x)) 'double-float) 'f64))
                     ((eq (first x) 'wrap-bits)
                      (multiple-value-bind (v type) (ev (second x))
                        (let* ((n (third x))
                               (low (ldb (byte n 0) v)))
                          (values (cond ((>= n (if (eq type 'i32) 32 8)) v)
                                        ((and (eq type 'i32) (>= low (expt 2 (1- n))))
                                         (- low (expt 2 n)))
                                        (t low))
                                  type))))
                     (t (let* ((pairs (mapcar (lambda (a) (multiple-value-list (ev a))) (rest x)))
                               (type (or (some #'second pairs) 'f64))
                               (args (mapcar (lambda (pair)
                                               (if (eq type 'f64)
                                                   (coerce (first pair) 'double-float)
                                                   (first pair)))
                                             pairs)))
                          (if (eq type 'f64)
                              (values (float-op (first x) (first args) (second args) (third args)) 'f64)
                              (values (integer-op (first x) (first args) (second args) type)
                                      type)))))))
      (coerce (ev tree) 'double-float))))

(define-test range-sound
  (nami::define-synthdef 'range-sound
    (loop for (name lo hi) in *range-sound-inputs* collect (list name :range (list lo hi)))
    '((out 0 a)))
  (let ((state (sb-ext:seed-random-state 6))
        (failures '())
        (bounded 0)
        (integer-trees 0))
    (dotimes (tree-index 30)
      (let ((tree (random-range-tree 4 state)))
        (when (search "(F64 " (prin1-to-string tree))
          (incf integer-trees))
        (multiple-value-bind (lo hi source) (nami:synthdef-value-range 'range-sound tree)
          (unless source (incf bounded))
          (dotimes (k 2000)
            (let* ((env (loop for (name ilo ihi) in *range-sound-inputs*
                              collect (cons name (case (random 8 state)
                                                   (0 ilo)
                                                   (1 ihi)
                                                   (t (+ ilo (random (- ihi ilo) state)))))))
                   (x (range-reference tree env)))
              (unless (if (nan-p x) source (<= lo x hi))
                (push (list tree env x lo hi source) failures)))))))
    (is eq nil (first failures))
    ;; The trees exercise both outcomes and the integer operations.
    (true (< 0 bounded 30))
    (true (<= 5 integer-trees))))

(define-test ranges-compiles-quietly
  ;; A fresh child SBCL compiles nami-engine's files in system order into a
  ;; scratch directory, loading each, up to ranges.lisp, in one compilation
  ;; unit as ASDF does: compiling
  ;; ranges.lisp signals no STYLE-WARNING. (An earlier file calling
  ;; RANGE-HI before ranges.lisp proclaimed it inline made SBCL warn that
  ;; the call was compiled before the INLINE proclamation.) A child, because
  ;; in this image RANGE-HI is already inline.
  (let* ((asd (merge-pathnames "lisp/nami-engine.asd" (nami:repository-root)))
         (dir (uiop:ensure-directory-pathname
               (merge-pathnames (format nil "build/test-ranges-quiet-~D/"
                                        (cffi:foreign-funcall "getpid" :int))
                                (nami:repository-root))))
         (program
           (format nil "(let ((dir ~S) (warnings '()))
  (ensure-directories-exist dir)
  (asdf:load-systems :cffi :bordeaux-threads)
  (with-compilation-unit ()
   (loop for c in (asdf:component-children (asdf:find-system :nami-engine))
        for source = (asdf:component-pathname c)
        for fasl = (merge-pathnames (format nil \"~~A.fasl\" (substitute #\\- #\\/ (asdf:component-name c))) dir)
        for ranges = (string= (asdf:component-name c) \"compiler/ranges\")
        do (handler-bind ((style-warning (lambda (w) (when ranges (push (remove #\\Newline (princ-to-string w)) warnings)) (muffle-warning w)))
                          (warning #'muffle-warning))
             (load (compile-file source :output-file fasl)))
        until ranges))
  (format t \"~~&RANGES-STYLE-WARNINGS ~~S~~%\" warnings))"
                   (uiop:native-namestring dir))))
    (unwind-protect
         (multiple-value-bind (out code)
             (run-sbcl (list "--noinform" "--non-interactive" "--disable-debugger"
                             "--eval" (format nil "(asdf:load-asd ~S)" (uiop:native-namestring asd))
                             "--eval" program))
           (is = 0 code "the child failed: ~A" (subseq out (max 0 (- (length out) 2000))))
           (let ((at (search "RANGES-STYLE-WARNINGS " out)))
             (true at "the child printed no result: ~A"
                   (subseq out (max 0 (- (length out) 2000))))
             (when at
               (is string= "NIL" (string-trim '(#\Space #\Newline #\Return)
                                              (subseq out (+ at (length "RANGES-STYLE-WARNINGS "))
                                                      (or (position #\Newline out :start at) (length out))))
                   "compiling ranges.lisp warned: ~A" (subseq out at)))))
      (uiop:delete-directory-tree dir :validate t :if-does-not-exist :ignore))))

;;; Bounds that follow the sample rate (rate-ranges.lisp): each at its widest
;;; over 8 to 192 kHz.

(define-test range-worst-case
  (flet ((bounds (range)
           (nami::define-synthdef 'range-rate `((x 0) (time :range ,range)) '((out 0 (delay-l x time))))
           (append (getf (second (nami:synthdef-param-info 'range-rate)) :range)
                   ;; The delay line's maximum, in seconds.
                   (list (sixth (find :delay (nami:synthdef-ir 'range-rate) :key #'second))))))
    ;; High at 8 kHz, and at 192 kHz.
    (is equal (list 0d0 (/ 480d0 8000) (/ 480d0 8000)) (bounds '(0 (/ 480 (sample-rate)))))
    (is equal (list 0d0 1.92d0 1.92d0) (bounds '(0 (/ (sample-rate) 100000))))
    ;; The low bound too: one that rises is lowest at 8 kHz, one that falls at 192.
    (is equal (list 0.08d0 3d0 3d0) (bounds '((/ (sample-rate) 100000) 3)))
    (is equal (list (/ 480d0 192000) 3d0 3d0) (bounds '((/ 480 (sample-rate)) 3)))
    ;; Highest between the two ends of the rates: no smaller than there.
    (destructuring-bind (lo hi max) (bounds '(0 (* 1/10000 (min (/ (sample-rate) 10) (- 20000 (/ (sample-rate) 10))))))
      (is = 0d0 lo)
      (true (>= hi 1d0))
      (is = hi max)))
  ;; The sample rate itself in a body: bounded, and it sizes what depends on it.
  (define-range-synth)
  (is equal '(8000d0 192000d0 nil) (value-range '(sample-rate)))
  (is equal (list 0d0 (* 10 (/ 1d0 8000)) nil) (value-range '(* a (/ 1 (sample-rate)))))
  (is equal '(80d0 1920d0 nil) (value-range '(f64 (i32 (/ (sample-rate) 100)))))
  (nami::define-synthdef 'range-rate-loop '((x 1))
    '((out 0 (loop for i below (i32 (/ (sample-rate) 1000)) sum (* x i)))))
  (is = 192 (fourth (find :loop (nami:synthdef-ir 'range-rate-loop) :key #'second)))
  ;; A type's range, and a ugen test wrapper's.
  (is equal '(20d0 20000d0 nil) (value-range 'f)))
