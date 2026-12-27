(in-package #:nami-engine/measure-tests)

;;;; Numeric types (lisp/src/compiler/types.lisp; docs/spec.md, "Numeric
;;;; types"): integer element types, their D2 semantics (wrapping
;;;; arithmetic, division and remainder by 0 and by -1, shifts, wrap-bits,
;;;; saturating float-to-integer conversion), checked bit for bit against
;;;; the Lisp references below, through the harness, in scalar and SIMD code.
;;;; The f64 synthdefs keep their IR and emitted source.

;;; The Lisp reference of the D2 semantics, written with CL's integers. A
;;; type is (name bits signed).

(defparameter *int-types*
  '((i8 8 t) (i16 16 t) (i32 32 t) (i64 64 t) (u8 8 nil) (u16 16 nil) (u32 32 nil) (u64 64 nil)))

(defun int-type (name)
  (or (assoc (symbol-name name) *int-types* :key #'symbol-name :test #'string=)
      (error "No integer type ~S." name)))

(defun type-min (type) (if (third type) (- (ash 1 (1- (second type)))) 0))
(defun type-max (type) (if (third type) (1- (ash 1 (1- (second type)))) (1- (ash 1 (second type)))))

(defun ref-wrap (type x)
  "X wrapped into TYPE: its low bits, two's complement for a signed type."
  (let* ((bits (second type))
         (v (ldb (byte bits 0) x)))
    (if (and (third type) (logbitp (1- bits) v)) (- v (ash 1 bits)) v)))

(defun ref-from-f64 (type x)
  "The f64 X converted to TYPE: truncated toward zero, saturated, NaN 0."
  (cond ((sb-ext:float-nan-p x) 0)
        ((>= x (1+ (type-max type))) (type-max type))
        ((< x (type-min type)) (type-min type))
        (t (values (truncate x)))))

(defun ref-div (type a b)
  (if (zerop b) 0 (ref-wrap type (truncate a b))))

(defun ref-rem (type a b)
  (declare (ignore type))
  (if (zerop b) 0 (rem a b)))

(defun ref-mod (type a b)
  (declare (ignore type))
  (if (zerop b) 0 (mod a b)))

(defun ref-ash (type a n)
  (if (>= n 128)                        ; (ash a n) would be huge; it wraps to 0
      0
      (ref-wrap type (ash a n))))

(defun ref-wrap-bits (type a n)
  (if (>= n (second type))
      a
      (let ((v (ldb (byte n 0) a)))
        (if (and (third type) (logbitp (1- n) v)) (- v (ash 1 n)) v))))

(defun f64-bits (x) (nami::double-bits x))

(defun nan () (sb-kernel:make-double-float #x7FF80000 0))

(defparameter *int-test-values*
  (list 0d0 1d0 -1d0 2d0 -2d0 3d0 -3d0 7d0 -7d0 100d0 -100d0 127d0 -128d0 128d0 -129d0
        255d0 256d0 32767d0 -32768d0 65535d0 2147483647d0 -2147483648d0 4294967295d0
        4294967296d0 9007199254740992d0 -9.223372036854775808d18 9.223372036854775808d18
        1.8446744073709551616d19 1.2345678901234567d17 1d300 -1d300
        sb-ext:double-float-positive-infinity sb-ext:double-float-negative-infinity
        -0.5d0 0.49d0 2.5d0 -2.5d0 12345.678d0 -0d0)
  "The f64 values the integer tests convert and combine (NaN is added).")

(defun int-test-values ()
  (cons (nan) *int-test-values*))

(defun pair-inputs (frames &key (rotate 0))
  "Three input vectors of FRAMES: every pair (a, b) of the test values, and
shift counts -70 to 70, each rotated by ROTATE frames."
  (let* ((values (coerce (int-test-values) 'vector))
         (n (length values))
         (a (make-array frames :element-type 'double-float))
         (b (make-array frames :element-type 'double-float))
         (s (make-array frames :element-type 'double-float)))
    (dotimes (f frames (list a b s))
      (let ((i (mod (+ f rotate) (* n n))))
        (setf (aref a f) (aref values (floor i n))
              (aref b f) (aref values (mod i n))
              (aref s f) (coerce (- (mod (+ f rotate) 141) 70) 'double-float))))))

;;; The operations of INT-REFERENCE and INT-SIMD: (name form-fn ref-fn kind),
;;; FORM-FN making the synth expression from A, B and N (forms) and the type
;;; name, REF-FN the expected value from the integers a and b, the shift
;;; count n, the type and the f64 inputs; KIND :int (an integer of the type)
;;; or :f64.

(defparameter *int-ops*
  (list
   (list "a" (lambda (a b n ty) (declare (ignore b n ty)) a)
         (lambda (a b n type fa fb) (declare (ignore b n type fa fb)) a) :int)
   (list "b" (lambda (a b n ty) (declare (ignore a n ty)) b)
         (lambda (a b n type fa fb) (declare (ignore a n type fa fb)) b) :int)
   (list "/" (lambda (a b n ty) (declare (ignore n ty)) `(/ ,a ,b))
         (lambda (a b n type fa fb) (declare (ignore n fa fb)) (ref-div type a b)) :int)
   (list "mod" (lambda (a b n ty) (declare (ignore n ty)) `(mod ,a ,b))
         (lambda (a b n type fa fb) (declare (ignore n fa fb)) (ref-mod type a b)) :int)
   (list "rem" (lambda (a b n ty) (declare (ignore n ty)) `(rem ,a ,b))
         (lambda (a b n type fa fb) (declare (ignore n fa fb)) (ref-rem type a b)) :int)
   (list "ash" (lambda (a b n ty) (declare (ignore b ty)) `(ash ,a ,n))
         (lambda (a b n type fa fb) (declare (ignore b fa fb)) (ref-ash type a n)) :int)
   (list "ash 3" (lambda (a b n ty) (declare (ignore b n ty)) `(ash ,a 3))
         (lambda (a b n type fa fb) (declare (ignore b n fa fb)) (ref-ash type a 3)) :int)
   (list "ash -3" (lambda (a b n ty) (declare (ignore b n ty)) `(ash ,a -3))
         (lambda (a b n type fa fb) (declare (ignore b n fa fb)) (ref-ash type a -3)) :int)
   (list "ash u64 count" (lambda (a b n ty) (declare (ignore b ty)) `(ash ,a (u64 (* (f64 ,n) 3d17))))
         (lambda (a b n type fa fb) (declare (ignore b fa fb))
           (ref-ash type a (ref-from-f64 (int-type 'u64) (* (coerce n 'double-float) 3d17))))
         :int)
   (list "ash i8 count" (lambda (a b n ty) (declare (ignore b ty)) `(ash ,a (i8 ,n)))
         (lambda (a b n type fa fb) (declare (ignore b fa fb)) (ref-ash type a (ref-wrap (int-type 'i8) n)))
         :int)
   (list "wrap-bits 1" (lambda (a b n ty) (declare (ignore b n ty)) `(wrap-bits ,a 1))
         (lambda (a b n type fa fb) (declare (ignore b n fa fb)) (ref-wrap-bits type a 1)) :int)
   (list "wrap-bits 17" (lambda (a b n ty) (declare (ignore b n ty)) `(wrap-bits ,a 17))
         (lambda (a b n type fa fb) (declare (ignore b n fa fb)) (ref-wrap-bits type a 17)) :int)
   (list "wrap-bits 64" (lambda (a b n ty) (declare (ignore b n ty)) `(wrap-bits ,a 64))
         (lambda (a b n type fa fb) (declare (ignore b n fa fb)) (ref-wrap-bits type a 64)) :int)
   (list "logand" (lambda (a b n ty) (declare (ignore n ty)) `(logand ,a ,b))
         (lambda (a b n type fa fb) (declare (ignore n fa fb)) (ref-wrap type (logand a b))) :int)
   (list "logior" (lambda (a b n ty) (declare (ignore n ty)) `(logior ,a ,b))
         (lambda (a b n type fa fb) (declare (ignore n fa fb)) (ref-wrap type (logior a b))) :int)
   (list "logxor" (lambda (a b n ty) (declare (ignore n ty)) `(logxor ,a ,b ,a ,b ,a))
         (lambda (a b n type fa fb) (declare (ignore n fa fb)) (ref-wrap type (logxor a b a b a))) :int)
   (list "lognot" (lambda (a b n ty) (declare (ignore b n ty)) `(lognot ,a))
         (lambda (a b n type fa fb) (declare (ignore b n fa fb)) (ref-wrap type (lognot a))) :int)
   (list "+" (lambda (a b n ty) (declare (ignore n ty)) `(+ ,a ,b))
         (lambda (a b n type fa fb) (declare (ignore n fa fb)) (ref-wrap type (+ a b))) :int)
   (list "+ 1" (lambda (a b n ty) (declare (ignore b n ty)) `(+ 1 ,a))
         (lambda (a b n type fa fb) (declare (ignore b n fa fb)) (ref-wrap type (+ 1 a))) :int)
   (list "-" (lambda (a b n ty) (declare (ignore n ty)) `(- ,a ,b))
         (lambda (a b n type fa fb) (declare (ignore n fa fb)) (ref-wrap type (- a b))) :int)
   (list "*" (lambda (a b n ty) (declare (ignore n ty)) `(* ,a ,b))
         (lambda (a b n type fa fb) (declare (ignore n fa fb)) (ref-wrap type (* a b))) :int)
   (list "neg" (lambda (a b n ty) (declare (ignore b n ty)) `(- ,a))
         (lambda (a b n type fa fb) (declare (ignore b n fa fb)) (ref-wrap type (- a))) :int)
   (list "abs" (lambda (a b n ty) (declare (ignore b n ty)) `(abs ,a))
         (lambda (a b n type fa fb) (declare (ignore b n fa fb)) (ref-wrap type (abs a))) :int)
   (list "min" (lambda (a b n ty) (declare (ignore n ty)) `(min ,a ,b))
         (lambda (a b n type fa fb) (declare (ignore n type fa fb)) (min a b)) :int)
   (list "max" (lambda (a b n ty) (declare (ignore n ty)) `(max ,a ,b))
         (lambda (a b n type fa fb) (declare (ignore n type fa fb)) (max a b)) :int)
   (list "select" (lambda (a b n ty) (declare (ignore n ty)) `(select (< ,a ,b) ,b ,a))
         (lambda (a b n type fa fb) (declare (ignore n type fa fb)) (if (< a b) b a)) :int)
   (list "select int test" (lambda (a b n ty) (declare (ignore n ty)) `(select ,a ,b 0))
         (lambda (a b n type fa fb) (declare (ignore n type fa fb)) (if (/= a 0) b 0)) :int)
   (list "select f64 values" (lambda (a b n ty) (declare (ignore b n ty)) `(select ,a 1.5d0 -2d0))
         (lambda (a b n type fa fb) (declare (ignore b n type fa fb)) (if (/= a 0) 1.5d0 -2d0)) :f64)
   (list "<" (lambda (a b n ty) (declare (ignore n ty)) `(< ,a ,b))
         (lambda (a b n type fa fb) (declare (ignore n type fa fb)) (if (< a b) 1d0 0d0)) :f64)
   (list "=" (lambda (a b n ty) (declare (ignore n ty)) `(= ,a ,b))
         (lambda (a b n type fa fb) (declare (ignore n type fa fb)) (if (= a b) 1d0 0d0)) :f64)
   (list ">=" (lambda (a b n ty) (declare (ignore n ty)) `(>= ,a ,b))
         (lambda (a b n type fa fb) (declare (ignore n type fa fb)) (if (>= a b) 1d0 0d0)) :f64)
   (list "f64" (lambda (a b n ty) (declare (ignore b n ty)) `(f64 ,a))
         (lambda (a b n type fa fb) (declare (ignore b n type fa fb)) (coerce a 'double-float)) :f64)
   (list "to i8" (lambda (a b n ty) (declare (ignore b n ty)) `(f64 (i8 ,a)))
         (lambda (a b n type fa fb) (declare (ignore b n type fa fb))
           (coerce (ref-wrap (int-type 'i8) a) 'double-float))
         :f64)
   (list "to u16" (lambda (a b n ty) (declare (ignore b n ty)) `(f64 (u16 ,a)))
         (lambda (a b n type fa fb) (declare (ignore b n type fa fb))
           (coerce (ref-wrap (int-type 'u16) a) 'double-float))
         :f64)
   (list "to i64" (lambda (a b n ty) (declare (ignore b n ty)) `(f64 (i64 ,a)))
         (lambda (a b n type fa fb) (declare (ignore b n type fa fb))
           (coerce (ref-wrap (int-type 'i64) a) 'double-float))
         :f64)
   (list "to u64" (lambda (a b n ty) (declare (ignore b n ty)) `(f64 (u64 ,a)))
         (lambda (a b n type fa fb) (declare (ignore b n type fa fb))
           (coerce (ref-wrap (int-type 'u64) a) 'double-float))
         :f64)
   ;; A signed value converted to a wider unsigned type: LLVM 20's SLP
   ;; vectoriser drops the sign extension of i8 to u32 or u64 and of i16 to
   ;; u64, whether directly, through a wider signed type or through
   ;; arithmetic, unless the compiler emits a barrier.
   (list "to u32" (lambda (a b n ty) (declare (ignore b n ty)) `(f64 (u32 ,a)))
         (lambda (a b n type fa fb) (declare (ignore b n type fa fb))
           (coerce (ref-wrap (int-type 'u32) a) 'double-float))
         :f64)
   (list "to u32 via i64" (lambda (a b n ty) (declare (ignore b n ty)) `(f64 (u32 (i64 ,a))))
         (lambda (a b n type fa fb) (declare (ignore b n type fa fb))
           (coerce (ref-wrap (int-type 'u32) a) 'double-float))
         :f64)
   (list "to u64 + 1" (lambda (a b n ty) (declare (ignore b n ty)) `(f64 (+ (u64 ,a) 1)))
         (lambda (a b n type fa fb) (declare (ignore b n type fa fb))
           (coerce (ref-wrap (int-type 'u64) (1+ a)) 'double-float))
         :f64)
   (list "+ 0.5" (lambda (a b n ty) (declare (ignore b n ty)) `(+ ,a 0.5d0))
         (lambda (a b n type fa fb) (declare (ignore b n type fa fb)) (+ (coerce a 'double-float) 0.5d0)) :f64)
   (list "floor" (lambda (a b n ty) (declare (ignore b n ty)) `(floor ,a))
         (lambda (a b n type fa fb) (declare (ignore b n type fa fb)) (ffloor (coerce a 'double-float))) :f64)
   (list "from f64" (lambda (a b n ty) (declare (ignore a n)) `(,ty (* ,b 3.5d0)))
         (lambda (a b n type fa fb) (declare (ignore a n fa fb))
           (sb-int:with-float-traps-masked (:overflow :invalid :inexact)
             (ref-from-f64 type (* (coerce b 'double-float) 3.5d0))))
         :int)))

(defun int-op-outputs (type-name op form)
  "The output forms of FORM, an operation's value of type TYPE-NAME: one
channel, or for a 64-bit integer its low and high 32 bits."
  (if (and (eq (fourth op) :int) (= 64 (second (int-type type-name))))
      (list `(f64 (logand ,form #xFFFFFFFF)) `(f64 (ash ,form -32)))
      (list `(f64 ,form))))

(defun int-op-expected (type op value)
  (if (and (eq (fourth op) :int) (= 64 (second type)))
      (list (coerce (ldb (byte 32 0) value) 'double-float) (coerce (ash value -32) 'double-float))
      (list (if (eq (fourth op) :int) (coerce value 'double-float) value))))

(defun define-int-synth (name type-name &key (width 1))
  "Defines the internal synthdef NAME computing every op of *INT-OPS* on
TYPE-NAME. WIDTH 1: A, B and N are inputs 0, 1 and 2, every op on them a
stateless (:vector) region. WIDTH > 1: A is inputs 0 to WIDTH - 1, B the
next WIDTH and N the next, each op's value read through (z1 ...), so
everything is one :per-sample region of WIDTH channels (SIMD across
channels). Returns the number of outputs per op, in order."
  (flet ((in (k)
           (if (= width 1)
               `(%input ,k)
               `(list ,@(loop for c below width collect `(%input ,(+ (* k width) c)))))))
    (let* ((a `(,type-name ,(in 0)))
           (b `(,type-name ,(in 1)))
           (n `(i32 ,(in 2)))
           (forms (loop for op in *int-ops*
                        for value = (funcall (second op) a b n type-name)
                        append (int-op-outputs type-name op (if (= width 1) value `(z1 ,value))))))
      (nami::define-synthdef name '()
        (loop for f in forms
              for bus from 0 by width
              collect `(out ,bus ,f))
        :internal t)
      (length forms))))

(defun int-expected (type-name inputs frames)
  "The expected output channels of DEFINE-INT-SYNTH's width-1 synth on INPUTS."
  (let* ((type (int-type type-name))
         (outs '()))
    (dolist (op *int-ops*)
      (let ((channels nil))
        (dotimes (f frames)
          (let* ((fa (aref (first inputs) f))
                 (fb (aref (second inputs) f))
                 (fs (aref (third inputs) f))
                 ;; REF-FROM-F64 tests NaN first, and comparing an infinity
                 ;; with an integer does not trap: no masking needed.
                 (a (ref-from-f64 type fa))
                 (b (ref-from-f64 type fb))
                 (n (ref-from-f64 (int-type 'i32) fs))
                 (values (int-op-expected type op (funcall (third op) a b n type fa fb))))
            (unless channels
              (setf channels (loop repeat (length values)
                                   collect (make-array frames :element-type 'double-float))))
            (loop for v in values for c in channels do (setf (aref c f) v))))
        (setf outs (append outs channels))))
    outs))

(defun first-mismatch (got want &key (start 0))
  "NIL, or (frame got want) at the first frame from START where the bits differ."
  (loop for i from start below (length want)
        unless (= (f64-bits (aref got i)) (f64-bits (aref want i)))
          return (list i (aref got i) (aref want i))))

(defun op-channel-names (type-name)
  (loop for op in *int-ops*
        append (if (and (eq (fourth op) :int) (= 64 (second (int-type type-name))))
                   (list (format nil "~A lo" (first op)) (format nil "~A hi" (first op)))
                   (list (first op)))))

;;; Typing (compile only)

(defun ir-elements (name op)
  "The element types of synthdef NAME's nodes of OP, in IR order."
  (let* ((ir (nami:synthdef-ir name))
         (types (nami::ir-value-types ir)))
    (loop for node in ir
          when (eq (second node) op)
            collect (nami::value-type-element (aref types (first node))))))

(defun compile-message (params body)
  (handler-case (progn (nami::define-synthdef 'int-bad params body) nil)
    (nami:synth-compile-error (c) (nami:synth-compile-error-message c))))

(define-test int-promotion
  (nami::define-synthdef 'int-promo '((x 0d0) (y 0d0)) '((out 0 (+ (i32 x) 1))))
  (is equal '(:i32) (ir-elements 'int-promo :+))
  ;; The literal takes the type of the integer operand.
  (true (find '(:const 1 :i32) (nami:synthdef-ir 'int-promo) :key #'rest :test #'equal))
  ;; A value reaching OUT becomes f64.
  (is equal '(:i32 :f64) (ir-elements 'int-promo :convert))
  (nami::define-synthdef 'int-promo '((x 0d0) (y 0d0)) '((out 0 (+ (i32 x) 1.5d0))))
  (is equal '(:f64) (ir-elements 'int-promo :+))
  (nami::define-synthdef 'int-promo '((x 0d0)) '((out 0 (< (u8 x) 3))))
  (is equal '(:f64) (ir-elements 'int-promo :<))
  (true (find '(:const 3 :u8) (nami:synthdef-ir 'int-promo) :key #'rest :test #'equal))
  (let ((m (compile-message '((x 0d0) (y 0d0)) '((out 0 (+ (i32 x) (u8 y)))))))
    (true m)
    (true (and m (search "i32" m) (search "u8" m)) "~S does not name i32 and u8" m))
  (let ((m (compile-message '((x 0d0)) '((out 0 (+ (u8 x) 300))))))
    (true m)
    (true (and m (search "300" m) (search "u8" m)) "~S does not name 300 and u8" m))
  (let ((m (compile-message '((x 0d0) (y 0d0)) '((out 0 (< (i32 x) (u32 y)))))))
    (true (and m (search "i32" m) (search "u32" m)) "comparison: ~S" m))
  ;; A ugen input is f64: an integer argument is converted.
  (nami::define-synthdef 'int-promo '((x 0d0)) '((out 0 (lpf (i32 x) 1000))))
  (is equal '(:i32 :f64) (ir-elements 'int-promo :convert))
  ;; So is the variable of FB, and a LIST of an integer and a float.
  (nami::define-synthdef 'int-promo '((x 0d0)) '((out 0 (fb (y) (+ y (i32 x))))))
  (is equal '(:f64) (ir-elements 'int-promo :fb))
  (nami::define-synthdef 'int-promo '((x 0d0)) '((out 0 (z1 (list (i32 x) 2.5d0)))))
  (is equal '(:f64) (ir-elements 'int-promo :pack))
  (nami::define-synthdef 'int-promo '((x 0d0)) '((out 0 (z1 (list (i32 x) 2)))))
  (is equal '(:i32) (ir-elements 'int-promo :pack)))

(define-test int-compile-errors
  (flet ((error-p (body &optional (params '((x 0d0))))
           (compile-message params body)))
    (true (error-p '((out 0 (logand x 3)))) "logand of an f64")
    (true (error-p '((out 0 (mod x 3)))) "mod of an f64")
    (true (error-p '((out 0 (ash (i32 x) x)))) "an f64 shift count")
    (true (error-p '((out 0 (ash x 2)))) "ash of an f64")
    (true (error-p '((out 0 (wrap-bits (i32 x) 0)))) "wrap-bits 0")
    (true (error-p '((out 0 (wrap-bits (i32 x) 65)))) "wrap-bits 65")
    (true (error-p '((out 0 (wrap-bits (i32 x) x)))) "wrap-bits of a variable width")
    (true (error-p '((out 0 (wrap-bits x 3)))) "wrap-bits of an f64")
    (true (error-p '((out 0 (u8 256)))) "a literal that does not fit")
    (true (error-p '((out 0 (i8 x 2)))) "a conversion takes one argument")
    (false (error-p '((out 0 (u64 #xFFFFFFFFFFFFFFFF)))) "the largest u64 literal")
    ;; A literal 0 divisor is a compile error naming the operation, as for
    ;; f64; a let-bound 0 counts as the literal. A divisor that is 0 at run
    ;; time gives 0 (INT-REFERENCE, whose B input includes 0).
    (loop for (body word) in '(((out 0 (/ (i32 x) 0)) "Division")
                               ((out 0 (mod (i32 x) 0)) "MOD")
                               ((out 0 (rem (u8 x) 0)) "REM")
                               ((out 0 (let ((z 0)) (mod (i64 x) z))) "MOD")
                               ((out 0 (let* ((z 0) (w z)) (/ (u16 x) w))) "Division")
                               ((out 0 (/ x 0)) "Division"))
          ;; The message begins with the operation's name, matched
          ;; exactly: "MOD by zero in ...", not MOD anywhere in the form.
          do (let ((m (error-p (list body)))
                   (prefix (format nil "~A by zero in " word)))
               (true (and m (eql 0 (search prefix m))) "~S: ~S does not begin ~S" body m prefix)))
    (false (error-p '((out 0 (/ (i32 x) (i32 y)))) '((x 0d0) (y 0d0)))
           "a computed integer divisor compiles")))

;;; A variable bound by LET or LET* to an integer literal counts as the
;;; literal: naming a constant never changes the arithmetic.

(define-test int-let-literals
  (at::with-scratch-synthdef-cache (cache)
    (flet ((run (body inputs)
             (nami::define-synthdef 'int-let '() body :internal t)
             (loop for simd in '(t nil)
                   collect (first (am:run-synthdef 'int-let :frames (length (first inputs))
                                                            :inputs inputs :simd simd))))
           (inputs (&rest values)
             (list (make-array (length values) :element-type 'double-float
                                               :initial-contents values))))
      ;; i32 arithmetic, which wraps: 2^30 * 3 is -2^30 in i32.
      (dolist (body '((out 0 (let ((k 3)) (* (i32 (%input 0)) k)))
                      (out 0 (let* ((j 3) (k j)) (* (i32 (%input 0)) k)))))
        (nami::define-synthdef 'int-let '() (list body) :internal t)
        (is equal '(:i32) (ir-elements 'int-let :*) "~S" body)
        (dolist (got (run (list body) (inputs 1073741824d0 5d0 -7d0)))
          (is equalp #(-1073741824d0 15d0 -21d0) got "~S" body)))
      ;; logand with a named mask compiles and matches the reference.
      (dolist (body '((out 0 (let ((m 255)) (logand (i32 (%input 0)) m)))
                      (out 0 (let* ((m 255)) (logand (i32 (%input 0)) m)))))
        (dolist (got (run (list body) (inputs -1d0 1000d0 255d0 256d0)))
          (is equalp (map 'vector (lambda (v) (coerce (logand v 255) 'double-float))
                          '(-1 1000 255 256))
              got "~S" body)))
      ;; A variable rebound to a non-literal is not a literal: f64 arithmetic.
      (nami::define-synthdef 'int-let '()
        '((out 0 (let ((k 3)) (let ((k (%input 0))) (* (i32 (%input 0)) k)))))
        :internal t)
      (is equal '(:f64) (ir-elements 'int-let :*))
      ;; A let-bound literal that does not fit is the bare literal's error.
      (let ((bare (compile-message '((x 0d0)) '((out 0 (+ (u8 x) 300)))))
            (named (compile-message '((x 0d0)) '((out 0 (let ((k 300)) (+ (u8 x) k))))))
            (named* (compile-message '((x 0d0)) '((out 0 (let* ((k 300)) (+ (u8 x) k)))))))
        (true bare)
        (is equal bare named)
        (is equal bare named*)))))

;;; Integer operations on integer literals alone (3b2 Task 3, [9]): a
;;; literal is f64 unless it meets an integer value, so the error says an
;;; integer type is needed and suggests one for the first literal.

(define-test literal-int-errors
  (loop for (body suggestion) in '(((ash 1 3) "(i32 1)")
                                   ((mod 7 3) "(i32 7)")
                                   ((rem 7 3) "(i32 7)")
                                   ((logand 12 10) "(i32 12)")
                                   ((lognot 5) "(i32 5)")
                                   ((let ((k 1)) (ash k 3)) "(i32 1)"))
        do (let ((m (compile-message '() `((out 0 ,body)))))
             (true (and m (search "integer type" m) (search suggestion m))
                   "~S: ~S does not ask for an integer type and suggest ~A" body m suggestion)))
  ;; With a typed operand the literal takes its type, as before.
  (false (compile-message '((x 0d0)) '((out 0 (ash (i32 x) 3)))))
  (false (compile-message '((x 0d0)) '((out 0 (mod 7 (i32 x)))))))

;;; A divisor that is 0 only after a conversion is a computed zero, not a
;;; literal: it compiles, and the division gives 0 (3b2 Task 3, [15]).

(define-test int-computed-zero-divisor
  (at::with-scratch-synthdef-cache (cache)
    (nami::define-synthdef 'int-czero '() '((out 0 (/ (i32 (%input 0)) (i32 0d0)))) :internal t)
    (is equal '(:i32) (ir-elements 'int-czero :/))
    (let ((in (make-array 8 :element-type 'double-float
                            :initial-contents '(0d0 1d0 -1d0 7d0 -2147483648d0 2147483647d0 3.5d0 -9d0))))
      (dolist (simd '(t nil))
        (let ((got (first (am:run-synthdef 'int-czero :frames 8 :inputs (list in) :simd simd))))
          (true (every (lambda (v) (= (f64-bits v) (f64-bits 0d0))) got)
                "~:[scalar~;SIMD~]: ~S" simd got))))))

;;; While a ugen's body is checked at its definition, a 0 stands for the value
;;; of a call, or of a CHAN, that only a wider :expand nil input makes valid.
;;; It is not a literal 0: dividing by it is no error (3b3 Task 3).

(define-test placeholder-divisor
  (at::with-scratch-ugens (pd-four pd-div pd-mod pd-rem pd-idiv pd-list pd-chan pd-bad)
    (at::with-scratch-synthdef-cache (cache)
      (eval '(nami:defugen pd-four ((x :expand nil :width 4)) (- (chan x 3) (* 3 (chan x 0)))))
      (eval '(nami:defugen pd-div ((y :expand nil)) (/ 1 (pd-four y))))
      (eval '(nami:defugen pd-mod ((y :expand nil)) (mod (i32 1) (i32 (pd-four y)))))
      (eval '(nami:defugen pd-rem ((y :expand nil)) (rem (i32 7) (i32 (pd-four y)))))
      (eval '(nami:defugen pd-idiv ((y :expand nil)) (/ (i32 7) (i32 (pd-four y)))))
      (eval '(nami:defugen pd-list ((y :expand nil)) (/ 1 (list 3 (pd-four y)))))
      (eval '(nami:defugen pd-chan ((y :expand nil)) (/ 1 (chan y 2))))
      (let* ((names '(pd-div pd-mod pd-rem pd-idiv pd-list pd-chan))
             (synthdefs (loop for name in names
                              for synthdef = (intern (format nil "~A-SYNTH" name) :nami-engine/measure-tests)
                              do (nami::define-synthdef synthdef '()
                                   `((out 0 (,name (list (%input 0) (%input 1) (%input 2) (%input 3)))))
                                   :internal t)
                              collect synthdef))
             (inputs (loop for seed from 1 to 4
                           collect (map '(simple-array double-float (*)) (lambda (v) (* 5 v))
                                        (am:white-noise 64 :seed seed)))))
        (nami:build-synthdefs synthdefs :block-size 64)
        (flet ((check (synthdef &rest references)
                 (let ((got (am:run-synthdef synthdef :frames 64 :inputs inputs)))
                   (is = (length references) (length got))
                   (loop for reference in references
                         for channel in got
                         do (true (loop for i below 64
                                        for (x0 nil x2 x3) = (mapcar (lambda (v) (aref v i)) inputs)
                                        ;; A bus turns -0.0 into 0.0.
                                        always (= (f64-bits (aref channel i))
                                                  (f64-bits (+ 0d0 (funcall reference (- x3 (* 3 x0)) x2)))))
                                  "~A differs from its reference" synthdef)))))
          (destructuring-bind (div mod rem idiv list chan) synthdefs
            (flet ((integer-op (function)
                     (lambda (four x2)
                       (declare (ignore x2))
                       (let ((b (truncate four)))
                         (if (zerop b) 0d0 (coerce (funcall function b) 'double-float))))))
              (check div (lambda (four x2) (declare (ignore x2)) (/ 1 four)))
              (check mod (integer-op (lambda (b) (mod 1 b))))
              (check rem (integer-op (lambda (b) (rem 7 b))))
              (check idiv (integer-op (lambda (b) (values (truncate 7 b)))))
              (check list (constantly (/ 1d0 3)) (lambda (four x2) (declare (ignore x2)) (/ 1 four)))
              (check chan (lambda (four x2) (declare (ignore four)) (/ 1 x2)))))))
      ;; A literal 0 is still an error, beside the stand-in too.
      (loop for (body word) in '(((/ 1 0) "Division")
                                 ((/ 1 (list 1 0)) "Division")
                                 ((/ (pd-four y) 0) "Division")
                                 ((/ 1 (list (pd-four y) 0)) "Division")
                                 ((+ (chan y 2) (/ 1 0)) "Division")
                                 ((mod (i32 (pd-four y)) 0) "MOD")
                                 ((rem (i32 (pd-four y)) (list (i32 1) 0)) "REM"))
            do (let ((c (handler-case (progn (eval `(nami:defugen pd-bad ((y :expand nil)) ,body)) nil)
                          (nami:synth-compile-error (c) c))))
                 (true (and c (eql 0 (search (format nil "~A by zero in " word)
                                             (nami:synth-compile-error-message c))))
                       "~S: ~A" body c))))))

;;; A let-bound literal shadowed by FB's variable, or by a parallel LET, is
;;; no longer the literal; a parallel LET's init forms still see the outer
;;; binding (3b2 Task 3, [18]).

(define-test int-let-literal-shadowing
  (at::with-scratch-synthdef-cache (cache)
    ;; FB's k is the f64 fed back: f64 arithmetic, not i32.
    (nami::define-synthdef 'int-shadow '() '((out 0 (let ((k 3)) (fb (k) (* (i32 (%input 0)) k)))))
      :internal t)
    (is equal '(:f64) (ir-elements 'int-shadow :*))
    ;; In a parallel LET the inner k is the input (f64), while j is bound
    ;; from the outer k, the literal 3 (i32).
    (nami::define-synthdef 'int-shadow '()
      '((out 0 (let ((k 3))
                 (let ((k (%input 0)) (j k))
                   (list (* (i32 (%input 0)) k) (* (i32 (%input 0)) j))))))
      :internal t)
    (is equal '(:f64 :i32) (sort (ir-elements 'int-shadow :*) #'string<))
    ;; 2^30 * 2^30 in f64, and 2^30 * 3 wrapping to -2^30 in i32.
    (let ((in (make-array 2 :element-type 'double-float :initial-contents '(1073741824d0 5d0))))
      (dolist (simd '(t nil))
        (let ((got (am:run-synthdef 'int-shadow :frames 2 :inputs (list in) :simd simd)))
          (is equalp #(1152921504606846976d0 25d0) (first got) "~:[scalar~;SIMD~]" simd)
          (is equalp #(-1073741824d0 15d0) (second got) "~:[scalar~;SIMD~]" simd))))))

;;; Integer to f64 rounds to nearest, ties to even: i64 and u64 values
;;; halfway between two doubles, made by adding to an exact input.

(define-test int-to-f64-rounding
  (at::with-scratch-synthdef-cache (cache)
    (let ((cases
            ;; (type input addend expected)
            (list (list 'i64 (expt 2d0 53) 1 (expt 2d0 53))              ; tie, down to even
                  (list 'i64 (expt 2d0 53) 3 (+ (expt 2d0 53) 4))        ; tie, up to even
                  (list 'i64 (- (expt 2d0 53)) -1 (- (expt 2d0 53)))      ; negative tie
                  (list 'i64 (expt 2d0 53) 2 (+ (expt 2d0 53) 2))        ; exact
                  (list 'u64 (expt 2d0 63) 1024 (expt 2d0 63))           ; tie, down to even
                  (list 'u64 (expt 2d0 63) 3072 (+ (expt 2d0 63) 4096))  ; tie, up to even
                  (list 'u64 (expt 2d0 63) 1025 (+ (expt 2d0 63) 2048))))) ; above the tie
      (nami::define-synthdef 'int-round '()
        (loop for (type nil addend) in cases
              for k from 0
              collect `(out ,k (f64 (+ (,type (%input ,k)) ,addend))))
        :internal t)
      (dolist (simd '(t nil))
        (let ((outs (am:run-synthdef 'int-round :frames 8 :simd simd
                                                :inputs (loop for (nil input) in cases
                                                              collect (make-array 8 :element-type 'double-float
                                                                                    :initial-element input)))))
          (loop for (type input addend want) in cases
                for got in outs
                do (true (every (lambda (v) (= (f64-bits v) (f64-bits want))) got)
                         "~A~:[ scalar~; SIMD~]: ~A + ~D gave ~A, want ~A"
                         type simd input addend (aref got 0) want)))))))

(define-test int-state-errors
  (unwind-protect
       (flet ((ugen-error-p (&rest body)
                (handler-case (progn (nami::register-ugen 'int-bad-ugen '() body) nil)
                  (nami:synth-compile-error (c) (nami:synth-compile-error-message c)))))
         (true (ugen-error-p '(state (n 0 :type i33)) 'n) "an unknown type")
         (true (ugen-error-p '(state (n 0 :type)) 'n) "a :type without a type")
         (true (ugen-error-p '(state (n 300 :type u8)) 'n) "an init that does not fit")
         (true (ugen-error-p '(state (n 0 :type u8)) '(setf n 1.5d0) 'n) "an f64 into a u8 state")
         (true (ugen-error-p '(state (n 0 :type u8)) '(setf n (i32 n)) 'n) "an i32 into a u8 state")
         (false (ugen-error-p '(state (n 0 :type u8)) '(setf n (+ n 1)) 'n))
         (false (ugen-error-p '(state (n 0 :type u8)) '(setf n 7) 'n) "a literal takes the state's type")
         (false (ugen-error-p '(state (x 0)) '(setf x (u8 3)) 'x) "an integer into an f64 state converts"))
    (remhash "INT-BAD-UGEN" nami::*ugens*)))

;;; MIN / -1 and MIN mod / rem -1, every signed width, at init, block and
;;; sample rate, scalar and SIMD (across time, and across 2, 3 and 4 channels).

(define-test int-min-div
  (at::with-scratch-synthdef-cache (cache)
    (dolist (type-name '(i8 i16 i32 i64))
      (let* ((type (int-type type-name))
             (min (type-min type))
             (forms
               (append
                ;; Constants: init rate, computed in LOAD.
                (loop for op in '(/ mod rem) collect `(f64 (,op (,type-name ,min) -1)))
                ;; Parameters: block rate, computed in UPDATE.
                (loop for op in '(/ mod rem) collect `(f64 (,op (,type-name a) (,type-name b))))
                ;; Inputs: per sample, a :vector region (four samples at a time).
                (loop for op in '(/ mod rem)
                      collect `(f64 (,op (,type-name (%input 0)) (,type-name (%input 1)))))
                ;; Per sample across W channels: SIMD across channels.
                (loop for w in '(2 3 4)
                      append (loop for op in '(/ mod rem)
                                   collect `(f64 (z1 (,op (,type-name (list ,@(make-list w :initial-element '(%input 0))))
                                                          (,type-name (list ,@(make-list w :initial-element '(%input 1)))))))))))
             (expected (append (list min 0 0) (list min 0 0) (list min 0 0)
                               (loop repeat 3 append (list min 0 0))))
             (widths (append (make-list 9 :initial-element 1)
                             (loop for w in '(2 3 4) append (make-list 3 :initial-element w))))
             (frames 16)
             (fmin (coerce min 'double-float))
             (inputs (list (make-array frames :element-type 'double-float :initial-element fmin)
                           (make-array frames :element-type 'double-float :initial-element -1d0))))
        (nami::define-synthdef 'int-min-div '((a 0d0) (b 0d0))
          (let ((bus 0))
            (loop for f in forms for w in widths
                  collect (prog1 `(out ,bus ,f) (incf bus w))))
          :internal t)
        (dolist (simd '(t nil))
          (let ((outs (am:run-synthdef 'int-min-div :frames frames :inputs inputs :simd simd
                                                    :args (list :a fmin :b -1d0)))
                (channel 0))
            (loop for want in expected
                  for w in widths
                  for k from 0
                  do (dotimes (c w)
                       (let ((got (nth channel outs))
                             ;; The z1 channels read 0 at the first sample.
                             (start (if (> w 1) 1 0)))
                         (loop for i from start below frames
                               do (unless (= (aref got i) want)
                                    (fail-once type-name simd k c i (aref got i) want)
                                    (return))))
                       (incf channel)))
            (is = channel (length outs))))))))

(defun fail-once (type simd k c i got want)
  (false t "~A~:[ scalar~; SIMD~]: form ~D channel ~D sample ~D: got ~A, want ~A"
         type simd k c i got want))

;;; Every D2 case per sample, against the Lisp reference.

(defun check-int-synth (name type-name inputs frames &key simd)
  (let ((outs (am:run-synthdef name :frames frames :inputs inputs :simd simd))
        (want (int-expected type-name inputs frames))
        (names (op-channel-names type-name)))
    (is = (length want) (length outs))
    (loop for got in outs
          for w in want
          for op in names
          do (let ((m (first-mismatch got w)))
               (false m "~A~:[ scalar~; SIMD~] ~A: frame ~D (a ~A, b ~A, n ~A) got ~A want ~A"
                      type-name simd op (first m)
                      (and m (aref (first inputs) (first m)))
                      (and m (aref (second inputs) (first m)))
                      (and m (aref (third inputs) (first m)))
                      (second m) (third m))))))

(defun numbered-name (base &rest parts)
  "The symbol BASE-PART-PART..., a name for each synthdef of a batch."
  (intern (format nil "~A~{-~A~}" base parts) '#:nami-engine/measure-tests))

(defun prebuild-simd-and-scalar (names &key split)
  "Builds the synthdefs NAMES in two batches, with SIMD and without, or, with
SPLIT, each of the two in several at the same time (BUILD-SYNTHDEFS). Fails
the test when a batch doesn't build, though its synthdefs then build one by
one: a batch has one header for all of them, and one that lacks a helper
shows only here."
  (dolist (nami:*simd* '(t nil))
    (let ((fallback nil))
      (handler-bind ((nami:batched-build-fallback
                       (lambda (c) (setf fallback c) (muffle-warning c))))
        (nami:build-synthdefs names :block-size 64 :split split))
      (false fallback "~:[scalar~;SIMD~]: ~A" nami:*simd* fallback))))

(define-test int-reference
  (at::with-scratch-synthdef-cache (cache)
    (let* ((n (length (int-test-values)))
           (frames (* n n))
           (inputs (pair-inputs frames)))
      (prebuild-simd-and-scalar
       (loop for (type) in *int-types*
             for name = (numbered-name 'int-reference type)
             do (define-int-synth name type)
             collect name))
      (loop for (type) in *int-types*
            for name = (numbered-name 'int-reference type)
            do (check-int-synth name type inputs frames :simd t)
               (check-int-synth name type inputs frames :simd nil)))))

;;; The same synth across 2, 3 and 4 channels (SIMD across channels) equals
;;; its scalar build bit for bit.

(define-test int-simd
  (at::with-scratch-synthdef-cache (cache)
    (let* ((n (length (int-test-values)))
           (frames (* n n)))
      (prebuild-simd-and-scalar
       (loop for (type) in *int-types*
             append (loop for width in '(2 3 4)
                          for name = (numbered-name 'int-simd type width)
                          do (define-int-synth name type :width width)
                          collect name)))
      (dolist (type *int-types*)
        (dolist (width '(2 3 4))
          (true (find-if (lambda (r) (and (eq (getf r :kind) :per-sample) (= (getf r :width) width)))
                         (nami:synthdef-regions (numbered-name 'int-simd (first type) width)))
                "~A width ~D: no SIMD region" (first type) width)
          (let* ((name (numbered-name 'int-simd (first type) width))
                 (per-channel (loop for c below width collect (pair-inputs frames :rotate (* 97 c))))
                 (inputs (loop for k below 3
                               append (loop for c below width collect (nth k (nth c per-channel)))))
                 (simd (am:run-synthdef name :frames frames :inputs inputs :simd t))
                 (scalar (am:run-synthdef name :frames frames :inputs inputs :simd nil)))
            (is = (length scalar) (length simd))
            (loop for s in simd
                  for c in scalar
                  for k from 0
                  do (let ((m (first-mismatch s c)))
                       (false m "~A width ~D channel ~D: frame ~D SIMD ~A scalar ~A"
                              (first type) width k (first m) (second m) (third m))))
            ;; Channel 0 of each op is also the reference, one sample late.
            (let ((want (int-expected (first type) (first per-channel) frames)))
              (loop for w in want
                    for k from 0
                    for got = (nth (* k width) simd)
                    do (let ((m (loop for i from 1 below frames
                                      unless (= (f64-bits (aref got i)) (f64-bits (aref w (1- i))))
                                        return (list i (aref got i) (aref w (1- i))))))
                         (false m "~A width ~D output ~D: frame ~D got ~A want ~A"
                                (first type) width k (first m) (second m) (third m)))))))))))

;;; Native integer SIMD: across channels, an integer operation is one vector
;;; operation or vector helper. Only 64-bit /, mod and rem, and ash by a
;;; computed amount, run lane by lane.

(defun lane-by-lane-lines (name)
  "The lines of the SIMD code of synthdef NAME's SEGMENT that take a vector
apart, but for those that store an output or the state after the loop."
  (with-input-from-string (s (at::proc-text (at::emitted-source name) "segment"))
    (loop for line = (read-line s nil)
          while line
          for text = (string-left-trim '(#\Tab) line)
          when (and (search "simd_extract" text)
                    (not (eql 0 (search "s." text)))
                    (not (and (char= #\o (char text 0)) (search "[i] = " text))))
            collect text)))

(define-test int-simd-native
  (unwind-protect
       (progn
         (nami::register-ugen 'int-crush '(x b)
                              '((state (h 0 :type i32))
                                (setf h (/ (+ h (i32 (* x 32767))) (i32 (* b 3))))
                                (/ (f64 h) 300)))
         (nami::register-ugen 'int-beat '(x)
                              '((state (n 0 :type i32))
                                (setf n (+ n 1))
                                (let ((k (+ n (i32 (* 100 x)))))
                                  (/ (f64 (wrap-bits (* k (logior (ash k -5) (ash k -8))) 8)) 128))))
         (flet ((in (k) `(list ,@(loop for c below 4 collect `(%input ,(+ k c))))))
           (loop for (name form) in `((int-native-crush (int-crush ,(in 0) ,(in 4)))
                                      (int-native-beat (int-beat ,(in 0))))
                 do (nami::define-synthdef name '() `((out 0 ,form)) :internal t)
                    (true (search "i32x4" (at::proc-text (at::emitted-source name) "segment"))
                          "~A has no integer vectors" name)
                    (is equal '() (lane-by-lane-lines name) "~A" name))
           ;; Every operation of INT-SIMD-EDGES, by itself, on every type.
           (loop for (type-name bits) in *int-types*
                 do (loop for (op form) in (edge-ops type-name `(,type-name ,(in 0)) `(,type-name ,(in 4))
                                                     (in 8) `(i32 ,(in 12)))
                          do (nami::define-synthdef 'int-native-op '() `((out 0 (f64 (z1 ,form)))) :internal t)
                             (is eq (and (or (search "ash n" op)
                                             (search "u64 /" op)
                                             (and (= bits 64) (member op '("/" "mod" "rem") :test #'string=)))
                                         t)
                                 (and (lane-by-lane-lines 'int-native-op) t)
                                 "~A ~A" type-name op)))))
    (remhash "INT-CRUSH" nami::*ugens*)
    (remhash "INT-BEAT" nami::*ugens*)))

;;; Every integer operation on the edges of every type, against the Lisp
;;; reference and scalar against SIMD: across 2, 3, 4 and 8 channels, and, one
;;; channel wide, across time.

(defun edge-shifts (bits)
  "The shift counts to test on a type of BITS bits."
  (let ((left (list 3 (1- bits) bits (1+ bits) 100)))
    (append '(0) left (mapcar #'- left))))

(defun edge-ops (type-name a b x n)
  "The operations INT-SIMD-EDGES checks on TYPE-NAME: (name form result-type
reference). FORM computes it from the forms A and B, of the type, X, an f64,
and N, an i32 shift count. RESULT-TYPE names its type, F64 or an integer's;
REFERENCE computes it from their values."
  (let* ((type (int-type type-name))
         (bits (second type))
         (ops '()))
    (labels ((op (name form result-type reference)
               (push (list name form result-type reference) ops))
             (converted (target a)
               (ref-wrap (int-type target) a)))
      (loop for (name reference) in (list (list '/ #'ref-div) (list 'mod #'ref-mod) (list 'rem #'ref-rem))
            do (let ((reference reference))
                 (op (string-downcase name) `(,name ,a ,b) type-name
                     (lambda (a b x n) (declare (ignore x n)) (funcall reference type a b)))))
      (loop for (name reference) in (list (list 'min #'min) (list 'max #'max))
            do (let ((reference reference))
                 (op (string-downcase name) `(,name ,a ,b) type-name
                     (lambda (a b x n) (declare (ignore x n)) (funcall reference a b)))))
      (loop for name in '(< <= > >= = /=)
            do (let ((name name))
                 (op (string name) `(,name ,a ,b) 'f64
                     (lambda (a b x n) (declare (ignore x n)) (if (funcall name a b) 1d0 0d0)))))
      (op "neg" `(- ,a) type-name
          (lambda (a b x n) (declare (ignore b x n)) (ref-wrap type (- a))))
      (op "abs" `(abs ,a) type-name
          (lambda (a b x n) (declare (ignore b x n)) (ref-wrap type (abs a))))
      (op "select on an integer" `(select ,b ,a 1) type-name
          (lambda (a b x n) (declare (ignore x n)) (if (zerop b) 1 a)))
      (op "select on an f64" `(select ,x ,a ,b) type-name
          ;; NaN is not 0.
          (lambda (a b x n)
            (declare (ignore n))
            (if (or (sb-ext:float-nan-p x) (/= x 0)) a b)))
      (op "select f64 values on an integer" `(select ,a 2.5d0 1.5d0) 'f64
          (lambda (a b x n) (declare (ignore b x n)) (if (zerop a) 1.5d0 2.5d0)))
      (dolist (n (list 1 (1- bits) bits))
        (let ((n n))
          (op (format nil "wrap-bits ~D" n) `(wrap-bits ,a ,n) type-name
              (lambda (a b x count) (declare (ignore b x count)) (ref-wrap-bits type a n)))))
      (dolist (n (edge-shifts bits))
        (let ((n n))
          (op (format nil "ash ~D" n) `(ash ,a ,n) type-name
              (lambda (a b x count) (declare (ignore b x count)) (ref-ash type a n)))))
      (op "ash n" `(ash ,a ,n) type-name
          (lambda (a b x n) (declare (ignore b x)) (ref-ash type a n)))
      (op "from f64" `(,type-name ,x) type-name
          (lambda (a b x n) (declare (ignore a b n)) (ref-from-f64 type x)))
      (op "to f64" `(f64 ,a) 'f64
          (lambda (a b x n) (declare (ignore b x n)) (coerce a 'double-float)))
      (loop for (target) in *int-types*
            unless (eq target type-name)
              do (let ((target target))
                   (op (format nil "to ~(~A~)" target) `(,target ,a) target
                       (lambda (a b x n) (declare (ignore b x n)) (converted target a)))
                   (op (format nil "to ~(~A~) to f64" target) `(f64 (,target ,a)) 'f64
                       (lambda (a b x n)
                         (declare (ignore b x n))
                         (coerce (converted target a) 'double-float)))))
      ;; A vector conversion whose lanes are then read one by one: the sign
      ;; extension that LLVM 20 drops in scalar code (INT-SIGNED-TO-UNSIGNED).
      (unless (eq type-name 'u64)
        (op "to u64 / b" `(f64 (/ (u64 ,a) (u64 ,b))) 'f64
            (lambda (a b x n)
              (declare (ignore x n))
              (coerce (ref-div (int-type 'u64) (converted 'u64 a) (converted 'u64 b)) 'double-float)))
        (op "to u64 ash n" `(f64 (ash (u64 ,a) ,n)) 'f64
            (lambda (a b x n)
              (declare (ignore b x))
              (coerce (ref-ash (int-type 'u64) (converted 'u64 a) n) 'double-float)))))
    (nreverse ops)))

(defun edge-integers (type)
  "The values of TYPE to pair with each other."
  (let ((min (type-min type)) (max (type-max type)))
    (remove-duplicates
     (append (list min (1+ min) (+ min 2) 0 1 2 3 7 (- max 2) (1- max) max)
             (if (third type)
                 (list -1 -2 -3 -7)
                 ;; The values around the top bit, which is not a sign here.
                 (let ((top (ash 1 (1- (second type))))) (list (1- top) top (1+ top))))
             ;; Ties, and beside them, on conversion to f64.
             (when (= 64 (second type))
               (list (1+ (expt 2 53)) (+ 3 (expt 2 53)) (+ (ash max -1) 1 512) (+ (ash max -1) 1 513)))
             (when (and (= 64 (second type)) (third type))
               (list (- -1 (expt 2 53))))))))

(defun edge-floats (type)
  "The f64 values to convert to TYPE: NaN, the infinities, the zeros, halves,
and each limit with the doubles beside it."
  (append (list (nan) sb-ext:double-float-positive-infinity sb-ext:double-float-negative-infinity
                0d0 -0d0 0.5d0 -0.5d0 1.5d0 -1.5d0 1d300 -1d300
                least-positive-normalized-double-float least-negative-normalized-double-float)
          (loop for limit in (list (type-min type) (1- (type-min type))
                                   (type-max type) (1+ (type-max type)) 1 -1)
                for x = (coerce limit 'double-float)
                unless (zerop x)        ; 0 is above, and its neighbours are flushed to it
                  append (list x (beside x 1) (beside x -1)))))

(defun beside (x direction)
  "The double next to X, not a zero nor an infinity: up for DIRECTION 1, down
for -1."
  (let ((bits (logior (ash (sb-kernel:double-float-high-bits x) 32) (sb-kernel:double-float-low-bits x)))
        (step (if (plusp x) direction (- direction))))
    (let ((next (+ bits step)))
      (sb-kernel:make-double-float (ash next -32) (ldb (byte 32 0) next)))))

(defun edge-pairs (type count)
  "Every pair of EDGE-INTEGERS of TYPE, then COUNT pseudorandom pairs of all
sizes, half of them one below a multiple of the divisor, where a quotient
rounded up would show."
  (let ((values (edge-integers type))
        (state 1))
    (labels ((next ()                   ; an LCG's upper bits
               (setf state (ldb (byte 128 0) (+ 1 (* state 47026247687942121848144207491837523525))))
               (ash state -64))
             (any ()
               (ref-wrap type (ash (ldb (byte (second type) 0) (next)) (- (mod (next) (second type)))))))
      (append (loop for a in values append (loop for b in values collect (cons a b)))
              (loop repeat count
                    for k from 0
                    collect (let ((a (any)) (b (any)))
                              (cons (if (oddp k) (ref-wrap type (1- (* b (ref-div type a b)))) a) b)))))))

(defun edge-inputs (type pairs)
  "The input channels carrying PAIRS and, beside them, EDGE-FLOATS and
EDGE-SHIFTS of TYPE: a, b, x and n, with a and b in two channels each, the
upper 32 bits and the lower, for 64-bit types, whose values an f64 can't hold."
  (let ((floats (coerce (edge-floats type) 'vector))
        (shifts (coerce (edge-shifts (second type)) 'vector))
        (frames (length pairs)))
    (flet ((channel (values)
             (map '(simple-array double-float (*)) (lambda (v) (coerce v 'double-float)) values)))
      (append (loop for key in '(car cdr)
                    for values = (mapcar key pairs)
                    append (if (= 64 (second type))
                               (list (channel (mapcar (lambda (v) (ash v -32)) values))
                                     (channel (mapcar (lambda (v) (ldb (byte 32 0) v)) values)))
                               (list (channel values))))
              (list (channel (loop for i below frames collect (aref floats (mod i (length floats)))))
                    (channel (loop for i below frames collect (aref shifts (mod i (length shifts))))))))))

(defun define-edge-synth (name type-name width)
  "Defines the internal synthdef NAME: EDGE-OPS on TYPE-NAME, WIDTH channels
wide, on the channels of EDGE-INPUTS, WIDTH inputs each. Every value is read
through Z1, so that all of it is one :per-sample region of WIDTH channels;
for WIDTH 1 it isn't, so that every operation is in a :vector region."
  (let ((type (int-type type-name))
        (next 0))
    (flet ((in ()
             (prog1 (if (= width 1)
                        `(%input ,next)
                        `(list ,@(loop for c below width collect `(%input ,(+ next c)))))
               (incf next width))))
      (flet ((integer-in ()
               (if (= 64 (second type))
                   `(logior (ash (,type-name ,(in)) 32) (,type-name ,(in)))
                   `(,type-name ,(in)))))
        (let* ((a (integer-in)) (b (integer-in)) (x (in)) (n `(i32 ,(in)))
               (bus 0))
          (nami::define-synthdef name '()
            (loop for (nil form result-type) in (edge-ops type-name a b x n)
                  for value = (if (= width 1) form `(z1 ,form))
                  append (loop for f in (edge-outputs result-type value)
                               collect `(out ,(prog1 bus (incf bus width)) ,f)))
            :internal t))))))

(defun edge-outputs (result-type value)
  "The output forms of the form VALUE, or, when it is an integer or a double,
the outputs' values: two for a 64-bit integer, its lower 32 bits and the rest."
  (if (consp value)
      (cond ((eq result-type 'f64) (list value))
            ((= 64 (second (int-type result-type)))
             (list `(f64 (logand ,value #xFFFFFFFF)) `(f64 (ash ,value -32))))
            (t (list `(f64 ,value))))
      (cond ((eq result-type 'f64) (list value))
            ((= 64 (second (int-type result-type)))
             (list (coerce (ldb (byte 32 0) value) 'double-float) (coerce (ash value -32) 'double-float)))
            (t (list (coerce value 'double-float))))))

(defun edge-expected (type-name pairs)
  "The outputs of DEFINE-EDGE-SYNTH's one-channel synth on PAIRS: (name .
samples) each."
  (let* ((type (int-type type-name))
         (floats (coerce (edge-floats type) 'vector))
         (shifts (coerce (edge-shifts (second type)) 'vector))
         (frames (length pairs)))
    (loop for (name nil result-type reference) in (edge-ops type-name nil nil nil nil)
          append (let ((channels (loop repeat (length (edge-outputs result-type 0))
                                       collect (make-array frames :element-type 'double-float))))
                   (loop for (a . b) in pairs
                         for i from 0
                         for value = (funcall reference a b (aref floats (mod i (length floats)))
                                              (aref shifts (mod i (length shifts))))
                         do (loop for v in (edge-outputs result-type value)
                                  for channel in channels
                                  do (setf (aref channel i) v)))
                   (mapcar (lambda (c) (cons name c)) channels)))))

(define-test int-simd-edges
  (at::with-scratch-synthdef-cache (cache)
    (let ((widths '(1 2 3 4 8)))
      (prebuild-simd-and-scalar
       (loop for (type-name) in *int-types*
             append (loop for width in widths
                          for name = (numbered-name 'int-edges type-name width)
                          do (define-edge-synth name type-name width)
                          collect name))
       :split t)
      (dolist (type *int-types*)
        (let* ((type-name (first type))
               (pairs (edge-pairs type 600))
               (frames (length pairs))
               (inputs (edge-inputs type pairs))
               (expected (edge-expected type-name pairs)))
          (flet ((rotated (channel c)
                   ;; Channel C starts 97 C frames in, so the lanes differ.
                   (let ((shift (mod (* 97 c) frames)))
                     (concatenate '(simple-array double-float (*))
                                  (subseq channel shift) (subseq channel 0 shift)))))
            (dolist (width widths)
              (let* ((name (numbered-name 'int-edges type-name width))
                     (wide-inputs (loop for channel in inputs
                                        append (loop for c below width collect (rotated channel c))))
                     (late (if (= width 1) 0 1)) ; z1's sample
                     (simd (am:run-synthdef name :frames frames :inputs wide-inputs :simd t))
                     (scalar (am:run-synthdef name :frames frames :inputs wide-inputs :simd nil)))
                (is equal (list (list (if (= width 1) :vector :per-sample) width))
                    (mapcar (lambda (r) (list (getf r :kind) (getf r :width)))
                            (nami:synthdef-regions name))
                    "~A width ~D: regions" type-name width)
                (is = (* width (length expected)) (length simd))
                (is = (length scalar) (length simd))
                (loop for (op . samples) in expected
                      do (false (loop for c below width
                                      for want = (rotated samples c)
                                      for got-simd = (pop simd)
                                      for got-scalar = (pop scalar)
                                      append (edge-mismatches c got-simd got-scalar want late))
                                "~A width ~D ~A" type-name width op))))))))))

(defun edge-mismatches (channel simd scalar want late)
  "Where channel CHANNEL of the SIMD run differs from the SCALAR one, and either
from the reference WANT, LATE samples before: (channel what frame got want)
each, at the first such frame."
  (flet ((differ (what got want late)
           (loop for i from late below (length got)
                 for w = (aref want (- i late))
                 unless (= (f64-bits (aref got i)) (f64-bits w))
                   return (list (list channel what i (aref got i) w)))))
    (append (differ "SIMD against scalar" simd scalar 0)
            (differ "SIMD against the reference" simd want late)
            (differ "scalar against the reference" scalar want late))))

;;; The other two places where integer code is SIMD: a runtime loop, across
;;; its iterations, and a local-feedback's chunks, across time.

(define-test int-simd-loops-and-chunks
  (at::with-scratch-synthdef-cache (cache)
    (let* ((type (int-type 'i32))
           (pairs (edge-pairs type 600))
           (frames (length pairs))
           (inputs (edge-inputs type pairs))
           (ops '(("/" (/ a b)) ("mod" (mod a b)) ("rem" (rem a b)) ("ash 3" (ash a 3)) ("ash -3" (ash a -3))
                  ("f64 to i32" (i32 x)) ("i32 to u8" (u8 a))))
           (names '(int-loops int-chunks)))
      (flet ((outs (wrap)
               ;; Each op, where WRAP puts it and binds A, B and X (from
               ;; inputs 0, 1 and 2).
               (loop for (nil form) in ops
                     for bus from 0
                     collect `(out ,bus ,(funcall wrap `(f64 ,form))))))
        ;; Up to 11 iterations: groups of four and a rest.
        (nami::define-synthdef 'int-loops '((n 11))
          (outs (lambda (form)
                  `(loop for k below n :max 11
                         sum (let ((a (i32 (- (%input 0) k))) (b (i32 (+ (%input 1) k))) (x (* (%input 2) (+ k 1))))
                               ,form))))
          :internal t)
        (nami::define-synthdef 'int-chunks '()
          (outs (lambda (form)
                  `(local-feedback (y :delay 37)
                     (let ((a (i32 (+ (%input 0) y))) (b (i32 (%input 1))) (x (+ (%input 2) y)))
                       (+ (* 1/2 y) ,form)))))
          :internal t))
      (true (find :chunked (nami:synthdef-regions 'int-chunks) :key (lambda (r) (getf r :kind))))
      (dolist (name names)
        (dolist (helper '("div_i32x4(" "mod_i32x4(" "rem_i32x4(" "cvt_i32x4(" "simd_shl(" "simd_shr("))
          (true (search helper (at::proc-text (at::emitted-source name) "segment"))
                "~A: no ~A in its SIMD code" name helper)))
      (prebuild-simd-and-scalar names)
      (dolist (name names)
        (flet ((run (simd)
                 (am:run-synthdef name :frames frames :inputs (subseq inputs 0 3) :simd simd
                                       :events (when (eq name 'int-loops)
                                                 (loop for n in '(8 3 5 0 11)
                                                       for frame from 100 by 100
                                                       collect `(,frame :n ,n))))))
          (loop for simd in (run t)
                for scalar in (run nil)
                for (op) in ops
                do (true (find-if-not #'zerop scalar) "~A ~A: silent" name op)
                   (check-bit-equal simd scalar (format nil "~A ~A" name op))))))))

;;; What the bits need not show: a conversion from f64 to an integer that
;;; doesn't fit is undefined in LLVM, yet can come out right by luck (MIN / -1
;;; does on arm64). So the text of the vector helpers is checked: every such
;;; conversion is of a value that fits, or of a quotient by neither 0 nor -1.

(define-test int-simd-guards
  (loop for (type-name bits signed) in *int-types*
        for element = (nami::element-named type-name)
        do (dolist (lanes '(2 4))
             (flet ((check (name conversion &rest others)
                      (let* ((helper (nami::integer-helper-name name element lanes))
                             (text (at::proc-text
                                    (format nil "~%~A"
                                            (with-output-to-string (s)
                                              (nami::emit-integer-helpers s (list element)
                                                                          (list (list name element lanes)))))
                                    helper)))
                        (true text "no ~A" helper)
                        (is = 1 (at::count-of (format nil ":= cast(~A)" (nami::vector-type element lanes)) text)
                            "~A" helper)
                        (dolist (line (cons conversion others))
                          (true (search line text) "~A: no ~S in ~A" helper line text)))))
               (let ((type (nami::vector-type element lanes))
                     (floats (nami::vector-type :f64 lanes)))
                 (check "cvt"
                        (format nil "cast(~A)intrinsics.simd_select(high | low | nan, ~A(0), x)" type floats)
                        (format nil "high := intrinsics.simd_lanes_ge(x, ~A(~A))" floats
                                (nami::odin-f64 (coerce (1+ (type-max (int-type type-name))) 'double-float)))
                        (format nil "low := intrinsics.simd_lanes_lt(x, ~A(~A))" floats
                                (nami::odin-f64 (coerce (type-min (int-type type-name)) 'double-float)))
                        "nan := intrinsics.simd_lanes_ne(x, x)")
                 (when (<= bits 32)
                   (dolist (name '("div" "rem" "mod"))
                     (apply #'check name
                            (format nil "cast(~A)((cast(~A)a) / (cast(~A)d))" type floats floats)
                            (format nil "zero := intrinsics.simd_lanes_eq(b, ~A(0))" type)
                            (format nil "d := intrinsics.simd_select(zero~:[~; | minus~], ~A(1), b)" signed type)
                            (when signed
                              (list (format nil "minus := intrinsics.simd_lanes_eq(b, ~A(-1))" type)))))))))))

;;; A signed value converted to a wider unsigned type keeps its sign
;;; extension. Each conversion is its own synth, of the sum of A and B:
;;; directly, through i64, and through arithmetic. In SIMD code it is a vector
;;; operation. INT-SIGNED-TO-UNSIGNED-LANES has the shape in which LLVM 20's
;;; SLP vectoriser, given the plain conversion instead of opaque_<type>'s,
;;; converts the narrow signed lanes to f64 as unsigned and drops the
;;; extension (i8 to u32, i8 to u64 and i16 to u64; LLVM 22 does not): the
;;; lanes of a vector converted one by one, in scalar code, then a vector again.

(defun signed-to-unsigned-op (source target form)
  "The *INT-OPS* entry converting (+ a b) of SOURCE to TARGET in FORM
(:direct, :via-i64 or :plus-1), as an f64."
  (list (format nil "~(~A~) to ~(~A~) ~(~A~)" source target form)
        (lambda (a b n ty)
          (declare (ignore n ty))
          (let ((x `(+ ,a ,b)))
            `(f64 ,(ecase form
                     (:direct `(,target ,x))
                     (:via-i64 `(,target (i64 ,x)))
                     (:plus-1 `(+ (,target ,x) 1))))))
        (lambda (a b n type fa fb)
          (declare (ignore n fa fb))
          (coerce (ref-wrap (int-type target)
                            (+ (ref-wrap type (+ a b)) (if (eq form :plus-1) 1 0)))
                  'double-float))
        :f64))

(defun signed-to-unsigned-cases ()
  "Every widening from a signed to an unsigned type, in every form of
SIGNED-TO-UNSIGNED-OP: (source target form) each."
  (loop for (source . targets) in '((i8 u16 u32 u64) (i16 u32 u64) (i32 u64))
        append (loop for target in targets
                     append (loop for form in '(:direct :via-i64 :plus-1)
                                  collect (list source target form)))))

(define-test int-signed-to-unsigned
  (at::with-scratch-synthdef-cache (cache)
    (let* ((n (length (int-test-values)))
           (frames (* n n))
           (inputs (pair-inputs frames))
           (cases (signed-to-unsigned-cases)))
      (prebuild-simd-and-scalar
       (loop for (source target form) in cases
             for name = (numbered-name 'int-convert source target form)
             do (let ((*int-ops* (list (signed-to-unsigned-op source target form))))
                  (define-int-synth name source))
             collect name))
      (loop for (source target form) in cases
            do (let ((*int-ops* (list (signed-to-unsigned-op source target form))))
                 (dolist (simd '(t nil))
                   (let ((got (first (am:run-synthdef (numbered-name 'int-convert source target form)
                                                      :frames frames :simd simd
                                                      ;; A and B only.
                                                      :inputs (subseq inputs 0 2))))
                         (want (first (int-expected source inputs frames))))
                     (let ((m (first-mismatch got want)))
                       (false m "~A~:[ scalar~; SIMD~]: frame ~D (a ~A, b ~A) got ~A want ~A"
                              (first (first *int-ops*)) simd (first m)
                              (and m (aref (first inputs) (first m)))
                              (and m (aref (second inputs) (first m)))
                              (second m) (third m))))))))))

;;; The conversions are those of single channels, so they are scalar code.

(define-test int-signed-to-unsigned-lanes
  (at::with-scratch-synthdef-cache (cache)
    (let* ((n (length (int-test-values)))
           (frames (* n n))
           (per-channel (loop for c below 4 collect (pair-inputs frames :rotate (* 97 c))))
           (inputs (append (mapcar #'first per-channel) (mapcar #'second per-channel)))
           (cases (signed-to-unsigned-cases)))
      (flet ((name (case) (apply #'numbered-name 'int-lanes case)))
        (prebuild-simd-and-scalar
         (loop for case in cases
               for (source target form) = case
               do (flet ((in (k) `(,source (list ,@(loop for c below 4 collect `(%input ,(+ k c))))))
                         (converted (x)
                           (second (funcall (second (signed-to-unsigned-op source target form)) x 0 nil nil))))
                    (nami::define-synthdef (name case) '()
                      ;; Channels 0 to 3: each lane converted to unsigned and
                      ;; to f64 by itself. 4 to 7: to unsigned as a vector.
                      `((out 0 (let ((v (+ ,(in 0) ,(in 4))))
                                 (z1 (list ,@(loop for c below 4 collect `(f64 ,(converted `(chan v ,c))))))))
                        (out 4 (let ((w ,(converted `(+ ,(in 0) ,(in 4)))))
                                 (z1 (list ,@(loop for c below 4 collect `(f64 (chan w ,c))))))))
                      :internal t))
               collect (name case)))
        (loop for case in cases
              for *int-ops* = (list (apply #'signed-to-unsigned-op case))
              do (dolist (simd '(t nil))
                   (loop for got in (am:run-synthdef (name case) :frames frames :inputs inputs :simd simd)
                         for channel-inputs in (append per-channel per-channel)
                         for c from 0
                         do (let ((want (first (int-expected (first case) channel-inputs frames))))
                              ;; z1 is a sample late.
                              (false (loop for i from 1 below frames
                                           unless (= (f64-bits (aref got i)) (f64-bits (aref want (1- i))))
                                             return (list i (aref got i) (aref want (1- i))))
                                     "~A~:[ scalar~; SIMD~] channel ~D"
                                     (first (first *int-ops*)) simd c)))))))))

;;; Integer state in a defugen.

(define-test int-counter
  (at::with-scratch-synthdef-cache (cache)
    (unwind-protect
         (let ((want (make-array 48000 :element-type 'double-float)))
           (dotimes (n 48000)
             (setf (aref want n)
                   (/ (coerce (logand (* n (logand (ash n -8) 42)) 255) 'double-float) 128d0)))
           (nami::register-ugen 'int-bytebeat '()
                                '((state (n 0 :type i64))
                                  (let ((y (/ (f64 (logand (* n (logand (ash n -8) 42)) 255)) 128d0)))
                                    (setf n (+ n 1))
                                    y)))
           (nami::define-synthdef 'int-counter '() '((out 0 (int-bytebeat))))
           (false (first-mismatch (first (am:run-synthdef 'int-counter :frames 48000)) want))
           ;; (sample-time) in place of the counter: the same samples.
           (nami::register-ugen 'int-bytebeat '()
                                '((let ((n (sample-time)))
                                    (/ (f64 (logand (* n (logand (ash n -8) 42)) 255)) 128d0))))
           (nami::define-synthdef 'int-counter '() '((out 0 (int-bytebeat))))
           (dolist (simd '(t nil))
             (false (first-mismatch (first (am:run-synthdef 'int-counter :frames 48000 :simd simd)) want)
                    "with (sample-time), ~:[scalar~;SIMD~]" simd)))
      (remhash "INT-BYTEBEAT" nami::*ugens*))))

;;; Time values (spec, "Time inside synths"): (sample-time), (session-seconds)
;;; and (node-elapsed).

(defun elapsed-reference (frames start-frame frac &optional divisor)
  "FRAMES samples of (node-elapsed :samples) for a node started at frame
START-FRAME + FRAC of the run: 0 before it and at its first sample, where the
exact answer is at most 0; divided by DIVISOR when given."
  (let ((want (make-array frames :element-type 'double-float :initial-element 0d0)))
    (loop for i from start-frame below frames
          do (let ((x (max 0d0 (- (float (- i start-frame) 1d0) (float frac 1d0)))))
               (setf (aref want i) (if divisor (/ x divisor) x))))
    want))

(define-test time-values
  (at::with-scratch-synthdef-cache (cache)
    (destructuring-bind (elapsed counters) (at::define-time-value-synthdefs)
      ;; A node started at sample 1000.25: 0 at 1000, where the exact answer
      ;; is -0.25; then 0.75, 1.75.
      (destructuring-bind (samples seconds)
          (am:run-synthdef elapsed :frames 3 :sample-time 1000 :start-offset 1/4)
        (is equalp #(0d0 0.75d0 1.75d0) samples)
        (is equalp (vector 0d0 (/ 0.75d0 48000d0) (/ 1.75d0 48000d0)) seconds))
      (destructuring-bind (seconds samples)
          (am:run-synthdef counters :frames 3 :sample-time 1000 :start-offset 1/4)
        (is = (/ 1001d0 48000d0) (aref seconds 1))
        (is equalp #(1000d0 1001d0 1002d0) samples))
      ;; The harness from sample 0, and the engine offline: the same bits.
      (let ((from-0 (loop for name in (list elapsed counters)
                          append (am:run-synthdef name :frames 1100 :start-offset 4001/4)))
            (engine (loop for name in (list elapsed counters)
                          append (at::render-time-values name 1100 4001/4))))
        (false (first-mismatch (first from-0) (elapsed-reference 1100 1000 0.25d0)))
        (false (first-mismatch (second from-0) (elapsed-reference 1100 1000 0.25d0 48000d0)))
        (is = 4 (length engine))
        (loop for got in from-0
              for want in engine
              for c from 0
              do (check-bit-equal got want (format nil "harness against engine, output ~D" c)))))))

(define-test time-values-late
  (at::with-scratch-synthdef-cache (cache)
    (destructuring-bind (elapsed counters) (at::define-time-value-synthdefs)
      ;; 2^53 + 1 is no double: the counters are subtracted as integers.
      (dolist (n0 (list (+ (expt 10 9) 1) (+ (expt 2 53) 1)))
        (let ((seconds (first (am:run-synthdef counters :frames 1000 :sample-time n0)))
              (want (make-array 1000 :element-type 'double-float)))
          (dotimes (i 1000)
            (setf (aref want i) (/ (float (+ n0 i) 1d0) 48000d0)))
          (false (first-mismatch seconds want) "(session-seconds) from ~D" n0))
        (let ((samples (first (am:run-synthdef elapsed :frames 1000 :sample-time n0))))
          (is equalp #(0d0 1d0 2d0) (subseq samples 0 3))
          (false (first-mismatch samples (elapsed-reference 1000 0 0)) "(node-elapsed) from ~D" n0))
        (false (first-mismatch (first (am:run-synthdef elapsed :frames 1000 :sample-time n0
                                                               :start-offset 1001/8))
                               (elapsed-reference 1000 125 0.125d0))
               "(node-elapsed) from ~D + 125.125" n0)))))

(defun call-with-time-value-library (name block-size function)
  (let ((lib (am:open-synthdef-library (nami:build-synthdef name :block-size block-size)
                                       :block-size block-size)))
    (unwind-protect (funcall function lib)
      (am:close-synthdef-library lib))))

(define-test node-elapsed-restart
  (at::with-scratch-synthdef-cache (cache)
    (call-with-time-value-library
     (first (at::define-time-value-synthdefs)) 64
     (lambda (lib)
       (am:with-synthdef-instance (inst lib)
         (am:start-synthdef-instance inst :start-offset 3/2)
         (true (am:state-equals-image-p inst) "start changed the state")
         (false (first-mismatch (first (am:render-synthdef-instance inst :frames 100))
                                (elapsed-reference 100 1 0.5d0)))
         ;; The next call continues.
         (is = 98.5d0 (aref (first (am:render-synthdef-instance inst :frames 100)) 0))
         (false (am:state-equals-image-p inst) "the start is not in the state")
         (am:reset-synthdef-instance inst)
         (true (am:state-equals-image-p inst) "reset did not clear the start")
         ;; Started again, elsewhere on the timeline: from 0.
         (am:start-synthdef-instance inst :sample-time 7000 :start-offset 41/4)
         (false (first-mismatch (first (am:render-synthdef-instance inst :frames 100))
                                (elapsed-reference 100 10 0.25d0))))))))

(define-test node-elapsed-blocks
  ;; The start is in the middle of a block of 64 and of 512.
  (at::with-scratch-synthdef-cache (cache)
    (let ((name (first (at::define-time-value-synthdefs))))
      (dolist (block-size '(1 64 512))
        (destructuring-bind (samples seconds)
            (am:run-synthdef name :frames 2048 :block-size block-size :sample-time 12345
                                  :start-offset 2801/4)
          (false (first-mismatch samples (elapsed-reference 2048 700 0.25d0))
                 "samples, block size ~D" block-size)
          (false (first-mismatch seconds (elapsed-reference 2048 700 0.25d0 48000d0))
                 "seconds, block size ~D" block-size))))))

(define-test time-values-simd
  ;; Each kind of region reads the three values: SIMD across channels, four
  ;; samples at a time, and in a local-feedback's chunks. The start and the
  ;; events are off the multiples of 4.
  (with-narrow-simd
    (at::with-scratch-ugens (time-simd-delayed)
      (eval '(nami:defugen time-simd-delayed (g)
              (delay-n (fb (y)
                         (+ (* 1/2 y) (* (list 1 2 3 4 5 6) g (node-elapsed :samples))
                            (session-seconds)
                            (f64 (logand (sample-time) 7))))
                       1/1000 :max 1/500)))
      (loop for (kind width body vectors) in
            `(,@(loop for width in '(2 3 4 5)
                      collect `(:per-sample ,width
                                (fb (y)
                                  (+ (* 1/2 y)
                                     (* (list ,@(loop for c from 1 to width collect c))
                                        g (node-elapsed :samples))
                                     (session-seconds)
                                     (f64 (rem (sample-time) (list ,@(loop for c from 3 repeat width
                                                                           collect `(i64 ,c)))))))))
              ;; The values beside a delay line, which is scalar code, and a vector
              ;; inside one channel, which makes the rest of the region SIMD (forced: it
              ;; is narrower than 32).
              (:per-sample 6 (time-simd-delayed g) :simd)
              (:vector 2 (+ (sin (* g (list 100 200) (node-elapsed)))
                            (session-seconds)
                            (f64 (logand (sample-time) 7))
                            (node-elapsed :samples)))
              (:chunked 2 (local-feedback (y :delay 37)
                            (+ (* 1/2 y) (* (list 1 g) (node-elapsed)) (session-seconds)
                               (f64 (logand (sample-time) 7))))))
            do (nami::define-synthdef 'time-simd '((g 1/2)) `((out 0 ,body)))
               (is equal (list (list kind width))
                   (mapcar (lambda (r) (list (getf r :kind) (getf r :width)))
                           (nami:synthdef-regions 'time-simd)))
               (when vectors
                 (true (built-vector-state-p 'time-simd 64) "width ~D: no vectors" width))
               (flet ((run (simd)
                        (am:run-synthdef 'time-simd :frames 1000 :simd simd :sample-time 1000001
                                                    :start-offset 181/4
                                                    :events '((99 :g 3/4) (514 :g 1/3)))))
                 (let ((simd (run t))
                       (scalar (run nil)))
                   (is = width (length simd))
                   (loop for a in simd
                         for b in scalar
                         for c from 0
                         do (true (/= 0 (aref b 999)))
                            (check-bit-equal a b (format nil "~(~A~), width ~D, channel ~D"
                                                         kind width c)))))))))

(define-test time-values-in-ugens-and-loops
  (at::with-scratch-synthdef-cache (cache)
    (unwind-protect
         (progn
           (nami::register-ugen 'time-ramp '(rate) '((* rate (node-elapsed :samples))))
           (nami::define-synthdef 'time-nested '()
             '((out 0 (time-ramp (list 2 3)))
               (out 2 (loop for k below 4 sum (* k (sample-time))))))
           (dolist (simd '(t nil))
             (destructuring-bind (a b c)
                 (am:run-synthdef 'time-nested :frames 9 :sample-time 50 :start-offset 1/2 :simd simd)
               (dotimes (i 9)
                 (let ((elapsed (max 0d0 (- i 0.5d0))))
                   (is = (* 2 elapsed) (aref a i))
                   (is = (* 3 elapsed) (aref b i))
                   (is = (* 6 (+ 50 i)) (aref c i)))))))
      (remhash "TIME-RAMP" nami::*ugens*))))

(define-test time-value-ir
  (nami::define-synthdef 'time-ir '()
    '((out 0 (list (sample-time) (sample-time) (node-elapsed) (node-elapsed :seconds)))))
  ;; One node each, sample rate; the seconds are the samples over the rate.
  (let ((ir (nami:synthdef-ir 'time-ir)))
    (is = 1 (count :sample-time ir :key #'second))
    (is = 1 (count :node-elapsed ir :key #'second))
    (is = 1 (count :/ ir :key #'second))
    (is equal '(:i64) (ir-elements 'time-ir :sample-time))
    (is equal '(:f64) (ir-elements 'time-ir :node-elapsed))
    (let ((rates (nami::node-rate-classes ir)))
      (dolist (node ir)
        (when (member (second node) '(:sample-time :node-elapsed))
          (is eq :sample (aref rates (first node)))))))
  (let ((dot (with-output-to-string (s) (nami:synthdef-graphviz 'time-ir s))))
    (true (search ":SAMPLE-TIME\\nw1 sample" dot) "~A" dot)
    (true (search ":NODE-ELAPSED\\nw1 sample" dot) "~A" dot))
  ;; The ranges: the counter is an i64 from 0.
  (is equal (list 0d0 (expt 2d0 63) nil)
      (multiple-value-list (nami:synthdef-value-range 'time-ir '(sample-time))))
  (is equal (list 0d0 (expt 2d0 63) nil)
      (multiple-value-list (nami:synthdef-value-range 'time-ir '(node-elapsed :samples))))
  ;; Only a synthdef that reads (node-elapsed) keeps its start.
  (flet ((source (form)
           (nami::define-synthdef 'time-ir '() `((out 0 ,form)))
           (at::emitted-source (quote time-ir))))
    (true (search "start_sample" (source '(node-elapsed))))
    (false (search "start_sample" (source '(session-seconds))))))

(define-test time-value-errors
  (flet ((check (form &rest parts)
           (let ((m (compile-message '() `((out 0 ,form)))))
             (true m "no error for ~S" form)
             (dolist (p parts)
               (true (and m (search p m)) "~S: ~S does not mention ~S" form m p)))))
    ;; Beats and bars come with the clocks.
    (check '(node-elapsed :beats) ":BEATS" "plan 5")
    (check '(node-elapsed :bars) ":BARS" "plan 5")
    (check '(node-elapsed :bars :clock :main) ":BARS" "plan 5")
    (check '(node-elapsed :minutes) ":MINUTES" ":SECONDS" ":SAMPLES")
    (check '(node-elapsed :samples 1) "NODE-ELAPSED" "1 argument")
    (check '(sample-time 1) "SAMPLE-TIME" "0 arguments")
    (check '(session-seconds 1) "SESSION-SECONDS" "0 arguments")
    ;; Known only as the synth runs.
    (check '(if (> (sample-time) 5) 1 2) "(SAMPLE-TIME)" "SELECT"))
  ;; No ugen can take the names.
  (dolist (name '(sample-time session-seconds node-elapsed))
    (fail (nami::register-ugen name '() '(1d0))))
  ;; A state variable starts at a constant or init-rate value.
  (dolist (init '((sample-time) (session-seconds) (node-elapsed) (+ 1 (node-elapsed))))
    (fail (nami::register-ugen 'time-state '() `((state (s ,init)) s)) 'nami:synth-compile-error)))

(define-test int-state
  (at::with-scratch-synthdef-cache (cache)
    (unwind-protect
         (progn
           ;; A 17-bit Fibonacci LFSR, taps 17 and 14.
           (nami::register-ugen 'int-lfsr '()
                                '((state (s 1 :type u32))
                                  (let ((y (f64 s)))
                                    (setf s (wrap-bits (logior (ash s 1)
                                                               (logand (logxor (ash s -16) (ash s -13)) 1))
                                                       17))
                                    y)))
           (nami::define-synthdef 'int-state '() '((out 0 (int-lfsr))))
           (let* ((period (1- (expt 2 17)))
                  (frames (+ (expt 2 17) 16))
                  (got (first (am:run-synthdef 'int-state :frames frames)))
                  (want (make-array frames :element-type 'double-float)))
             (let ((s 1))
               (dotimes (i frames)
                 (setf (aref want i) (coerce s 'double-float)
                       s (ldb (byte 17 0) (logior (ash s 1)
                                                 (logand (logxor (ash s -16) (ash s -13)) 1))))))
             (false (first-mismatch got want))
             ;; Period 2^17 - 1: every state once, then again.
             ;; Keyed by integers: whole doubles hash to few values, and the
             ;; table takes seconds to fill.
             (let ((seen (make-hash-table)))
               (true (every (lambda (x) (= x (round x))) got) "a state is not a whole number")
               (dotimes (i period)
                 (setf (gethash (round (aref got i)) seen) t))
               (is = period (hash-table-count seen)))
             (true (loop for i below 16 always (= (aref got i) (aref got (+ i period)))))))
      (remhash "INT-LFSR" nami::*ugens*))))

;;; Integer state across channels: a ugen with i64 and u8 state variables
;;; called on 2, 3 and 4 channels (SIMD across channels) against its
;;; reference, SIMD and scalar.

(define-test int-state-simd
  (at::with-scratch-synthdef-cache (cache)
    (unwind-protect
         (progn
           (nami::register-ugen 'int-acc '(step)
                                '((state (n 0 :type i64) (m 7 :type u8))
                                  (let ((y (+ (f64 (logand n 1023)) (f64 m))))
                                    (setf n (+ n (i64 step)))
                                    (setf m (* m 3))
                                    y)))
           (dolist (width '(2 3 4))
             (nami::define-synthdef 'int-state-simd '()
               `((out 0 (int-acc (list ,@(loop for c from 1 to width collect (* c 1000)))))))
             (true (find-if (lambda (r) (and (eq (getf r :kind) :per-sample) (= (getf r :width) width)))
                            (nami:synthdef-regions 'int-state-simd))
                   "width ~D: no SIMD region" width)
             (dolist (simd '(t nil))
               (let ((outs (am:run-synthdef 'int-state-simd :frames 3000 :simd simd)))
                 (is = width (length outs))
                 (loop for got in outs
                       for c from 1
                       do (let ((want (make-array 3000 :element-type 'double-float))
                                (n 0) (m 7))
                            (dotimes (i 3000)
                              (setf (aref want i) (+ (coerce (logand n 1023) 'double-float)
                                                     (coerce m 'double-float))
                                    n (+ n (* c 1000))
                                    m (ldb (byte 8 0) (* m 3))))
                            (false (first-mismatch got want)
                                   "width ~D~:[ scalar~; SIMD~] channel ~D" width simd c)))))))
      (remhash "INT-ACC" nami::*ugens*))))

;;; f64 synthdefs are unchanged: their graph IR (with the ugen fingerprints
;;; the hash covers) and their emitted source, with *COMPILER-VERSION* bound
;;; to the version before numeric types, are those recorded with that
;;; compiler (0.17.0), with and without SIMD. Only the version changes their
;;; hash; identical source gives identical output bits.

(defun define-f64-pin-synthdefs ()
  "Defines the f64 synthdefs whose IR and emitted source F64-UNCHANGED pins;
returns their names."
  (at::define-test-tone)
  (nami::define-synthdef 'pin-fb-stereo '()
    '((out 0 (fb (y) (+ (* 0.5d0 y) (list (%input 0) (%input 1))))))
    :internal t)
  (nami::define-synthdef 'pin-splay '((freq 220d0))
    '((out 0 (splay (list (lf-saw freq) (sin-osc freq) (lf-pulse freq))))))
  (nami::define-synthdef 'pin-vector '((k 0.25d0))
    '((out 0 (let ((x (%input 0)))
               (select (< x 0d0)
                       (min x (abs (sin x)))
                       (max (sqrt x) (- (floor (* k x)) (/ x 3d0) (/ x))))))
      (out 1 (z1 (exp (cos (log (tan (%input 1))))))))
    :internal t)
  (nami::define-synthdef 'pin-wide '((cutoff 1000d0))
    '((out 0 (lpf (list (%input 0) (%input 1) (%input 2) (%input 3) (%input 4)) cutoff 0.7d0))
      (out 5 (mix (hpf (list (%input 0) (%input 1) (%input 2)) (list 200d0 300d0 400d0))))
      (out 6 (bpf (onepole (%input 0) 300d0) 900d0 2d0)))
    :internal t)
  (let ((wrappers (loop for u in '(lf-saw sin-osc lf-pulse lpf hpf bpf onepole)
                        collect (nami::define-ugen-test-synthdef u)
                        collect (nami::define-ugen-test-synthdef u :width 3))))
    (nami-engine/contract-tests::prebuild-synthdefs wrappers)
    (append '(at::test-tone pin-fb-stereo pin-splay pin-vector pin-wide)
            (mapcar #'nami::%synthdef-name wrappers))))

(defun f64-ir-digest (ir fingerprints)
  (nami::sha-256-hex
   (with-standard-io-syntax
     (let ((*print-readably* nil))
       (prin1-to-string (list :ir ir :ugens fingerprints))))))

(defun source-before-image-size (name)
  "Synthdef NAME's emitted source without the line of its descriptor that synth
ABI v6 added (plan 3b4 Task 3), Synth_Desc.image_size, which must be there once.
The pinned digests, recorded before it, are of this: nothing else changed."
  (let* ((source (at::emitted-source name))
         (line (format nil "	image_size    = size_of(State),~%"))
         (at (search line source)))
    (unless (and at (null (search line source :start2 (1+ at))))
      (error "The emitted code should have this once:~%~A" line))
    (concatenate 'string (subseq source 0 at) (subseq source (+ at (length line))))))

(defun f64-pin (name)
  "(name ir-digest source-digest-simd source-digest-scalar): SHA-256 of the
printed IR and ugen fingerprints of synthdef NAME, as the hash input prints
them, and of its emitted source (SOURCE-BEFORE-IMAGE-SIZE) with
*COMPILER-VERSION* \"0.17.0\", with and without SIMD."
  (flet ((source (simd)
           (let ((nami:*compiler-version* "0.17.0")
                 (nami:*simd* simd))
             (nami::sha-256-hex (source-before-image-size name)))))
    (list (symbol-name name)
          (f64-ir-digest (nami:synthdef-ir name)
                         (nami::%synthdef-ugen-fingerprints (nami::find-synthdef name)))
          (source t)
          (source nil))))

(defparameter *f64-pins*
  '(("TEST-TONE" "27ab26ecff38dde9b79e0c437ce5617c710c8fe511965007fbaf817bbf2ff182"
     "dc80aa0519d1091fe860a58e49ec153b9c382485c23b60d9a1d4513b5d38c580"
     "dc80aa0519d1091fe860a58e49ec153b9c382485c23b60d9a1d4513b5d38c580")
    ("PIN-FB-STEREO" "dde25adad787b903d8b43dad6d8856b013957f6201cbccb4c0b2b63a5e42c6e2"
     "f7450c10f861962d5425a564032a8a0a1f5c8c531270cd28ff70500c0ed8faf1"
     "158f687b4ca52d64f94cca5fbad2b6a3380eee22a50cccf0b6a32c7e35be374a")
    ("PIN-SPLAY" "c4c14a27e03f883f61c91c7200d15606f35d7c2070e547f798ee1aa61f5026f2"
     "40eb2be66f2803ec0a4e2b8e02b714bc6c0f2246a5c1fa9152815c08b1c2c77e"
     "8fe38fe0e4b592ad99e0c137c86b257b73d911baa59da1b831dc25f9d983aaa5")
    ("PIN-VECTOR" "248949557624113beba8c52a45c6685326e91e88db8449ad70d19c78c0450e9d"
     "f99f20d497ef2f6e2c5da147ddd47eb354e943fa4fd74eb938a6e33b28bd39a7"
     "9a9d7717fc115f95bac88145c86ff823d868f8b0fe42072e3a5eef15e12aae7b")
    ("PIN-WIDE" "795bea37d4abbb163a7b9044a6f51c26ec2bf9fa781fff2e6c8342f4178f36d5"
     "dc83eb884f40b1717282d1ee5fa55c0cb9effee4f0ba556c0ca14e60aaa7a17a"
     "828d7ff131e14998bd374c7f82d2971e6382feb4aeef842526461d7a34d84484")
    ("UGEN-TEST/LF-SAW" "158941114dc940cfc60d2704c0fcbf79bd43fe205a1518bdb1ace249c45f0edb"
     "4673afec0c86536cff130d6e0ec053e9244f00249e21ca42d5094d63737e7931"
     "4673afec0c86536cff130d6e0ec053e9244f00249e21ca42d5094d63737e7931")
    ("UGEN-TEST/LF-SAW/3" "77e2a192e59791ce5674c8ecf9e06a4bfc27cdcd1e813a89f808222e32212255"
     "64d8f60d4f924f8d7019c01f4da3ac23a9c1aae650d09e7f8a36a22f5cd2063f"
     "557702c5d8d92e2a8d5b9b335f3258bbfa84ec6a858b696dd413a877ed635ecd")
    ("UGEN-TEST/SIN-OSC" "a738e54ceccba3a74bea7b01a1097810eee8fae8720ff636697464843cb62bae"
     "18da35eb339fc48853429b1733ed333bd63f50739933f5abe412c2b47d5cf538"
     "18da35eb339fc48853429b1733ed333bd63f50739933f5abe412c2b47d5cf538")
    ("UGEN-TEST/SIN-OSC/3" "80f06a9d6e05743cd1e83952d75cb938bb6cd0327d7afa3c98eeec3f50d4b9ec"
     "141308c18109585905f66aca7a1208c193873f1c09e7d6d033c4816a72fdc27f"
     "cb6acf41871d93ca65c921565efb9ddcd49fc02596842959264c4d42107466de")
    ("UGEN-TEST/LF-PULSE" "3eaaa236024b0844cb391488f81cd0b6acd0689ecac9a0719f53a22db5084803"
     "ff520aef274aafe7e86d97c3957d5d7306475a1e2bdc845def9dd122a8afe19a"
     "ff520aef274aafe7e86d97c3957d5d7306475a1e2bdc845def9dd122a8afe19a")
    ("UGEN-TEST/LF-PULSE/3" "f5d504802efda1d63c3c92f85397289204d3b10cab016c5a253d0f593f69d842"
     "882a9bc4da8d2b97f5d2d3e962dbdaa9d22f2edf155e01ebf1d2c348f3ea7ea9"
     "ea0514c9f741556a6dbe25b679d9051b68c18e1114989198aaff682506cc34b1")
    ("UGEN-TEST/LPF" "5e80e75a2fb775fce8a12831e3b5d0e83d6f83229db666936e1f3281df7b7583"
     "1f200299d2c128061a6dcf9f8447e9b52c4fdb4b8988d7daef7944ee737cd863"
     "1f200299d2c128061a6dcf9f8447e9b52c4fdb4b8988d7daef7944ee737cd863")
    ("UGEN-TEST/LPF/3" "d5882fca72b74a919bcb480675c8d1541300ab78b78ea3d7dea31f0d91f817fe"
     "9483d83597ea228d156b71e3bbf95d4fb01bb79317794956af7370bf17957fcc"
     "af233e27d0a9532170fcef5ba5860809291b16aefd345d56b137464080a3bc35")
    ("UGEN-TEST/HPF" "7dca29b5577f34d438f0fb1ec2bddfa58a83d70c7dd077bee2d8d1d6611aaca5"
     "4e529af7bf322909b497edf499b60c3007fc11e70a975cc48d50a6689279089c"
     "4e529af7bf322909b497edf499b60c3007fc11e70a975cc48d50a6689279089c")
    ("UGEN-TEST/HPF/3" "03930cf5f11a27fb596822c111f8054591afdc1b47c82ceb69e97235fcf37ca7"
     "7b1bdb486be2a824814b4ea69ec2f885522a7e7156890af18638c94f32a7b394"
     "50aeff23a17607506ca7c2d99e89fd3ae583202a4283be72540bed557a166556")
    ("UGEN-TEST/BPF" "1c15f8ac4e1b8bc4f46fff5ab790d3ab90b54028cc8899ab4f9abfedeef80cd8"
     "83e6b7479bae4772e2e736efb50e025a76974fe4756ff265e21796cb833f717d"
     "83e6b7479bae4772e2e736efb50e025a76974fe4756ff265e21796cb833f717d")
    ("UGEN-TEST/BPF/3" "b75462456ce806b6550a399d7c9ba3cbf708b9790b751c83c11d21652d57c508"
     "5f9a3969d3057e02cf88e75bf3997ad809327e6f1be7b92f093d34c070a105e1"
     "3a7180cf0bd26103513745ee109879c209960f0c5a9f243bc79a7174927865ef")
    ("UGEN-TEST/ONEPOLE" "7adafb42abfa883e57c4d57dc311599a2548be0449552b9fa83c2a564198e33a"
     "eee0b4b0a318224418d24e662c23424856090af225b05ddc2e2baeab8c2f2b8f"
     "eee0b4b0a318224418d24e662c23424856090af225b05ddc2e2baeab8c2f2b8f")
    ("UGEN-TEST/ONEPOLE/3" "7e76fe579bf28369b49d56bb851eda8d75cc47a0bee5c7319ea7de6bbcbc2498"
     "4cb973eea4bd81d5c2d8092df1b4b5cf5c7fe58e9ab22099de245d4db8c75b70"
     "e6cc3ef07052e03da5f763d2404d5b2e22526f79fadb64a10167428072345121"))
  "F64-PIN of each synthdef of DEFINE-F64-PIN-SYNTHDEFS, recorded with
compiler 0.17.0 (before numeric types). The source digests were recorded
again for protocol v6 (plan 3b, Task 5), whose EVENT_PARAM payload moved a
parameter event's value after a count: only PROCESS's reading of a
parameter event changed (F64-PINS-TRANSITION maps those lines back and
checks the old digests). The IR digests are the ones recorded first, except
those of the 8 synthdefs using saw, sin-osc or pulse, recorded again in plan
3b Task 8 (compiler 0.24.0) with the user's approval: those ugens'
fingerprints gained their :output-range; the emitted source was compared
byte for byte with the one before and is identical. Those of PIN-SPLAY,
UGEN-TEST/PULSE and UGEN-TEST/PULSE/3 were recorded again in plan 3b3 Task 5,
with the user's approval, only because PULSE's body now uses SELECT instead of
IF; no generated code changed: all 38 source digests are unchanged. 45 were
recorded again in plan 3b3 Task 8 (compiler 0.28.0), with the user's approval:
17 IR digests and the 28 source digests of the test wrappers. The upper bound of
the FREQ inputs now follows the sample rate, so the text of their range, the
bounds LOAD computes and the maximum published in Param_Desc changed;
F64-PINS-TRANSITION and F64-PINS-RATE-RANGES-TRANSITION map them back and check
the old digests. The 42 of the test wrappers were recorded again in plan 3b3
Task 9 (compiler 0.29.0), as the user approved: their parameters are not clamped,
and those bounds, which LOAD now computes only for clamping, are gone from their
IR and source. F64-PINS-CLAMPING-TRANSITION puts them back and checks the digests
from before. 14 were recorded again in plan 3b3 Task 10 (compiler 0.30.0), with the
user's approval: the naive SAW and PULSE that these synthdefs use are now named LF-SAW
and LF-PULSE, and only names changed. F64-PINS-LF-NAMES-TRANSITION puts the old names
back and checks the digests from before.")

(define-test f64-unchanged
  (at::with-scratch-synthdef-cache (cache)
    (isnt string= "0.17.0" nami:*compiler-version*)
    (let ((names (define-f64-pin-synthdefs)))
      (is = (length *f64-pins*) (length names))
      (loop for name in names
            for want in *f64-pins*
            do (is equal want (f64-pin name) "~A changed" (symbol-name name))))))

;;; Plan 3b3 Task 10: SAW and PULSE became band-limited. The pinned synthdefs use
;;; the naive ugens, now named LF-SAW and LF-PULSE. Their bodies are as they were:
;;; only names changed, in the fingerprints and in the wrappers' source.

(defparameter *f64-pins-before-lf-names*
  '(("TEST-TONE" "527bca9452fda89c0e3d45e0c05cabb3329105939484db2dba807adcbda6fe47"
     "dc80aa0519d1091fe860a58e49ec153b9c382485c23b60d9a1d4513b5d38c580"
     "dc80aa0519d1091fe860a58e49ec153b9c382485c23b60d9a1d4513b5d38c580")
    ("PIN-SPLAY" "a4cbb0caebe9a5148f4d1df019ca69ee00d6f0ef23ee38b8cfdd317c8e384b3b"
     "40eb2be66f2803ec0a4e2b8e02b714bc6c0f2246a5c1fa9152815c08b1c2c77e"
     "8fe38fe0e4b592ad99e0c137c86b257b73d911baa59da1b831dc25f9d983aaa5")
    ("UGEN-TEST/SAW" "fa52ac8b80020e87d50cea56bdd3d0aa34e7b48ee0eadd8a6477cd8956ebc7db"
     "6cb10817e2b652461a9b8061f0e191b6907091d8f1c8a68eacbd598bbeb21941"
     "6cb10817e2b652461a9b8061f0e191b6907091d8f1c8a68eacbd598bbeb21941")
    ("UGEN-TEST/SAW/3" "9e3240f93e18bc4f26cedca817703233e38a520f69616d525646c3778743ac2e"
     "65b9650154beaa8d4a1f89c8aec46f12f96df42ed8b0a7bbbfe15096da4a2236"
     "6a522fb6fd2deac32d2e354d2d178390ed6477ff84d2d1c99dc02bcd2c48fcb9")
    ("UGEN-TEST/PULSE" "d0aa68121b23fd5d1059697b4fc405a78d32f990710fd874c33e783e2142c098"
     "451cd2da1564139b06b5bdb473bb15a83ddafd79641a72a84052bf75168f7da3"
     "451cd2da1564139b06b5bdb473bb15a83ddafd79641a72a84052bf75168f7da3")
    ("UGEN-TEST/PULSE/3" "afb2acafc8d731783a45b456a56a4ed980865677730ac4da0fc2325a16155549"
     "80704768d7baa91238356062e6cbc27a887fbd3f5d33044b42c06d55a4774282"
     "5678e347a4ba0267137755ff7e9638ddc77c8bf0e67c5297b20e382c306e611e"))
  "The entries of *F64-PINS* that plan 3b3 Task 10 is about, as they were before it.")

(defun before-lf-names (text)
  "TEXT, a ugen's or a test wrapper's name or emitted code, with SAW for LF-SAW and
PULSE for LF-PULSE, also as emitted code spells them."
  (loop for (new old) in '(("LF-SAW" "SAW") ("lf-saw" "saw") ("lf_saw" "saw")
                           ("LF-PULSE" "PULSE") ("lf-pulse" "pulse") ("lf_pulse" "pulse"))
        do (setf text (uiop:frob-substrings text (list new) old)))
  text)

(defun fingerprints-before-lf-names (fingerprints)
  "FINGERPRINTS (%SYNTHDEF-UGEN-FINGERPRINTS), which are in the order of the
ugens' names, with the old names."
  (sort (loop for (name . rest) in fingerprints collect (cons (before-lf-names name) rest))
        #'string< :key #'first))

(define-test f64-pins-lf-names-transition
  ;; With the old names every digest is the one from before Task 10.
  (at::with-scratch-synthdef-cache (cache)
    (is = 6 (length *f64-pins-before-lf-names*))
    (dolist (name (define-f64-pin-synthdefs))
      (let ((old-name (before-lf-names (symbol-name name))))
        (is equal (or (assoc old-name *f64-pins-before-lf-names* :test #'string=)
                      (assoc old-name *f64-pins* :test #'string=))
            (let ((nami:*compiler-version* "0.17.0"))
              (list* old-name
                     (f64-ir-digest (nami:synthdef-ir name)
                                    (fingerprints-before-lf-names
                                     (nami::%synthdef-ugen-fingerprints (nami::find-synthdef name))))
                     (loop for nami:*simd* in '(t nil)
                           collect (nami::sha-256-hex (before-lf-names (source-before-image-size name))))))
            "~A" name)))))

(defparameter *f64-pins-before-arrays*
  '(("TEST-TONE" "5007e18124f5963c1384b18422b895c83c2ee9d8e05d56a8b7d3c4cfe2bd6263"
     "5007e18124f5963c1384b18422b895c83c2ee9d8e05d56a8b7d3c4cfe2bd6263")
    ("PIN-FB-STEREO" "f7450c10f861962d5425a564032a8a0a1f5c8c531270cd28ff70500c0ed8faf1"
     "158f687b4ca52d64f94cca5fbad2b6a3380eee22a50cccf0b6a32c7e35be374a")
    ("PIN-SPLAY" "aa5175997ddf75067c633aded39dd6f1c6f4d5e50747f3a38f65e6040c3edbc8"
     "cfa7d6fdce0cf5ee73ce7caacaf206334c64acaa52efe85b993f34f2d7ca15c2")
    ("PIN-VECTOR" "b0fc91b80467bb75ff05dd119406a3e67aaf1ce8ae96b6b6141ceb8586b2212e"
     "10f3d653cc41b9192a9dd9648f569c84d69ad71d7290973e61acbb59dba6a2f1")
    ("PIN-WIDE" "093601875fcbb195537fb2ed3fe0cb23c80a8a34f2d47668ece7353d1379c944"
     "a5a5d0b6a7aef143c491954a18b9deb08443722d831b885da8f34602051468f2")
    ("UGEN-TEST/SAW" "af33bdd52db14031c1fd98dcfd173f40e7014789f10fc4909a84a400d9e7fe3b"
     "af33bdd52db14031c1fd98dcfd173f40e7014789f10fc4909a84a400d9e7fe3b")
    ("UGEN-TEST/SAW/3" "c3d5213eb9b9b89f7db9a3760c4a9a56838810f8a8b8d049f85bda24ecbff77f"
     "01802b21889c477d4f2154f80c1327e75b8bd76cb2870ea3690effb80a20f62e")
    ("UGEN-TEST/SIN-OSC" "ba7539a7c8b09d669be93937a0f4ccb67da7d4e4d826fe291814aee540ffaacb"
     "ba7539a7c8b09d669be93937a0f4ccb67da7d4e4d826fe291814aee540ffaacb")
    ("UGEN-TEST/SIN-OSC/3" "5c2a62e785cdab8e9df26fd99bc49f0149390ecac8347887ad16ed5dfaf9d223"
     "d91713311c391eb8b75704303baaadc64b8ff3455d4ecbb9dc276a0c9d1cf8bb")
    ("UGEN-TEST/PULSE" "9453ab1d73841746bcafbd58fbd98215b09fa4c81294f00726d35fd6cc2a2e02"
     "9453ab1d73841746bcafbd58fbd98215b09fa4c81294f00726d35fd6cc2a2e02")
    ("UGEN-TEST/PULSE/3" "0c5e7b0b63238117c1b15cc3f1395b0822164b825c4038aabf287a7325edaa7b"
     "f1396a7a93f8dfceebd0d4a72ca0947226f4b47ee4d4520a75b565151a94d166")
    ("UGEN-TEST/LPF" "c871a72ec818469e126862d53e57899f2ad83cf8bf47b13127af558ea61824fe"
     "c871a72ec818469e126862d53e57899f2ad83cf8bf47b13127af558ea61824fe")
    ("UGEN-TEST/LPF/3" "aea10e9fd71b4ea2fd2259c06da09cb081565e799aadcaec330ff7f48c8e4262"
     "53005fffa10078c355f1c0f32134cdba18552b558cd8fc8751f0d8d42a1aefff")
    ("UGEN-TEST/HPF" "095db6ded87314b8b0ee355ac3ebc64e568bb2bb6c209f91319459bdb3eaef89"
     "095db6ded87314b8b0ee355ac3ebc64e568bb2bb6c209f91319459bdb3eaef89")
    ("UGEN-TEST/HPF/3" "58767b973ffd73036291a9c0927ada542a00a99d419b10d94bfeb298f798ab2f"
     "fbb72f28f5908291d53683bda1c7a32a1c01d01b9339e07e5b85807da611fd29")
    ("UGEN-TEST/BPF" "fd9aea1b050d395cdc8776ab39299615a9b3d728639b68352acf843e2ef2e27c"
     "fd9aea1b050d395cdc8776ab39299615a9b3d728639b68352acf843e2ef2e27c")
    ("UGEN-TEST/BPF/3" "98d3f4877bb83b6f33a3096a8c335164742d662ade7e794bad42dbe83896a944"
     "4d21c50aa3e6e5aeb657b5ddd796167a6c14ac94df17b79649097746e3907dc2")
    ("UGEN-TEST/ONEPOLE" "b88d20675d5d041ff3f666dd5da12fa5f8677ace8a935f7232d795d67faa8feb"
     "b88d20675d5d041ff3f666dd5da12fa5f8677ace8a935f7232d795d67faa8feb")
    ("UGEN-TEST/ONEPOLE/3" "8de8dff8a26646ce8c1a9bef48fc7857cb30c252311d6c744dc2b48ccd6744d4"
     "58fc0a5d8b43cc8c2619487de8d4de1ac71240e29f457bd5797374cbc7bcfcf4"))
  "The source digests of *F64-PINS* as recorded before protocol v6 (plan 3b,
Task 5): name, then SIMD and scalar digests of the emitted source with
*COMPILER-VERSION* \"0.17.0\".")

(defun source-before-arrays (source)
  "SOURCE (emitted code) with the three lines of PROCESS that read a
parameter event mapped back to their form before EVENT_PARAM gained a count."
  (let* ((a (format nil "		pe := (^abi.Param_Event)(ev)~%"))
         (b "&& int(h.port) < NUM_PARAMS && pe.count == 1 {")
         (c "s.p[h.port] = abi.param_event_values(pe)[0]"))
    (setf source (uiop:frob-substrings source (list a) ""))
    (setf source (uiop:frob-substrings source (list b) "&& int(h.port) < NUM_PARAMS {"))
    (uiop:frob-substrings source (list c) "s.p[h.port] = (^f64)(rawptr(uintptr(ev) + size_of(abi.Event_Header)))^")))

(define-test f64-pins-transition
  ;; The re-recorded source digests differ from the first ones only in how
  ;; PROCESS reads a parameter event, and in the bounds that follow the sample
  ;; rate (SOURCE-BEFORE-RATE-RANGES): mapping those lines back gives the old
  ;; digests, for every pin synthdef, with and without SIMD. The wrappers no
  ;; longer have those bounds, so they are put back first.
  (at::with-scratch-synthdef-cache (cache)
    (let ((names (define-f64-pin-synthdefs)))
      (is = (length *f64-pins-before-arrays*) (length names))
      (loop for name in names
            for (want-name want-simd want-scalar) in *f64-pins-before-arrays*
            do (is string= want-name (before-lf-names (symbol-name name)))
               (define-with-rate-bounds name)
               (flet ((old (simd)
                        (let ((nami:*compiler-version* "0.17.0")
                              (nami:*simd* simd))
                          (nami::sha-256-hex
                           (source-before-arrays
                            (source-before-rate-ranges
                             name (source-before-clamping
                                   (before-lf-names (source-before-image-size name)))))))))
                 (is string= want-simd (old t) "~A (SIMD)" want-name)
                 (is string= want-scalar (old nil) "~A (scalar)" want-name))))))

;;; Plan 3b3 Task 8: the FREQ inputs' ranges, up to 24000, became
;;; (:nyquist 1). A synthdef's IR digest covers the text of its ugens' inputs;
;;; and a test wrapper's parameters took bounds that LOAD computes, in its IR and
;;; its emitted source.

(defun bound-nodes-start (ir)
  "The id of the first node that IR has only for its parameters' bounds, which
follow the body's last :out."
  (1+ (first (find :out ir :key #'second :from-end t))))

(defun ir-before-rate-ranges (ir)
  "IR without its parameters' bounds, each such parameter up to 24000 again."
  (let ((bounded (loop for (nil op index) in ir when (eq op :param-range) collect index)))
    (loop for node in (subseq ir 0 (bound-nodes-start ir))
          collect (if (and (eq (second node) :param) (member (third node) bounded))
                      (substitute 24000d0 96000d0 node)
                      node))))

(defun fingerprints-before-rate-ranges (fingerprints)
  "FINGERPRINTS (%SYNTHDEF-UGEN-FINGERPRINTS) with the old text of the inputs'
ranges: 24000 for 96000, and no :range-form."
  (labels ((input (spec)
             (destructuring-bind (name . keys) spec
               (cons name (loop for (key value) on keys by #'cddr
                                unless (eq key :range-form)
                                  append (list key (if (eq key :range) (substitute 24000d0 96000d0 value) value))))))
           (walk (x)
             (cond ((atom x) x)
                   ((eq (car x) :inputs) (list* :inputs (mapcar #'input (second x)) (cddr x)))
                   (t (cons (walk (car x)) (walk (cdr x)))))))
    (walk fingerprints)))

(defun maxima-before-rate-ranges (text)
  "TEXT, emitted code, with 24000 for each parameter's max of 96000."
  (uiop:frob-substrings text (list (format nil "max = ~A" (nami::odin-f64 96000d0)))
                        (format nil "max = ~A" (nami::odin-f64 24000d0))))

(defun source-before-rate-ranges (name source)
  "SOURCE, synthdef NAME's emitted code, without the lines its parameters'
bounds added, each only where it belongs: the constants, beside the others; the
fields of Shared; and in LOAD, what computes and stores a node of theirs, and
what loads one of the body's constants when nothing else in LOAD reads it. Each
parameter's max is 24000 for 96000. Nothing else is changed."
  (let* ((ir (nami:synthdef-ir name))
         (start (bound-nodes-start ir))
         (own (loop for id from start below (length ir) collect id))
         (lines (uiop:split-string source :separator '(#\Newline))))
    (labels ((begins-p (line control ids)
               (some (lambda (id) (uiop:string-prefix-p (format nil control id) line)) ids))
             (without (controls ids lines)
               (remove-if (lambda (line) (some (lambda (control) (begins-p line control ids)) controls)) lines))
             (in-block (header function lines)
               ;; LINES, those of the block that starts with HEADER through FUNCTION.
               (let* ((from (position-if (lambda (line) (uiop:string-prefix-p header line)) lines))
                      (to (position "}" lines :test #'string= :start from)))
                 (append (subseq lines 0 from) (funcall function (subseq lines from to)) (nthcdr to lines))))
             (read-p (id lines)
               ;; More than its own line names nID.
               (< 1 (count-if (lambda (line)
                                (member (format nil "n~D" id)
                                        (uiop:split-string
                                         (substitute-if #\Space (complement #'alphanumericp) line))
                                        :test #'string=))
                              lines)))
             (load-before (lines)
               (let ((lines (without '("	n~D := " "	sh.n~D = ") own lines)))
                 (without '("	n~D := opaque(")
                          (loop for (id op) in ir
                                when (and (eq op :const) (< id start) (not (read-p id lines))) collect id)
                          lines)))
             (params-before (lines)
               (mapcar #'maxima-before-rate-ranges lines)))
      (if (null own)
          source
          (format nil "~{~A~^~%~}"
                  (in-block "load :: proc" #'load-before
                            (in-block "Shared :: struct"
                                      (lambda (lines) (without '("	n~D: f64,") own lines))
                                      (in-block "params := " #'params-before
                                                (without '("c~D ::") own lines)))))))))

(define-test bounds-only-in-load
  ;; A line of a bound outside LOAD stays, so that F64-PINS-TRANSITION fails.
  (at::with-scratch-synthdef-cache (cache)
    (let* ((name (nami::%synthdef-name (nami::define-ugen-test-synthdef 'lf-saw)))
           (source (progn (define-with-rate-bounds name)
                          (source-before-clamping (at::emitted-source name))))
           (line (find-if (lambda (line) (search " := ieee_min(" line))
                          (uiop:split-string source :separator '(#\Newline))))
           (update "update :: proc \"contextless\" (s: ^State, sh: ^Shared, changed: int) {")
           (moved (uiop:frob-substrings source (list update) (format nil "~A~%~A" update line))))
      (true line)
      (false (string= source moved))
      (false (string= (source-before-rate-ranges name source) (source-before-rate-ranges name moved))))))

(defparameter *f64-ir-pins-before-rate-ranges*
  '(("TEST-TONE" "86968d95440172a4590c058eeb9088d0db31a29b3ec35b0d85db7874ca812100")
    ("PIN-SPLAY" "5d097cfb257dd2d79627a860dd309d1384e579e1564119bc39d7c616f23983c4")
    ("PIN-WIDE" "3b10ece9c9a7bd2912469fea1aea3fba0e659c5b0ad037d3ccaf50d9ad32cd40")
    ("UGEN-TEST/SAW" "9d1b392959320400031b5e2984c4b7c99791e1085fdb1c75827fc2877eae9eae")
    ("UGEN-TEST/SAW/3" "1cc6ad93c73a0c5c50a821e6439b2742cf7dbdc8faa54295af337281f7df179c")
    ("UGEN-TEST/SIN-OSC" "30a589ee24e952e78153a4aa0857196fb315c6e500b08f8811dfdb029f96d4f8")
    ("UGEN-TEST/SIN-OSC/3" "31f8c1405f9fe6d40073fce482a8b594096442fee94276da5d8ee8ad9fabad5c")
    ("UGEN-TEST/PULSE" "03bd09c0959c1968515576e0aff0eb007c86a174182a601c417d6da6572a0779")
    ("UGEN-TEST/PULSE/3" "9c78d43adfeb62c396eb294cc0e52596edf5ecec6f2889c4c8c226f4b8eb8e7b")
    ("UGEN-TEST/LPF" "6496a33bbdd9cde202ead568beb20f239d00ed00918f674f406b7798f9e4d7f1")
    ("UGEN-TEST/LPF/3" "356736a8140351821e824dc48625f56c8e754d312bdab140ae88bf8fc905d274")
    ("UGEN-TEST/HPF" "48273c4a76fb4e3ad94dc4106c6313cc63cacbde5e12d82b7e6b9d69538be8df")
    ("UGEN-TEST/HPF/3" "a7d8ad1b1e1a044a097095b944077534f6bb1ffc9a014ac1bda1ee8229a80c92")
    ("UGEN-TEST/BPF" "e1d0f49f16daf20e6fd8960ff91206ec23d4dce575ef350238708ddb88cee4ef")
    ("UGEN-TEST/BPF/3" "7e79ed07f81066d9ab9ed4fe0d1e36d806765f41dee63e3f2c79ff22fb9920c1")
    ("UGEN-TEST/ONEPOLE" "15addc8fc009a0f6520f51364ab3d6fb26c53cbd1eb4d9e5d103d31ba6cd4225")
    ("UGEN-TEST/ONEPOLE/3" "422e13bb0f91618b0a0996451d6d3c49cad143a7eedefa548a0fd13f7664e6e3"))
  "The IR digests of *F64-PINS* that plan 3b3 Task 8 changed, as they were
before it; it left the other two alone.")

(define-test f64-pins-rate-ranges-transition
  ;; With the old text of the ranges and without the bounds, each IR digest is
  ;; the old one. (F64-PINS-TRANSITION maps the emitted source back.)
  (at::with-scratch-synthdef-cache (cache)
    (dolist (name (define-f64-pin-synthdefs))
      (define-with-rate-bounds name)
      (let ((synthdef (nami::find-synthdef name))
            (want (second (loop with old-name = (before-lf-names (symbol-name name))
                                for pins in (list *f64-ir-pins-before-rate-ranges* *f64-pins-before-lf-names* *f64-pins*)
                                  thereis (assoc old-name pins :test #'string=)))))
        (is string= want
            (f64-ir-digest (ir-before-rate-ranges (nami:synthdef-ir name))
                           (fingerprints-before-rate-ranges
                            (fingerprints-before-lf-names (nami::%synthdef-ugen-fingerprints synthdef))))
            "~A" name)))))

;;; Plan 3b3 Task 9: a parameter with a range is clamped to it in the synth. The
;;; parameters of a test wrapper are not, so its bounds that follow the sample
;;; rate, which only clamping reads, are gone.

(defparameter *f64-pins-before-clamping*
  '(("UGEN-TEST/SAW" "199cd49ffdc9db41115737f9c396863cd33c8bbce5e37b999d08ade284838328"
     "adb069ef2757836be419bc5f2446a40e5731bdb984c1638817e6f097cff85309"
     "adb069ef2757836be419bc5f2446a40e5731bdb984c1638817e6f097cff85309")
    ("UGEN-TEST/SAW/3" "4c79e729a6116530bda77ca0d0bc51622199f99c2dec99c2eed13d644891981d"
     "ae2bfa76ee895ad8f6aa2cb1e3721680a5d65ea3b9e45237004b25b28f99f588"
     "e7a66b9557269b2f001d3c0b3eb608bf26aaaded94357a79591a148ab4a0c2bf")
    ("UGEN-TEST/SIN-OSC" "dfea271b69ed540f14a24c9e4776825a7631d1f51f368bcf1c49ff58e95e3541"
     "e7f387d2fe0e58c8d9c21c651a493b386fd9571b6cf1e77c6fa173c0f2c5b5f3"
     "e7f387d2fe0e58c8d9c21c651a493b386fd9571b6cf1e77c6fa173c0f2c5b5f3")
    ("UGEN-TEST/SIN-OSC/3" "e0b725c7a647dc9e639a74b4fa8accdc34715d9d714956d53254d3d176cac196"
     "14b9859aa07c77ea03c482b057bbcef1a24d849488c89ff8cd42fe2c738a5706"
     "3bdc282486881c1ee158adad1964bdae0dfb98791bb565c3cb92395d4153258f")
    ("UGEN-TEST/PULSE" "572b608ffd00eab7704af08b29dce0fa40c5ecf3601680a690415fa7acd6ba6d"
     "bda9f06f8c519109a841b2dac019b03f8ab68027fb1f56f49cd2a076c288f81e"
     "bda9f06f8c519109a841b2dac019b03f8ab68027fb1f56f49cd2a076c288f81e")
    ("UGEN-TEST/PULSE/3" "ccda96ea435f47dab75c94666c1a429162f1f03e4ce1f1e253db78e4497ffefe"
     "4c663f9f334464f3611ab732b227760b3e26db03113c4ae145cd33431d3bb525"
     "783cf235d67e8ac3d2787c59239abec4447a80701c03a367505d20117c114b2a")
    ("UGEN-TEST/LPF" "38e8d6b07a586440897dcd38ffd5051bb1a9c72e39046d45dbfb6e62364ca276"
     "94143f024b51486e42e6f7105d9e038c19744ac4fc5679c6a07503e57fb777c2"
     "94143f024b51486e42e6f7105d9e038c19744ac4fc5679c6a07503e57fb777c2")
    ("UGEN-TEST/LPF/3" "f24bbefd9eac49b64b46a26a638127a7e20b7b347d1268239732d46a60c09b80"
     "f00c8a0e0f9230329277708339d10973bfff5ee2555e18fcc0b6da215b697f8f"
     "5a50712168f35db8de7e4fa158c8421e82e05983d4fea45a564c18356a2f3e40")
    ("UGEN-TEST/HPF" "4b0766217a8553395894178d8e7255f6b9750a5cb4324d60613ec94ef9d1e4ad"
     "6a82e61417aef6eeb83e1fe1ea858b20907ba2941e65b83979f827892212e0e8"
     "6a82e61417aef6eeb83e1fe1ea858b20907ba2941e65b83979f827892212e0e8")
    ("UGEN-TEST/HPF/3" "eecc7c0ef5021826770ccb6d19ad925fcb260f3ba4046ef48637b2f40bbbd12d"
     "c9fc7e41fde47086739b10cecbeea8c76be63302496a5480acd8883cbb994a0b"
     "b77f0257932871552feeac8f74999032dfec7ceb39ed92014e5949b322fb4689")
    ("UGEN-TEST/BPF" "d77b68a860ccf7d4a880e4c90c2375554ef5593aa7e4e32390be3a481d1048ba"
     "56afe0efd1a44b4f58bb6b8da6ec6b9ab29559dc1ff4bd06d42247999a3f1d4d"
     "56afe0efd1a44b4f58bb6b8da6ec6b9ab29559dc1ff4bd06d42247999a3f1d4d")
    ("UGEN-TEST/BPF/3" "fbdd6aaf6666f68c9e575e2c58772ca78a0f648e97974c83920b893d07289012"
     "8c142a8a6167a9cb63d4d93225aabab6914b6fddbeeb4451dd735e3c854d0ebd"
     "44a41b30bf2809424549ea57de4a561ce7fe6d9b56e1149aefdd72a33deba3cd")
    ("UGEN-TEST/ONEPOLE" "d186fc45758e765237c74e3574dc60d023ee30894d348c5be16562c279380c6c"
     "402b760d0844c2bc42e49c2eee5ae397703756d299b12d53134780fb73b516c3"
     "402b760d0844c2bc42e49c2eee5ae397703756d299b12d53134780fb73b516c3")
    ("UGEN-TEST/ONEPOLE/3" "1afbfb0d56bb1638cc287a30ecb0864a4ba051a74d948b3d3533c87f10945771"
     "45a9c4183deb7d93aae126b9029087671a5fc7ef41778aa326055916a53275e0"
     "e1962b5a7eb4151ed75800a274795bbb28b0ba0e09656121e626dd25f6d44338"))
  "The digests of *F64-PINS* that plan 3b3 Task 9 changed, as they were before
it: those of the test wrappers.")

(defun define-with-rate-bounds (name)
  "Defines the synthdef NAME again with its parameters whose internal range
follows the sample rate declared with that range, which clamps them: so with the
bounds that LOAD computed for a test wrapper before Task 9. Any other synthdef is
left as it is."
  (destructuring-bind (params body &key param-ranges internal)
      (nami::%synthdef-source (nami::find-synthdef name))
    (flet ((bounded-p (entry)
             (nth-value 1 (nami::normalize-param-range (rest entry) :f64 #'error))))
      (let ((bounded (remove-if-not #'bounded-p param-ranges)))
        (when bounded
          (nami::define-synthdef name
              (loop for param in params
                    for entry = (assoc (first param) bounded)
                    collect (if entry
                                (list (first param) :default (second param) :range (rest entry))
                                param))
            body :param-ranges (remove-if #'bounded-p param-ranges) :internal internal :test-wrapper t))))))

(defun source-before-clamping (source)
  "SOURCE (emitted code of a synthdef without arrays) without what clamping its
parameters added: CLAMP_PARAM, LOAD's call of it, and START's and PROCESS's, whose
lines are as they were. Each of those must be there once. SOURCE itself when it has
no CLAMP_PARAM."
  (let ((start (search "// What parameter i becomes" source)))
    (if (null start)
        source
        (let* ((close (format nil "~%}~%~%"))
               (end (+ (search close source :start2 start) (length close)))
               (source (concatenate 'string (subseq source 0 start) (subseq source end))))
          (loop for (new old)
                  in `((,(format nil "	for i in 0 ..< NUM_PARAMS {sh.image.p[i] = clamp_param(sh, i, sh.image.p[i], sh.image.p[i])}~%")
                        "")
                       (,(format nil "	sh := (^Shared)(shared)~%	if args != nil {~%") ,(format nil "	if args != nil {~%"))
                       ("s.p[idx] = clamp_param(sh, idx, args.values[i], s.p[idx])" "s.p[idx] = args.values[i]")
                       ("transmute(u64)sh.image.p[i] {update(s, sh, i)}"
                        "transmute(u64)params[i].default_value {update(s, (^Shared)(shared), i)}")
                       ("s.p[h.port] = clamp_param(sh, int(h.port), abi.param_event_values(pe)[0], s.p[int(h.port)])"
                        "s.p[h.port] = abi.param_event_values(pe)[0]"))
                for at = (search new source)
                do (unless (and at (null (search new source :start2 (1+ at))))
                     (error "The emitted code should have this once:~%~A" new))
                   (setf source (concatenate 'string (subseq source 0 at) old (subseq source (+ at (length new))))))
          source))))

(define-test f64-pins-clamping-transition
  ;; Before Task 9 a wrapper had the bounds of its parameters that follow the
  ;; sample rate. With them again, and without the code that clamps, its digests
  ;; are the old ones; and what it has today is that without the bounds.
  (at::with-scratch-synthdef-cache (cache)
    (let ((names (define-f64-pin-synthdefs))
          (nami:*compiler-version* "0.17.0")
          (nami:*simd* t))
      (is = 14 (length *f64-pins-before-clamping*))
      (dolist (name names)
        (let ((want (assoc (before-lf-names (symbol-name name)) *f64-pins-before-clamping* :test #'string=))
              (today (nami:synthdef-ir name)))
          (flet ((sources ()
                   (loop for nami:*simd* in '(t nil) collect (source-before-image-size name))))
            (let ((today-sources (sources)))
              ;; No parameter of a pinned synthdef is clamped.
              (false (find :param-range today :key #'second))
              (false (some (lambda (source) (search "clamp_param" source)) today-sources))
              (define-with-rate-bounds name)
              (let* ((ir (nami:synthdef-ir name))
                     (sources (mapcar #'source-before-clamping (sources))))
                (cond (want
                       (is equal (rest want)
                           (cons (f64-ir-digest ir (fingerprints-before-lf-names
                                                    (nami::%synthdef-ugen-fingerprints (nami::find-synthdef name))))
                                 (loop for source in sources
                                       collect (nami::sha-256-hex (before-lf-names source))))
                           "~A" name)
                       (is equal today (subseq ir 0 (bound-nodes-start ir)))
                       (loop for source in sources
                             for today-source in today-sources
                             do (is string= (maxima-before-rate-ranges today-source)
                                    (source-before-rate-ranges name source))))
                      (t
                       (is equal today ir)
                       (is equal today-sources sources)))))))))))

;;; Arrays (docs/spec.md, "Arrays"; plan 3b D3): a vector literal is one
;;; constant array and never expands; AREF clamps its index; LENGTH is i64;
;;; CHANNELS is a flat value of the maximum's channels. A ugen input not
;;; declared :type (array ...) refuses an array; one declared so takes it whole.

(define-test array-literal-no-expand
  (at::with-scratch-synthdef-cache (cache)
    (at::with-scratch-ugens (arr-counter arr-u64-0 arr-u64-1 arr-u64-2 arr-u64-3)
      (nami::register-ugen 'arr-counter '()
                           '((state (n -1 :type i64))
                             (let ((y n)) (setf n (+ n 1)) y)))
      (loop for name in '(arr-u64-0 arr-u64-1 arr-u64-2 arr-u64-3)
            for index in (list (expt 2 63) (1- (expt 2 64)) (expt 2 40) 1)
            do (nami::register-ugen name '() `((state (n ,index :type u64)) n)))
      ;; A form, and the outputs it gives at the first sample.
      (let ((cases '(;; A literal index is clamped to [0, length - 1].
                     ((aref #(1 2 3) 5) (3d0))
                     ((aref #(1 2 3) -1) (1d0))
                     ((aref #(1 2 3) 1) (2d0))
                     ;; An empty array gives 0.
                     ((aref #() 2) (0d0))
                     ;; LENGTH is an i64 (shown here as f64 at OUT); CHANNELS a
                     ;; flat value.
                     ((length #(4 5 6)) (3d0))
                     ((channels #(4 5 6)) (4d0 5d0 6d0))
                     ;; Bound by LET, an array is still one value; a list
                     ;; still expands.
                     ((let ((a #(4 5 6))) (list (aref a 9) (length a))) (6d0 3d0))
                     ((* (list 1 2) (aref #(4 5 6) 0)) (4d0 8d0))
                     ;; A u64 index at run time is clamped as a u64: 2^63,
                     ;; 2^64 - 1 and 2^40 select the last element (they do not
                     ;; wrap to a negative i64), 1 the second.
                     ((aref #(10 20 30) (arr-u64-0)) (30d0))
                     ((aref #(10 20 30) (arr-u64-1)) (30d0))
                     ((aref #(10 20 30) (arr-u64-2)) (30d0))
                     ((aref #(10 20 30) (arr-u64-3)) (20d0)))))
        (loop for (form) in cases
              for k from 0
              do (nami::define-synthdef (numbered-name 'arr k) '() `((out 0 ,form)) :internal t))
        ;; An integer index computed at run time (an i64 counter).
        (nami::define-synthdef 'arr-counted '() '((out 0 (list (aref #(10 20 30) (arr-counter)))))
          :internal t)
        (prebuild-simd-and-scalar
         (cons 'arr-counted (loop for k below (length cases) collect (numbered-name 'arr k))))
        (loop for (form want) in cases
              for k from 0
              do (is equal (list want want)
                     (loop for simd in '(t nil)
                           collect (mapcar (lambda (v) (aref v 0))
                                           (am:run-synthdef (numbered-name 'arr k) :frames 2 :simd simd)))
                     "~S" form))
        ;; It is clamped too.
        (is equal '((10d0 10d0 20d0 30d0 30d0) (10d0 10d0 20d0 30d0 30d0))
            (loop for simd in '(t nil)
                  collect (coerce (first (am:run-synthdef 'arr-counted :frames 5 :simd simd)) 'list)))))
    ;; An array is never expanded over a ugen input: an error naming the
    ;; ugen and the input.
    (flet ((message-has (body &rest parts)
             (let ((m (compile-message '() body)))
               (true m "no error for ~S" body)
               (dolist (p parts)
                 (true (and m (search p m)) "~S: ~S does not mention ~S" body m p)))))
      (message-has '((out 0 (sin-osc #(1 2)))) "SIN-OSC" "FREQ" "array")
      (message-has '((out 0 (+ 1 #(1 2)))) "array")
      (message-has '((out 0 #(1 2))) "array")
      (message-has '((out 0 (aref #(1 2) 0.5))) "AREF" "integer")
      (message-has '((out 0 (aref 3 0))) "AREF" "array")
      (message-has '((out 0 (length 3))) "LENGTH" "array")
      (message-has '((out 0 (aref #(1 :x) 0))) "array")
      (message-has '((out 0 (channels (list 1 2)))) "CHANNELS" "array"))))

(define-test array-ugen-input
  (at::with-scratch-synthdef-cache (cache)
    (unwind-protect
         (progn
           ;; An input declared :type (array :max 8) receives the array whole.
           (eval '(nami:defugen arr-sum ((xs :type (array :max 8)))
                   (+ (mix (channels xs)) (* 100 (length xs)))))
           (eval '(nami:defugen arr-pick ((xs :type (array :max 4)) (i))
                   (aref xs (i64 i))))
           (flet ((run (body)
                    (nami::define-synthdef 'arr-in '((n :type :int :default 1)) body :internal t)
                    (loop for simd in '(t nil)
                          collect (mapcar (lambda (v) (aref v 0))
                                          (am:run-synthdef 'arr-in :frames 2 :simd simd)))))
             (is equal '((306d0) (306d0)) (run '((out 0 (arr-sum #(1 2 3))))))
             (is equal '((0d0) (0d0)) (run '((out 0 (arr-sum #())))))
             (is equal '((5d0) (5d0)) (run '((out 0 (arr-pick #(4 5 6) n)))))
             ;; The other input still expands.
             (is equal '((4d0 6d0) (4d0 6d0)) (run '((out 0 (arr-pick #(4 5 6) (list 0 2)))))))
           ;; An array parameter passes through too.
           (nami::define-synthdef 'arr-param '((fs :type (array :max 3) :default #(1 2))) '((out 0 (arr-sum fs))))
           (is equal '(203d0) (mapcar (lambda (v) (aref v 0)) (am:run-synthdef 'arr-param :frames 1)))
           (is equal '(160d0) (mapcar (lambda (v) (aref v 0))
                                      (am:run-synthdef 'arr-param :frames 1 :args '(:fs #(60)))))
           ;; Errors: a non-array to an array input; an array longer than the maximum.
           (flet ((message-has (body &rest parts)
                    (let ((m (compile-message '() body)))
                      (true m "no error for ~S" body)
                      (dolist (p parts)
                        (true (and m (search p m)) "~S: ~S does not mention ~S" body m p)))))
             (message-has '((out 0 (arr-sum 3))) "ARR-SUM" "XS" "#(")
             (message-has '((out 0 (arr-sum (list 1 2)))) "ARR-SUM" "XS")
             (message-has '((out 0 (arr-sum #(1 2 3 4 5 6 7 8 9)))) "ARR-SUM" "XS" "8"))
           ;; A ugen whose body has an array literal keeps its fingerprint when
           ;; defined again with the same body (a vector compares by identity
           ;; under EQUAL; the fingerprint holds its elements).
           (eval '(nami:defugen arr-lit ((x)) (* x (aref #(1 2) 1))))
           (let ((before (nami::ugen-fingerprint (nami::find-ugen 'arr-lit))))
             (eval '(nami:defugen arr-lit ((x)) (* x (aref #(1 2) 1))))
             (is equal before (nami::ugen-fingerprint (nami::find-ugen 'arr-lit)))))
      (remhash "ARR-LIT" nami::*ugens*)
      (remhash "ARR-SUM" nami::*ugens*)
      (remhash "ARR-PICK" nami::*ugens*))))
