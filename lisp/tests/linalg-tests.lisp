(in-package #:nami-engine/measure-tests)

;;;; Small vectors and matrices (lisp/src/compiler/linalg.lisp; docs/spec.md,
;;;; "Vectors and matrices"; plan 3b4 Task 5). Outputs are compared bit for bit
;;;; with the textbook loops below, in SIMD and scalar builds. A matrix is a
;;;; list of rows here, a vector a list.

;;; The references

(defmacro with-ieee-arithmetic (&body body)
  "Runs BODY as the synths run: a division by 0, an overflow or a NaN traps
nothing."
  `(sb-int:with-float-traps-masked (:divide-by-zero :invalid :overflow :inexact :underflow)
     ,@body))

(defun ref-dot (u v)
  "The products summed left to right, from the first one."
  (reduce #'+ (mapcar #'* u v)))

(defun ref-transpose (m) (apply #'mapcar #'list m))

(defun ref-mat* (a b)
  "The matrix A by the matrix B, or by the vector B."
  (if (consp (first b))
      (let ((columns (ref-transpose b)))
        (loop for row in a collect (loop for column in columns collect (ref-dot row column))))
      (loop for row in a collect (ref-dot row b))))

(defun ref-solve (m v)
  "Gaussian elimination, column by column, the pivot the first row whose element
has the largest absolute value, swapped with the column's row; then back
substitution from the last row."
  (let* ((n (length v))
         (a (make-array (list n (1+ n)) :initial-contents (mapcar (lambda (row b) (append row (list b))) m v)))
         (x (make-list n)))
    (dotimes (k n)
      (let ((pivot k))
        (loop for i from (1+ k) below n
              when (> (abs (aref a i k)) (abs (aref a pivot k))) do (setf pivot i))
        (loop for j from k to n do (rotatef (aref a k j) (aref a pivot j))))
      (loop for i from (1+ k) below n
            for factor = (/ (aref a i k) (aref a k k))
            do (loop for j from (1+ k) to n
                     do (setf (aref a i j) (- (aref a i j) (* factor (aref a k j)))))))
    (loop for i from (1- n) downto 0
          do (let ((rest (aref a i n)))
               (loop for j from (1+ i) below n do (setf rest (- rest (* (aref a i j) (nth j x)))))
               (setf (nth i x) (/ rest (aref a i i)))))
    x))

(defun ref-elements (value)
  "The elements of VALUE, a number, a vector or a matrix, row by row."
  (cond ((atom value) (list value))
        ((atom (first value)) value)
        (t (reduce #'append value))))

(defun ref-map (function a &rest more)
  "FUNCTION on each element of A and those of MORE: values of A's shape, or numbers."
  (if (atom a)
      (apply function a more)
      (loop for x in a for k from 0
            collect (apply #'ref-map function x (mapcar (lambda (m) (if (atom m) m (nth k m))) more)))))

;;; Running the forms

(defun same-number-p (a b)
  "True when the doubles A and B have the same bits, or both are NaN."
  (or (= (f64-bits a) (f64-bits b))
      (and (sb-ext:float-nan-p a) (sb-ext:float-nan-p b))))

(defun input-forms (count start)
  (loop for k from start repeat count collect `(%input ,k)))

(defun rows-of (elements columns)
  (loop while elements collect (loop repeat columns collect (pop elements))))

(defun result-elements (kind n)
  "The forms reading each element of R, a KIND (:number, :vector or :matrix) of size N."
  (ecase kind
    (:number '(r))
    (:vector (loop for i below n collect `(aref r ,i)))
    (:matrix (loop for i below n append (loop for j below n collect `(mref r ,i ,j))))))

(defun define-linalg-synth (name n form kind)
  "Defines synthdef NAME: the elements of FORM's value, a KIND of size N, in
which A and B are N x N matrices, U and V vectors of N, S a number: the audio
inputs, in this order (LINALG-ARGUMENTS)."
  (nami::define-synthdef name '()
    `((out 0 (let* ((a (mat ,@(rows-of (input-forms (* n n) 0) n)))
                    (b (mat ,@(rows-of (input-forms (* n n) (* n n)) n)))
                    (u (vec ,@(input-forms n (* 2 n n))))
                    (v (vec ,@(input-forms n (+ (* 2 n n) n))))
                    (s (%input ,(* 2 n (1+ n))))
                    (r ,form))
               (list ,@(result-elements kind n)))))
    :internal t))

(defun linalg-arguments (n inputs frame)
  "(a b u v s) of DEFINE-LINALG-SYNTH at FRAME of INPUTS, as the references take
them."
  (let ((values (mapcar (lambda (input) (aref input frame)) inputs)))
    (flet ((take (count) (loop repeat count collect (pop values))))
      (list (rows-of (take (* n n)) n) (rows-of (take (* n n)) n) (take n) (take n) (pop values)))))

(defun linalg-inputs (n frames &optional (function #'identity))
  "White noise on each input of DEFINE-LINALG-SYNTH, FUNCTION of each sample."
  (loop for k below (1+ (* 2 n (1+ n)))
        collect (map '(vector double-float) function (am:white-noise frames :seed (+ 100 k)))))

(defun check-linalg-synth (name n inputs reference what)
  "Checks the outputs of synthdef NAME (DEFINE-LINALG-SYNTH) on INPUTS against
REFERENCE, a function of (a b u v s), with SIMD and without."
  (let* ((frames (length (first inputs)))
         (inputs (mapcar (lambda (i) (coerce i '(simple-array double-float (*)))) inputs))
         (want (with-ieee-arithmetic
                 (loop for f below frames
                       ;; An output is summed into its bus, from 0, so -0 arrives as 0.
                       collect (mapcar (lambda (w) (+ 0d0 w))
                                       (ref-elements (apply reference (linalg-arguments n inputs f))))))))
    (dolist (simd '(t nil))
      (let ((got (am:run-synthdef name :frames frames :inputs inputs :simd simd)))
        (is = (length (first want)) (length got))
        (false (loop for row in want
                     for f from 0
                     thereis (loop for w in row
                                   for channel in got
                                   for c from 0
                                   unless (same-number-p w (aref channel f))
                                     return (list :frame f :element c :got (aref channel f) :want w)))
               "~A, size ~D, ~:[scalar~;SIMD~]" what n simd)))))

(defun check-linalg-cases (cases sizes inputs-of)
  "Checks each of CASES, (form kind reference), at each of SIZES, N in FORM being
the size, on the inputs (FUNCALL INPUTS-OF n)."
  (flet ((name (k n) (numbered-name 'linalg k n)))
    (prebuild-simd-and-scalar
     (loop for (form kind) in cases
           for k from 0
           append (loop for n in sizes
                        do (define-linalg-synth (name k n) n (subst n 'n form) kind)
                        collect (name k n))))
    (dolist (n sizes)
      (let ((inputs (funcall inputs-of n)))
        (loop for (form nil reference) in cases
              for k from 0
              do (check-linalg-synth (name k n) n inputs reference form))))))

;;; The operators

(define-test linalg-operations
  (at::with-scratch-synthdef-cache (cache)
    (macrolet ((ref (form) `(lambda (a b u v s) (declare (ignorable a b u v s)) ,form)))
      (check-linalg-cases
       (list
        ;; Element by element, on equal shapes and with a number on either side.
        (list '(+ a b) :matrix (ref (ref-map #'+ a b)))
        (list '(- a b) :matrix (ref (ref-map #'- a b)))
        (list '(* a b) :matrix (ref (ref-map #'* a b)))
        (list '(/ a b) :matrix (ref (ref-map #'/ a b)))
        (list '(+ u v) :vector (ref (ref-map #'+ u v)))
        (list '(- u v) :vector (ref (ref-map #'- u v)))
        (list '(* u v) :vector (ref (ref-map #'* u v)))
        (list '(/ u v) :vector (ref (ref-map #'/ u v)))
        (list '(- a) :matrix (ref (ref-map #'- a)))
        (list '(- u) :vector (ref (ref-map #'- u)))
        (list '(/ u) :vector (ref (ref-map (lambda (x) (/ 1d0 x)) u)))
        (list '(- a s) :matrix (ref (ref-map (lambda (x) (- x s)) a)))
        (list '(/ s a) :matrix (ref (ref-map (lambda (x) (/ s x)) a)))
        (list '(- 3 u) :vector (ref (ref-map (lambda (x) (- 3d0 x)) u)))
        ;; More than two, folded left as numbers are.
        (list '(+ u v s u) :vector (ref (ref-map (lambda (x y) (+ (+ (+ x y) s) x)) u v)))
        (list '(- s 1/3 u v) :vector (ref (ref-map (lambda (x y) (- (- (- s (/ 1d0 3d0)) x) y)) u v)))
        (list '(* 3 a s b) :matrix (ref (ref-map (lambda (x y) (* (* (* 3d0 x) s) y)) a b)))
        ;; Linear algebra.
        (list '(+ (identity-mat n) a) :matrix
              (ref (loop for row in a for i from 0
                         collect (loop for x in row for j from 0 collect (+ (if (= i j) 1d0 0d0) x)))))
        (list '(dot u v) :number (ref (ref-dot u v)))
        (list '(mat* a b) :matrix (ref (ref-mat* a b)))
        (list '(mat* a v) :vector (ref (ref-mat* a v)))
        (list '(transpose a) :matrix (ref (ref-transpose a)))
        (list '(solve a v) :vector (ref (ref-solve a v))))
       '(2 3 8)
       (lambda (n) (linalg-inputs n 200))))))
;;; No sum starts from 0: 0 + -0 is 0, -0 + -0 is -0. Only the reciprocal shows
;;; it, as an output is itself summed into its bus.

(defun output-values (form &key (params '()) args inputs (frame 0))
  "The channels of FORM at FRAME, compiled with SIMD, after checking that they are
those of the scalar build."
  (nami::define-synthdef 'linalg-form params `((out 0 ,form)) :internal t)
  (destructuring-bind (simd scalar)
      (loop for simd in '(t nil)
            collect (mapcar (lambda (channel) (aref channel frame))
                            (am:run-synthdef 'linalg-form :frames (1+ frame) :simd simd :args args
                                                          :inputs inputs)))
    (true (every #'same-number-p simd scalar) "~S: SIMD ~S, scalar ~S" form simd scalar)
    simd))

(define-test linalg-negative-zero-sums
  (at::with-scratch-synthdef-cache (cache)
    (dolist (form '((/ 1 (dot (vec z z) (vec 1 1)))
                    (/ 1 (mref (mat* (mat (z z)) (mat (1) (1))) 0 0))
                    (/ 1 (aref (mat* (mat (z z)) (vec 1 1)) 0))))
      (is equal (list sb-ext:double-float-negative-infinity)
          (output-values form :params '((z 0d0)) :args '(:z -0d0))
          "~S" form))))

;;; SOLVE

(define-test solve-known
  (at::with-scratch-synthdef-cache (cache)
    ;; x = (1, -2, 3); the second system has a zero first pivot, the third a zero
    ;; pivot after the first column.
    (dolist (case '(((mat (4 -2 1) (-2 4 -2) (1 -2 4)) (vec 11 -16 17))
                    ((mat (0 2 1) (1 -2 -3) (-1 1 2)) (vec -1 -4 3))
                    ((mat (2 1 1) (4 2 -1) (1 5 3)) (vec 3 -3 0))))
      (destructuring-bind (m v) case
        (loop for got in (output-values `(let ((x (solve ,m ,v))) (channels x)))
              for want in '(1d0 -2d0 3d0)
              do (true (<= (abs (- got want)) 1d-12) "~S: ~S, not ~S" case got want))))))

(define-test solve-singular
  ;; The elimination of this matrix is exact, so its last pivot is 0. That is not
  ;; so of every singular matrix: where rounding leaves a pivot a little off 0,
  ;; the values are finite and may look ordinary, so they don't tell that a
  ;; matrix is singular.
  (at::with-scratch-synthdef-cache (cache)
    ;; Known when the synthdef is loaded, and only as it runs.
    (dolist (entries '((1 2 2 4) (a (* 2 a) (* 2 a) (* 4 a))))
      (dolist (v '((vec 1 1) (vec 1 2)))
        (destructuring-bind (a b c d) entries
          (let ((got (output-values `(channels (solve (mat (,a ,b) (,c ,d)) ,v)) :params '((a 1d0)))))
            (is = 2 (length got))
            (dolist (x got)
              (true (or (sb-ext:float-nan-p x) (sb-ext:float-infinity-p x)) "~S ~S: ~S" entries v x))))))))

(define-test solve-pivots
  ;; Elements of -2 to 2: many candidates for a pivot are equal, and many
  ;; matrices singular. Each channel and sample chooses for itself.
  (at::with-scratch-synthdef-cache (cache)
    (check-linalg-cases (list (list '(solve a v) :vector
                                    (lambda (a b u v s) (declare (ignore b u s)) (ref-solve a v))))
                        '(2 3 4 5)
                        (lambda (n) (linalg-inputs n 3000 (lambda (x) (- (ffloor (* 2.5d0 (1+ x))) 2d0)))))))

(define-test solve-special-values
  ;; NaN, infinities and values whose products overflow, in any place.
  (at::with-scratch-synthdef-cache (cache)
    (let ((special (vector (nan) sb-ext:double-float-positive-infinity
                           sb-ext:double-float-negative-infinity 0d0 -0d0 1d300 -1d300 1d-150)))
      (check-linalg-cases (list (list '(solve a v) :vector
                                      (lambda (a b u v s) (declare (ignore b u s)) (ref-solve a v))))
                          '(2 3 4)
                          (lambda (n)
                            (linalg-inputs n 2000 (lambda (x)
                                                    (let ((k (floor (* 16 (1+ x)))))
                                                      (if (< k 8) (aref special k) x)))))))))

(define-test solve-multichannel
  ;; In a ugen, each channel of a call solves its own system, and picks its own
  ;; pivots, in one SIMD region.
  (at::with-scratch-synthdef-cache (cache)
    (at::with-scratch-ugens (linalg-solver)
      (eval '(nami:defugen linalg-solver (p q (i :default 0))
              (let ((x (solve (mat (p 1/2 q) (q p 1/3) (1/5 q p)) (vec q p 1))))
                (fb (y) (+ (* 0 y) (dot x #(1 1 1)))))))
      (flet ((want (p q)
               (with-ieee-arithmetic
                 (let ((x (ref-solve (list (list p 0.5d0 q) (list q p (/ 1d0 3d0)) (list (/ 1d0 5d0) q p))
                                     (list q p 1d0))))
                   (ref-dot x '(1d0 1d0 1d0))))))
        (dolist (width '(1 3 4))
          (let ((inputs (loop for k below (* 2 width) collect (am:white-noise 500 :seed (+ 7 k)))))
            (nami::define-synthdef 'linalg-wide '()
              `((out 0 (linalg-solver (list ,@(input-forms width 0)) (list ,@(input-forms width width)))))
              :internal t)
            (when (> width 1)
              (is equal (list (list :per-sample width))
                  (mapcar (lambda (r) (list (getf r :kind) (getf r :width)))
                          (nami:synthdef-regions 'linalg-wide))))
            (dolist (simd '(t nil))
              (loop for got in (am:run-synthdef 'linalg-wide :frames 500 :inputs inputs :simd simd)
                    for p in inputs
                    for q in (nthcdr width inputs)
                    for c from 0
                    do (check-bit-equal got (map '(vector double-float) #'want p q)
                                        (format nil "width ~D, channel ~D, ~:[scalar~;SIMD~]" width c simd))))))))))

;;; Vectors in state

(defun ref-state-space (inputs)
  "The output of LINALG-FILTER on INPUTS."
  (let ((a '((0.5d0 -0.25d0 0.125d0 0.1d0) (0.3d0 0.6d0 -0.2d0 0.05d0)
             (-0.1d0 0.2d0 0.7d0 -0.3d0) (0.15d0 -0.05d0 0.25d0 0.4d0)))
        (b '(1d0 0.5d0 -0.25d0 0.75d0))
        (c '(0.7d0 -0.3d0 0.2d0 0.9d0))
        (x '(0d0 0d0 0d0 0d0)))
    (map '(vector double-float)
         (lambda (u)
           (setf x (ref-map #'+ (ref-mat* a x) (ref-map (lambda (b) (* b u)) b)))
           (ref-dot c x))
         inputs)))

(define-test state-space-filter
  (at::with-scratch-synthdef-cache (cache)
    (at::with-scratch-ugens (linalg-filter)
      (eval '(nami:defugen linalg-filter (u)
              (state (x #(0 0 0 0)))
              (let ((a (mat (0.5d0 -0.25d0 0.125d0 0.1d0) (0.3d0 0.6d0 -0.2d0 0.05d0)
                            (-0.1d0 0.2d0 0.7d0 -0.3d0) (0.15d0 -0.05d0 0.25d0 0.4d0)))
                    (b (vec 1 0.5d0 -0.25d0 0.75d0))
                    (c #(0.7d0 -0.3d0 0.2d0 0.9d0)))
                (setf x (+ (mat* a x) (* b u)))
                (dot c x))))
      (dolist (width '(1 3))
        (let ((inputs (loop for k below width collect (am:white-noise 2000 :seed (+ 40 k)))))
          (nami::define-synthdef 'linalg-filtered '()
            `((out 0 (linalg-filter (list ,@(input-forms width 0)))))
            :internal t)
          (is equal (list (list :per-sample width))
              (mapcar (lambda (r) (list (getf r :kind) (getf r :width)))
                      (nami:synthdef-regions 'linalg-filtered)))
          (dolist (simd '(t nil))
            (loop for got in (am:run-synthdef 'linalg-filtered :frames 2000 :inputs inputs :simd simd)
                  for input in inputs
                  for c from 0
                  do (check-bit-equal got (ref-state-space input)
                                      (format nil "width ~D, channel ~D, ~:[scalar~;SIMD~]" width c simd)))))))))

(defun ugen-output (ugen frames &key (args '()) (width 1))
  "The first FRAMES samples of (UGEN . ARGS) on every channel, as lists, compiled
with SIMD, after checking that they are those of the scalar build."
  (nami::define-synthdef 'linalg-ugen '((n 3)) `((out 0 (,ugen ,@args))) :internal t)
  (destructuring-bind (simd scalar)
      (loop for simd in '(t nil)
            collect (mapcar (lambda (channel) (coerce channel 'list))
                            (am:run-synthdef 'linalg-ugen :frames frames :simd simd)))
    (is = width (length simd))
    (is equal scalar simd)
    simd))

(define-test setf-state-array
  (at::with-scratch-synthdef-cache (cache)
    (at::with-scratch-ugens (sa-swap sa-shift sa-int sa-long sa-one sa-convert sa-loop sa-two)
      ;; Every element of the new value is computed from the old ones.
      (eval '(nami:defugen sa-swap ()
              (state (s #(1 2)))
              (setf s (vec (aref s 1) (aref s 0)))
              (+ (* 10 (aref s 0)) (aref s 1))))
      (is equal '((21d0 12d0 21d0)) (ugen-output 'sa-swap 3))
      (eval '(nami:defugen sa-shift (x)
              (state (s #(0 0 0)) (n 0))
              (setf n (+ n x) s (vec n (aref s 0) (aref s 1)))
              (+ (* 100 (aref s 0)) (* 10 (aref s 1)) (aref s 2))))
      (is equal '((100d0 210d0 321d0 432d0) (200d0 420d0 642d0 864d0))
          (ugen-output 'sa-shift 4 :args '((list 1 2)) :width 2))
      ;; The elements' type is the state's, by the rules of one variable.
      (eval '(nami:defugen sa-int ()
              (state (s #(1 1) :type i32))
              (setf s (vec (aref s 1) (+ (aref s 0) (aref s 1))))
              (f64 (aref s 0))))
      (is equal '((1d0 2d0 3d0 5d0 8d0)) (ugen-output 'sa-int 5))
      (eval '(nami:defugen sa-convert ()
              (state (s #(0 0)) (k 1 :type i32))
              (setf k (+ k 1) s (vec k (* k k)))
              (dot s #(1 10))))
      (is equal '((42d0 93d0)) (ugen-output 'sa-convert 2))
      ;; Any array of the same, constant length sets it.
      (eval '(nami:defugen sa-long ()
              (state (s #(0 0 0 0 0 0 0 0 0 0)))
              (setf s (loop for x across s for i from 0 collect (+ x i)))
              (mix (channels s))))
      (is equal '((45d0 90d0)) (ugen-output 'sa-long 2))
      (eval '(nami:defugen sa-one () (state (s #(4))) (setf s #(5)) (aref s 0)))
      (is equal '((5d0)) (ugen-output 'sa-one 1))
      ;; In a loop's DO, of constant and of runtime count.
      (dolist (count '(3 (i64 n)))
        (eval `(nami:defugen sa-loop (n)
                 (state (s #(0 1)))
                 (loop for i below ,count :max 8 do (setf s (vec (aref s 1) (+ (aref s 0) (aref s 1)))))
                 (aref s 0)))
        (is equal '((2d0 8d0 34d0)) (ugen-output 'sa-loop 3 :args '(n))))
      ;; Two state arrays, one after the other, as SETF's pairs are.
      (eval '(nami:defugen sa-two ()
              (state (s #(1 2)) (r #(0 0)))
              (setf s (+ s 1) r (* s 2))
              (dot r #(1 10))))
      (is equal '((64d0 86d0)) (ugen-output 'sa-two 2)))))

;;; Plain integers set a whole integer state array, as they set one variable.

(define-test setf-state-array-integers
  (at::with-scratch-synthdef-cache (cache)
    (at::with-scratch-ugens (sai-set sai-bad)
      (dolist (value '(#(3 4) (vec 3 4) (vec 3 (i32 4)) (vec three (if (= three 3) 4 5))))
        (eval `(nami:defugen sai-set ()
                 (state (s #(1 2) :type i32))
                 (let ((old (+ (* 10 (aref s 0)) (aref s 1))) (three 3))
                   (setf s ,value)
                   (+ (* 100 old) (* 10 (aref s 0)) (aref s 1)))))
        (is equal '((1234d0 3434d0)) (ugen-output 'sai-set 2) "~S" value))
      ;; In a DO, and an integer too large for an f64 to hold exactly.
      (eval '(nami:defugen sai-set ()
              (state (s #(0 0) :type i64))
              (loop for i below 2 do (setf s #(9007199254740993 1)))
              (- (aref s 0) 9007199254740992)))
      (is equal '((1d0)) (ugen-output 'sai-set 1))
      ;; Every other element is still refused: one that isn't an integer, or doesn't fit.
      (loop for (value . texts) in '((#(3 4.5d0) "is f64, not i8") ((vec 3 x) "is f64, not i8")
                                     (#(3 400) "400" "does not fit in i8") (#(1 2 3) "a state array of 2"))
            for m = (handler-case
                        (progn (eval `(nami:defugen sai-bad (x) (state (s #(1 2) :type i8)) (setf s ,value) x))
                               nil)
                      (nami:synth-compile-error (c) (nami:synth-compile-error-message c)))
            do (true (and m (every (lambda (text) (search text m)) texts)) "~S: ~S" value m)))))

;;; Shapes and where they can be

(define-test linalg-shapes
  (at::with-scratch-synthdef-cache (cache)
    (at::with-scratch-ugens (ls-sum)
      (eval '(nami:defugen ls-sum ((xs :type (array :max 4))) (+ (mix (channels xs)) (* 100 (length xs)))))
      (loop for (form . want) in
            '(;; One row, one column.
              ((let ((m (mat* (mat (1 2 3)) (mat (4) (5) (6))))) (mref m 0 0)) 32)
              ((let ((m (mat* (mat (4) (5)) (mat (1 2))))) (list (mref m 0 0) (mref m 0 1) (mref m 1 0) (mref m 1 1)))
               4 8 5 10)
              ((let ((m (transpose (mat (1 2 3))))) (list (mref m 0 0) (mref m 1 0) (mref m 2 0))) 1 2 3)
              ;; A matrix of one row by a vector: an array of one element.
              ((let ((y (mat* (mat (1 2)) #(3 4)))) (list (aref y 0) (length y))) 11 1)
              ((channels (mat* (mat (1 2) (3 4) (5 6)) (vec x 1))) 5 13 21)
              ((mref (+ (mat (x)) (identity-mat 1)) 0 0) 4)
              ;; A vector literal is a vector, and a vector an array.
              ((channels (+ #(1 2 3) (vec x x x))) 4 5 6)
              ((length (vec x 1)) 2)
              ((aref (vec x 1) 7) 1)
              ((aref (vec x 5 7) (i64 (- x 1))) 7)
              ((loop for y across (vec x 5 7) sum y) 15)
              ((ls-sum (vec x 5)) 208)
              ((dot (loop for i below 3 collect (* x i)) #(1 1 1)) 9)
              ;; Bound by LET, and chosen as the body compiles.
              ((let* ((n 2) (m (if (= n 2) (mat (1 2) (3 4)) (identity-mat 3))) (i 1)) (mref m i 0)) 3)
              ((let ((m (let ((k x)) (mat (k 0) (0 k))))) (channels (solve m (vec 6 9)))) 2 3)
              ((let ((v (cond ((= 1 1) (vec x 1)) (t 0)))) (if (= (length v) 2) (aref v 0) 0)) 3)
              ((let ((n 3)) (mref (identity-mat n) 2 2)) 1)
              ;; Used in a feedback form and in loops of constant and runtime count.
              ((fb (y) (dot (vec y x) #(1/2 1))) 3)
              ((loop for i below 3 sum (dot (vec x 1) #(2 3))) 27)
              ((loop for i below 3 sum (dot (vec i 1) #(1 2))) 9)
              ((loop for i below (i64 x) :max 4 sum (dot (vec i 1) (vec 2 x))) 15)
              ((loop for i below (i64 x) :max 4
                     sum (aref (solve (mat (2 0) (0 (+ i 1))) (vec 0 12)) 1)) 22)
              ;; Several channels: of each element's own.
              ((* (list 1 2) (dot (vec x 1) #(1 1))) 4 8))
            do (is equal (mapcar (lambda (w) (coerce w 'double-float)) want)
                   (output-values form :params '((x 3d0)))
                   "~S" form)))))

(define-test linalg-integers
  ;; The elements have one type, by the rules of LIST's channels.
  (at::with-scratch-synthdef-cache (cache)
    (loop for (form . want) in
          '(((channels (+ (vec i 100) 100)) -56 -56) ; i8 wraps, and gives literals its type
            ((channels (/ (vec i -7) 2)) 50 -3)      ; and truncates
            ((channels (/ (vec i -7) (vec z 2))) 0 -3)
            ((dot (vec i i) (vec 1 1)) 200)          ; f64 with f64
            ((dot (vec i i) (vec i z)) 16)
            ((channels (* (vec i 1/2) 3)) 300 3/2)
            ((mref (mat* (mat (i z) (z i)) (mat (2 z) (z 2))) 0 0) -56)
            ;; SOLVE divides as f64.
            ((channels (solve (mat (z i) (i z)) (vec i (i8 50)))) 1/2 1))
          do (is equal (mapcar (lambda (w) (coerce w 'double-float)) want)
                 (output-values `(let ((i (i8 100)) (z (i8 x))) ,form) :params '((x 0d0)))
                 "~S" form))))

;;; Compile errors

(defparameter *linalg-errors*
  '(;; Shapes: the operator and both shapes.
    ((+ (vec x 1) (vec 1 2 3)) "+" "a vector of 2" "a vector of 3")
    ((* (vec x 1) (mat (1 2) (3 4))) "*" "a vector of 2" "a 2 x 2 matrix")
    ((- (mat (1 2 3)) (mat (1) (2) (3))) "-" "a 1 x 3 matrix" "a 3 x 1 matrix")
    ((/ 1 (vec x 1) #(1 2 3)) "/ takes 1 or 2 arguments")
    ((+ 1 #(1 2) x #(1 2 3)) "+" "a vector of 2" "a vector of 3")
    ((dot (vec x 1) #(1 2 3)) "DOT" "a vector of 2" "a vector of 3")
    ((dot (vec x 1) (mat (1 2))) "DOT" "a vector of 2" "a 1 x 2 matrix")
    ((dot (vec x 1) x) "DOT" "a vector of 2" "a number")
    ((mat* (mat (1 2) (3 4)) (vec 1 2 3)) "MAT*" "a 2 x 2 matrix" "a vector of 3")
    ((mat* (mat (1 2 3)) (mat (1 2 3))) "MAT*" "a 1 x 3 matrix" "a 1 x 3 matrix")
    ((mat* (vec 1 2) (mat (1 2) (3 4))) "MAT*" "a vector of 2" "a 2 x 2 matrix")
    ((solve (mat (1 2 3) (4 5 6)) (vec 1 2)) "SOLVE" "a 2 x 3 matrix" "a vector of 2")
    ((solve (identity-mat 3) (vec 1 2)) "SOLVE" "a 3 x 3 matrix" "a vector of 2")
    ((solve (identity-mat 2) (identity-mat 2)) "SOLVE" "a 2 x 2 matrix")
    ((transpose (vec 1 2)) "TRANSPOSE" "a vector of 2")
    ((mref (vec 1 2) 0 0) "MREF" "a vector of 2")
    ((mref x 0 0) "MREF" "a number")
    ;; Sizes.
    ((vec x) "VEC" "2 to 8" "1")
    ((vec 1 2 3 4 5 6 7 8 9) "VEC" "2 to 8" "9")
    ((mat) "MAT" "1 to 8 rows" "0")
    ((mat (1) (2) (3) (4) (5) (6) (7) (8) (9)) "MAT" "1 to 8 rows" "9")
    ((mat (1 2 3 4 5 6 7 8 9)) "MAT" "1 to 8" "9")
    ((mat (1 2) ()) "MAT" "1 to 8" "0")
    ((mat (1 2) (3)) "MAT" "rows" "2" "1")
    ((mat (1 2) x) "MAT" "X")
    ((mat #(1 2) #(3 4)) "MAT" "#(1 2)")
    ((identity-mat 0) "IDENTITY-MAT" "1 to 8" "0")
    ((identity-mat 9) "IDENTITY-MAT" "1 to 8" "9")
    ((identity-mat x) "IDENTITY-MAT" "literal" "X")
    ((+ 1 #(1)) "#(1)" "array" "2 to 8")
    ((+ 1 #(1 2 3 4 5 6 7 8 9)) "array" "2 to 8")
    ((+ xs 1) "XS" "array" "2 to 8")
    ((dot xs xs) "XS" "array" "2 to 8")
    ((+ (loop for i below 3 when (> x i) collect i) 1) "array" "2 to 8")
    ;; Indices.
    ((mref (mat (1 2) (3 4)) (i64 x) 0) "MREF" "literal" "(I64 X)")
    ((mref (mat (1 2) (3 4)) 0 1/2) "MREF" "literal" "1/2")
    ((mref (mat (1 2) (3 4)) 0 -1) "MREF" "literal" "-1")
    ((mref (mat (1 2) (3 4)) 2 0) "MREF" "a 2 x 2 matrix" "2 0")
    ((mref (mat (1 2 3)) 0 3) "MREF" "a 1 x 3 matrix" "0 3")
    ;; Argument counts.
    ((dot (vec x 1)) "DOT takes 2 arguments, got 1")
    ((mat* (mat (1))) "MAT* takes 2 arguments, got 1")
    ((solve (mat (1))) "SOLVE takes 2 arguments, got 1")
    ((transpose) "TRANSPOSE takes 1 argument, got 0")
    ((identity-mat) "IDENTITY-MAT takes 1 argument, got 0")
    ((mref (mat (1)) 0) "MREF takes 3 arguments, got 2")
    ;; One channel each.
    ((vec (list x 1) 2) "VEC" "one channel" "(LIST X 1)")
    ((mat (x (list 1 (list 2 3)))) "MAT" "one channel")
    ((* (vec x 1) (list 1 2)) "*" "one channel" "a vector of 2" "a signal of 2 channels")
    ((loop for i below 3 sum (dot (vec (list i x) 1) #(1 2))) "VEC" "one channel" "(LIST I X)" "2 channels")
    ;; Types.
    ((vec (i32 x) (u8 x)) "VEC combines i32 and u8")
    ((mat ((i32 x) 1) (2 (u8 x))) "MAT combines i32 and u8")
    ((mat ((i32 x) 1000) (2 (i8 x))) "MAT combines i32 and i8")
    ((vec (i8 x) 1000) "1000 does not fit in i8")
    ((/ (vec x 1) 0) "Division by zero")
    ((/ (vec x 1) #(1 0)) "Division by zero")
    ;; Where a number is needed: a matrix says how to take one of its elements.
    ((mat (1 2) (3 4)) "matrix" "MREF")
    ((list (identity-mat 2) 1) "matrix" "MREF")
    ((sin-osc (identity-mat 2)) "matrix" "MREF")
    ((select (mat (x)) 1 2) "matrix" "MREF")
    ((select (> (mat (x)) 0) 1 2) "matrix" "MREF")
    ((select x (mat (x)) 2) "matrix" "MREF")
    ((let ((m (mat (x)))) (if (> m 0) 1 2)) "M" "matrix" "MREF")
    ((let ((m (mat (x)))) (max m 1)) "M" "matrix" "MREF")
    ((let ((m (mat (x)))) (aref m 0)) "M" "matrix" "MREF")
    ((let ((m (mat (x)))) (length m)) "M" "matrix" "MREF")
    ((vec (mat (x)) 1) "matrix" "MREF")
    ((fb (y) (mat (y))) "matrix" "MREF")
    ((loop for i below 2 sum (mat (1))) "matrix" "MREF")
    ((loop for i below 2 collect (mat (1))) "matrix" "MREF")
    ((loop for v across (mat (1)) sum v) "matrix" "MREF")
    ((vec x 1) "array" "AREF")
    ((sin (vec x 1)) "array" "AREF")
    ((select x (vec 1 2) (vec 3 4)) "array" "AREF")
    ((select-nth x (vec 1 2) (vec 3 4)) "array" "AREF")
    ((fb (y) (vec y 1)) "array" "AREF")
    ((loop for i below 2 sum (vec 1 2)) "array" "AREF")
    ((vec (vec 1 2) 1) "array" "AREF"))
  "Forms that do not compile, X a parameter and XS an array parameter, each with
parts of its message.")

(defun check-message (message what parts)
  (true message "no error for ~S" what)
  (dolist (part parts)
    (true (and message (search part message)) "~S: ~S does not mention ~S" what message part)))

(define-test linalg-errors
  (loop for (form . parts) in *linalg-errors*
        do (check-message (compile-message '((x 1d0) (xs :type (array :max 4))) `((out 0 ,form))) form parts))
  ;; A stability check takes numbers.
  (dolist (form '((load-check (mat (1)) "no") (load-check 1 "~A" (mat (1)))))
    (check-message (compile-message '() `(,form (out 0 1))) form '("matrix" "MREF")))
  (dolist (form '((load-check (vec 1 2) "no") (load-check 1 "~A" #(1 2))))
    (check-message (compile-message '() `(,form (out 0 1))) form '("array" "AREF")))
  ;; The names are reserved.
  (dolist (name '(vec mat mref identity-mat dot mat* transpose solve))
    (fail (nami::register-ugen name '() '(1d0)) 'error))
  ;; State arrays and ugens' values.
  (at::with-scratch-ugens (le-bad)
    (loop for (body . parts) in
          '((((state (s #(0 0))) (setf s (vec x 1 2)) x) "S" "a state array of 2" "a vector of 3")
            (((state (s #(0 0 0))) (setf s #(1 2)) x) "S" "a state array of 3" "a vector of 2")
            (((state (s #(0 0))) (setf s x) x) "S" "a state array of 2" "a number" "(SETF (AREF S i) x)")
            (((state (s #(0 0))) (setf s (mat (1 2))) x) "matrix")
            (((state (s #(0 0) :type i32)) (setf s (vec x 1)) x) "S" "f64" "i32")
            (((state (s #(0 0) :type i32)) (setf s (vec (i8 x) 1)) x) "S" "i8" "i32")
            (((state (s 0)) (setf s (vec x 1)) x) "array")
            (((state (s #(0 0))) (setf s (vec x 1))) "array" "AREF")
            (((vec x 1)) "array" "AREF")
            (((mat (x))) "matrix" "MREF"))
          do (check-message (handler-case (progn (eval `(nami:defugen le-bad (x) ,@body)) nil)
                              (nami:synth-compile-error (c) (nami:synth-compile-error-message c)))
                            body parts)))
  (true (search "array" (compile-message '((xs :type (array :max 2))) '((out 0 (* 2 xs)))))))

(define-test linalg-by-width
  ;; Shapes that a call's width decides: a ugen compiles at its definition, one
  ;; channel wide, though only wider calls have shapes that agree.
  (at::with-scratch-synthdef-cache (cache)
    (at::with-scratch-ugens (lw-dot lw-scale lw-solve lw-choose lw-ecase lw-state lw-bad)
      (eval '(nami:defugen lw-dot ((x :expand nil))
              (dot (loop for i below (case (length x) (1 1) (2 2) (t 3)) collect (* i 1)) #(1 10 100))))
      (is equal '((210d0)) (ugen-output 'lw-dot 1 :args '((list 7 8 9))))
      (eval '(nami:defugen lw-scale ((x :expand nil))
              (let ((v (loop for i below (case (length x) (1 1) (2 2) (t 3)) collect (+ i 1))))
                (aref (+ (* 2 v) v 1) 1))))
      (is equal '((7d0)) (ugen-output 'lw-scale 1 :args '((list 7 8))))
      (is equal '((7d0)) (ugen-output 'lw-scale 1 :args '((list 7 8 9))))
      (eval '(nami:defugen lw-solve ((x :expand nil))
              (aref (* 2 (solve (if (= (length x) 1) (identity-mat 5) (mat (2 0) (0 4)))
                                (mat* (transpose (if (= (length x) 1) (mat (1)) (mat (1 2) (3 4)))) (vec 1 1))))
                    1)))
      (is equal '((3d0)) (ugen-output 'lw-solve 1 :args '((list 7 8))))
      (eval '(nami:defugen lw-choose ((x :expand nil))
              (mref (if (= (length x) 1) (mat (1)) (mat (1 2) (3 4))) 1 1)))
      (is equal '((4d0)) (ugen-output 'lw-choose 1 :args '((list 7 8))))
      ;; No value is chosen at one channel.
      (eval '(nami:defugen lw-ecase ((x :expand nil))
              (let ((v (ecase (length x) (2 #(1 2)) (3 #(3 4))))
                    (m (ecase (length x) (2 (mat (2 0) (1 4))) (3 (identity-mat 2)))))
                (+ (dot v #(1 10)) (mref m 1 0) (aref (+ v #(1 1)) 0) (aref (mat* m v) 0)
                   (aref (solve m v) 0) (mref (transpose m) 0 1)))))
      (is equal '((27.5d0)) (ugen-output 'lw-ecase 1 :args '((list 7 8))))
      (is equal '((53d0)) (ugen-output 'lw-ecase 1 :args '((list 7 8 9))))
      (eval '(nami:defugen lw-state ((x :expand nil))
              (state (s #(0 0)))
              (setf s (if (= (length x) 1) #(1 2 3) (vec (+ (aref s 0) 1) 5)))
              (aref s 0)))
      (is equal '((1d0 2d0)) (ugen-output 'lw-state 2 :args '((list 7 8))))
      ;; A call whose width gives shapes that do not agree is an error naming it.
      (loop for (call . parts) in '(((lw-dot (list 1 2)) "LW-DOT" "a vector of 2" "a vector of 3")
                                    ((lw-dot 1) "LW-DOT" "2 to 8")
                                    ((lw-solve 1) "LW-SOLVE" "MAT*" "a 1 x 1 matrix")
                                    ((lw-choose 1) "LW-CHOOSE" "a 1 x 1 matrix")
                                    ((lw-state 1) "LW-STATE" "a state array of 2" "a vector of 3"))
            do (check-message (compile-message '() `((out 0 ,call))) call parts))
      ;; One that no width can repair is an error at the definition.
      (dolist (body '((dot #(1 2) (vec (if (= (length x) 1) 1 2) 1 1))
                      (+ (vec (chan x 0) 1) #(1 2 3))
                      (mref (mat ((if (= (length x) 1) 1 2))) 1 0)))
        (check-message (handler-case (progn (eval `(nami:defugen lw-bad ((x :expand nil)) ,body)) nil)
                         (nami:synth-compile-error (c) (nami:synth-compile-error-message c)))
                       body '("a "))))))

;;; SOLVE-NEWTON (lisp/src/compiler/newton.lisp; docs/spec.md, "solve-newton";
;;; plan 3b4 Task 6)

(defun non-finite-p (x)
  (or (sb-ext:float-nan-p x) (sb-ext:float-infinity-p x)))

(defun ref-newton (step x &key (max-iterations 8) (tolerance 1d-9))
  "Newton's method from X, a list: (FUNCALL STEP x), a list, is the step at x. It
stops after a step all of whose elements are below TOLERANCE, or before one that
would make an element of x infinite or NaN."
  (loop repeat max-iterations
        for s = (funcall step x)
        for next = (mapcar #'- x s)
        until (some #'non-finite-p next)
        do (setf x next)
        until (every (lambda (e) (< (abs e) tolerance)) s))
  x)

(defun run-newton (form inputs frames &rest options &key (simd t) &allow-other-keys)
  "The channels of FORM, in which U0, U1, ... are INPUTS."
  (declare (ignore simd))
  (nami::define-synthdef 'newton-run '()
    `((out 0 (let ,(loop for nil in inputs for k from 0
                         collect `(,(intern (format nil "U~D" k) '#:nami-engine/measure-tests) (%input ,k)))
               ,form)))
    :internal t)
  (apply #'am:run-synthdef 'newton-run :frames frames :inputs inputs options))

(defun check-newton (form inputs reference what)
  "Checks the one channel of FORM (RUN-NEWTON) against REFERENCE, a function of the
inputs' values at a sample, with SIMD and without."
  (let ((want (with-ieee-arithmetic
                (apply #'map '(vector double-float) (lambda (&rest us) (+ 0d0 (apply reference us))) inputs))))
    (dolist (simd '(t nil))
      (check-bit-equal (first (run-newton form inputs (length want) :simd simd)) want
                       (format nil "~A, ~:[scalar~;SIMD~]" what simd)))))

(defun newton-sine (amplitude frequency frames)
  (let ((out (make-array frames :element-type 'double-float)))
    (dotimes (n frames out)
      (setf (aref out n) (* amplitude (sin (+ (/ (* 2 pi frequency n) 48000d0) 0.3d0)))))))

;;; The diode clipper: v - u + 2 r Is sinh(v / vt) = 0, r = 2200, Is = 2.52e-9,
;;; vt = 0.04568.

(defparameter *diode*
  '(lambda (v)
    (let* ((a (/ v 0.04568d0)) (e (exp a)) (g (exp (- a))))
      (+ (- v u0) (* 2 2200 2.52d-9 (/ (- e g) 2)))))
  "The clipper's function, U0 its input.")

(defun ref-diode-step (u)
  "The step of *DIODE*, its derivative by the rules in their order."
  (let ((k (* (* 2d0 2200d0) 2.52d-9)) (vt 0.04568d0))
    (lambda (x)
      (let* ((v (first x)) (a (/ v vt)) (e (exp a)) (g (exp (- a)))
             (da (/ 1d0 vt))
             (f (+ (- v u) (* k (/ (- e g) 2d0))))
             (df (+ 1d0 (* k (/ (- (* e da) (* g (- da))) 2d0)))))
        (list (/ f df))))))

(defparameter *diode-start*
  '(let ((q (/ (abs u0) (* 2 2200 2.52d-9))))
    (* (select (< u0 0) -1 1) (min (abs u0) (* 0.04568d0 (log (+ q (sqrt (+ (* q q) 1))))))))
  "The smaller of |u| and vt asinh(|u| / (2 r Is)), with u's sign.")

(define-test newton-diode
  ;; From 0 it doesn't converge in 8 iterations at every sample above about 1 V:
  ;; this is about the bits, not the solution.
  (at::with-scratch-synthdef-cache (cache)
    (dolist (amplitude '(0.1d0 1d0 3d0 10d0))
      (let ((inputs (list (newton-sine amplitude 997.3d0 2000))))
        (check-newton `(solve-newton ,*diode* 0) inputs
                      (lambda (u) (first (ref-newton (ref-diode-step u) '(0d0))))
                      (format nil "~A V" amplitude))
        ;; Other options than the defaults.
        (check-newton `(solve-newton ,*diode* (* u0 1/8) :max-iterations 3 :tolerance 1/100) inputs
                      (lambda (u) (first (ref-newton (ref-diode-step u) (list (* u 0.125d0))
                                                     :max-iterations 3 :tolerance 1d-2)))
                      (format nil "~A V, 3 iterations" amplitude))))))

(define-test newton-converged
  (at::with-scratch-synthdef-cache (cache)
    (dolist (amplitude '(0.1d0 1d0 10d0 100d0 1000d0))
      (dolist (frequency '(103.7d0 997.3d0 8999.1d0))
        (let ((inputs (list (newton-sine amplitude frequency 2000))))
          (flet ((run (iterations)
                   (first (run-newton `(solve-newton ,*diode* ,*diode-start* :max-iterations ,iterations)
                                      inputs 2000))))
            (check-bit-equal (run 8) (run 64) (format nil "~A V, ~A Hz" amplitude frequency))))))))

(defmacro newton-rule (form f df)
  "(form reference): FORM of X and P, and a function of (x p) giving its value F and
derivative DF, written by the rules."
  `(list ',form (lambda (x p) (declare (ignorable x p)) (values ,f ,df))))

(defun newton-rules ()
  (list
   (newton-rule (+ x p) (+ x p) 1d0)
   (newton-rule (+ (* p x) (* x x)) (+ (* p x) (* x x)) (+ p (+ x x)))
   (newton-rule (- (* p x) (exp x)) (- (* p x) (exp x)) (- p (exp x)))
   (newton-rule (- p x) (- p x) (- 1d0))
   (newton-rule (- (exp x)) (- (exp x)) (- (exp x)))
   (newton-rule (* (sin x) (exp x)) (* (sin x) (exp x)) (+ (* (cos x) (exp x)) (* (sin x) (exp x))))
   (newton-rule (/ x p) (/ x p) (/ 1d0 p))
   (newton-rule (/ p x) (/ p x) (/ (- (/ p x)) x))
   (newton-rule (/ (sin x) (+ 2 (* p x))) (/ (sin x) (+ 2d0 (* p x)))
                (/ (- (cos x) (* (/ (sin x) (+ 2d0 (* p x))) p)) (+ 2d0 (* p x))))
   (newton-rule (sqrt (+ 2 (* p x))) (sqrt (+ 2d0 (* p x))) (/ p (* 2d0 (sqrt (+ 2d0 (* p x))))))
   (newton-rule (exp (* p x)) (exp (* p x)) (* (exp (* p x)) p))
   (newton-rule (log (+ 2 (* p x))) (log (+ 2d0 (* p x))) (/ p (+ 2d0 (* p x))))
   (newton-rule (sin (* p x)) (sin (* p x)) (* (cos (* p x)) p))
   (newton-rule (cos (* p x)) (cos (* p x)) (- (* (sin (* p x)) p)))
   (newton-rule (tan (* p x)) (tan (* p x)) (* (+ 1d0 (* (tan (* p x)) (tan (* p x)))) p))
   (newton-rule (abs (* p x)) (abs (* p x)) (if (>= (* p x) 0) p (- p)))
   (newton-rule (min (* p x) (exp x)) (min (* p x) (exp x)) (if (< (* p x) (exp x)) p (exp x)))
   (newton-rule (max (* p x) (sin x)) (max (* p x) (sin x)) (if (> (* p x) (sin x)) p (cos x)))
   (newton-rule (+ x (max (* p x) 0)) (+ x (max (* p x) 0d0)) (+ 1d0 (if (> (* p x) 0) p 0d0)))
   (newton-rule (select (> x p) (* 3 x) (exp x)) (if (> x p) (* 3d0 x) (exp x)) (if (> x p) 3d0 (exp x)))
   (newton-rule (+ (* p x) (floor (* 3 x))) (+ (* p x) (ffloor (* 3d0 x))) p)
   (newton-rule (+ (* p x) (< x p) (>= x 0)) (+ (+ (* p x) (if (< x p) 1d0 0d0)) (if (>= x 0) 1d0 0d0)) p)
   ;; Through a value of several channels, LET, a loop and the choosing forms.
   (newton-rule (mix (* (list x p) (list p x))) (+ (* x p) (* p x)) (+ p p))
   (newton-rule (loop for i below 3 sum (* (+ i 1) (sin x)))
                (+ (+ (* 1d0 (sin x)) (* 2d0 (sin x))) (* 3d0 (sin x)))
                (+ (+ (* 1d0 (cos x)) (* 2d0 (cos x))) (* 3d0 (cos x))))
   (newton-rule (let ((y (* p x))) (if (= 1 1) (chan (list 1 (exp y)) 1) y)) (exp (* p x)) (* (exp (* p x)) p))))

(define-test newton-derivative
  (at::with-scratch-synthdef-cache (cache)
    ;; One step from x, so the result is x - f / f'.
    (let ((inputs (list (am:white-noise 1000 :seed 60) (am:white-noise 1000 :seed 61))))
      (loop for (form reference) in (newton-rules)
            do (check-newton `(solve-newton (lambda (x) ,(subst 'u1 'p form)) u0 :max-iterations 1) inputs
                             (lambda (x p)
                               (let ((s (multiple-value-bind (f df) (funcall reference x p) (/ f df))))
                                 (if (non-finite-p s) x (- x s))))
                             form)))
    ;; :DERIVATIVE, the same expression as the compiler's.
    (let ((inputs (list (newton-sine 3d0 997.3d0 2000))))
      (loop for got in (run-newton `(solve-newton ,*diode* 0
                                      :derivative (lambda (w)
                                                    (let* ((a (/ w 0.04568d0)) (da (/ 1 0.04568d0)))
                                                      (+ 1 (* (* 2 2200 2.52d-9)
                                                              (/ (- (* (exp a) da) (* (exp (- a)) (- da))) 2))))))
                                   inputs 2000)
            do (check-bit-equal got (first (run-newton `(solve-newton ,*diode* 0) inputs 2000))
                                "the diode's :derivative")))
    ;; It replaces the compiler's: the chord method, and a function with none.
    (let ((inputs (list (am:white-noise 500 :seed 62))))
      (check-newton '(solve-newton (lambda (x) (- (* x x) 2 (* 1/8 u0))) 1 :derivative (lambda (x) 3)) inputs
                    (lambda (u)
                      (first (ref-newton (lambda (x) (list (/ (- (- (* (first x) (first x)) 2d0) (* 0.125d0 u)) 3d0)))
                                         '(1d0))))
                    "a constant derivative")
      (check-newton '(solve-newton (lambda (x) (- (f64 (i32 (* 8 x))) (* 8 u0))) 0 :derivative (lambda (x) 8)) inputs
                    (lambda (u)
                      (first (ref-newton (lambda (x) (list (/ (- (ftruncate (* 8d0 (first x))) (* 8d0 u)) 8d0)))
                                         '(0d0))))
                    "integers with :derivative"))))

(define-test newton-ties
  (at::with-scratch-synthdef-cache (cache)
    ;; Where a slope has two answers: ABS at 0 takes that of its argument, and MIN
    ;; and MAX of equal arguments that of the second. One step from Z = 0, a tie,
    ;; and in the second channel from -2, where there is none.
    (loop for (f . want) in '(((- (abs x) 1) 1d0 -1d0) ; the other slope gives -1 at the tie
                              ((- (abs (- x)) 1) -1d0 -1d0)
                              ((- (min x (* 3 x)) 3) 1d0 1d0) ; and here 3
                              ((- (min (* 3 x) x) 3) 3d0 1d0)
                              ((- (max x (* 3 x)) 3) 1d0 3d0)
                              ((- (max (* 3 x) x) 3) 3d0 3d0))
          do (is equal want (output-values `(solve-newton (lambda (x) ,f) (list z (- z 2)) :max-iterations 1)
                                           :params '((z 0d0)))
                 "~S" f))))

(defparameter *circle*
  '(lambda (v) (let ((x (aref v 0)) (y (aref v 1))) (vec (- (+ (* x x) (* y y)) 4 u0) (- (* x y) 1))))
  "x^2 + y^2 = 4 + u, x y = 1.")

(defun ref-circle-step (u)
  (lambda (v)
    (destructuring-bind (x y) v
      (ref-solve (list (list (+ x x) (+ y y)) (list y x))
                 (list (- (- (+ (* x x) (* y y)) 4d0) u) (- (* x y) 1d0))))))

(define-test newton-vector
  (at::with-scratch-synthdef-cache (cache)
    ;; The root of x^2 + y^2 = 4, x y = 1 near (2, 0.6).
    (loop for got in (run-newton `(channels (solve-newton ,*circle* (vec 2 0.6d0)))
                                 (list (coerce #(0d0) '(simple-array double-float (*)))) 1)
          for want in (list (/ (+ (sqrt 6d0) (sqrt 2d0)) 2d0) (/ (- (sqrt 6d0) (sqrt 2d0)) 2d0))
          do (true (<= (abs (- (aref got 0) want)) 1d-12) "~S, not ~S" (aref got 0) want))
    ;; The same steps as the reference, from starts all over the plane: on x = y
    ;; and x = -y the matrix is singular. Every element must be below the
    ;; tolerance to stop.
    (let ((inputs (list (am:white-noise 2000 :seed 63)
                        (map '(simple-array double-float (*)) (lambda (x) (/ (ffloor (* 8 x)) 2d0))
                             (am:white-noise 2000 :seed 64))
                        (map '(simple-array double-float (*)) (lambda (x) (/ (ffloor (* 8 x)) 2d0))
                             (am:white-noise 2000 :seed 65)))))
      (dolist (k '(0 1))
        (check-newton `(aref (solve-newton ,*circle* (vec u1 u2) :max-iterations 5 :tolerance 1/100) ,k) inputs
                      (lambda (u x y) (nth k (ref-newton (ref-circle-step u) (list x y)
                                                         :max-iterations 5 :tolerance 1d-2)))
                      (format nil "element ~D" k))
        (check-newton `(aref (solve-newton ,*circle* (vec u1 u2) :max-iterations 5 :tolerance 1/100
                                           :derivative (lambda (v)
                                                         (let ((x (aref v 0)) (y (aref v 1)))
                                                           (mat ((+ x x) (+ y y)) (y x)))))
                             ,k)
                      inputs
                      (lambda (u x y) (nth k (ref-newton (ref-circle-step u) (list x y)
                                                         :max-iterations 5 :tolerance 1d-2)))
                      (format nil "element ~D, :derivative" k))))))

(define-test newton-bad-step
  ;; exp(a x) = b from x = 1. In channel 1, a is 0 (f' = 0: the step is infinite,
  ;; and NaN where b is 1), then 1000 (exp overflows: the step is NaN). It stops
  ;; where it is; the other channels don't notice.
  (at::with-scratch-synthdef-cache (cache)
    (flet ((samples (function) (let ((out (make-array 300 :element-type 'double-float)))
                                 (dotimes (n 300 out) (setf (aref out n) (funcall function n)))))
           (form (channels)
             `(solve-newton (lambda (x) (- (exp (* (list ,@(loop for k in channels collect (nth k '(u0 u1 u2)))) x))
                                           (list ,@(loop for k in channels collect (nth k '(u3 u4 u5))))))
                            1)))
      (let* ((noise (loop for k below 4 collect (am:white-noise 300 :seed (+ 70 k))))
             (inputs (list (samples (lambda (n) (+ 1.5d0 (aref (first noise) n))))
                           (samples (lambda (n) (cond ((< n 100) 0d0) ((< n 200) 1000d0) (t 1d0))))
                           (samples (lambda (n) (+ 1.5d0 (aref (second noise) n))))
                           (samples (lambda (n) (+ 1.5d0 (aref (third noise) n))))
                           (samples (lambda (n) (if (evenp n) 1d0 2d0)))
                           (samples (lambda (n) (+ 1.5d0 (aref (fourth noise) n)))))))
        (dolist (simd '(t nil))
          (destructuring-bind (a bad b) (run-newton (form '(0 1 2)) inputs 300 :simd simd)
            (false (some #'non-finite-p bad))
            (true (every (lambda (x) (= x 1d0)) (subseq bad 0 200)) "not left at its start")
            (check-bit-equal bad
                             (with-ieee-arithmetic
                               (map '(vector double-float)
                                    (lambda (a b)
                                      (first (ref-newton (lambda (x)
                                                           (let ((y (exp (* a (first x)))))
                                                             (list (/ (- y b) (* y a)))))
                                                         '(1d0))))
                                    (second inputs) (fifth inputs)))
                             "the reference")
            (destructuring-bind (a2 b2) (run-newton (form '(0 2)) inputs 300 :simd simd)
              (check-bit-equal a a2 "the channel before")
              (check-bit-equal b b2 "the channel after")))))
      ;; A vector stops as a whole: one element's step is infinite.
      (let ((inputs (list (samples (lambda (n) (if (< n 5) 0d0 1d0))))))
        (loop for got in (run-newton '(channels (solve-newton
                                                 (lambda (v) (vec (- (aref v 0) 3) (- (* u0 (aref v 1)) 2)))
                                                 #(1 1)))
                                     inputs 10)
              for want in '(3d0 2d0)
              do (is equal (append (make-list 5 :initial-element 1d0) (make-list 5 :initial-element want))
                     (coerce got 'list)))))))

(defun ref-line-step (a)
  "The step of a x = 10 and, for a second element, y = 3."
  (lambda (v) (cons (/ (- (* a (first v)) 10d0) a) (mapcar (lambda (y) (- y 3d0)) (rest v)))))

(define-test newton-step-overflow
  ;; a x = 10 with a = 5e-308, from x = 1e308: x and the step, -1e308, are finite,
  ;; but x - step isn't. x stays, and the channels beside it don't notice.
  (let ((step (with-ieee-arithmetic (first (funcall (ref-line-step 5d-308) '(1d308))))))
    (false (non-finite-p step))
    (true (non-finite-p (with-ieee-arithmetic (- 1d308 step)))))
  (at::with-scratch-synthdef-cache (cache)
    (at::with-scratch-ugens (nso-number nso-first nso-second nso-held)
      (eval '(nami:defugen nso-number (a start) (solve-newton (lambda (x) (- (* a x) 10)) start)))
      ;; It stops the other element too, whose step is ordinary.
      (loop for (name k) in '((nso-first 0) (nso-second 1))
            do (eval `(nami:defugen ,name (a start)
                        (aref (solve-newton (lambda (v) (vec (- (* a (aref v 0)) 10) (- (aref v 1) 3))) (vec start 1))
                              ,k))))
      (eval '(nami:defugen nso-held (a)
              (state (last 0))
              (setf last (solve-newton (lambda (x) (- (* a x) 10)) last))
              last))
      (labels ((samples (function)
                 (let ((out (make-array 300 :element-type 'double-float)))
                   (dotimes (n 300 out) (setf (aref out n) (funcall function n)))))
               (check (form middle-a middle-start value reference)
                 ;; VALUE is the middle channel's at samples 100 to 199, where it overflows.
                 (let ((as (list (am:white-noise 300 :seed 80) (samples middle-a) (am:white-noise 300 :seed 81)))
                       (starts (list (am:white-noise 300 :seed 82) (samples middle-start)
                                     (am:white-noise 300 :seed 83))))
                   (dolist (simd '(t nil))
                     (let ((got (run-newton form (append as starts) 300 :simd simd)))
                       (is = 3 (length got))
                       (true (every (lambda (x) (= x value)) (subseq (second got) 100 200)) "~S moved" form)
                       (loop for g in got
                             for a in as
                             for start in starts
                             for k from 0
                             do (check-bit-equal g (with-ieee-arithmetic
                                                     (map '(vector double-float) (funcall reference) a start))
                                                 (format nil "~S, channel ~D, ~:[scalar~;SIMD~]" form k simd))))))))
        (flet ((small-a (n) (if (<= 100 n 199) 5d-308 2d0))
               (large-start (n) (if (<= 100 n 199) 1d308 1d0)))
          (check '(nso-number (list u0 u1 u2) (list u3 u4 u5)) #'small-a #'large-start 1d308
                 (lambda () (lambda (a x) (first (ref-newton (ref-line-step a) (list x))))))
          (check '(nso-first (list u0 u1 u2) (list u3 u4 u5)) #'small-a #'large-start 1d308
                 (lambda () (lambda (a x) (first (ref-newton (ref-line-step a) (list x 1d0))))))
          (check '(nso-second (list u0 u1 u2) (list u3 u4 u5)) #'small-a #'large-start 1d0
                 (lambda () (lambda (a x) (second (ref-newton (ref-line-step a) (list x 1d0)))))))
        ;; Held: x reaches 1e308 at sample 99, stays there, and comes back after 199.
        (check '(nso-held (list u0 u1 u2))
               (lambda (n) (cond ((< n 99) 2d0) ((= n 99) 1d-307) ((< n 200) 5d-308) (t 2d0)))
               (constantly 0d0) (/ 10d0 1d-307)
               (lambda ()
                 (let ((last 0d0))
                   (lambda (a start)
                     (declare (ignore start))
                     (setf last (first (ref-newton (ref-line-step a) (list last))))))))))))

(define-test newton-simd
  ;; Each channel stops by itself: three channels are three runs of one, for
  ;; which the number of iterations differs, called directly, in a ugen that
  ;; holds its last solution, and for a vector in a ugen.
  (at::with-scratch-synthdef-cache (cache)
    (at::with-scratch-ugens (newton-held newton-circle newton-gate)
      (eval `(nami:defugen newton-held (u0)
              (state (last 0))
              (setf last (solve-newton ,*diode* (max -4 (min 4 last))))
              last))
      (eval `(nami:defugen newton-circle (u0) (dot (solve-newton ,*circle* #(2 0.6d0)) #(1 10))))
      ;; Only the tolerance and only the start follow the input.
      (eval '(nami:defugen newton-gate (u0 (start :default 1))
              (solve-newton (lambda (x) (- (* x x) 2)) start :tolerance (abs u0))))
      (let ((inputs (list (newton-sine 0.1d0 997.3d0 1000) (newton-sine 10d0 331.7d0 1000)
                          (newton-sine 1d0 5003.9d0 1000))))
        (dolist (form `((solve-newton ,*diode* 0)
                        (solve-newton ,*diode* (* 1/2 u0) :max-iterations 20)
                        (newton-held u0)
                        (newton-circle u0)
                        (newton-gate u0)
                        (newton-gate 1/8 (+ 2 u0))
                        (+ (newton-held (saw u0)) (newton-held u0))))
          (dolist (simd '(t nil))
            (let ((wide (run-newton (subst '(list u0 u1 u2) 'u0 form) inputs 1000 :simd simd)))
              (is = 3 (length wide) "~S has ~D channels" form (length wide))
              (loop for got in wide
                    for input in inputs
                    for k from 0
                    do (check-bit-equal got (first (run-newton form (list input) 1000 :simd simd))
                                        (format nil "~S, channel ~D, ~:[scalar~;SIMD~]" form k simd))))))
        ;; The state holds what the reference holds.
        (let ((last 0d0))
          (check-newton '(newton-held u0) (list (third inputs))
                        (lambda (u) (setf last (first (ref-newton (ref-diode-step u) (list (max -4d0 (min 4d0 last)))))))
                        "held"))))))

(defparameter *diode-pair*
  '(lambda (v)
    (let* ((x (aref v 0)) (y (aref v 1)) (a (/ x 0.04568d0)))
      (vec (+ (- (+ x (* u1 y)) u0) (* 2200 2.52d-9 (- (exp a) (exp (- a))))) (- (+ (* u1 x) y) 1/4))))
  "Two nodes coupled by U1, one with the diodes of *DIODE*, U0 its input.")

(define-test newton-clamped-start
  ;; Ten samples at which the matrix is nearly singular (its determinant about
  ;; 1e-4) throw a held start far away. Clamped, it finds its way back to the bits
  ;; of a run without them; unclamped, exp overflows from there and it sticks, so
  ;; these samples do test the clamp.
  (at::with-scratch-synthdef-cache (cache)
    (at::with-scratch-ugens (ncs-held ncs-clamped)
      (loop for (name start) in '((ncs-held (vec a b)) (ncs-clamped (vec (max -4 (min 4 a)) (max -4 (min 4 b)))))
            do (eval `(nami:defugen ,name (u0 u1)
                        (state (a 0) (b 0))
                        (let ((v (solve-newton ,*diode-pair* ,start)))
                          (setf a (aref v 0))
                          (setf b (aref v 1))
                          (list a b)))))
      (let* ((frames 4800)
             (drive (newton-sine 1d0 997.3d0 frames))
             (good (make-array frames :element-type 'double-float :initial-element 0.5d0))
             (bad (copy-seq good)))
        (flet ((run (name coupling simd)
                 (run-newton `(,name u0 u1) (list drive coupling) frames :simd simd)))
          ;; The determinant is 1 + (2 r Is / vt) cosh(x / vt) - u1^2: small at x, the
          ;; solution just before them.
          (let ((x (aref (first (run 'ncs-clamped good t)) 99))
                (k (/ (* 2 2200 2.52d-9) 0.04568d0)))
            (fill bad (sqrt (- (+ 1 (* k (cosh (/ x 0.04568d0)))) 1d-4)) :start 100 :end 110))
          (dolist (simd '(t nil))
            (loop for clean in (run 'ncs-clamped good simd)
                  for clamped in (run 'ncs-clamped bad simd)
                  for held in (run 'ncs-held bad simd)
                  for k from 0
                  do (check-bit-equal (subseq clamped 3800) (subseq clean 3800)
                                      (format nil "clamped, element ~D, ~:[scalar~;SIMD~]" k simd))
                     (true (every (lambda (x) (= x (aref held 110))) (subseq held 110))
                           "element ~D does not stick without the clamp" k)
                     (false (some #'non-finite-p held)))))))))

(define-test newton-places
  ;; Where it can be, and what its function may use.
  (at::with-scratch-synthdef-cache (cache)
    (at::with-scratch-ugens (np-shape np-root np-wide np-choose np-square-root np-elapsed)
      (eval '(nami:defugen np-shape (x) (+ (* x x) (loop for i below 2 sum (* i x)))))
      (eval '(nami:defugen np-root (a (start :default 1)) (solve-newton (lambda (x) (- (np-shape x) a)) start)))
      (eval '(nami:defugen np-wide ((a :expand nil))
              (mix (solve-newton (lambda (x) (- (* x x) a)) (if (= (length a) 1) 1 (list 1 2 3))))))
      (eval '(nami:defugen np-choose ((a :expand nil))
              (let ((x (solve-newton (lambda (x) (- (* x x) 4)) (ecase (length a) (2 1) (3 #(1 -1))))))
                (if (= (length a) 2) x 0))))
      (eval '(nami:defugen np-square-root (a) (solve-newton (lambda (x) (- (* x x) a)) 1)))
      (eval '(nami:defugen np-elapsed () (node-elapsed :samples)))
      (loop for (form . want) in
            '(;; Computed once per event, and in the ugen of a call.
              ((solve-newton (lambda (x) (- (* x x) c)) 1) 2)
              ((np-root 6) 2)
              ((np-root (list 6 (* c 3))) 2 3)
              ((np-wide (list c 9 16)) 9)
              ((np-choose (list 1 2)) 2)
              ;; The start's and the function's channels.
              ((solve-newton (lambda (x) (- (* x x) c)) (list 1 -1)) 2 -2)
              ((solve-newton (lambda (x) (- (* x x) (list c 9))) 1) 2 3)
              ((solve-newton (lambda (x) (- (* x x) (list c 9))) (list 1 -1 -1)) 2 -3 -2)
              ;; A start, function or derivative with fewer channels than x wraps, when each
              ;; channel still uses its own x only.
              ((solve-newton (lambda (x) (- (* x x) (list c 9 16))) (list 1 -1)) 2 -3 4)
              ((solve-newton (lambda (x) (- x 1)) (list 1 -1) :derivative (lambda (x) (list 1 2 4))
                             :max-iterations 1)
               1 0 1)
              ((solve-newton (lambda (x) (list 5 (- (chan x 1) c))) (list 1 2 3) :derivative (lambda (x) 2)
                             :max-iterations 1)
               -3/2 3 1/2)
              ((solve-newton (lambda (x) (list 5 c)) (list 1 2 3) :derivative (lambda (x) 2) :max-iterations 1)
               -3/2 0 1/2)
              ((solve-newton (lambda (x) (list 5 c)) (list 1 2 3) :derivative (lambda (x) (list 2 4))
                             :max-iterations 1)
               -3/2 1 1/2)
              ((solve-newton (lambda (x) (- x c)) (list 1 2 3) :derivative (lambda (x) (list 1 2)) :max-iterations 1)
               4 3 4)
              ((solve-newton (lambda (x) (- x c)) (list 1 2 3) :derivative (lambda (x) (list 2 (chan x 1)))
                             :max-iterations 1)
               5/2 3 7/2)
              ;; Used in f: state and random numbers from outside it, the time, another
              ;; solution, one that doesn't use x, also in a ugen, a loop that doesn't.
              ((let ((z (z1 c)) (n (* 0 (white-noise)))) (solve-newton (lambda (x) (+ (- x z) n)) 1)) 0)
              ((solve-newton (lambda (x) (- x (sample-time) 3)) 0) 3)
              ((let ((y (solve-newton (lambda (x) (- (* x x) c)) 1))) (solve-newton (lambda (x) (- (* x y) 6)) 1)) 3)
              ((solve-newton (lambda (x) (- x (solve-newton (lambda (y) (- (* y y) c)) 1))) 1) 2)
              ((solve-newton (lambda (x) (- x (np-square-root c))) 1) 2)
              ((solve-newton (lambda (x) (- x (np-square-root (list c 9)))) 1) 2 3)
              ((solve-newton (lambda (x) (- x (loop for i below (i64 c) :max 8 sum i))) 0) 6)
              ;; In loops: one per iteration of a constant count, or one for all.
              ((loop for i below 3 sum (solve-newton (lambda (x) (- (* 2 x) i)) 0)) 3/2)
              ((loop for i below (i64 c) :max 8 sum (solve-newton (lambda (x) (- (* 2 x) c)) 0)) 8)
              ((fb (y) (solve-newton (lambda (x) (- (* 2 x) y c)) 0)) 2)
              ;; Several forms, of which the last counts; integers beside x.
              ((solve-newton (lambda (x) 1 (- x (i32 c) (select (> (i32 c) 3) 1 0))) 0) 5)
              ((solve-newton (lambda (x) (- (* 2 x) c)) (i32 c)) 2)
              ;; It stops after a step below the tolerance, not after one equal to it: the
              ;; steps are 1/2 and 1/4.
              ((solve-newton (lambda (x) x) 1 :derivative (lambda (x) 2) :tolerance 1/2) 1/4)
              ;; A vector as a vector.
              ((dot #(1 10) (solve-newton (lambda (v) (- (* 2 v) (vec c 6))) (vec 0 0))) 32)
              ((channels (solve-newton (lambda (v) (- (mat* (mat (2 0) (0 4)) v) (vec c 8))) #(0 0))) 2 2))
            do (let ((got (output-values form :params '((c 4d0)))))
                 (is = (length want) (length got) "~S has ~D channels" form (length got))
                 (loop for g in got
                       for w in want
                       do (true (= g w) "~S: ~S, not ~S" form g w))))
      ;; The node's time isn't memory of f's: it is one number at each sample, here 5.
      (dolist (elapsed '((node-elapsed :samples) (np-elapsed)))
        (is equal '(8d0) (output-values `(solve-newton (lambda (x) (- x ,elapsed 3)) 0) :frame 5)))))
  ;; Its range is unbounded, whatever its function's.
  (nami::define-synthdef 'newton-ranged '((c :range (1 2))) '((out 0 c)))
  (is equal '(:newton (solve-newton (lambda (x) (- (* x x) c)) 1))
      (nth-value 2 (nami:synthdef-value-range 'newton-ranged '(solve-newton (lambda (x) (- (* x x) c)) 1))))
  (finish (nami::define-synthdef 'newton-ranged '()
            '((out 0 (delay-n (saw 220) (solve-newton (lambda (x) (- (* 9 x) 1)) 1) :max 1/2))))))

(define-test newton-errors
  (at::with-scratch-ugens (ne-state ne-wide ne-loop ne-solve ne-bad)
    (eval '(nami:defugen ne-state (x) (state (s 0)) (setf s (+ s x)) s))
    (eval '(nami:defugen ne-wide ((a :expand nil)) (z1 (mix a)))) ; compiled for each width, at the call
    (eval '(nami:defugen ne-loop (x n) (loop for i below (i64 n) :max 4 sum (* i x))))
    (eval '(nami:defugen ne-solve (a) (solve-newton (lambda (x) (- (* x x) a)) 1)))
    (loop for (form . parts) in
          '(;; No memory in f, nor in the derivative, though the same value outside is no error.
            ((solve-newton (lambda (x) (- x (z1 c))) 0) "SOLVE-NEWTON" "no memory" "Z1")
            ((let ((z (z1 c))) (solve-newton (lambda (x) (- (+ x z) (z1 c))) 0)) "SOLVE-NEWTON" "no memory" "Z1")
            ((solve-newton (lambda (x) (z1 x)) 0) "no memory" "Z1")
            ((solve-newton (lambda (x) (fb (y) (+ x (* 1/2 y)))) 0) "no memory" "FB")
            ((solve-newton (lambda (x) (local-feedback (y :delay 9) (+ x y))) 0) "no memory" "LOCAL-FEEDBACK")
            ((solve-newton (lambda (x) (- x (delay-n c 1/10 :max 1))) 0) "no memory" "DELAY-N")
            ((solve-newton (lambda (x) (ne-state x)) 0) "no memory" "NE-STATE")
            ((let ((z (ne-state c))) (solve-newton (lambda (x) (- (+ x z) (ne-state c))) 0)) "no memory" "NE-STATE")
            ((solve-newton (lambda (x) (ne-wide (list x 1 2 3))) 0) "no memory" "but NE-WIDE does")
            ((solve-newton (lambda (x) (- x (sin-osc 220))) 0) "no memory" "SIN-OSC")
            ((solve-newton (lambda (x) (- x (white-noise))) 0) "no memory" "WHITE-NOISE")
            ((solve-newton (lambda (x) (- x 1)) 0 :derivative (lambda (x) (z1 x))) "no memory" "Z1")
            ;; Integer operations on x, by name.
            ((solve-newton (lambda (x) (- (i32 x) c)) 0) "SOLVE-NEWTON" "I32" ":DERIVATIVE")
            ((solve-newton (lambda (x) (- x (logand (i64 x) 3))) 0) "I64" ":DERIVATIVE")
            ((solve-newton (lambda (x) (select (> (u8 x) 3) x 1)) 0) "U8" ":DERIVATIVE")
            ;; The options.
            ((solve-newton (lambda (x) x) 0 :max-iterations 0) ":MAX-ITERATIONS" "1 to 64" "0")
            ((solve-newton (lambda (x) x) 0 :max-iterations 65) ":MAX-ITERATIONS" "1 to 64" "65")
            ((solve-newton (lambda (x) x) 0 :max-iterations 5/2) ":MAX-ITERATIONS" "1 to 64" "5/2")
            ((solve-newton (lambda (x) x) 0 :max-iterations c) ":MAX-ITERATIONS" "1 to 64" "C")
            ((solve-newton (lambda (x) x) 0 :tolerance (list 1 2)) ":TOLERANCE" "one channel")
            ((solve-newton (lambda (x) x) 0 :tolerance) "SOLVE-NEWTON")
            ((solve-newton (lambda (x) x) 0 :steps 3) ":STEPS")
            ((solve-newton (lambda (x) x) 0 :tolerance 1 :tolerance 1) ":TOLERANCE" "twice")
            ((solve-newton (lambda (x) x)) "SOLVE-NEWTON" "start")
            ;; The function.
            ((solve-newton c 0) "SOLVE-NEWTON" "(LAMBDA (x)")
            ((solve-newton (lambda (x y) x) 0) "(LAMBDA (x)")
            ((solve-newton (lambda (x)) 0) "(LAMBDA (x)")
            ((solve-newton (lambda (1) 2) 0) "(LAMBDA (x)")
            ((solve-newton (lambda (x) x) 0 :derivative 1) ":DERIVATIVE" "(LAMBDA (x)")
            ;; Shapes.
            ((solve-newton (lambda (v) (vec 1 2 (aref v 0))) #(1 2)) "a vector of 2" "a vector of 3")
            ((solve-newton (lambda (v) (aref v 0)) #(1 2)) "a vector of 2" "a number")
            ((solve-newton (lambda (x) (vec x 1)) 0) "a number" "a vector of 2")
            ((solve-newton (lambda (x) (list x (list 1 2))) 0) "nested")
            ((solve-newton (lambda (x) x) (list 1 (list 2 3))) "nested")
            ((solve-newton (lambda (x) x) (mat (1 2))) "a 1 x 2 matrix")
            ((solve-newton (lambda (x) x) xs) "XS" "array")
            ((solve-newton (lambda (v) v) #(1 2) :derivative (lambda (v) v)) ":DERIVATIVE" "a 2 x 2 matrix"
             "a vector of 2")
            ((solve-newton (lambda (x) x) 0 :derivative (lambda (x) (mat (x)))) ":DERIVATIVE" "a number"
             "a 1 x 1 matrix")
            ;; A derivative that is 0 whatever x is.
            ((solve-newton (lambda (x) (- c 1)) 0) "SOLVE-NEWTON" "derivative" "0")
            ((solve-newton (lambda (x) (floor x)) 0) "SOLVE-NEWTON" "derivative" "0")
            ((solve-newton (lambda (x) (* 0 x)) 0) "SOLVE-NEWTON" "derivative" "0")
            ((solve-newton (lambda (x) x) 0 :derivative (lambda (x) 0)) "SOLVE-NEWTON" "derivative" "0")
            ((solve-newton (lambda (v) (vec (aref v 0) (* 2 (aref v 0)))) #(1 2)) "SOLVE-NEWTON" "derivative"
             "element 1 of X")
            ((solve-newton (lambda (v) (vec (dot v v) c)) #(1 2)) "SOLVE-NEWTON" "derivative" "element 1 of the function")
            ;; Each channel is solved on its own.
            ((solve-newton (lambda (x) (- (mix x) c)) (list 1 2)) "SOLVE-NEWTON" "channel" "vector")
            ((solve-newton (lambda (x) (- (list (chan x 1) (chan x 0)) c)) (list 1 2)) "channel" "vector")
            ;; Of three channels of x, the third takes f's or the derivative's first. The error
            ;; names the one that needs the other channel.
            ((solve-newton (lambda (x) (list (- (chan x 0) 1) (- (chan x 1) 2))) (list 1 2 3))
             "Channel 2 of the function" "channel 0" "vector")
            ((solve-newton (lambda (x) (* 2 (list (chan x 0) (chan x 1)))) (list 1 1 1))
             "Channel 2 of the function" "channel 0" "vector")
            ((solve-newton (lambda (x) (- (* x x) c)) (list 1 1 1)
                           :derivative (lambda (x) (list (* 2 (chan x 0)) (* 2 (chan x 1)))))
             "Channel 2 of :DERIVATIVE of SOLVE-NEWTON" "channel 0" "vector")
            ((solve-newton (lambda (x) (- (* x x) c)) (list 1 1) :derivative (lambda (x) (* 2 (mix x))))
             "Channel 0 of :DERIVATIVE of SOLVE-NEWTON" "channel 1" "vector")
            ;; A derivative that is 0 on one channel, worked out or given, the last narrower
            ;; than x.
            ((solve-newton (lambda (x) (list 5 (- (chan x 1) c))) (list 1 2 3))
             "SOLVE-NEWTON has no step" "the derivative of channel 0 of the function is 0")
            ((solve-newton (lambda (x) (list (- (chan x 0) c) (* 2 (chan x 1)) 7)) (list 1 2 3))
             "the derivative of channel 2 of the function is 0")
            ((solve-newton (lambda (x) (- x c)) (list 1 2 3) :derivative (lambda (x) (list 1 0 2)))
             "the derivative of channel 1 of the function is 0")
            ((solve-newton (lambda (x) (- x c)) (list 1 2 3) :derivative (lambda (x) (list 1 0)))
             "the derivative of channel 1 of the function is 0")
            ;; In a runtime loop's body, a runtime loop on x, one in another's function.
            ((loop for i below (i64 c) :max 4 sum (solve-newton (lambda (x) (- x i)) 0)) "SOLVE-NEWTON" "runtime LOOP")
            ((loop for i below (i64 c) :max 4 sum (solve-newton (lambda (x) (- x c)) i)) "SOLVE-NEWTON" "runtime LOOP")
            ((loop for i below (i64 c) :max 4 sum (ne-solve i)) "SOLVE-NEWTON" "runtime LOOP")
            ((solve-newton (lambda (x) (loop for i below (i64 c) :max 4 sum (* i x))) 0) "SOLVE-NEWTON" "runtime LOOP")
            ((solve-newton (lambda (x) (loop for i below (i64 x) :max 4 sum i)) 0) "SOLVE-NEWTON" "runtime LOOP")
            ((solve-newton (lambda (x) (ne-loop x c)) 0) "runtime LOOP whose count or body")
            ((solve-newton (lambda (x) (ne-loop c x)) 0) "runtime LOOP whose count or body")
            ;; Runtime loops in f that x has no part in: the error is the loops' own.
            ((solve-newton (lambda (x) (- x (loop for i below (i64 c) :max 4 sum (loop for j below i :max 4 sum j)))) 0)
             "inside another runtime LOOP's body")
            ((solve-newton (lambda (x) (- x (loop for i below (i64 c) :max 4 sum (ne-loop i c)))) 0)
             "inside another runtime LOOP's body")
            ((solve-newton (lambda (x) (- x (loop for i below (i64 c) :max 4 sum (ne-solve i)))) 0)
             "A SOLVE-NEWTON inside a runtime LOOP's body")
            ((loop for i below (i64 c) :max 4
                   sum (solve-newton (lambda (x) (- x (loop for j below (i64 c) :max 4 sum j))) i))
             "A SOLVE-NEWTON inside a runtime LOOP's body")
            ;; One that depends on the x of the function around it, or of the next one out.
            ((solve-newton (lambda (x) (- x (loop for i below (i64 c) :max 4 sum (loop for j below 3 sum (* i j x))))) 0)
             "runtime LOOP whose count or body")
            ((solve-newton (lambda (x) (- x (solve-newton (lambda (y) (- y (loop for i below (i64 x) :max 4 sum i))) 0)))
                           0)
             "runtime LOOP whose count or body")
            ((solve-newton (lambda (x) (- x (solve-newton (lambda (y) (- y x)) 0))) 0) "inside the function of another")
            ((solve-newton (lambda (x) (- x (ne-solve x))) 0) "inside the function of another")
            ;; An unbounded result.
            ((delay-n c (solve-newton (lambda (x) (- x 1)) 0)) "maximum" ":MAX" "SOLVE-NEWTON"))
          do (check-message (compile-message '((c 1d0) (xs :type (array :max 4))) `((out 0 ,form))) form parts))
    (loop for (body . parts) in
          '((((state (s 0)) (solve-newton (lambda (x) (setf s x) (- x 1)) 0)) "no memory" "SETF")
            (((solve-newton (lambda (x) (- a 1)) 0)) "derivative" "0"))
          do (check-message (handler-case (progn (eval `(nami:defugen ne-bad (a) ,@body)) nil)
                              (nami:synth-compile-error (c) (nami:synth-compile-error-message c)))
                            body parts)))
  (dolist (name '(solve-newton loop-newton))
    (fail (nami::register-ugen name '() '(1d0)) 'error)))
