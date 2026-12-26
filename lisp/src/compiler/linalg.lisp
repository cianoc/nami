(in-package #:nami)

;;;; Small vectors and matrices (spec, "Vectors and matrices").
;;;;
;;;;   (vec a b ...)          a vector of 2 to 8 elements
;;;;   (mat (a b) (c d) ...)  a matrix, row by row, of 1 to 8 rows and columns
;;;;   (identity-mat n)       N a literal (WRITTEN-NUMBER)
;;;;   (aref v i) (mref m i j)  an element; I and J of MREF are literals
;;;;   + - * /                element by element, on operands of one shape and
;;;;                          one-channel numbers (ELEMENTWISE-OP)
;;;;   (dot u v) (mat* a b) (transpose m) (solve m v)
;;;;
;;;; They exist only while a body compiles: a vector is an ARRAY-VALUE
;;;; (graph.lisp) whose length is a constant from 2 to 8, so a vector literal, a
;;;; state array or a COLLECT of that length is one too; a matrix is a
;;;; MATRIX-VALUE. Their elements are ordinary one-channel nodes of one element
;;;; type, combined as the channels of LIST are (UNIFY-OPERANDS), so ranges,
;;;; rates, emission and SIMD across the channels of a ugen call need nothing
;;;; new. Only LET, the forms that choose (conditions.lisp) and the operators
;;;; above take a matrix; anywhere else it is a compile error (MATRIX-ERROR).
;;;;
;;;; The operations are nodes in the order of the textbook loops: a sum starts
;;;; with its first product and runs left to right.
;;;;
;;;; In a ugen, a call's width may decide a shape, as the length of an :expand
;;;; nil input decides that of a COLLECT (ARRAY-VALUE-NARROW). Shapes that don't
;;;; agree because of it are left to the calls (SHAPE-ERROR).

(defconstant +max-shape-size+ 8
  "The most elements of a vector, and the most rows and columns of a matrix.")

(defstruct (matrix-value (:constructor make-matrix-value (rows cols elements &optional narrow)))
  (rows 1 :read-only t)
  (cols 1 :read-only t)
  (elements '() :read-only t)           ; ROWS * COLS one-channel nodes of one type, row by row
  (narrow nil))                         ; true when a call's width decides the shape

(defun matrix-row-lists (matrix)
  "The rows of MATRIX, a list of elements each."
  (loop with elements = (matrix-value-elements matrix)
        repeat (matrix-value-rows matrix)
        collect (loop repeat (matrix-value-cols matrix) collect (pop elements))))

(defun matrix-of-rows (rows narrow)
  "The MATRIX-VALUE of ROWS, lists of elements of one length."
  (make-matrix-value (length rows) (length (first rows)) (reduce #'append rows) narrow))

(defun vector-of (graph elements narrow)
  "The ARRAY-VALUE of ELEMENTS, one-channel nodes of one type."
  (let ((n (length elements)))
    (make-array-value elements (add-node graph :const (list n :i64)) n
                      (if elements (graph-element graph (first elements)) :f64) n narrow)))

;;; Shapes

(defun shaped-value-p (value)
  (or (array-value-p value) (matrix-value-p value)))

(defun shape-elements (value)
  (if (matrix-value-p value) (matrix-value-elements value) (array-value-elements value)))

(defun shape-sizes (value)
  "The sizes of the shaped VALUE: (rows columns) of a matrix, (n) of a vector."
  (if (matrix-value-p value)
      (list (matrix-value-rows value) (matrix-value-cols value))
      (list (length (array-value-elements value)))))

(defun shape-narrow-p (value)
  "True when a call's width decides the shape of VALUE."
  (cond ((matrix-value-p value) (matrix-value-narrow value))
        ((array-value-p value) (array-value-narrow value))))

(defun narrowed-shape (value)
  "The shaped VALUE as one whose shape a call's width decides."
  (let ((copy (copy-structure value)))
    (if (matrix-value-p copy)
        (setf (matrix-value-narrow copy) t)
        (setf (array-value-narrow copy) t))
    copy))

(defun vector-value-p (value)
  (and (array-value-p value) (typep (array-value-literal-length value) `(integer 2 ,+max-shape-size+))))

(defun shape-text (graph value)
  "What VALUE is, for errors: \"a vector of 3\", \"a 2 x 3 matrix\", \"a number\"."
  (cond ((matrix-value-p value)
         (format nil "~:[a~;an~] ~D x ~D matrix" (= (matrix-value-rows value) 8)
                 (matrix-value-rows value) (matrix-value-cols value)))
        ((vector-value-p value) (format nil "a vector of ~D" (array-value-literal-length value)))
        ((and (array-value-p value) (array-value-literal-length value))
         (format nil "an array of ~D element~:P" (array-value-literal-length value)))
        ((array-value-p value) "an array whose length is known only as the synth runs")
        ((consp value) "a nested signal")
        ((= (graph-width graph value) 1) "a number")
        (t (format nil "a signal of ~D channels" (graph-width graph value)))))

(defun shape-error (graph form narrow stand-in control &rest args)
  "A compile error of FORM from the shapes of its operands. NARROW: a call's
width decides one of them, so another width may be no error; then, while a
ugen's body is checked at its definition, no error: returns STAND-IN, a shaped
value, or when it is NIL a node, that stands for the result (see
COMPILE-WIDTH-ERROR)."
  (let ((placeholder (let ((*choice-narrow* narrow)
                           (*print-pretty* nil)) ; each form on one line
                       (apply #'compile-width-error graph '() form control args))))
    (cond (stand-in (narrowed-shape stand-in))
          (t (note-stand-in graph placeholder)
             placeholder))))

(defun matrix-error (form)
  (compile-error form "~S is a matrix, which is not a signal: take an element with (MREF m i j), I and ~
                       J literals." form))

;;; Operands

(defun compile-operand (graph form name arg)
  "The value of ARG, an operand of NAME (a string) in FORM: a signal, a vector or
a matrix. (While a ugen's body is checked, also an array whose length is a
vector's only in a wider call.)"
  (let ((value (compile-value graph arg :matrix)))
    (if (and (array-value-p value) (not (vector-value-p value)))
        (shape-error graph form (array-value-narrow value) value
                     "~A takes an array only as a vector, of 2 to ~D elements, and ~S is ~A: take an ~
                      element with (AREF a i)."
                     name +max-shape-size+ arg (shape-text graph value))
        value)))

(defun compile-elements (graph form name args)
  "The nodes of ARGS, the elements of the vector or matrix that NAME (a string)
makes in FORM: one channel each, of one type."
  (values
   (unify-operands
    graph form (intern name :keyword)
    (loop for arg in args
          for value = (compile-expression graph arg)
          collect (if (flat-width-1-p graph value)
                      (plain-signal graph value)
                      (compile-width-error graph value form
                                           "The elements of ~A are one channel each, and ~S is ~A. (The ~
                                            variable of a LOOP of constant count has a channel per ~
                                            iteration.)"
                                           name arg (shape-text graph value))))
    (literal-integers graph args))))

;;; + - * /

(defun elementwise-op (graph op args &key form literals)
  "APPLY-OP, or, when some of the values ARGS are vectors or matrices, OP on their
elements one by one: they must have one shape, and each other argument is one
channel, used by every element."
  (let ((shaped (remove-if-not #'shaped-value-p args)))
    (cond
      ((null shaped) (apply-op graph op args :form form :literals literals))
      ((notevery (lambda (v) (equal (shape-sizes v) (shape-sizes (first shaped)))) (rest shaped))
       (shape-error graph form (some #'shape-narrow-p shaped)
                    (or (find-if-not #'shape-narrow-p shaped) (first shaped))
                    "~A works element by element on operands of one shape, or with a number, not on ~
                     ~{~A~^ and ~}."
                    (arithmetic-name op) (mapcar (lambda (v) (shape-text graph v)) shaped)))
      (t
       (let* ((columns (loop for a in args
                             collect (cond ((shaped-value-p a) (shape-elements a))
                                           ((flat-width-1-p graph a) a)
                                           (t (compile-width-error
                                               graph a form
                                               "~A takes one channel beside ~A, not ~A."
                                               (arithmetic-name op) (shape-text graph (first shaped))
                                               (shape-text graph a))))))
              (elements (loop for k below (length (shape-elements (first shaped)))
                              collect (apply-op graph op
                                                (mapcar (lambda (c) (if (listp c) (nth k c) c)) columns)
                                                :form form :literals literals)))
              (narrow (some #'shape-narrow-p shaped)))
         (if (matrix-value-p (first shaped))
             (make-matrix-value (matrix-value-rows (first shaped)) (matrix-value-cols (first shaped))
                                elements narrow)
             (vector-of graph elements narrow)))))))

(defun arithmetic-name (op)
  "The name in the synth language of OP, one of + - * / or :neg."
  (if (eq op :neg) "-" (op-name op)))

;;; The operators

(defparameter *linalg-operators*
  '(("VEC" nil 0 compile-vec) ("MAT" nil 0 compile-mat) ("IDENTITY-MAT" 1 0 compile-identity-mat)
    ("MREF" 3 1 compile-mref) ("DOT" 2 2 compile-dot) ("MAT*" 2 2 compile-mat*)
    ("TRANSPOSE" 1 1 compile-transpose) ("SOLVE" 2 2 compile-solve))
  "(name arguments operands function): the number of arguments, NIL for any, and
how many of the first are compiled (COMPILE-OPERAND) before FUNCTION gets them,
after the graph and the form.")

(defun linalg-operator-p (name)
  (and (assoc name *linalg-operators* :test #'string=) t))

(defun compile-linalg-form (graph form name args)
  "The value of FORM, a call of NAME (a string, LINALG-OPERATOR-P) on ARGS."
  (destructuring-bind (count operands function) (rest (assoc name *linalg-operators* :test #'string=))
    (unless (or (null count) (= (length args) count))
      (compile-error form "~A takes ~D argument~:P, got ~D." name count (length args)))
    (let ((values (loop for arg in args
                        repeat operands
                        collect (compile-operand graph form name arg))))
      (if (some (lambda (v) (stand-in-p graph v)) values)
          (width-placeholder graph :chosen t)
          (apply function graph form (append values (nthcdr operands args)))))))

(defun compile-vec (graph form &rest args)
  (unless (<= 2 (length args) +max-shape-size+)
    (compile-error form "VEC takes 2 to ~D elements, got ~D." +max-shape-size+ (length args)))
  (vector-of graph (compile-elements graph form "VEC" args) nil))

(defun compile-mat (graph form &rest rows)
  (unless (<= 1 (length rows) +max-shape-size+)
    (compile-error form "MAT takes 1 to ~D rows, got ~D." +max-shape-size+ (length rows)))
  (dolist (row rows)
    (unless (and (listp row) (proper-list-p row))
      (compile-error form "A row of MAT is a list of its elements, as in (MAT (a b) (c d)), not ~S." row))
    (unless (<= 1 (length row) +max-shape-size+)
      (compile-error form "A row of MAT has 1 to ~D elements, got ~D." +max-shape-size+ (length row)))
    (unless (= (length row) (length (first rows)))
      (compile-error form "The rows of MAT must have one length: the first has ~D element~:P, ~S ~D."
                     (length (first rows)) row (length row))))
  (make-matrix-value (length rows) (length (first rows))
                     (compile-elements graph form "MAT" (reduce #'append rows))))

(defun chosen-number (graph form)
  "(values number narrow): WRITTEN-NUMBER of FORM, and whether a call's width
chose it."
  (multiple-value-bind (number narrow) (call-noting-choice (lambda () (written-number graph form)))
    (note-choice narrow)
    (values number narrow)))

(defun compile-identity-mat (graph form size)
  (multiple-value-bind (n narrow) (chosen-number graph size)
    (unless (typep n `(integer 1 ,+max-shape-size+))
      (compile-error form "IDENTITY-MAT takes a literal size from 1 to ~D, not ~S.~A"
                     +max-shape-size+ n (written-number-advice graph n)))
    (matrix-of-rows (loop for i below n
                          collect (loop for j below n collect (const-node graph (if (= i j) 1 0))))
                    narrow)))

(defun compile-mref (graph form matrix row column)
  (flet ((index (x)
           (multiple-value-bind (index narrow) (chosen-number graph x)
             (unless (typep index '(integer 0))
               (compile-error form "The indices of MREF must be literal non-negative integers, not ~S.~A"
                              index (written-number-advice graph index)))
             (values index narrow))))
    (multiple-value-bind (i i-narrow) (index row)
      (multiple-value-bind (j j-narrow) (index column)
        (cond ((not (matrix-value-p matrix))
               (shape-error graph form (shape-narrow-p matrix) nil
                            "MREF takes a matrix, not ~A." (shape-text graph matrix)))
              ((and (< i (matrix-value-rows matrix)) (< j (matrix-value-cols matrix)))
               (nth (+ (* i (matrix-value-cols matrix)) j) (matrix-value-elements matrix)))
              (t (shape-error graph form (or i-narrow j-narrow (matrix-value-narrow matrix)) nil
                              "The indices ~D ~D of MREF, from 0, are out of range for ~A."
                              i j (shape-text graph matrix))))))))

(defun dot-elements (graph form u v)
  "The products of the nodes U and V, lists of one length, summed left to right
from the first one."
  (reduce (lambda (sum product) (apply-op graph :+ (list sum product) :form form))
          (mapcar (lambda (x y) (apply-op graph :* (list x y) :form form)) u v)))

(defun compile-dot (graph form u v)
  (if (and (array-value-p u) (array-value-p v) (array-value-elements u)
           (equal (shape-sizes u) (shape-sizes v)))
      (dot-elements graph form (array-value-elements u) (array-value-elements v))
      (shape-error graph form (or (shape-narrow-p u) (shape-narrow-p v)) nil
                   "DOT takes two vectors of one length, not ~A and ~A."
                   (shape-text graph u) (shape-text graph v))))

(defun compile-mat* (graph form a b)
  (let ((narrow (or (shape-narrow-p a) (shape-narrow-p b))))
    (cond ((not (and (matrix-value-p a) (shaped-value-p b)
                     (= (matrix-value-cols a) (first (shape-sizes b)))))
           (shape-error graph form narrow (and (shaped-value-p b) b)
                        "MAT* takes a matrix, and a matrix with as many rows or a vector with as many ~
                         elements as the first has columns, not ~A and ~A."
                        (shape-text graph a) (shape-text graph b)))
          ((matrix-value-p b)
           (let ((columns (apply #'mapcar #'list (matrix-row-lists b))))
             (matrix-of-rows (loop for row in (matrix-row-lists a)
                                   collect (loop for column in columns
                                                 collect (dot-elements graph form row column)))
                             narrow)))
          (t (vector-of graph
                        (loop for row in (matrix-row-lists a)
                              collect (dot-elements graph form row (array-value-elements b)))
                        narrow)))))

(defun compile-transpose (graph form matrix)
  (if (matrix-value-p matrix)
      (matrix-of-rows (apply #'mapcar #'list (matrix-row-lists matrix)) (matrix-value-narrow matrix))
      (shape-error graph form (shape-narrow-p matrix) nil
                   "TRANSPOSE takes a matrix, not ~A." (shape-text graph matrix))))

(defun compile-solve (graph form matrix vector)
  (flet ((f64 (id) (convert-node graph id :f64)))
    (let ((narrow (or (shape-narrow-p matrix) (shape-narrow-p vector))))
      (if (and (matrix-value-p matrix) (array-value-p vector)
               (= (matrix-value-rows matrix) (matrix-value-cols matrix)
                  (length (array-value-elements vector))))
          (vector-of graph
                     (solve-elements graph form
                                     (mapcar (lambda (row) (mapcar #'f64 row)) (matrix-row-lists matrix))
                                     (mapcar #'f64 (array-value-elements vector)))
                     narrow)
          (shape-error graph form narrow (and (array-value-p vector) vector)
                       "SOLVE takes a square matrix and a vector with an element for each row, not ~A ~
                        and ~A."
                       (shape-text graph matrix) (shape-text graph vector))))))

;;; Linear systems

(defun solve-elements (graph form rows right)
  "The nodes x of the solution of ROWS x = RIGHT: ROWS are N lists of N f64 nodes
and RIGHT a list of N, of any widths that combine; errors name FORM. Gaussian
elimination, column by column, then back substitution from the last row.

The pivot of column K is the first row, from K on, whose element there has the
largest absolute value. Each channel picks its own as the synth runs: every
candidate is computed, and the rows are swapped with :if nodes, so there is no
branch and no index to go out of bounds. A NaN is never larger, nor is anything
larger than a NaN. A singular matrix has no single answer: a pivot of 0 gives
infinities or NaN, and one that rounding leaves a little off 0 finite values,
which may look ordinary. Only a pivot that is the constant 0, possible when N is
1, is a compile error."
  (let* ((n (length right))
         ;; ROWS, with RIGHT as column N.
         (a (make-array (list n (1+ n))
                        :initial-contents (mapcar (lambda (row r) (append row (list r))) rows right))))
    (flet ((op (op &rest operands) (apply-op graph op operands :form form))
           (row-number (i) (const-node graph i)))
      (dotimes (k n)
        (let ((pivot (row-number k))
              (largest (op :abs (aref a k k))))
          (loop for i from (1+ k) below n
                for size = (op :abs (aref a i k))
                for larger = (op :> size largest)
                do (setf pivot (op :if larger (row-number i) pivot)
                         largest (op :if larger size largest)))
          ;; Row K takes the pivot row, and that one row K.
          (loop for j from k to n
                for old = (aref a k j)
                do (loop for i from (1+ k) below n
                         for chosen = (op := pivot (row-number i))
                         do (setf (aref a k j) (op :if chosen (aref a i j) (aref a k j))
                                  (aref a i j) (op :if chosen old (aref a i j))))))
        (loop for i from (1+ k) below n
              for factor = (op :/ (aref a i k) (aref a k k))
              do (loop for j from (1+ k) to n
                       do (setf (aref a i j) (op :- (aref a i j) (op :* factor (aref a k j)))))))
      (let ((x (make-list n)))
        (loop for i from (1- n) downto 0
              do (let ((rest (aref a i n)))
                   (loop for j from (1+ i) below n
                         do (setf rest (op :- rest (op :* (aref a i j) (nth j x)))))
                   (setf (nth i x) (op :/ rest (aref a i i)))))
        x))))
