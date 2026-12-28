(in-package #:nami)

;;;; SOLVE-NEWTON (spec, "solve-newton"): Newton's method on a function that the
;;;; compiler differentiates.
;;;;
;;;;   (solve-newton (lambda (x) f ...) x0 &key (max-iterations 8) (tolerance 1d-9)
;;;;                 derivative)
;;;;
;;;; X is a number, or a vector (linalg.lisp) when X0 is one, and the function's
;;;; value, its last form's, has X's shape. MAX-ITERATIONS is a literal from 1 to
;;;; 64, TOLERANCE any one-channel value, and DERIVATIVE another function of X,
;;;; that gives the derivative in place of the compiler's: for a vector, the
;;;; matrix whose element i j is the derivative of f's element i by x's element j.
;;;;
;;;; One iteration computes f, its derivative f' and the step f / f' (for a vector,
;;;; SOLVE-ELEMENTS of the matrix and f). When an element of x - step is infinite or
;;;; NaN, as it is after any step that is, the channel stops, with x as it was.
;;;; Otherwise x becomes x - step, and the channel stops if every element of the
;;;; step is below TOLERANCE in absolute value. The value is the last x, converged or not.
;;;;
;;;; A start held in state must be clamped: a step can be huge but finite, and with
;;;; EXP in f every later sample can then overflow, so that x sticks at a finite,
;;;; wrong value for good.
;;;;
;;;; It is a runtime loop (loops.lisp, loop-ir.lisp) of its own kind, computed at
;;;; the rate of what it reads, at least block rate:
;;;;
;;;;   (id :loop count max)         MAX the most iterations, COUNT a constant of it
;;;;   (id :loop-carry L x0 w)      one per element of x
;;;;   (id :loop-newton L tolerance n . ids)
;;;;                                runs loop L: IDS are the N carries, the N steps,
;;;;                                and what the loop reads from outside it
;;;;   (id :loop-final carry run)   x's element after it
;;;;
;;;; and its nodes that x doesn't reach are outside the loop, computed once. Each
;;;; channel runs the loop on its own, one after another (NEWTON-LINES, emit.lisp),
;;;; and leaves it once it has stopped. So channel k of f may use channel k of x
;;;; only (LOOP-LANE finds what a channel needs).
;;;;
;;;; A function has no memory: it is computed a number of times that differs from
;;;; sample to sample. What has state in it is a compile error (MEMORY-ERROR), also
;;;; where x doesn't reach it; the value of such a form, from outside, is a number
;;;; like any other.

(defconstant +max-newton-iterations+ 64)

(defun memory-error (form name)
  "The compile error that FORM, a call of NAME (a string), is in the function of a
SOLVE-NEWTON."
  (compile-error form "The function of SOLVE-NEWTON has no memory (state, delays, feedback, random ~
                       numbers), but ~A does: compute it outside the function, and use its value there."
                 name))

;;; Differentiation

;;; A derivative is a node, or :ZERO or :ONE, for which no node is made: a term or
;;; a product with :ZERO is left out, and a factor of :ONE too. The operations are
;;; in the order written here, which decides the bits.

(defun derivative-node (graph derivative)
  "DERIVATIVE, a node, :ZERO or :ONE, as a node."
  (case derivative
    (:zero (const-node graph 0))
    (:one (const-node graph 1))
    (t derivative)))

(defun differentiate (graph form members value x)
  "The derivative of the node VALUE by X, a :loop-carry node, on each channel:
:ZERO, :ONE or a node; errors name FORM. MEMBERS (IR-LOOP-MEMBERS) says which
nodes a loop computes; the others don't depend on X."
  (let ((known (make-hash-table)))
    (labels ((node (d) (derivative-node graph d))
             (op (op &rest operands) (apply-op graph op (mapcar #'node operands) :form form))
             (negated (a) (if (eq a :zero) a (op :neg a)))
             (sum (a b) (cond ((eq a :zero) b) ((eq b :zero) a) (t (op :+ a b))))
             (difference (a b) (cond ((eq b :zero) a) ((eq a :zero) (negated b)) (t (op :- a b))))
             (product (a b)
               (cond ((or (eq a :zero) (eq b :zero)) :zero)
                     ((eq a :one) b)
                     ((eq b :one) a)
                     (t (op :* a b))))
             (quotient (a b) (if (eq a :zero) a (op :/ a b)))
             (choice (c a b) (if (and (eq a :zero) (eq b :zero)) a (op :if c a b)))
             (d (id)
               (cond ((= id x) :one)
                     ((null (aref members id)) :zero)
                     (t (multiple-value-bind (derivative found) (gethash id known)
                          (if found derivative (setf (gethash id known) (rule id)))))))
             (rule (y)
               (destructuring-bind (op &optional a b c &rest more) (rest (graph-node graph y))
                 (declare (ignore more))   ; a :pack's
                 (ecase op
                   (:loop-carry :zero)  ; another element of x
                   (:pack (let ((ds (mapcar #'d (cddr (graph-node graph y)))))
                            (if (every (lambda (d) (eq d :zero)) ds)
                                :zero
                                (add-node graph :pack (mapcar #'node ds)))))
                   (:chan (let ((da (d a))) (if (integerp da) (value-channel graph da b) da)))
                   (:neg (negated (d a)))
                   (:+ (sum (d a) (d b)))
                   (:- (difference (d a) (d b)))
                   (:* (sum (product (d a) b) (product a (d b))))
                   (:/ (quotient (difference (d a) (product y (d b))) b))
                   ((:sqrt :exp :log :sin :cos :tan :abs) (function-rule op y a (d a)))
                   (:min (choice (op :< a b) (d a) (d b)))
                   (:max (choice (op :> a b) (d a) (d b)))
                   (:if (choice a (d b) (d c)))
                   ((:floor :< :<= :> :>= := :/=) :zero))))
             (function-rule (op y a da)
               ;; The derivative of Y, (OP A), DA being A's.
               (if (eq da :zero)
                   da
                   (ecase op
                     (:sqrt (quotient da (op :* (const-node graph 2) y)))
                     (:exp (product y da))
                     (:log (quotient da a))
                     (:sin (product (op :cos a) da))
                     (:cos (negated (product (op :sin a) da)))
                     (:tan (product (op :+ :one (op :* y y)) da))
                     (:abs (choice (op :>= a :zero) da (negated da)))))))
      (d value))))

(defun check-differentiable (graph form members l values)
  "A compile error naming the first integer operation on x that VALUES, the
function's elements in the loop L of FORM, are computed from."
  (dotimes (lane (reduce #'max values :key (lambda (id) (graph-width graph id))))
    (loop for (id) in (graph-loop-lane graph members l values lane)
          for (op) = (rest (graph-node graph id))
          when (integer-element-p (graph-element graph id))
            do (compile-error form "SOLVE-NEWTON cannot differentiate ~A, an integer operation on its variable, ~
                                    in ~S; give it the derivative, as in :DERIVATIVE (LAMBDA (x) form ...)."
                              (if (eq op :convert) (graph-element graph id) (string-upcase (op-name op)))
                              (gethash id (graph-forms graph))))))

(defun zero-derivative-p (graph derivative)
  "True when DERIVATIVE (DIFFERENTIATE) is 0 whatever x is, as the code shows it."
  (or (eq derivative :zero)
      (and (integerp derivative)
           (destructuring-bind (op &optional value &rest more) (rest (graph-node graph derivative))
             (declare (ignore more))
             (and (eq op :const) (zerop value) (not (member derivative *narrow-args*)))))))

(defun zero-derivative-channel (graph derivative)
  "The first channel of DERIVATIVE, a :pack, that is 0 whatever x is, or NIL."
  (and (integerp derivative)
       (destructuring-bind (op &rest channels) (rest (graph-node graph derivative))
         (and (eq op :pack)
              (position-if (lambda (d) (zero-derivative-p graph d)) channels)))))

(defun zero-derivative (graph rows vector)
  "What is 0 whatever x is in the derivative ROWS, so that there is no step: a row
or a column, or for a number, not a VECTOR, all of it or a channel. A phrase, or
NIL."
  (flet ((zeros (lists)
           (position-if (lambda (l) (every (lambda (d) (zero-derivative-p graph d)) l)) lists)))
    (let ((row (zeros rows))
          (column (zeros (apply #'mapcar #'list rows))))
      (cond ((not vector)
             (let ((channel (zero-derivative-channel graph (first (first rows)))))
               (cond (row "the function")
                     (channel (format nil "channel ~D of the function" channel)))))
            (row (format nil "element ~D of the function" row))
            (column (format nil "the function by element ~D of X" column))))))

;;; Compiling

(defun parse-newton-function (form function what)
  "(values variable body) of FUNCTION, WHAT (a string) of the SOLVE-NEWTON FORM."
  (unless (and (consp function) (proper-list-p function) (>= (length function) 3)
               (symbolp (first function)) (string= (symbol-name (first function)) "LAMBDA")
               (consp (second function)) (proper-list-p (second function))
               (= (length (second function)) 1) (valid-variable-p (first (second function))))
    (compile-error form "~A of SOLVE-NEWTON must be written there, as (LAMBDA (x) form ...), not ~S."
                   what function))
  (values (first (second function)) (cddr function)))

(defun newton-options (form)
  "The options of FORM, a SOLVE-NEWTON, a plist."
  (let ((options (cdddr form)))
    (loop for (key . more) on options by #'cddr
          for seen = '() then (cons previous seen)
          for previous = key
          do (unless (member key '(:max-iterations :tolerance :derivative))
               (compile-error form "~S is not an option of SOLVE-NEWTON (:MAX-ITERATIONS :TOLERANCE ~
                                    :DERIVATIVE)." key))
             (unless more
               (compile-error form "Option ~S of SOLVE-NEWTON has no value." key))
             (when (member key seen)
               (compile-error form "Option ~S of SOLVE-NEWTON is given twice." key)))
    options))

(defun newton-start (graph form)
  "The value of FORM's X0: a flat signal, a vector, or a value that stands for one
of them (STAND-IN-P)."
  (let ((x0 (compile-operand graph form "SOLVE-NEWTON" (third form))))
    (when (matrix-value-p x0)
      (compile-error form "The start of SOLVE-NEWTON is a number or a vector, not ~A." (shape-text graph x0)))
    (when (consp x0)
      (compile-error form "The start of SOLVE-NEWTON must be flat, not nested; pick its elements with CHAN."))
    x0))

(defun compile-newton-function (graph form function what l x size matrix)
  "The f64 nodes of the value of FUNCTION, WHAT of FORM, of X, a value of the loop
L of a SOLVE-NEWTON: a list of rows, each a list. SIZE is X's length, NIL when it is
a number. The value has X's shape, or with MATRIX that of the derivative. Second
value: instead, a value that stands for FORM's, whose shapes a call's width
decides."
  (multiple-value-bind (variable body) (parse-newton-function form function what)
    (let ((value (call-with-loop-bindings graph (list (cons variable x))
                                          (lambda ()
                                            (let ((*newton-function* (cons l *newton-function*)))
                                              (compile-forms graph body nil :matrix))))))
      (flet ((f64 (nodes) (mapcar (lambda (id) (convert-node graph id :f64)) nodes)))
        (cond ((stand-in-p graph value) (values nil value))
              ((consp value)
               (compile-error form "~A of SOLVE-NEWTON must be flat, not nested; pick its elements with CHAN."
                              what))
              ((and (not size) (integerp value)) (list (f64 (list value))))
              ((and size matrix (matrix-value-p value) (equal (shape-sizes value) (list size size)))
               (mapcar #'f64 (matrix-row-lists value)))
              ((and size (not matrix) (array-value-p value) (equal (shape-sizes value) (list size)))
               (mapcar #'list (f64 (array-value-elements value))))
              (t (values nil
                         (shape-error graph form (or *choice-narrow* (shape-narrow-p value) (shape-narrow-p x))
                                      (and size x)
                                      "~A of SOLVE-NEWTON must give ~A, as X is ~A, not ~A."
                                      what
                                      (cond ((not size) "a number")
                                            (matrix (format nil "~:[a~;an~] ~D x ~:*~D matrix" (= size 8) size))
                                            (t (format nil "a vector of ~D" size)))
                                      (if size (shape-text graph x) "a number")
                                      (shape-text graph value)))))))))

(defun begin-newton (graph form x0 inits width iterations derivative)
  "Adds the loop of FORM and its functions' nodes to GRAPH, x's elements being
WIDTH channels wide and starting at INITS, X0's elements: (values loop carries
values derivatives), VALUES the function's elements and DERIVATIVES the rows of
DERIVATIVE, a function or NIL. A start narrower than x wraps. Fifth value:
instead of them, a value that stands for FORM's (COMPILE-NEWTON-FUNCTION)."
  (let* ((l (add-node graph :loop (list (add-node graph :const (list iterations :i64)) iterations) :intern nil))
         (carries (mapcar (lambda (init)
                            (add-node graph :loop-carry (list l (repack graph init width) width) :intern nil))
                          inits))
         (size (and (array-value-p x0) (length inits)))
         (x (if size (vector-of graph carries (array-value-narrow x0)) (first carries))))
    (flet ((rows (function what matrix)
             (multiple-value-bind (rows stand-in) (compile-newton-function graph form function what l x size matrix)
               (when stand-in
                 (return-from begin-newton (values nil nil nil nil stand-in)))
               rows)))
      (values l carries
              (mapcar #'first (rows (second form) "The function" nil))
              (and derivative (rows derivative ":DERIVATIVE" t))))))

(defun newton-width (graph form width begin)
  "The width of x in FORM, a number whose start is WIDTH channels wide: that or,
when it is wider, the width of the function's value, found by calling BEGIN
(BEGIN-NEWTON, a function of the graph and x's width) on copies of GRAPH."
  (flet ((trial (width)
           (let ((*single-floats* *single-floats*) ; warned once, by the real compile
                 (*narrow-args* *narrow-args*)     ; its placeholders are the trial's
                 (trial (copy-graph graph)))
             (multiple-value-bind (l carries values derivatives) (funcall begin trial width)
               (declare (ignore l carries))
               (reduce #'max (reduce #'append derivatives :initial-value values)
                       :key (lambda (id) (graph-width trial id)) :initial-value width)))))
    (let ((wide (trial width)))
      (unless (or (= wide width) (= (trial wide) wide))
        (compile-error form "The width of the function of SOLVE-NEWTON depends on the width of its variable."))
      wide)))

(defun newton-in-loop-error (form)
  "The compile error that a SOLVE-NEWTON depends on the iterations of a loop."
  (compile-error form "A SOLVE-NEWTON inside a runtime LOOP's body, or inside the function of another ~
                       (its start or its function depends on the loop's iterations, or on the other's ~
                       variable), is not supported."))

(defun check-newton-loop (graph form l carries values derivatives)
  "Compile errors of the loop L of FORM, x's elements being CARRIES, its
function's VALUES, and DERIVATIVES the rows that :DERIVATIVE gives, or NIL: inside
another loop, another in it, or a channel that needs another's x. Returns the
loops of GRAPH's nodes (IR-LOOP-MEMBERS)."
  (multiple-value-bind (members conflict) (ir-loop-members (graph-nodes graph))
    (when conflict
      (when (loop for node across (graph-nodes graph)
                  for (id op) = node
                  thereis (and (loop-run-op-p op) (/= (loop-run-loop node) l)
                               (not (eq op :loop-newton))
                               (or (eql (aref members id) l)
                                   (eql (aref members (third (graph-node graph (loop-run-loop node)))) l))))
        (loop-in-newton-error form)) ; in a ugen that the function calls
      (newton-in-loop-error form))
    (loop for (what . ids) in (list (cons "the function" values)
                                    (cons ":DERIVATIVE" (reduce #'append derivatives)))
          do (dotimes (lane (graph-width graph (first carries)))
               (loop for (id k) in (graph-loop-lane graph members l ids lane)
                     when (and (member id carries) (/= k lane))
                       do (compile-error form "Channel ~D of ~A of SOLVE-NEWTON depends on channel ~D of its ~
                                               variable, but each channel is solved on its own: to solve them ~
                                               together, make them a vector." lane what k))))
    members))

(defun graph-loop-lane (graph members l ids lane)
  "LOOP-LANE of the nodes IDS of GRAPH."
  (loop-lane (graph-nodes graph) members l (lambda (id) (graph-width graph id)) ids lane))

(defun derivative-rows (graph form l members carries values given)
  "The rows of the derivative, as DIFFERENTIATE gives them, of the function of
FORM, whose elements in the loop L are VALUES, by x's elements, CARRIES: GIVEN,
those of :DERIVATIVE, or when it is NIL worked out. MEMBERS as for DIFFERENTIATE."
  (or given
      (progn
        (check-differentiable graph form members l values)
        (loop for value in values
              collect (loop for x in carries
                            collect (differentiate graph form members value x))))))

(defun compile-solve-newton (graph form)
  "The value of FORM, a SOLVE-NEWTON (see the file comment): a flat f64 value, or a
vector."
  (unless (cddr form)
    (compile-error form "SOLVE-NEWTON takes a function and a start, as in (SOLVE-NEWTON (LAMBDA (x) form ~
                         ...) x0)."))
  (let* ((options (newton-options form))
         (iterations (chosen-number graph (getf options :max-iterations 8)))
         (derivative (getf options :derivative))
         (tolerance (compile-expression graph (getf options :tolerance 1d-9)))
         (x0 (newton-start graph form)))
    (unless (typep iterations `(integer 1 ,+max-newton-iterations+))
      (compile-error form ":MAX-ITERATIONS of SOLVE-NEWTON takes a literal integer from 1 to ~D, not ~S.~A"
                     +max-newton-iterations+ iterations (written-number-advice graph iterations)))
    (unless (flat-width-1-p graph tolerance)
      (setf tolerance (compile-width-error graph tolerance form ":TOLERANCE of SOLVE-NEWTON must be one channel.")))
    (when (stand-in-p graph x0)
      (return-from compile-solve-newton (width-placeholder graph :chosen t)))
    (let* ((tolerance (convert-node graph tolerance :f64))
           (vector (array-value-p x0))
           (inits (mapcar (lambda (id) (convert-node graph id :f64))
                          (if vector (array-value-elements x0) (list x0)))))
      (flet ((begin (graph width)
               (begin-newton graph form x0 inits width iterations derivative)))
        (multiple-value-bind (l carries values derivatives stand-in)
            ;; The elements of a vector are one channel each.
            (begin graph (if vector 1 (newton-width graph form (graph-width graph x0) #'begin)))
          (or stand-in
              (let* ((width (graph-width graph (first carries)))
                     ;; Narrower than x, they wrap, as an operand does.
                     (values (mapcar (lambda (id) (repack graph id width)) values))
                     (derivatives (loop for row in derivatives
                                        collect (loop for id in row collect (repack graph id width))))
                     (members (check-newton-loop graph form l carries values derivatives))
                     (rows (derivative-rows graph form l members carries values derivatives))
                     (zero (zero-derivative graph rows vector)))
                (if zero
                    (shape-error graph form (or *choice-narrow* (and vector (array-value-narrow x0))
                                                (narrow-value-p graph values))
                                 (and vector x0)
                                 "SOLVE-NEWTON has no step: the derivative of ~A is 0 whatever X is." zero)
                    (finish-newton graph l tolerance carries (newton-step graph form values rows vector)
                                   (and vector x0))))))))))

(defun newton-step (graph form values rows vector)
  "The nodes of the step at x, one per element: the function's VALUES by its
derivative, ROWS; for a VECTOR, the solution of the system they make."
  (cond (vector
         (solve-elements graph form (mapcar (lambda (row) (mapcar (lambda (d) (derivative-node graph d)) row)) rows)
                         values))
        ((eq (first (first rows)) :one) values)
        (t (list (apply-op graph :/ (append values (first rows)) :form form)))))

(defun finish-newton (graph l tolerance carries steps x0)
  "Adds the node that runs the loop L, x's elements being CARRIES and their
steps STEPS; returns x after it: a flat value, or a vector as X0 is."
  (let* ((n (length carries))
         (members (ir-loop-members (graph-nodes graph)))
         (outer (sort (remove-duplicates
                       (loop for lane below (graph-width graph (first carries))
                             append (nth-value 1 (graph-loop-lane graph members l
                                                                  (append steps carries (list tolerance)) lane))))
                      #'<))
         (run (add-node graph :loop-newton (list* l tolerance n (append carries steps outer)) :intern nil))
         (finals (mapcar (lambda (c) (add-node graph :loop-final (list c run) :intern nil)) carries)))
    (if x0
        (vector-of graph finals (array-value-narrow x0))
        (first finals))))
