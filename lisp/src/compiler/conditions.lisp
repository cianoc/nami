(in-package #:nami)

;;;; IF, WHEN, UNLESS, COND, CASE and ECASE (spec, "The language"): they
;;;; choose while the body compiles, as Lisp's choose while it runs. The
;;;; condition must be known then; only the chosen forms are compiled, in
;;;; place, so the IR holds no trace of the choice. The other forms cost
;;;; nothing, and their errors are not found. SELECT chooses per sample.
;;;;
;;;; A condition is known (KNOWN-VALUE) when it is built from
;;;;
;;;;   numbers, keywords, T and NIL (and pi, the number the compiler emits)
;;;;   variables that LET or LET* bound to a known form. SETF sets only state
;;;;     variables, so nothing changes one. Any other binding (a parameter, an
;;;;     input, state, LOOP's and feedback's variables) is not known, and one
;;;;     inside another hides it, as names do.
;;;;   literal inputs of a ugen (:one-of): its body is compiled for each of
;;;;     their values, as if a LET bound the input to it (defugen.lisp)
;;;;   (length x) of an array of fixed length, or of a flat signal
;;;;   the operators of *CONDITION-OPERATORS*, AND and OR
;;;;   the forms of this file, when what they choose is known
;;;;
;;;; and is computed with rationals, exactly: a float counts as the double the
;;;; compiler would emit for it. No computed value reaches the emitted code.
;;;;
;;;; NIL is false, T and keywords are true, and a number as a condition is an
;;;; error, as an argument of NOT and as one that AND or OR tests: any but the
;;;; last. Otherwise AND and OR give the values Lisp's give, from left to right,
;;;; and stop as they do: (and nil x) is known whatever X is, and (or nil 3) is 3.
;;;;
;;;; In a ugen, (length x) of an :expand nil input is the call's width. A choice
;;;; that fails because of that width (an ECASE without a match, a division by
;;;; zero, no form chosen where a value is needed) is a SYNTH-WIDTH-ERROR: at
;;;; the ugen's definition, where the input is one channel wide, it is left to
;;;; the calls (COMPILE-WIDTH-ERROR). So is an error from the width of a value
;;;; chosen that way (NOTE-CHOICE).

(defparameter *condition-operators*
  '(("=" 1 nil = t) ("/=" 1 nil /= t) ("<" 1 nil < t) ("<=" 1 nil <= t) (">" 1 nil > t) (">=" 1 nil >= t)
    ("+" 1 nil + t) ("-" 1 nil - t) ("*" 1 nil * t) ("/" 1 nil / t)
    ("MIN" 1 nil min t) ("MAX" 1 nil max t) ("ABS" 1 1 abs t)
    ("MOD" 2 2 mod t) ("REM" 2 2 rem t) ("FLOOR" 1 2 floor t)
    ("EQ" 2 2 eql nil) ("EQL" 2 2 eql nil) ("NOT" 1 1 not nil))
  "The operators of a condition that compute all their arguments: (name
fewest-arguments most-arguments function numbers-only).")

(defvar *depends-on-width* nil
  "True once the condition being computed has used a width that a call may
change (NARROW-VALUE-P).")

(defstruct (known (:constructor make-known (form result error narrow)))
  "What a LET variable bound to a known form, or a literal input, is in a
condition (*LET-KNOWN*)."
  (form nil :read-only t)               ; the form it is bound to
  (result nil :read-only t)             ; a rational, a keyword, T or NIL
  (error nil :read-only t)              ; or the compile error that computing it is
  (narrow nil :read-only t)             ; true when a call's width may change it
  ;; Why FORM is no signal, a string; the KNOWN is then the variable's binding.
  (problem nil))

(defun choice-error (form control &rest args)
  "COMPILE-ERROR, with each form in the message on one line."
  (let ((*print-pretty* nil))
    (apply #'compile-error form control args)))

(defun width-choice-error (form control &rest args)
  "CHOICE-ERROR, but a SYNTH-WIDTH-ERROR when another width may be no error."
  (if *depends-on-width*
      (error 'synth-width-error
             :name *graph-name* :kind *graph-kind* :form form
             :message (let ((*print-pretty* nil)) (apply #'format nil control args)))
      (apply #'choice-error form control args)))

;;; Known values

(defun finite-number-p (x)
  "True when conditions, which compute exactly, can use the number X: it is no
infinity and no NaN."
  (or (rationalp x)
      (not (or (sb-ext:float-infinity-p x) (sb-ext:float-nan-p x)))))

(defun known-symbol-p (graph symbol)
  "True when SYMBOL stands for something in a condition: a keyword, T or NIL, a
variable in scope (whose value may still not be known) or pi."
  (or (typep symbol '(or keyword boolean))
      (and (assoc symbol (graph-params graph)) t)
      (string= (symbol-name symbol) "PI")))

(defun known-value (graph form)
  "Computes FORM, a condition or a part of one, by the rules above: (values
value known-p culprit narrow). VALUE is a rational, a keyword, T or NIL.
When KNOWN-P is false, CULPRIT is the first subform that is not known. NARROW
is true when VALUE depends on a width that a call may change. A form that is
an error in any case, such as (/ 1 0), signals it."
  (let ((*depends-on-width* nil))
    (multiple-value-bind (value known-p culprit) (compute-known graph form)
      (values value known-p culprit *depends-on-width*))))

(defun width-decides-p (graph form)
  "True when FORM is known, or an error, by a width that a call may change."
  (and *narrow-args*
       (let ((*single-floats* *single-floats*)) ; FORM is not emitted here
         (handler-case (nth-value 3 (known-value graph form))
           (synth-width-error () t)
           (synth-compile-error () nil)))))

(defun compute-known (graph form)
  "KNOWN-VALUE's first three values; sets *DEPENDS-ON-WIDTH*."
  (cond ((realp form) (values (exact-value form form) t))
        ((typep form '(or keyword boolean)) (values form t))
        ((symbolp form) (known-variable graph form))
        ((not (consp form)) (literal-error form))
        ((not (proper-list-p form)) (choice-error form "~S is not a proper list." form))
        ((not (symbolp (car form))) (choice-error form "~S is not an operator." (car form)))
        ((eq (car form) 'quote) (literal-error form))
        ((conditional-form-p form)
         (multiple-value-bind (chosen narrow) (chosen-forms graph form)
           (when narrow (setf *depends-on-width* t))
           (unless chosen
             (width-choice-error form "~A" (no-value-message form)))
           (compute-known graph (first (last chosen)))))
        (t
         (let* ((name (symbol-name (car form)))
                (operator (assoc name *condition-operators* :test #'string=)))
           (cond (operator (compute-operator graph form operator))
                 ((string= name "AND") (compute-and-or graph form t))
                 ((string= name "OR") (compute-and-or graph form nil))
                 ((string= name "LENGTH") (known-length graph form))
                 ;; An operator of the synth language is computed as the synth runs.
                 ((or (member name *reserved-operator-names* :test #'string=) (find-ugen (car form)))
                  (values nil nil form))
                 (t (choice-error form "Unknown operator ~S in a condition; it can use LENGTH, AND, OR, ~
                                        ~{~A~^, ~}."
                                  (car form) (mapcar #'first *condition-operators*))))))))

(defun literal-error (form)
  "FORM is a literal that no condition can use: a string, an array, 'a."
  (cond ((not (and (consp form) (rest form) (symbolp (second form))))
         (choice-error form "The literal ~S cannot be used in a condition, which takes numbers, ~
                             keywords, T and NIL." form))
        ((typep (second form) '(or keyword boolean))
         (choice-error form "~S is no value of a condition: write it without the quote, as ~S."
                       form (second form)))
        (t (choice-error form "~S is no value of a condition: use a keyword, as in :~A."
                         form (second form)))))

(defun exact-value (x form)
  "The rational of the literal X in FORM: that of the double emitted for a
float, whose single-float warning it gives too (LITERAL-DOUBLE)."
  (if (rationalp x)
      x
      (let ((double (literal-double x form)))
        (unless (finite-number-p x)
          (choice-error form "A condition computes exactly, so it cannot use ~S." x))
        (rational double))))

(defun known-variable (graph symbol)
  (let* ((binding (assoc symbol (graph-params graph)))
         (known (cdr (assoc binding *let-known* :test #'eq))))
    (cond ((matrix-value-p (cdr binding)) (matrix-error symbol))
          ((and binding (null known)) (values nil nil symbol))
          (known
           (when (known-error known)
             (error (known-error known)))
           (when (known-narrow known)
             (setf *depends-on-width* t))
           (values (known-result known) t))
          ((known-symbol-p graph symbol) (values (exact-value pi symbol) t))
          (t (unbound-variable-error symbol)))))

(defun compute-and-or (graph form and)
  "AND (else OR) of FORM's arguments."
  (let ((value and))
    (loop for (arg . more) on (rest form)
          do (multiple-value-bind (v known-p culprit) (compute-known graph arg)
               (unless known-p
                 (return-from compute-and-or (values nil nil culprit)))
               (when (and more (realp v))
                 (number-condition-error form "argument" (symbol-name (first form)) arg))
               (when (if and (not v) v)
                 (return-from compute-and-or (values v t)))
               (setf value v)))
    (values value t)))

(defun compute-operator (graph form operator)
  "FORM, a call of OPERATOR (an entry of *CONDITION-OPERATORS*)."
  (destructuring-bind (name least most function numbers) operator
    (let ((count (length (rest form)))
          (values '()))
      (unless (<= least count (or most count))
        (choice-error form "~A takes ~:[at least ~D~;~D~]~:[~; or ~:*~D~] argument~P, got ~D, in a ~
                            condition."
                      name most least (and most (/= least most) most) (or most least) count))
      (dolist (arg (rest form))
        (multiple-value-bind (value known-p culprit) (compute-known graph arg)
          (unless known-p
            (return-from compute-operator (values nil nil culprit)))
          (when (and numbers (not (realp value)))
            (choice-error form "~A takes numbers, not ~S, in a condition." name value))
          (push value values)))
      (setf values (nreverse values))
      (when (and (string= name "NOT") (realp (first values)))
        (number-condition-error form "argument" name (second form)))
      (when (and (member name '("/" "MOD" "REM" "FLOOR") :test #'string=)
                 (find 0 (or (rest values) (and (string= name "/") values))))
        (width-choice-error form "~:[~A~;Division~*~] by zero in ~S, in a condition."
                            (string= name "/") name form))
      (values (values (apply function values)) t))))

(defun known-length (graph form)
  "(length x) in a condition: the number of elements of an array of fixed
length, or of channels of a flat signal. X is compiled on a copy of GRAPH, so it
leaves no nodes."
  (let* ((graph (copy-graph graph))
         (*single-floats* *single-floats*) ; X is not emitted
         (*narrow-args* *narrow-args*))    ; its placeholders are the copy's
    (multiple-value-bind (value narrow) (call-noting-choice (lambda () (length-argument graph form)))
      (when (or narrow (and (not (array-value-p value)) (narrow-value-p graph value)))
        (setf *depends-on-width* t))
      (cond ((not (array-value-p value)) (values (graph-width graph value) t))
            ((array-value-literal-length value) (values (array-value-literal-length value) t))
            (t (values nil nil form))))))

;;; Choosing

(defparameter *conditional-operators* '("IF" "WHEN" "UNLESS" "COND" "CASE" "ECASE")
  "The forms that choose as the body compiles.")

(defun conditional-form-p (form)
  (and (consp form) (symbolp (car form)) (proper-list-p form)
       (member (symbol-name (car form)) *conditional-operators* :test #'string=)
       t))

(defun number-condition-error (form what operator test)
  "WHAT, the condition of OPERATOR (or an argument of NOT, AND or OR), is a
number: 0 is true in Lisp and false in SELECT, so it is neither."
  (choice-error form "The ~A ~S of ~A is a number, not true or false: compare it, as in (/= ~S 0)."
                what test operator test))

(defun no-value-message (form)
  (let ((*print-pretty* nil))
    (format nil "~S chooses no form, so it has no value, and its value is used here." form)))

(defun choice-value (graph form what test)
  "The value of TEST, WHAT (\"condition\" or \"key\") of the conditional FORM,
and whether it depends on a width that a call may change; a compile error that
points to SELECT when it is not known."
  (multiple-value-bind (value known-p culprit narrow) (known-value graph test)
    (unless known-p
      (choice-error form "The ~A ~S of ~A must be known when the body compiles, but ~:[it depends on ~
                           ~S, which is~;is~*~] known only as the synth runs. ~:[SELECT chooses~;~
                           SELECT-NTH and SELECT choose~]~:* per sample, computing every value: ~
                           (SELECT~:[ c a b~;-NTH i a b ...~])."
                     what test (symbol-name (first form)) (eq culprit test) culprit
                     (string= what "key")))
    (values value narrow)))

(defun chosen-forms (graph form)
  "The forms that the conditional FORM chooses, in order, perhaps none; and
whether the choice depends on a width that a call may change."
  (let ((name (symbol-name (first form)))
        (args (rest form))
        (narrow nil))
    (labels ((true-p (test)
               (multiple-value-bind (value n) (choice-value graph form "condition" test)
                 (when n (setf narrow t))
                 (when (realp value)
                   (number-condition-error form "condition" name test))
                 value))
             (check-clauses (clauses)
               (dolist (clause clauses)
                 (unless (and (consp clause) (proper-list-p clause))
                   (choice-error form "A clause of ~A must be a list, ~:[(keys form ...)~;(condition ~
                                        form ...)~], not ~S."
                                  name (string= name "COND") clause)))))
      (values
       (cond
         ((string= name "IF")
          (unless (<= 2 (length args) 3)
            (choice-error form "IF takes a condition and 1 or 2 forms, got ~D argument~:P." (length args)))
          (if (true-p (first args)) (list (second args)) (cddr args)))
         ((or (string= name "WHEN") (string= name "UNLESS"))
          (when (null args)
            (choice-error form "~A takes a condition and forms." name))
          (and (if (true-p (first args)) (string= name "WHEN") (string= name "UNLESS"))
               (rest args)))
         ((string= name "COND")
          (check-clauses args)
          (rest (find-if #'true-p args :key #'first)))
         (t
          (when (null args)
            (choice-error form "~A takes a key and clauses." name))
          (check-clauses (rest args))
          (let ((clauses (case-clauses form name (rest args))))
            (multiple-value-bind (key n) (choice-value graph form "key" (first args))
              (when n (setf narrow t))
              (let ((clause (find-if (lambda (keys) (or (eq keys t) (member key keys))) clauses
                                     :key #'first)))
                (when (and (null clause) (string= name "ECASE"))
                  (let ((*depends-on-width* narrow))
                    (width-choice-error form "The key ~S of ECASE~:[ is ~S and~;~*~] matches none ~
                                              of its keys: ~{~S~^, ~}."
                                        (first args) (eql key (first args)) key
                                        (loop for (keys) in (rest args)
                                              append (if (listp keys) keys (list keys))))))
                (rest clause))))))
       narrow))))

(defun case-clauses (form name clauses)
  "CLAUSES of FORM, a CASE or ECASE (NAME), as (keys . forms) each, KEYS a list
of known values, or T for CASE's last clause when it takes any key."
  (loop for ((keys . forms) . more) on clauses
        for any = (and (string= name "CASE") (symbolp keys)
                       (or (eq keys t) (otherwise-p keys)))
        do (when (and any more)
             (choice-error form "The clause ~S of CASE takes any key, so it must be the last one." keys))
        collect (cons (or any
                          (loop for key in (if (listp keys) keys (list keys))
                                collect (cond ((realp key) (exact-value key form))
                                              ((typep key '(or keyword boolean)) key)
                                              (t (choice-error form "~S is not a key of ~A: a key is a ~
                                                                     number, a keyword, T or NIL." key name)))))
                      forms)))

(defun otherwise-p (x)
  (and (symbolp x) (not (keywordp x)) (string= (symbol-name x) "OTHERWISE")))

(defun chosen-form (graph form)
  "FORM or, when it is a conditional that chooses one form, what that is in turn:
for the places where a literal or a LIST counts as written."
  (if (not (conditional-form-p form))
      form
      (let ((floats *single-floats*))
        (multiple-value-bind (chosen narrow)
            (handler-case (chosen-forms graph form)
              (synth-width-error (e) (if *width-check* '() (error e))))
          (cond ((and chosen (null (rest chosen)))
                 (note-choice narrow)
                 (chosen-form graph (first chosen)))
                ;; FORM is compiled as it is, with its warnings.
                (t (setf *single-floats* floats)
                   form))))))

;;; Compiling

(defun compile-conditional (graph form statement array-allowed &optional dropped)
  "The value of the forms that the conditional FORM chooses, compiled in its
place like the body of a LET: statements when STATEMENT is true, the last one's
value an array or a matrix only when ARRAY-ALLOWED lets it (*ARRAY-ALLOWED*).
When it chooses none, NIL if its value is DROPPED, else a compile error."
  (multiple-value-bind (chosen narrow)
      (handler-case (chosen-forms graph form)
        (synth-width-error (e)
          (if *width-check*
              (return-from compile-conditional (width-placeholder graph :chosen t))
              (error e))))
    (cond (chosen
           (note-choice narrow)
           (let ((value (compile-forms graph chosen statement array-allowed dropped)))
             (if (and narrow (shaped-value-p value)) (narrowed-shape value) value)))
          (dropped nil)
          ((and narrow *width-check*) (width-placeholder graph :chosen t))
          (t (let ((*depends-on-width* narrow))
               (width-choice-error form "~A" (no-value-message form)))))))

(defun compile-let-value (graph form)
  "FORM as the value of a LET variable: (values binding known). BINDING is its
value (COMPILE-VALUE) and KNOWN a KNOWN when conditions can compute it, else NIL.
A known form that is no signal, such as a keyword or (floor 7 2), is its KNOWN
in both places."
  (let ((known (let ((*single-floats* *single-floats*)) ; warned by COMPILE-VALUE
                 (handler-case
                     (multiple-value-bind (value known-p culprit narrow) (known-value graph form)
                       (declare (ignore culprit))
                       (and known-p (make-known form value nil narrow)))
                   (synth-width-error (e) (make-known form nil e t))
                   ;; An error only if a condition uses it: (/ 4 (- 1 1)) is a signal.
                   (synth-compile-error (e) (make-known form nil e nil))))))
    (when (and known (or (null (known-error known)) (known-narrow known)))
      (let ((problem (no-signal-reason graph form)))
        (when problem
          (setf (known-problem known) problem)
          (unless (known-error known)
            (known-value graph form))   ; for its single-float warnings
          (return-from compile-let-value (values known known)))))
    (values (compile-value graph form :matrix) known)))

(defun no-signal-reason (graph form)
  "Why the known FORM is no signal, a string, or NIL when it is one."
  (cond ((consp form)
         (handler-case
             (let ((*single-floats* *single-floats*)
                   (*narrow-args* *narrow-args*))
               (compile-value (copy-graph graph) form)
               nil)
           (synth-compile-error (e) (synth-compile-error-message e))))
        ((typep form '(or keyword boolean)) (format nil "~S is not a signal." form))
        ((symbolp form)
         (let ((binding (cdr (assoc form (graph-params graph)))))
           (and (known-p binding) (known-problem binding))))))

(defun known-as-signal-error (symbol known)
  "The compile error of using SYMBOL, bound to KNOWN, as a signal."
  (choice-error symbol "~S is bound to ~S, which only a condition can use: ~A"
                symbol (known-form known) (known-problem known)))
