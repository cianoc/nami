(in-package #:nami)

;;;; LOOP in the synth language (spec, "Arrays and loops"; plan 3b D5): a
;;;; subset of CL's LOOP.
;;;;
;;;;   (loop for v below n          v = 0, 1, ... (an i64)
;;;;         for v from a below b   v = a, a + 1, ... below b (to b: up to b);
;;;;                                FROM alone does not end (an i64)
;;;;         for x across array     x = each element, up to the current length
;;;;         ...                    several FOR clauses run in parallel and
;;;;                                stop at the shortest
;;;;         [:max m]               M a literal positive integer (WRITTEN-NUMBER),
;;;;                                at most 4096
;;;;         [when test]            only the iterations where TEST is not 0
;;;;         sum expr | maximize expr | minimize expr | collect expr | do form ...)
;;;;
;;;; SUM, MAXIMIZE and MINIMIZE fold the terms in iteration order (the first
;;;; term as it is, then (+ acc term), (max acc term) or (min acc term));
;;;; with no term (no iteration, or no test true) the value is 0. COLLECT
;;;; gives an array (graph.lisp) of the maximum's elements, one channel per
;;;; iteration, its length the number collected. DO evaluates its forms as
;;;; statements: SETF of the ugen's state variables or state-array elements
;;;; (defugen.lisp), seen by the later iterations; where WHEN's test is 0 they
;;;; keep their values. Its value is 0. Anything else is a compile error that
;;;; lists the subset.
;;;;
;;;; A count is constant when every FOR clause's is a literal (or a literal
;;;; array's length), else runtime. A constant count N lowers to
;;;; multichannel expansion: each variable is a value of N channels, one per
;;;; iteration, the body is compiled once (one node of width N per
;;;; operation, so SIMD across channels applies) and the channels are
;;;; folded (SUM of a flat value is MIX). When that would not compute each
;;;; iteration on its own (the body mixes its channels, picks one, asks how
;;;; many there are, or meets a value of another width wider than one
;;;; channel; EXPANDS-P), the body is compiled once per iteration instead;
;;;; the result is the same. A constant DO runs its iterations one after
;;;; another the same way, and a constant COLLECT with WHEN is a runtime loop
;;;; of constant count.
;;;;
;;;; A runtime count needs a maximum: :MAX, or one from the FOR clauses: a
;;;; constant count, an array's maximum, or the upper bound of the count's
;;;; range (range analysis, ranges.lisp), rounded down, at most
;;;; +MAX-RANGED-LOOP-COUNT+; otherwise it is a compile error that asks for
;;;; :MAX. At run time the count is clamped, always, whatever its range
;;;; promises: count = clamp(n, 0, max), n converted to i64 as D2 converts
;;;; (NaN 0, saturated). It becomes a real loop in the loop IR (loop-ir.lisp:
;;;; a :loop node, the body's nodes, and the node running it), with state
;;;; per iteration sized to the maximum, so CPU follows the count; emitted
;;;; in SIMD lanes of four iterations with a scalar tail (emit.lisp). A
;;;; runtime loop inside another runtime loop's body is not supported.
;;;;
;;;; IR ops (graph.lisp's list):
;;;;
;;;;   (id :loop count max)         the loop's iteration index j (i64, 0 to
;;;;                                count - 1); COUNT an i64 node, clamped to
;;;;                                [0, MAX] when the loop runs
;;;;   (id :loop-reduce op L term test . outer)
;;;;                                runs loop L, folding TERM by OP (:+, :max
;;;;                                or :min) where TEST (or NIL) is not 0;
;;;;                                OUTER are the ids its body reads from
;;;;                                outside (LOOP-BODY-OUTER-READS)
;;;;   (id :loop-collect L term test . outer)
;;;;                                runs loop L, collecting TERM; its value is
;;;;                                read by (:loop-elt id k) (element K, 0 at
;;;;                                or past the length) and (:loop-len id)
;;;;   (id :loop-do L . outer)      runs loop L for its statements; each state
;;;;                                variable it sets is (id :loop-carry L init
;;;;                                w) in the body (INIT before the first
;;;;                                iteration, then the value (:loop-next carry
;;;;                                value) stores), and (id :loop-final carry
;;;;                                run) after it
;;;;   (id :loop-newton ...)        runs loop L for a SOLVE-NEWTON, whose x is
;;;;                                its carries (newton.lisp)
;;;;   (id :param-at param index)   element INDEX (clamped) of the array
;;;;                                parameter whose :param node is PARAM
;;;;   (id :array-at index e0 ...)  element INDEX (clamped) of the elements E

(defparameter *loop-subset*
  "LOOP takes this subset of CL's LOOP: one or more FOR clauses, FOR var BELOW n, FOR var FROM a
[BELOW b | TO b] or FOR var ACROSS array (several run in parallel and stop at the shortest); then
optionally :MAX m, a literal positive integer; then optionally WHEN test; then one of SUM expr,
MAXIMIZE expr, MINIMIZE expr, COLLECT expr or DO form ...."
  "The subset of LOOP the synth language takes, for compile errors.")

(defconstant +max-loop-count+ 4096
  "The largest maximum of a LOOP: the most a literal :MAX gives, and the most a
runtime count's range gives (above that, :MAX is needed).")

;;; Parsing

(defstruct (loop-spec (:constructor make-loop-spec (clauses max test kind forms)))
  (clauses '() :read-only t)            ; (var :below n), (var :from a end-kind end), (var :across a)
  (max nil :read-only t)                ; :MAX's integer, or NIL
  (test nil :read-only t)               ; WHEN's form, or NIL
  (kind nil :read-only t)               ; :sum :maximize :minimize :collect or :do
  (forms '() :read-only t))             ; the term (one form), or DO's forms

(defun loop-word-p (x name)
  "True when X is a symbol named NAME: loop keywords match by name, as in CL."
  (and (symbolp x) x (string= (symbol-name x) name)))

(defun loop-syntax-error (form control &rest args)
  (compile-error form "~? ~A" control args *loop-subset*))

(defun loop-exit-form-p (form)
  "True when FORM holds a call of RETURN, RETURN-FROM or LOOP-FINISH."
  (and (consp form)
       (or (and (symbolp (car form))
                (member (symbol-name (car form)) '("RETURN" "RETURN-FROM" "LOOP-FINISH") :test #'string=))
           (and (proper-list-p form) (some #'loop-exit-form-p form)))))

(defun parse-loop (graph form)
  "FORM, a LOOP, as a LOOP-SPEC; a compile error listing the subset when it
is not in it."
  (unless (proper-list-p form)
    (loop-syntax-error form "~S is not a proper list." form))
  (let ((tokens (rest form))
        (clauses '())
        (max nil)
        (test nil))
    (flet ((next (what)
             (if tokens (pop tokens) (loop-syntax-error form "~A is missing." what))))
      (loop while (and tokens (loop-word-p (first tokens) "FOR"))
            do (pop tokens)
               (let ((var (next "A FOR clause's variable")))
                 (unless (valid-variable-p var)
                   (loop-syntax-error form "~S is not a variable name." var))
                 (when (find (symbol-name var) clauses :key (lambda (c) (symbol-name (first c)))
                                                       :test #'string=)
                   (loop-syntax-error form "The variable ~S is bound twice." var))
                 (let ((word (next (format nil "The rest of FOR ~S" var))))
                   (cond ((loop-word-p word "BELOW")
                          (push (list var :below (next "BELOW's count")) clauses))
                         ((loop-word-p word "ACROSS")
                          (push (list var :across (next "ACROSS's array")) clauses))
                         ((loop-word-p word "FROM")
                          (let ((a (next "FROM's start")))
                            (cond ((and tokens (loop-word-p (first tokens) "BELOW"))
                                   (pop tokens)
                                   (push (list var :from a :below (next "BELOW's end")) clauses))
                                  ((and tokens (loop-word-p (first tokens) "TO"))
                                   (pop tokens)
                                   (push (list var :from a :to (next "TO's end")) clauses))
                                  (t (push (list var :from a nil nil) clauses)))))
                         (t (loop-syntax-error form "FOR ~S ~S is not supported." var word))))))
      (when (null clauses)
        (if tokens
            (loop-syntax-error form "~S is not supported." (first tokens))
            (loop-syntax-error form "It has no FOR clause.")))
      (when (and tokens (loop-word-p (first tokens) "MAX"))
        (pop tokens)
        (setf max (written-number graph (next ":MAX's value")))
        (unless (typep max '(integer 1))
          (loop-syntax-error form ":MAX takes a literal positive integer, not ~S.~A"
                             max (written-number-advice graph max)))
        (when (> max +max-loop-count+)
          (compile-error form ":MAX ~D in ~A is above ~D, the most a LOOP's maximum can be."
                         max (let ((*print-pretty* nil)) (prin1-to-string form)) +max-loop-count+)))
      (when (and tokens (loop-word-p (first tokens) "WHEN"))
        (pop tokens)
        (setf test (next "WHEN's test")))
      (let ((word (and tokens (pop tokens))))
        (cond
          ((null word)
           (loop-syntax-error form "It has no SUM, MAXIMIZE, MINIMIZE, COLLECT or DO clause."))
          ((and (symbolp word)
                (member (symbol-name word) '("SUM" "MAXIMIZE" "MINIMIZE" "COLLECT") :test #'string=))
           (let ((expr (next (format nil "~A's value" (symbol-name word)))))
             (when tokens
               (loop-syntax-error form "~S follows ~A ~S." (first tokens) (symbol-name word) expr))
             (make-loop-spec (reverse clauses) max test (intern (symbol-name word) :keyword) (list expr))))
          ((loop-word-p word "DO")
           (unless tokens
             (loop-syntax-error form "DO needs at least one form."))
           (dolist (f tokens)
             (unless (consp f)
               (loop-syntax-error form "DO takes compound forms, not ~S." f))
             (when (loop-exit-form-p f)
               (loop-syntax-error form "~S leaves the loop early, which is not supported." f)))
           (make-loop-spec (reverse clauses) max test :do tokens))
          (t (loop-syntax-error form "~S is not supported." word)))))))

;;; FOR clauses

(defstruct (loop-clause (:constructor make-loop-clause (var source constant count bound
                                                        constant-value loop-value narrow
                                                        &optional span)))
  (var nil :read-only t)                ; the symbol
  (source nil :read-only t)             ; the clause as written, for errors
  (constant nil :read-only t)           ; a constant count (an integer), or NIL
  (count nil :read-only t)              ; a runtime count (an i64 node), or NIL
  (bound nil :read-only t)              ; what a runtime count cannot exceed (an array's max), or NIL
  (constant-value nil :read-only t)     ; (lambda (graph k)): the variable at iteration K
  (loop-value nil :read-only t)         ; (lambda (graph loop)): the variable in a runtime loop
  (narrow nil :read-only t)             ; true when a call's width decides the count
  (span nil :read-only t))              ; FROM's (a b inclusive) nodes, whose ranges bound its count

(defun loop-i64-constant (graph form n)
  (integer-literal-node graph form n :i64))

(defun loop-i64 (graph form value what)
  "VALUE, one channel, as an i64: an f64 converted by D2 (truncated, NaN 0,
saturated), a u64 first clamped to the i64 maximum."
  (unless (flat-width-1-p graph value)
    (compile-error form "~A of LOOP must be one channel." what))
  (when (eq (graph-element graph value) :u64)
    (setf value (add-node graph :min (list value (add-node graph :const (list (element-max :i64) :u64))))))
  (convert-node graph value :i64))

(defun loop-integer-form (graph form x what)
  "The i64 node of the count or bound X of a FOR clause, X when it is an
integer literal, and whether a call's width decides it."
  (let ((literal nil))
    (multiple-value-bind (node chosen)
        (call-noting-choice
         (lambda ()
           (if (setf literal (literal-integer graph x))
               (loop-i64-constant graph form literal)
               (loop-i64 graph form (compile-expression graph x) what))))
      (note-choice chosen)
      (values node literal (or chosen (width-decides-p graph x))))))

(defun array-param-node (graph elements)
  "The id of the :param node of the array parameter whose elements, in
order, ELEMENTS are (each its :param-elt node, or that converted), or NIL."
  (flet ((index-of (id k)
           (let ((node (graph-node graph id)))
             (when (eq (second node) :convert)
               (setf node (graph-node graph (fourth node))))
             (and (eq (second node) :param-elt) (= (fourth node) k) (third node)))))
    (let ((p (and elements (index-of (first elements) 0))))
      (and p
           (loop for e in elements for k from 0 always (eql (index-of e k) p))
           (loop for node across (graph-nodes graph)
                 when (and (eq (second node) :param) (= (third node) p)) return (first node))))))

(defun array-element-at (graph array index)
  "Element INDEX (an i64 node) of the ARRAY-VALUE ARRAY, clamped: an array
parameter's from the state (:param-at), else one of its element nodes
(:array-at)."
  (let* ((elements (array-value-elements array))
         (param (array-param-node graph elements)))
    (if param
        (convert-node graph (add-node graph :param-at (list param index)) (array-value-element array))
        (add-node graph :array-at (list* index elements)))))

(defun from-count (graph form a b inclusive)
  "The i64 node of the count of FOR v FROM A BELOW B (TO B when INCLUSIVE),
A and B i64 nodes: B - A (+ 1), 0 when that is not positive, and the i64
maximum when it does not fit (the wrapped difference would be negative),
so a count beyond the loop's maximum never wraps to a negative one."
  (let* ((zero (loop-i64-constant graph form 0))
         (top (loop-i64-constant graph form (element-max :i64)))
         (d (add-node graph :- (list b a)))
         (sat (flet ((if-negative (x then else)
                       (apply-op graph :if (list (apply-op graph :< (list x zero) :form form) then else)
                                 :form form)))
                (if inclusive
                    (let ((d1 (add-node graph :+ (list d (loop-i64-constant graph form 1)))))
                      (if-negative d top (if-negative d1 top d1)))
                    (if-negative d top d)))))
    (apply-op graph :if (list (apply-op graph (if inclusive :>= :>) (list b a) :form form) sat zero)
              :form form)))

(defun compile-loop-clause (graph form clause)
  "The LOOP-CLAUSE of CLAUSE, a parsed FOR clause; compiles its count, start
and array, with the bindings outside the loop."
  (destructuring-bind (var kind &rest args) clause
    (let ((source (list* 'for var kind args)))
      (ecase kind
        (:below
         (multiple-value-bind (n literal narrow)
             (loop-integer-form graph form (first args) "The count")
           (make-loop-clause var source (and literal (max 0 literal)) (and (not literal) n) nil
                             (lambda (graph k) (loop-i64-constant graph form k))
                             (lambda (graph l) (declare (ignore graph)) l)
                             narrow)))
        (:from
         (destructuring-bind (start end-kind end) args
           (multiple-value-bind (a a-literal a-narrow) (loop-integer-form graph form start "The start")
             (multiple-value-bind (b b-literal b-narrow)
                 (if end-kind (loop-integer-form graph form end "The end") (values nil nil nil))
               (let* ((extra (if (eq end-kind :to) 1 0))
                      (constant (and a-literal b-literal (max 0 (+ (- b-literal a-literal) extra))))
                      (count (and end-kind (not constant)
                                  (from-count graph form a b (eq end-kind :to)))))
                 (make-loop-clause var source constant count nil
                                   (lambda (graph k)
                                     (if a-literal
                                         (loop-i64-constant graph form (+ a-literal k))
                                         (add-node graph :+ (list a (loop-i64-constant graph form k)))))
                                   (lambda (graph l)
                                     (if (eql a-literal 0) l (add-node graph :+ (list a l))))
                                   (and end-kind (or a-narrow b-narrow))
                                   (and count (list a b (eq end-kind :to)))))))))
        (:across
         (let* ((array (compile-array graph (first args) "ACROSS"))
                (length (array-value-literal-length array)))
           (make-loop-clause var source length (and (not length) (array-value-length array))
                             (and (not length) (array-value-max array))
                             (lambda (graph k) (declare (ignore graph)) (nth k (array-value-elements array)))
                             (lambda (graph l) (array-element-at graph array l))
                             (array-value-narrow array))))))))

;;; Compiling

(defun call-with-loop-bindings (graph bindings fn)
  "Calls FN with each (var . value) of BINDINGS bound in GRAPH."
  (let ((outer (graph-params graph)))
    (unwind-protect
         (progn
           (dolist (b bindings) (push b (graph-params graph)))
           (funcall fn))
      (setf (graph-params graph) outer))))

(defun compile-loop (graph form statement)
  "The value of FORM, a LOOP (see the file comment). STATEMENT: DO's forms
are statements (SETF is allowed in them)."
  (let* ((spec (parse-loop graph form))
         (clauses (mapcar (lambda (c) (compile-loop-clause graph form c)) (loop-spec-clauses spec)))
         (max (loop-spec-max spec)))
    (when (notany (lambda (c) (or (loop-clause-constant c) (loop-clause-count c))) clauses)
      (loop-syntax-error form "None of its FOR clauses ends (FROM needs BELOW or TO)."))
    (let ((value
            (if (notany #'loop-clause-count clauses)
                (let ((n (reduce #'min (remove nil (mapcar #'loop-clause-constant clauses)))))
                  (compile-constant-loop graph form spec clauses (if max (min n max) n) statement))
                (compile-runtime-loop graph form spec clauses
                                      (reduce (lambda (a b) (add-node graph :min (list a b)))
                                              (loop for c in clauses
                                                    when (or (loop-clause-count c) (loop-clause-constant c))
                                                    collect (or (loop-clause-count c)
                                                                (loop-i64-constant graph form
                                                                                   (loop-clause-constant c)))))
                                      (loop-maximum graph form spec clauses)
                                      statement))))
      ;; COLLECT's array is as long as its clauses say; a runtime count with
      ;; no bound of its own leaves that to :MAX.
      (when (and (array-value-p value)
                 (some (lambda (c)
                         (and (loop-clause-narrow c)
                              (or (loop-clause-constant c) (loop-clause-bound c) (not max))))
                       clauses))
        (setf (array-value-narrow value) t))
      value)))

(defun describe-unbounded (source)
  "Why a count with the unbounded range SOURCE (RANGE-UNBOUNDED-SOURCE) has
no maximum, as a phrase."
  (case (first source)
    (:param (format nil "parameter ~A has no range" (second source)))
    (:arg (format nil "it depends on input ~D of the ugen, whose range is not known" (1+ (second source))))
    (:input (format nil "it depends on audio input ~D" (second source)))
    (:seed "it depends on the node's random seed")
    (:state (format nil "it depends on the state of ugen ~(~A~)" (second source)))
    (:feedback (format nil "it depends on feedback, in ~S" (second source)))
    (:division (format nil "it depends on a division by a value that can be 0, in ~S" (second source)))
    (:function (format nil "it depends on ~(~A~) outside its bounded domain, in ~S"
                       (second source) (third source)))
    (:overflow (format nil "it can overflow, in ~S" (second source)))
    (:newton (format nil "it depends on a solution, which can be any number, of ~S" (second source)))
    (t (format nil "~S" source))))

(defun loop-maximum (graph form spec clauses)
  "The maximum count of a runtime LOOP (see the file comment): :MAX, or the
least of the bounds its FOR clauses give; a compile error when there is
none."
  (let ((bounds (append (remove nil (mapcar #'loop-clause-constant clauses))
                        (remove nil (mapcar #'loop-clause-bound clauses))))
        (problem nil))
    (cond
      ((loop-spec-max spec)
       (max 1 (reduce #'min bounds :initial-value (loop-spec-max spec))))
      (t
       (let ((ranges nil))
         (dolist (c clauses)
           (when (and (loop-clause-count c) (not (loop-clause-bound c)))
             (unless ranges
               (setf ranges (compute-ranges (coerce (graph-nodes graph) 'list) nil
                                            (graph-range-notes graph))))
             (let* ((span (loop-clause-span c))
                    (rs (if span
                            (list (aref ranges (first span)) (aref ranges (second span)))
                            (list (aref ranges (loop-clause-count c)))))
                    (unbounded (some #'range-unbounded-source rs)))
               (if unbounded
                   (setf problem (or problem (list :unbounded c unbounded)))
                   ;; FROM's count is B - A (+ 1): at most B's top minus
                   ;; A's bottom (the count's own range includes its
                   ;; saturation, FROM-COUNT).
                   (let ((hi (if span
                                 (+ (- (floor (rational (range-hi (second rs))))
                                       (ceiling (rational (range-lo (first rs)))))
                                    (if (third span) 1 0))
                                 (floor (rational (range-hi (first rs)))))))
                     (if (> hi +max-loop-count+)
                         (setf problem (or problem (list :large c hi)))
                         (push (max 0 hi) bounds))))))))
       (cond
         (bounds (max 1 (reduce #'min bounds)))
         ((eq (first problem) :unbounded)
          (compile-error form "The count of ~S has no maximum: ~A. Give the loop one with :MAX, as in ~
                               (LOOP FOR I BELOW N :MAX 32 SUM ...), or give the count a range (a ~
                               ranged parameter type)."
                         (loop-clause-source (second problem)) (describe-unbounded (third problem))))
         (t
          (compile-error form "The count of ~S can reach ~D by its range, above ~D, the most a range ~
                               gives a LOOP. Give the loop a maximum with :MAX, as in (LOOP FOR I ~
                               BELOW N :MAX 32 SUM ...)."
                         (loop-clause-source (second problem)) (third problem)
                         +max-loop-count+)))))))

;;; Constant counts

(defun compile-constant-loop (graph form spec clauses n statement)
  "The value of a LOOP of constant count N (see the file comment)."
  (let ((kind (loop-spec-kind spec)))
    (cond
      ((eq kind :do)
       (dotimes (k n)
         (call-with-loop-bindings graph (iteration-bindings graph clauses k)
                                  (lambda () (compile-do-iteration graph form spec statement))))
       (const-node graph 0d0))
      ((zerop n)
       (if (eq kind :collect)
           (make-array-value '() (loop-i64-constant graph form 0) 0 :f64 0)
           (const-node graph 0d0)))
      ((and (eq kind :collect) (loop-spec-test spec))
       ;; The length is known only at run time.
       (compile-runtime-loop graph form spec clauses (loop-i64-constant graph form n) n statement))
      (t
       (fold-iterations graph form kind
                        (or (and (> n 1) (expanded-iterations graph spec clauses n))
                            (loop for k below n
                                  collect (call-with-loop-bindings
                                           graph (iteration-bindings graph clauses k)
                                           (lambda () (compile-test-and-term graph spec))))))))))

(defun iteration-bindings (graph clauses k)
  (mapcar (lambda (c) (cons (loop-clause-var c) (funcall (loop-clause-constant-value c) graph k)))
          clauses))

(defun compile-test-and-term (graph spec)
  "(test . term): the values of WHEN's test (or NIL) and of the term."
  (cons (and (loop-spec-test spec) (compile-expression graph (loop-spec-test spec)))
        (compile-expression graph (first (loop-spec-forms spec)))))

(defun compile-statements (graph forms statement)
  (compile-forms graph forms statement nil t))

(defun compile-do-iteration (graph form spec statement)
  "Compiles DO's forms, one iteration of the LOOP FORM. With WHEN, whose test sees
the state as the iteration starts, each state variable they set keeps its value
where the test is 0. (Every form is computed all the same, as SUM's term is, so
the state of a ugen called in one advances on every iteration.)"
  (let ((test (and (loop-spec-test spec) (compile-expression graph (loop-spec-test spec)))))
    (unless (or (null test) (flat-width-1-p graph test))
      (compile-error form "WHEN's test in ~A has ~:[several~;~:*~D~] channels, but DO sets state variables, ~
                           which have one: give it one channel, as CHAN picks. For a state of its own in ~
                           each channel, let the input that gives the test its channels expand (without ~
                           :EXPAND NIL)."
                     (let ((*print-pretty* nil)) (prin1-to-string form))
                     (and (integerp test) (graph-width graph test))))
    (let* ((state (and test (state-bindings-in-scope graph)))
           (before (mapcar #'state-binding-value state)))
      (compile-statements graph (loop-spec-forms spec) statement)
      (loop for b in state
            for old in before
            for new = (state-binding-value b)
            unless (eql new old)
              do (setf (state-binding-value b)
                       (typed-flat-call graph form :if (list test new old) '(nil nil nil)))))))

(defun expanded-iterations (graph spec clauses n)
  "Each iteration's (test . term) from the body compiled once, every
variable a value of N channels, the iterations' values: one unique alias
per channel (so that no other node shares them). NIL when that does not
compute each iteration on its own: see EXPANDS-P, whose choices for the
LOOPs inside this compile follows, so that a nest is decided once."
  (multiple-value-bind (expands choices)
      (if (eq (car *loop-choices*) :replay)
          (values (pop (cdr *loop-choices*)) *loop-choices*)
          (multiple-value-bind (expands inner) (expands-p graph spec clauses n)
            (when *loop-choices*
              (setf (cdr *loop-choices*) (append inner (list expands) (cdr *loop-choices*))))
            (values expands (cons :replay (reverse inner)))))
    (when expands
      (destructuring-bind (values dependent &rest ids)
          (let ((*loop-choices* choices)) (compile-iterations graph spec clauses n))
        (declare (ignore ids))
        (when dependent
          (flet ((channel (v k)
                   (if (and v (gethash v dependent)) (value-channel graph v k) v)))
            (loop for k below n
                  collect (cons (channel (car values) k) (channel (cdr values) k)))))))))

(defun compile-iterations (graph spec clauses n &optional alone)
  "Compiles the body of the constant LOOP of SPEC once, every variable a value of N
channels, each iteration's; ALONE, its first iteration's value, one channel, in a graph
that numbers the other nodes the same. Returns (values dependent start variables), a list: the
test and the term, EXPANSION-DEPENDENTS' table (NIL for ALONE), the first id, and the ids
the variables are bound to."
  (let* ((start (fill-pointer (graph-nodes graph)))
         (bases (mapcar (lambda (c)
                          (loop for k below n
                                collect (add-node graph :chan
                                                  (list (funcall (loop-clause-constant-value c) graph k) 0)
                                                  :intern nil)))
                        clauses))
         (packs (mapcar (lambda (b) (add-node graph :pack b)) bases))
         (vars (if alone (mapcar #'first bases) packs))
         (values (call-with-loop-bindings graph (mapcar #'cons (mapcar #'loop-clause-var clauses) vars)
                                          (lambda () (compile-test-and-term graph spec)))))
    (list values
          (unless alone
            (expansion-dependents graph start (reduce #'append bases) packs
                                  (list (car values) (cdr values)) n))
          start vars)))

(defun expands-p (graph spec clauses n)
  "True when the body of the constant LOOP of SPEC, compiled once with every variable
a value of its N iterations, computes each iteration on its own. It is tried on copies of
GRAPH, and does not when
  - a node mixes the iterations or reads one of them (EXPANSION-DEPENDENTS);
  - it draws random numbers: each iteration has random calls of its own, also those
    that do not read a variable;
  - one iteration alone, its variables one channel wide, compiles to other code
    (SAME-ITERATION-P): the body asked how wide a value is, which is N only here;
  - it is an error: compiling each iteration reports it, or has none.
The second value, when it is true, is the choices made for the LOOPs inside, the last
first (*LOOP-CHOICES*)."
  (flet ((try (alone choices)
           (let ((trial (copy-graph graph))
                 (*single-floats* *single-floats*) ; warned once, by the real compile
                 (*narrow-args* *narrow-args*)     ; its placeholders are the trial's
                 (*width-check* (and *width-check* (list nil))) ; noted by the real compile
                 (*choice-narrow* nil)
                 (*loop-choices* choices))
             (handler-case (cons trial (compile-iterations trial spec clauses n alone))
               (synth-compile-error () nil)))))
    (let* ((choices (list :record))
           (wide (try nil choices)))
      (and wide
           (third wide)
           (= (graph-random-calls (first wide)) (graph-random-calls graph))
           ;; The LOOPs inside compile as they did, so that only a width makes a difference.
           (let ((alone (try t (cons :replay (reverse (rest choices))))))
             (and alone
                  (same-iteration-p wide alone)
                  (values t (rest choices))))))))

(defun same-iteration-p (wide alone)
  "True when the body of a LOOP compiled for all its iterations, WIDE, and for one
ALONE, each (graph values dependent start variables) from COMPILE-ITERATIONS, are the
same nodes but for the width of those that depend on the variables."
  (destructuring-bind (graph values dependent start vars) wide
    (destructuring-bind (graph1 values1 dependent1 start1 vars1) alone
      (declare (ignore dependent1 start1))
      (let ((end (fill-pointer (graph-nodes graph)))
            (pairs (mapcar #'cons vars vars1)))
        (labels ((same-id-p (id id1)
                   (or (eql id id1) (and (member (cons id id1) pairs :test #'equal) t)))
                 (same-node-p (id)
                   (destructuring-bind (op &rest operands) (rest (graph-node graph id))
                     (destructuring-bind (op1 &rest operands1) (rest (graph-node graph1 id))
                       (and (eq op op1)
                            (= (length operands) (length operands1))
                            (loop with ids = (if (eq op :const) '() (node-operand-ids op operands))
                                  for o in operands
                                  for o1 in operands1
                                  for i from 0
                                  always (cond ((equal o o1))
                                               ;; A state variable's width.
                                               ((eql i (case op ((:fb-var :lfb-var) 0) (:loop-carry 2)))
                                                (and (gethash id dependent) (eql o1 1)))
                                               (t (and (member o ids) (same-id-p o o1))))))))))
          (and (= end (fill-pointer (graph-nodes graph1)))
               (same-id-p (car values) (car values1))
               (same-id-p (cdr values) (cdr values1))
               (loop for id from start below end always (same-node-p id))))))))

(defun expansion-dependents (graph start bases vars values n)
  "When the nodes of GRAPH from START on, compiled with the loop variables
VARS (N-channel :packs of the unique BASES), compute each channel from
that channel alone, a hash table of the nodes that depend on VARS; else
NIL. They do when no node but the variables reads a base (one iteration's
value), every node depending on them is N channels wide and reads, beside
those, values of one channel only, and VALUES (the test and the term, or
NIL) are flat."
  (let ((end (fill-pointer (graph-nodes graph)))
        (dependent (make-hash-table))
        (base-p (make-hash-table)))
    (dolist (b bases) (setf (gethash b base-p) t (gethash b dependent) t))
    (dolist (v vars) (setf (gethash v dependent) t))
    (loop with changed = t
          while changed
          do (setf changed nil)
             (loop for id from start below end
                   for node = (graph-node graph id)
                   do (when (and (not (gethash id dependent))
                                 (some (lambda (o) (gethash o dependent)) (node-inputs node)))
                        (setf (gethash id dependent) t changed t))
                      ;; A state variable is the iterations' when its stored value is.
                      (when (and (member (second node) '(:fb :lfb)) (gethash (fourth node) dependent)
                                 (not (gethash (third node) dependent)))
                        (setf (gethash (third node) dependent) t changed t))))
    (and (every (lambda (v) (or (null v) (integerp v))) values)
         (loop for id from start below end
               for node = (graph-node graph id)
               for inputs = (node-inputs node)
               never (or (and (not (member id vars)) (some (lambda (o) (gethash o base-p)) inputs))
                         (and (gethash id dependent) (not (gethash id base-p))
                              (or (/= (graph-width graph id) n)
                                  (some (lambda (o) (and (not (gethash o dependent))
                                                         (/= (graph-width graph o) 1)))
                                        inputs)))))
         dependent)))

(defun fold-iterations (graph form kind iterations)
  "The value of a constant LOOP from its ITERATIONS, (test . term) each:
COLLECT's array, or the fold of SUM, MAXIMIZE or MINIMIZE (see the file
comment)."
  (if (eq kind :collect)
      (let ((terms (mapcar #'cdr iterations)))
        (dolist (term terms)
          (unless (and (integerp term) (= (graph-width graph term) 1))
            (compile-error form "COLLECT collects one channel per iteration.")))
        (make-array-value terms (loop-i64-constant graph form (length terms)) (length terms)
                          (graph-element graph (first terms)) (length terms)))
      (let ((op (ecase kind (:sum :+) (:maximize :max) (:minimize :min))))
        (flet ((apply2 (op a b) (apply-op graph op (list a b) :form form)))
          (if (null (car (first iterations)))
              (reduce (lambda (acc term) (apply2 op acc term)) (mapcar #'cdr iterations))
              ;; WHEN: acc = term where the first test holds; then
              ;; (if test (if any (op acc term) term) acc).
              (let ((acc nil) (any nil))
                (loop for (test . term) in iterations
                      do (if acc
                             (setf acc (apply-op graph :if
                                                 (list test (apply-op graph :if (list any (apply2 op acc term) term)
                                                                      :form form)
                                                       acc)
                                                 :form form)
                                   any (apply-op graph :if (list test (const-node graph 1d0) any) :form form))
                             (setf acc (apply-op graph :if (list test term (const-node graph 0d0))
                                                 :form form :literals '(nil nil 0))
                                   any (apply-op graph :if (list test (const-node graph 1d0) (const-node graph 0d0))
                                                 :form form))))
                acc))))))

;;; Runtime counts

(defun runtime-loop-flat (graph form body what)
  (let ((v (compile-expression graph body)))
    (when (consp v)
      (compile-error form "~A of a runtime LOOP must be flat, not nested; pick its elements with ~
                           CHAN." what))
    v))

(defun loop-in-newton-error (form)
  "The compile error that a runtime loop depends on the x of a SOLVE-NEWTON."
  (compile-error form "A runtime LOOP whose count or body depends on the variable of a SOLVE-NEWTON's ~
                       function is not supported; give the loop a constant count."))

(defun conflict-with-newton (nodes members conflict)
  "How the node CONFLICT, which belongs to two loops (MEMBERS and CONFLICT are
IR-LOOP-MEMBERS' values), involves a SOLVE-NEWTON whose function is being
compiled: :START when its start depends on another loop, :VARIABLE when a runtime
loop depends on its variable, NIL when neither does."
  (destructuring-bind (op &rest operands) (rest (aref nodes conflict))
    (cond ((and (eq op :loop-carry) (member (first operands) *newton-function*)) :start)
          ((loop for id in (if (eq op :loop) (list (first operands)) (node-inputs (aref nodes conflict)))
                   thereis (member (aref members id) *newton-function*))
           :variable))))

(defun runtime-loop-outer (graph form l &rest values)
  "What the runtime loop L reads from outside it: what its body reads, and
those of VALUES (its term and WHEN test, or NIL) that do not depend on its
iterations (loop-invariant); a compile error when L is inside another
runtime loop's body."
  (let ((nodes (graph-nodes graph)))
    (multiple-value-bind (members conflict) (ir-loop-members nodes)
      (when conflict
        (cond ((eq (conflict-with-newton nodes members conflict) :variable)
               (loop-in-newton-error form))
              ((eq (conflict-with-newton nodes members conflict) :start)
               (newton-in-loop-error form))
              ((loop for node across nodes
                       thereis (and (eq (second node) :loop-newton)
                                    (some (lambda (id) (eql (aref members id) l)) (node-inputs node))))
               (compile-error form "A SOLVE-NEWTON inside a runtime LOOP's body (its start or its function ~
                                    depends on the loop's iterations) is not supported; give the loop a ~
                                    constant count."))
              (t
               (compile-error form "A runtime LOOP inside another runtime LOOP's body (its count or its ~
                                    body depends on the outer loop's iterations) is not supported; give ~
                                    the inner loop a constant count."))))
      (sort (remove-duplicates
             (append (loop-body-outer-reads members l nodes)
                     (remove-if (lambda (v) (or (null v) (eql (aref members v) l))) values)))
            #'<))))

(defun compile-runtime-loop (graph form spec clauses count max statement)
  "The value of a LOOP whose count, the i64 node COUNT, is known at run
time, MAX its maximum (see the file comment). A random ugen in its body is
a compile error: its iterations would all share one stream."
  (let ((random-calls (graph-random-calls graph)))
    (prog1 (%compile-runtime-loop graph form spec clauses count max statement)
      (unless (= random-calls (graph-random-calls graph))
        (compile-error form "A random ugen inside a runtime LOOP's body is not supported: the loop's ~
                             iterations would share one random stream. Draw the number outside the ~
                             loop, or give the loop a constant count.")))))

(defun %compile-runtime-loop (graph form spec clauses count max statement)
  (let* ((kind (loop-spec-kind spec))
         (l (add-node graph :loop (list count max) :intern nil))
         (bindings (mapcar (lambda (c) (cons (loop-clause-var c) (funcall (loop-clause-loop-value c) graph l)))
                           clauses)))
    (if (eq kind :do)
        (compile-runtime-do graph form spec l bindings statement)
        (destructuring-bind (test . term)
            (call-with-loop-bindings
             graph bindings
             (lambda ()
               (cons (and (loop-spec-test spec)
                          (runtime-loop-flat graph form (loop-spec-test spec) "WHEN's test"))
                     (runtime-loop-flat graph form (first (loop-spec-forms spec)) "The value"))))
          (when (and test (/= (graph-width graph test) 1) (/= (graph-width graph test) (graph-width graph term)))
            (compile-error form "WHEN's test has ~D channels, the value ~D: it must have one, or as many."
                           (graph-width graph test) (graph-width graph term)))
          (if (eq kind :collect)
              (progn
                (unless (= (graph-width graph term) 1)
                  (compile-error form "COLLECT collects one channel per iteration, not ~D."
                                 (graph-width graph term)))
                (let ((r (add-node graph :loop-collect (list* l term test (runtime-loop-outer graph form l term test))
                                   :intern nil)))
                  (make-array-value (loop for k below max collect (add-node graph :loop-elt (list r k)))
                                    (add-node graph :loop-len (list r)) max (graph-element graph term) nil)))
              (add-node graph :loop-reduce (list* (ecase kind (:sum :+) (:maximize :max) (:minimize :min))
                                                  l term test (runtime-loop-outer graph form l term test))
                        :intern nil))))))

(defun compile-runtime-do (graph form spec l bindings statement)
  "A runtime DO: the state variables its forms set (found by compiling them
on a copy of GRAPH) are carried from each iteration to the next, and take
their last values after the loop. Returns 0."
  (let* ((forms (loop-spec-forms spec))
         (state (state-bindings-in-scope graph))
         (set (let ((saved (mapcar #'state-binding-value state))
                    (*setf-log* (list '())))
                (unwind-protect
                     (let ((trial (copy-graph graph))
                           (*single-floats* *single-floats*)
                           (*narrow-args* *narrow-args*))
                       (call-with-loop-bindings trial bindings
                                                (lambda () (compile-statements trial forms statement)))
                       (car *setf-log*))
                  (loop for b in state for v in saved do (setf (state-binding-value b) v)))))
         (carried (remove-if-not (lambda (b) (member b set)) state))
         (carries (mapcar (lambda (b)
                            (let ((v (state-binding-value b)))
                              (setf (state-binding-value b)
                                    (add-node graph :loop-carry (list l v (graph-width graph v)) :intern nil))))
                          carried)))
    (call-with-loop-bindings graph bindings (lambda () (compile-do-iteration graph form spec statement)))
    (loop for b in carried
          for c in carries
          do (add-node graph :loop-next (list c (state-binding-value b)) :intern nil))
    (let ((r (add-node graph :loop-do (list* l (runtime-loop-outer graph form l)) :intern nil)))
      (loop for b in carried
            for c in carries
            do (setf (state-binding-value b) (add-node graph :loop-final (list c r) :intern nil))))
    (const-node graph 0d0)))
