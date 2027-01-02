(in-package #:nami)

;;;; DEFUGEN: ugens written in the synth language (spec, "Ugens are a
;;;; function library"). A ugen's body is compiled once, when it is defined,
;;;; into an IR template (the compile cache): graph IR whose inputs are
;;;; placeholder (:arg i w) nodes. A call inlines the template, mapping each
;;;; placeholder to the argument's value and giving every state variable a
;;;; fresh node, so each call has its own state. Nothing in the template
;;;; depends on how a ugen will be used: its coefficients are ordinary nodes,
;;;; and the rate classes (loop-ir.lisp) decide where each is computed.
;;;;
;;;; The body is the synth language of DEFSYNTH bodies (without OUT), plus:
;;;;
;;;;   (state (var init [:type type]) ...)
;;;;                           as the first form: per-instance, per-channel
;;;;                           variables. INIT is a one-channel constant or
;;;;                           init-rate expression; its value is the
;;;;                           variable's at the first sample, written into the
;;;;                           initial state image in LOAD. The variable has
;;;;                           INIT's element type, or TYPE (f64, i32, u8, ...;
;;;;                           types.lisp): an integer literal INIT is then a
;;;;                           constant of TYPE, and an integer INIT of an f64
;;;;                           variable is converted.
;;;;   (setf var expr)         at the top level of the body (or in the body of
;;;;                           a LET or LET* there, or a form that an IF or
;;;;                           its like chooses there): later forms of the same
;;;;                           sample see the new value, and so does the next
;;;;                           sample. EXPR is one channel wide (per channel
;;;;                           of the call), of the variable's element type:
;;;;                           an integer literal takes it, an integer value
;;;;                           given to an f64 variable is converted, and any
;;;;                           other mismatch is an error. When VAR is a state
;;;;                           array, EXPR is an array of its length, whose
;;;;                           elements are all computed before one is set.
;;;;
;;;;   (load-check test message arg ...)  before the last form, as in a DEFSYNTH:
;;;;                           a :load-check node. Its test and arguments may
;;;;                           read the ugen's inputs; a call that gives one
;;;;                           of those a value LOAD does not know is a
;;;;                           compile error (CHECK-LOAD-CHECK-INPUTS).
;;;;                           Checks are interned, so equal ones of several
;;;;                           calls are one.
;;;;
;;;; The value of the last form is the ugen's output. A state variable is an
;;;; (:fb-var 1 init) node holding the value it had at the end of the last
;;;; sample; a SETF rebinds the name to the new value, and after the last form
;;;; an (:fb var value) node stores each variable's final value for the next
;;;; sample.
;;;;
;;;; Multichannel expansion. A call expands like any operation (expand-call,
;;;; graph.lisp) into flat calls. A flat call whose expanding arguments are
;;;; at most one channel wide inlines the template as it is. One N channels
;;;; wide is, by SuperCollider's rules, N independent instances, one per
;;;; channel: the template is inlined once with every node that depends on an
;;;; expanding input (or on state that does) N channels wide, each state
;;;; variable among them N variables. When the template cannot be widened
;;;; that way (such a node, or the output, is wider than one channel in the
;;;; template), it is inlined once per channel instead; so it is when a runtime
;;;; loop in it collects, or goes across, values that differ between the
;;;; channels of the call (ONCE-PER-CHANNEL-P). Inputs declared
;;;; :expand nil take no part: the template sees their whole value, and is
;;;; compiled (and cached) for each combination of their widths, at the call.
;;;; (length x) of such an input is therefore a constant of the template. An
;;;; input that declares :width n gets exactly n channels: a call giving it
;;;; another number is a compile error naming the input (CHECK-INPUT-WIDTH).
;;;; A ugen with inputs declared :expand nil is checked at definition with
;;;; each of them as wide as its :width, or one channel wide when it has none.
;;;; A CHAN past the last channel of a value that depends on one with no
;;;; :width (as (chan xs 2) may), or such a value given to an input with
;;;; another :width, may compile at another width: there the
;;;; check goes on with a placeholder, and the error is left to the calls
;;;; (a SYNTH-WIDTH-ERROR, naming the call's form). Every other error is an
;;;; error at definition, as for any ugen. A runtime loop's count is one
;;;; channel: a multichannel call whose count would differ between channels
;;;; (it depends on an expanding input given more than one channel) is a
;;;; compile error naming the input (CHECK-LOOP-COUNTS-ONE-CHANNEL).
;;;;
;;;; An input declared :type (array :max n) takes an array (graph.lisp)
;;;; whole: it never expands, and the template sees it as an array of N f64
;;;; elements, an (:arg i n) placeholder, and its current length, an (:arg j
;;;; 1 :i64) placeholder numbered after the inputs (j = the number of inputs
;;;; plus the array input's ordinal). A call passes an array of at most N
;;;; elements (a longer one is a compile error), its elements converted to
;;;; f64 and padded with zeros to N; any other value there is a compile
;;;; error, as is an array given to an input not declared so.
;;;;
;;;; An input declared :one-of is literal: a call gives it one of the values
;;;; it lists, known as the call compiles (LITERAL-ARGUMENT). It is no signal
;;;; and no parameter, so it has no width, no placeholder and no part in
;;;; expansion: where the inputs' widths or values are listed, one per input,
;;;; it has NIL, and the literal inputs' values are a list of their own, in
;;;; the order they are declared (LITERALS). The body is compiled for each
;;;; combination of them, with each literal input bound as a LET binds a
;;;; variable to that value, so conditions, constant loop counts and the
;;;; types of integer literals take it as they take such a variable. Every
;;;; combination is compiled when the ugen is defined, and a template is cached
;;;; per combination and widths.
;;;;
;;;; A ugen's fingerprint, for the hash of the synthdefs that use it, is its
;;;; name, :version, inputs and body forms, and its :output-range when it
;;;; declares one (delay lines are sized from ranges); the ugens it calls are
;;;; recorded in each such synthdef with their own fingerprints. Redefining a ugen with a
;;;; new fingerprint recompiles its dependents (propagate.lisp).
;;;;
;;;; Identical calls (the same ugen on the same values) are inlined once,
;;;; unless the ugen draws random numbers (its body, or a ugen it calls, has a
;;;; (%random-bits) form, graph.lisp): then every call is inlined, and a
;;;; multichannel call once per channel, each with streams of its own.

(declaim (ftype function propagate-change)  ; propagate.lisp
         (ftype function feedback-op-p newton-carries)) ; loop-ir.lisp

(defstruct (state-binding (:constructor make-state-binding (name var value)))
  (name nil :read-only t)               ; the variable's symbol
  (var nil :read-only t)                ; its :fb-var node
  (value nil))                          ; the node of its current value

(defun binding-value (binding)
  "The node a name bound to BINDING (a value, or a STATE-BINDING) stands for."
  (if (state-binding-p binding) (state-binding-value binding) binding))

;;; A state array, (state (s #(0 0 0 0) [:type type])): one state variable
;;; per element, each its own STATE-BINDING, and the name an array
;;; (graph.lisp) of their current values, of constant length.

(defstruct (state-array (:constructor make-state-array (name bindings element)))
  (name nil :read-only t)               ; the symbol
  (bindings '() :read-only t)           ; a STATE-BINDING per element
  (element :f64 :read-only t))          ; the elements' type

(defun state-array-value (graph array)
  "The ARRAY-VALUE of the state array ARRAY: its elements' current values."
  (let ((n (length (state-array-bindings array))))
    (make-array-value (mapcar #'state-binding-value (state-array-bindings array))
                      (add-node graph :const (list n :i64)) n (state-array-element array) n)))

(defun state-bindings-in-scope (graph)
  "Every STATE-BINDING the names of GRAPH reach, a state array's elements
included."
  (let ((bindings '()))
    (loop for (nil . b) in (graph-params graph)
          do (cond ((state-binding-p b) (pushnew b bindings))
                   ((state-array-p b) (dolist (e (state-array-bindings b)) (pushnew e bindings)))))
    (nreverse bindings)))

;;; Templates

(defun template-form (template)
  "TEMPLATE as data: (:nodes nodes :output id :expands flags), the IR
template of UGEN-METADATA and of a ugen's fingerprint."
  (list :nodes (template-nodes template) :output (template-output template)
        :expands (template-expands template)))

(defun template-random-p (template)
  "True when TEMPLATE draws random numbers: it has an :rng-seed node."
  (and (find :rng-seed (template-nodes template) :key #'second) t))

(defun template-memory-p (template)
  "True when TEMPLATE has state, a delay, feedback or random numbers."
  (some (lambda (node) (or (feedback-op-p (second node)) (eq (second node) :rng-seed)))
        (template-nodes template)))

(defun ugen-random-p (ugen &optional (literals (ugen-base-literals ugen)))
  "True when UGEN draws random numbers, itself or through a ugen it calls, for
LITERALS, the values of its literal inputs, at the widths of its definition or
at any other it has been compiled for (a condition may choose another branch
there)."
  (ugen-base-template ugen literals)    ; compiled, if it can be
  (bt2:with-lock-held (*ugens-lock*)
    (loop for (nil . its-literals) being the hash-keys of (ugen-templates ugen) using (hash-value template)
            thereis (and (equal its-literals literals) (template-random-p template)))))

(defun template-dependence (nodes expands)
  "By id, whether each of NODES depends on an input that expands (EXPANDS,
per input): through its operands, and, for a state or fb variable or the x of a
SOLVE-NEWTON, through the value stored into it."
  (let ((dependent (make-array (length nodes) :initial-element nil))
        (changed t))
    (flet ((mark (id)
             (unless (aref dependent id)
               (setf (aref dependent id) t changed t))))
      (loop while changed
            do (setf changed nil)
               (dolist (node nodes)
                 (destructuring-bind (id op &rest operands) node
                   (when (case op
                           (:arg (nth (first operands) expands))
                           ((:const :sample-rate :sample-time :node-elapsed :fb-var :lfb-var :rng-seed)
                            nil)
                           (:chan (aref dependent (first operands)))
                           (t (some (lambda (o) (aref dependent o)) (node-operand-ids op operands))))
                     (mark id))
                   (when (and (member op '(:fb :lfb :loop-next)) (aref dependent (second operands)))
                     (mark (first operands)))
                   ;; The elements of a SOLVE-NEWTON's x stop together, so what
                   ;; any part of it depends on, all of them do.
                   (when (and (eq op :loop-newton) (aref dependent id))
                     (mapc #'mark (newton-carries node)))))))
    dependent))

(defun constant-or-init-p (graph id &key inputs)
  "True when node ID of GRAPH depends on nothing but constants and the
sample rate (its rate class is :constant or :init) and, with INPUTS, the inputs of
the ugen being compiled, which a call may give such values. Each node is visited
once."
  (let ((seen (make-hash-table)))
    (labels ((walk (id)
               (multiple-value-bind (known found) (gethash id seen)
                 (if found
                     known
                     (setf (gethash id seen)
                           (let ((node (graph-node graph id)))
                             (case (second node)
                               ((:const :sample-rate) t)
                               (:arg inputs)
                               ((:param :param-elt :param-len :input :fb-var :z1 :fb
                                 :loop :loop-reduce :loop-collect :loop-do :loop-newton :loop-elt :loop-len
                                 :loop-carry :loop-next :loop-final :param-at :delay :lfb-var :lfb
                                 :rng-seed :sample-time :node-elapsed)
                                nil)
                               (:chan (walk (third node)))
                               (t (every #'walk (node-operand-ids (second node) (cddr node)))))))))))
      (walk id))))

(defun state-form-p (form)
  (and (consp form) (symbolp (car form)) (string= (symbol-name (car form)) "STATE")))

(defun compile-state-form (graph form ugen)
  "Adds the state variables of FORM, (state (var init [:type type]) ...), to
GRAPH and binds them; returns their STATE-BINDINGs in order."
  (unless (proper-list-p form)
    (compile-error form "STATE takes a list of (variable init) pairs."))
  (let ((bindings '()))
    (dolist (spec (rest form) (nreverse bindings))
      (unless (and (proper-list-p spec) (member (length spec) '(2 4)) (valid-variable-p (first spec))
                   (or (= (length spec) 2) (eq (third spec) :type)))
        (compile-error form "A STATE variable must be (name init) or (name init :type type), not ~S."
                       spec))
      (when (and (= (length spec) 4) (not (element-named (fourth spec))))
        (compile-error spec "~S is not a numeric type; the types are f64, i8, i16, i32, i64, u8, ~
                             u16, u32 and u64." (fourth spec)))
      (let ((name (first spec)))
        (when (find (symbol-name name) bindings
                    :key (lambda (b) (symbol-name (state-binding-name b))) :test #'string=)
          (compile-error form "State variable ~S is declared twice." name))
        (when (find (symbol-name name) (ugen-inputs ugen)
                    :key (lambda (i) (symbol-name (input-name i))) :test #'string=)
          (compile-error form "State variable ~S has the name of an input." name))
        (if (and (vectorp (second spec)) (not (stringp (second spec))))
            ;; A state array: a variable per element.
            (setf bindings (revappend (compile-state-array graph spec name
                                                           (and (= (length spec) 4)
                                                                (element-named (fourth spec))))
                                      bindings))
            (let* ((element (and (= (length spec) 4) (element-named (fourth spec))))
                   (literal (and element (integer-element-p element)
                                 (literal-integer graph (second spec))))
                   (init (if literal
                             (integer-literal-node graph spec literal element)
                             (compile-expression graph (second spec)))))
              (unless (flat-width-1-p graph init)
                (compile-error spec "The init of state variable ~S must be one channel." name))
              (when (and element (not (eq element (graph-element graph init))))
                (if (eq element :f64)
                    (setf init (convert-node graph init :f64))
                    (compile-error spec "The init of state variable ~S is ~(~A~), not ~(~A~); convert ~
                                         it, as in (~(~A~) x)."
                                   name (graph-element graph init) element element)))
              (unless (constant-or-init-p graph init)
                (compile-error spec "The init of state variable ~S must be a constant or init-rate ~
                                     expression (of constants and (sample-rate) only)." name))
              (let ((var (add-node graph :fb-var (list 1 init) :intern nil)))
                (let ((binding (make-state-binding name var var)))
                  (push (cons name binding) (graph-params graph))
                  (push binding bindings)))))))))

(defun compile-state-array (graph spec name element)
  "The state variables of the state array SPEC, (NAME #(init ...) [:type
type]), ELEMENT the type or NIL (f64), bound to NAME; returns their
STATE-BINDINGs in order."
  (let ((init (second spec))
        (element (or element :f64)))
    (when (zerop (length init))
      (compile-error spec "State array ~S needs at least one element." name))
    (let ((bindings
            (loop for x across init
                  collect (let ((value (cond ((not (realp x))
                                              (compile-error spec "The elements of state array ~S must be ~
                                                                   numbers, not ~S." name x))
                                             ((integer-element-p element)
                                              (unless (integerp x)
                                                (compile-error spec "State array ~S is ~(~A~): its element ~
                                                                     ~S is not an integer." name element x))
                                              (integer-literal-node graph spec x element))
                                             (t (add-node graph :const (list (literal-double x spec)))))))
                            (let ((var (add-node graph :fb-var (list 1 value) :intern nil)))
                              (make-state-binding name var var))))))
      (push (cons name (make-state-array name bindings element)) (graph-params graph))
      bindings)))

(defun compile-setf (graph form statement)
  "(setf var value ...): each VAR, a state variable, takes VALUE (one
channel), from here on and for the next sample; VAR may also be a state array
(COMPILE-SETF-ARRAY) or an element of one. Returns the last value."
  (unless statement
    (compile-error form "SETF is only valid at the top level of a DEFUGEN body (or in the body ~
                         of a LET there, or a form that an IF or its like chooses there)."))
  (unless (and (proper-list-p form) (rest form) (evenp (length (rest form))))
    (compile-error form "SETF takes pairs of a state variable and a value."))
  (let ((last nil))
    (loop for (name value) on (rest form) by #'cddr
          for binding = (and (symbolp name) (cdr (assoc name (graph-params graph))))
          do (setf last
                   (cond ((and (consp name) (symbolp (car name)) (string= (symbol-name (car name)) "AREF"))
                          (compile-setf-element graph form name value))
                         ((state-array-p binding)
                          (compile-setf-array graph form binding value))
                         ((state-binding-p binding)
                          (set-state binding (setf-value graph form name value
                                                         (graph-element graph (state-binding-var binding)))))
                         (t (compile-error form "~S is not a state variable: SETF sets only the ~
                                                 variables of the ugen's STATE form." name)))))
    last))

(defun set-state (binding value)
  "Makes the node VALUE the current value of the state variable of BINDING, and
returns it."
  (when *setf-log*
    (pushnew binding (car *setf-log*)))
  (setf (state-binding-value binding) value))

(defun setf-value (graph form name value element)
  "The node of VALUE, given by SETF to state variable NAME of type ELEMENT:
one channel, of that type (an integer literal takes it, an integer given
to an f64 variable is converted)."
  (let ((v (compile-expression graph value)))
    (unless (flat-width-1-p graph v)
      (compile-error form "The value given to state variable ~S must be one channel." name))
    (let ((literal (literal-integer graph value)))
      (if (and literal (not (member element (list :f64 (graph-element graph v)))))
          (integer-literal-node graph form literal element)
          (state-element graph form name v element)))))

(defun state-element (graph form name v element)
  "The one-channel node V, given by SETF to state variable NAME, as its type
ELEMENT (types.lisp): an integer given to an f64 variable is converted, and any
other mismatch is a compile error."
  (if (or (eq (graph-element graph v) element) (eq element :f64))
      (convert-node graph v element)
      (compile-error form "The value given to state variable ~S is ~(~A~), not ~(~A~); ~
                           convert it, as in (~(~A~) x).~A"
                     name (graph-element graph v) element element
                     (chosen-value-advice graph (list v)))))

(defun written-integers (graph value)
  "The integers that VALUE, a vector literal or a call of VEC, is written as, or NIL
when it is neither or has an element that is none."
  (let ((integers (cond ((stringp value) '())
                        ((vectorp value) (coerce value 'list))
                        ((and (consp value) (symbolp (car value)) (string= (symbol-name (car value)) "VEC"))
                         (literal-integers graph (rest value))))))
    (and (every #'integerp integers) integers)))

(defun compile-setf-array (graph form array value)
  "(setf s value): the state array ARRAY takes the elements of VALUE, an array of
its length, a constant. They are nodes before any is set, so VALUE may read S.
Plain integers take the type of an integer array, as SETF-VALUE's do. Returns VALUE's
array."
  (let* ((name (state-array-name array))
         (bindings (state-array-bindings array))
         (n (length bindings))
         (v (compile-value graph value)))
    (cond ((stand-in-p graph v) v)      ; a wider call chooses the array
          ((and (array-value-p v) (eql (array-value-literal-length v) n))
           (loop for binding in bindings
                 for e in (let ((element (state-array-element array))
                                (integers (written-integers graph value)))
                            (if (and integers (integer-element-p element))
                                (loop for i in integers collect (integer-literal-node graph form i element))
                                (loop for e in (array-value-elements v)
                                      collect (state-element graph form name e element))))
                 do (set-state binding e))
           v)
          (t (shape-error graph form (shape-narrow-p v) (and (array-value-p v) v)
                          "~S is a state array of ~D: SETF sets it from a vector of ~:*~D, or one element, as ~
                           in (SETF (AREF ~S i) x), not from ~A."
                          name n name (shape-text graph v))))))

(defun compile-setf-element (graph form place value)
  "(setf (aref s i) value): element I of the state array S takes VALUE, I
clamped to [0, length - 1] as AREF clamps it. A literal I sets one
element; any other (an integer, one channel) sets each element to VALUE
where it is I and to itself elsewhere. Returns VALUE's node."
  (unless (and (proper-list-p place) (= (length place) 3))
    (compile-error form "(SETF (AREF s i) x) takes a state array S and an index I."))
  (let ((array (cdr (assoc (second place) (graph-params graph)))))
    (unless (state-array-p array)
      (compile-error form "~S is not a state array: (SETF (AREF s i) x) sets an element of an array ~
                           of the ugen's STATE form." (second place)))
    (let* ((bindings (state-array-bindings array))
           (n (length bindings))
           (literal (literal-integer graph (third place)))
           (index (and (not literal) (compile-aref-index graph place)))
           (v (setf-value graph form (second place) value (state-array-element array))))
      (if literal
          (set-state (nth (max 0 (min literal (1- n))) bindings) v)
          (let ((k (add-node graph :max (list (add-node graph :const (list 0 :i64))
                                              (add-node graph :min (list index (add-node graph :const
                                                                                         (list (1- n) :i64))))))))
            (loop for binding in bindings
                  for j from 0
                  do (set-state binding
                                (typed-flat-call graph form :if
                                                 (list (add-node graph := (list k (add-node graph :const
                                                                                             (list j :i64))))
                                                       v (state-binding-value binding))
                                                 '(nil nil nil))))))
      v)))

(defun bind-literal-input (graph input value)
  "Binds INPUT to VALUE, one of its :one-of, in the body compiled into GRAPH, as
COMPILE-LET binds a variable to that literal."
  (let ((entry (list (input-name input))))
    (multiple-value-bind (binding known) (compile-let-value graph value)
      (setf (cdr entry) binding)
      (push (cons entry known) *let-known*))
    (when (realp value)
      (push (cons entry value) *let-literals*))
    (push entry (graph-params graph))))

(defun compile-template (ugen widths literals &key check)
  "UGEN's body compiled into a template for LITERALS, the values of its literal
inputs, any other input I an (:arg i w) node of width (nth i WIDTHS). Returns
(values template single-float-literals width-limited). CHECK: a width error
from an :expand nil input does not signal, and WIDTH-LIMITED is then true (the
template is not usable)."
  (let* ((name (symbol-name (ugen-name ugen)))
         (*narrow-args* '())
         (*choice-narrow* nil)
         (*choice-bindings* '())
         (*width-check* (and check (list nil)))
         (*single-floats* '())
         (*graph-name* (ugen-name ugen))
         (*graph-kind* "ugen")
         (*graph-literals* (literals-plist ugen literals))
         (*let-known* '())
         (*let-literals* '())
         (*internal-ops* nil)
         (*statement* nil)
         (*newton-function* '())
         (*loop-choices* nil)           ; a template is compiled once, then cached
         (*inlining* (cons name *inlining*))
         (*ugens-used* '())
         (*ugens-called* '())
         (*held-defaults* '())
         (graph (make-graph))
         (body (ugen-body ugen))
         (expands (mapcar #'input-expands-p (ugen-inputs ugen))))
    (loop with arrays = 0
          with n = (length (ugen-inputs ugen))
          for input in (ugen-inputs ugen)
          for w in widths
          for i from 0
          for max = (input-array-max input)
          if (input-one-of input)
            do (bind-literal-input graph input (pop literals))
          else
          do (let ((arg (add-node graph :arg (list i w) :intern nil)))
               (cond (max
                      (push (cons (input-name input)
                                  (make-array-value (value-channels graph arg)
                                                    (add-node graph :arg (list (+ n arrays) 1 :i64)
                                                              :intern nil)
                                                    max :f64 nil))
                            (graph-params graph))
                      (incf arrays))
                     (t
                      (unless (or (input-expands-p input) (input-width input))
                        (push arg *narrow-args*))
                      (push (cons (input-name input) arg) (graph-params graph))))))
    (let ((state (when (state-form-p (first body))
                   (compile-state-form graph (pop body) ugen)))
          (value nil))
      (unless body
        (compile-error (ugen-body ugen) "The body of ~A needs a form giving its value." name))
      (setf value (compile-forms graph body t))
      (when (consp value)
        (compile-error (car (last body)) "The value of a ugen must be flat, not nested; pick ~
                                          its elements with CHAN."))
      ;; Each state variable keeps its final value for the next sample.
      (dolist (binding state)
        (unless (eql (state-binding-value binding) (state-binding-var binding))
          (add-node graph :fb (list (state-binding-var binding) (state-binding-value binding)))))
      (let* ((nodes (coerce (graph-nodes graph) 'list))
             (node-widths (coerce (graph-widths graph) 'vector))
             (dependent (template-dependence nodes expands)))
        (values
         (%make-template
          :nodes nodes :output value :expands expands :widths node-widths :dependent dependent
          :widenable (and (= (aref node-widths value) 1)
                          (loop for id below (length nodes)
                                ;; (A :load-check has no width.)
                                never (and (aref dependent id) (> (or (aref node-widths id) 1) 1))))
          :ugens (sort (copy-list *ugens-used*) #'string<)
          :calls (sort (copy-list *ugens-called*) #'string<)
          :held-defaults (reverse *held-defaults*)
          :checks (loop for (id op) in nodes
                        when (eq op :load-check)
                          collect (cons id (gethash id (graph-forms graph))))
          :declared (loop for id being the hash-keys of (graph-declared graph)
                            using (hash-value declared)
                          collect (destructuring-bind (lo hi args) declared
                                    (list id lo hi args)))
          ;; A state variable's width is the ugen's own when every input is one
          ;; channel (a literal one, NIL, has none), or it is already that of a
          ;; ugen the body calls.
          :inner (loop with own = (every (lambda (w) (member w '(nil 1))) widths)
                       for (id op width) in nodes
                       when (and (eq op :fb-var) (> width 1) (or own (gethash id (graph-inner graph))))
                         collect id))
         (reverse *single-floats*)
         (and *width-check* (car *width-check*)))))))

(defun ugen-template (ugen widths &optional (literals (ugen-base-literals ugen)))
  "UGEN's template for input WIDTHS (1 for every input that expands, NIL for a
literal one) and LITERALS, the values of its literal inputs, compiled once and
cached. (Its single-float literals warned when it was defined.)"
  (let ((key (cons widths literals)))
    (or (bt2:with-lock-held (*ugens-lock*) (gethash key (ugen-templates ugen)))
        (let ((template (compile-template ugen widths literals)))
          (note-template-calls ugen template)
          (bt2:with-lock-held (*ugens-lock*)
            (setf (gethash key (ugen-templates ugen)) template))))))

(defun note-template-calls (ugen template)
  "Adds the ugens that TEMPLATE, one of UGEN's, calls to UGEN-CALLS: templates
of other widths or other values of its literal inputs may call others."
  (note-calls ugen (template-calls template)))

(defun note-calls (ugen names)
  "Adds NAMES to UGEN-CALLS of UGEN."
  (bt2:with-lock-held (*ugens-lock*)
    (setf (ugen-calls ugen) (sort (union (ugen-calls ugen) names :test #'string=) #'string<))))

(defun ugen-base-widths (ugen)
  "The input widths of UGEN's template at its definition: an array input's
:max, the :width an input declares, NIL for a literal input, 1 for every other
input."
  (mapcar (lambda (input)
            (and (not (input-one-of input)) (or (input-array-max input) (input-width input) 1)))
          (ugen-inputs ugen)))

(defun ugen-narrow-inputs-p (ugen)
  "True when UGEN has an input declared :EXPAND NIL with no :WIDTH (not an
array input or a literal one), whose width comes from each call."
  (some (lambda (input)
          (not (or (input-expands-p input) (input-array-max input) (input-width input)
                   (input-one-of input))))
        (ugen-inputs ugen)))

(defun ugen-base-template (ugen &optional (literals (ugen-base-literals ugen)))
  "UGEN's template for LITERALS, the values of its literal inputs, with every
other input one channel wide (an array input its :max, an input that declares a
:WIDTH that wide), or NIL when UGEN has an input declared :EXPAND NIL with no
:WIDTH and its body needs that input wider."
  (handler-case (ugen-template ugen (ugen-base-widths ugen) literals)
    (synth-width-error () nil)))

;;; Calls

(defun replay-template (template graph args width ugen &optional delay-max)
  "Adds TEMPLATE's nodes, UGEN's, to GRAPH, input i being the flat value (nth
i ARGS), each state variable a fresh node. WIDTH NIL: as they are; else
every node that depends on an expanding input is WIDTH wide (TEMPLATE must
be widenable, and each expanding argument 1 or WIDTH wide). DELAY-MAX, a
delay ugen's :MAX, is the maximum of a :delay node that has none
(delays.lisp). Returns the value. Records for range analysis (ranges.lisp) that the state variables
are UGEN's, and the declared output ranges of UGEN and of the ugens TEMPLATE
calls; and, for SIMD-REGION-P, which of them are vectors inside one channel."
  (let ((map (make-array (length (template-nodes template))))
        (dependent (template-dependent template))
        (calls '()))                    ; (template's random call . GRAPH's) pairs
    (flet ((m (id) (aref map id)))
      (dolist (node (template-nodes template))
        (destructuring-bind (id op &rest operands) node
          (setf (aref map id)
                (case op
                  (:arg (nth (first operands) args))
                  ((:const :sample-rate :sample-time :node-elapsed) (add-node graph op operands))
                  ;; Each random call of TEMPLATE is a new one of GRAPH.
                  (:rng-seed
                   (destructuring-bind (call word) operands
                     (add-node graph op (list (or (cdr (assoc call calls))
                                                  (let ((new (next-random-call graph)))
                                                    (push (cons call new) calls)
                                                    new))
                                              word))))
                  (:fb-var (let ((var (add-node graph :fb-var
                                                (list* (if (and width (aref dependent id))
                                                           width
                                                           (first operands))
                                                       (mapcar #'m (rest operands)))
                                                :intern nil)))
                             (setf (gethash var (graph-owners graph)) (ugen-name ugen))
                             (when (member id (template-inner template))
                               (setf (gethash var (graph-inner graph)) t))
                             var))
                  ;; local-feedback's variable (delays.lisp): a new one, its
                  ;; delay kept.
                  (:lfb-var (add-node graph :lfb-var
                                      (list (if (and width (aref dependent id)) width (first operands))
                                            (second operands))
                                      :intern nil))
                  (:chan (value-channel graph (m (first operands)) (second operands)))
                  ;; Runtime loops (loops.lisp): literal operands are kept,
                  ;; and every loop, carry and run node is a new one.
                  (:loop (add-node graph :loop (list (m (first operands)) (second operands)) :intern nil))
                  (:loop-reduce (add-node graph op (list* (first operands) (m (second operands))
                                                          (m (third operands))
                                                          (and (fourth operands) (m (fourth operands)))
                                                          (mapcar #'m (nthcdr 4 operands)))
                                          :intern nil))
                  (:loop-collect (add-node graph op (list* (m (first operands)) (m (second operands))
                                                           (and (third operands) (m (third operands)))
                                                           (mapcar #'m (nthcdr 3 operands)))
                                           :intern nil))
                  ((:loop-do :loop-next :loop-final) (add-node graph op (mapcar #'m operands) :intern nil))
                  (:loop-newton (destructuring-bind (l tolerance n &rest ids) operands
                                  (add-node graph op (list* (m l) (m tolerance) n (mapcar #'m ids))
                                            :intern nil)))
                  (:loop-elt (add-node graph op (list (m (first operands)) (second operands))))
                  (:loop-carry (add-node graph op (list (m (first operands)) (m (second operands))
                                                        (if (and width (aref dependent id))
                                                            width
                                                            (third operands)))
                                         :intern nil))
                  ;; Literal operands (types.lisp) are kept.
                  (:convert (add-node graph op (list (first operands) (m (second operands)))))
                  (:wrap-bits (add-node graph op (list (m (first operands)) (second operands))))
                  ;; A stability check, on each channel; its form names it in
                  ;; the errors of a call (CHECK-LOAD-CHECK-INPUTS).
                  (:load-check
                   (destructuring-bind (test control &rest check-args) operands
                     (dolist (check (add-load-checks graph (m test) control (mapcar #'m check-args)))
                       (unless (nth-value 1 (gethash check (graph-forms graph)))
                         (setf (gethash check (graph-forms graph))
                               (cdr (assoc id (template-checks template)))))))
                   nil)
                  ;; A delay line (delays.lisp): a new one, its literals kept.
                  (:delay (destructuring-bind (kind in time max) operands
                            (add-node graph op (list kind (m in) (m time) (or max delay-max))
                                      :intern nil)))
                  (t (add-node graph op (mapcar #'m operands)))))))
      (loop for (id lo hi call-args) in (template-declared template)
            do (setf (gethash (m id) (graph-declared graph)) (list lo hi (mapcar #'m call-args))))
      (let ((value (m (template-output template)))
            (range (ugen-output-range ugen)))
        (when range
          (setf (gethash value (graph-declared graph))
                (list (first range) (second range) (remove nil args)))) ; not the literal inputs
        value))))

(defun once-per-channel-p (graph template flat expands)
  "True when a call of TEMPLATE on the flat values FLAT must inline it once per
channel though it could be widened: one of its runtime loops collects, or goes
ACROSS elements, that depend on an expanding input (EXPANDS, per value) given
several channels here. Such a loop's array has one channel per element, so a
widened loop would give every channel the first one's. (A loop's count may not
differ by channel: CHECK-LOOP-COUNTS-ONE-CHANNEL. The other nodes of one channel
that read a loop, :loop-do and :loop-newton, have their values in carries,
which are widened.)"
  (let ((nodes (template-nodes template)))
    (flet ((array-op-p (op) (member op '(:loop-collect :array-at))))
      (when (find-if #'array-op-p nodes :key #'second)
        (let ((dependent (template-dependence
                          nodes (loop for a in flat
                                      for e in expands
                                      collect (and e (> (graph-width graph a) 1))))))
          (loop for (id op) in nodes
                  thereis (and (array-op-p op) (aref dependent id))))))))

(defun check-loop-counts-one-channel (graph ugen form template flat input-expands)
  "Signals a compile error, naming the input, when a runtime loop count in
TEMPLATE (UGEN's) depends on an expanding input whose argument in FLAT is
wider than one channel: the count would differ between channels, and a
runtime LOOP's count is one channel (spec, \"Arrays and loops\")."
  (let ((counts (loop for node in (template-nodes template)
                      when (eq (second node) :loop) collect (third node))))
    (when counts
      (loop for input in (ugen-inputs ugen)
            for expands in input-expands
            for arg in flat
            for i from 0
            when (and expands (> (graph-width graph arg) 1))
              do (let ((dependent (template-dependence
                                   (template-nodes template)
                                   (loop for k below (length (template-expands template))
                                         collect (= k i)))))
                   (when (some (lambda (count) (aref dependent count)) counts)
                     (compile-error form "Input ~A of ~A sets the count of a runtime LOOP, and is ~D ~
                                          channels wide in this call: a runtime LOOP's count is one ~
                                          channel, so it cannot differ between channels. Declare the ~
                                          input :EXPAND NIL to share one count, or call ~A once per ~
                                          channel."
                                    (symbol-name (input-name input)) (symbol-name (ugen-name ugen))
                                    (graph-width graph arg) (symbol-name (ugen-name ugen)))))))))

(defun check-load-check-inputs (graph ugen form template flat)
  "Signals a compile error, naming the input and the check, when a LOAD-CHECK in
TEMPLATE (UGEN's) reads an input whose value in FLAT, FORM's, is not known when
the synthdef is loaded. (In a ugen's body, that body's own inputs may be: the
calls of that ugen are checked in turn.)"
  (when (template-checks template)
    (loop with inputs = (ugen-inputs ugen)
          with arrays = (remove-if-not #'input-array-max inputs)
          for arg in flat
          for i from 0
          ;; After the inputs, the array inputs' lengths.
          for input = (if (< i (length inputs)) (nth i inputs) (nth (- i (length inputs)) arrays))
          when (and arg (not (constant-or-init-p graph arg :inputs t)))
            do (let* ((dependent (template-dependence (template-nodes template)
                                                      (loop for k to i collect (= k i))))
                      (check (find-if (lambda (check) (aref dependent (car check)))
                                      (template-checks template)))
                      (*print-pretty* nil))
                 (when check
                   (compile-error form "Input ~A of ~A is read by a check that runs when the synthdef is ~
                                        loaded, ~S, and this call gives it a value not known then: it may ~
                                        use only numbers, (sample-rate) and values computed from them."
                                  (symbol-name (input-name input)) (symbol-name (ugen-name ugen))
                                  (cdr check)))))))

(defun check-input-width (graph form ugen input value)
  "NIL when VALUE, the flat value FORM, a call of UGEN, gives INPUT, has the
:width INPUT declares (or it declares none); else signals a compile error,
or, while checking a body, returns a value that stands for the call's (see
COMPILE-WIDTH-ERROR)."
  (let ((declared (input-width input))
        (width (graph-width graph value)))
    (when (and declared (/= width declared))
      (compile-width-error graph value form
                           "Input ~A of ~A is declared :width ~D: every call must give it ~
                            exactly ~:*~D channel~:P, and this one gives it ~D."
                           (symbol-name (input-name input)) (symbol-name (ugen-name ugen))
                           declared width))))

(defun inline-ugen (graph ugen form flat &key delay-max literals)
  "The value of a flat call of UGEN (FORM) on the flat values FLAT, one per
input, NIL for a literal input, whose values are LITERALS: the template inlined
(see the file comment); DELAY-MAX as for REPLAY-TEMPLATE. Second value: true
when UGEN draws random numbers, so another call on the same values must not
share this one."
  (let* ((input-expands (mapcar #'input-expands-p (ugen-inputs ugen)))
         ;; FLAT has the inputs' values, then the array inputs' lengths,
         ;; which do not expand.
         (expands (append input-expands (make-list (- (length flat) (length input-expands)))))
         (width (reduce #'max (loop for a in flat for e in expands
                                    when e collect (graph-width graph a))
                        :initial-value 1))
         (template
           (handler-case (ugen-template ugen (loop for a in flat for e in input-expands
                                                   collect (cond (e 1)
                                                                 (a (graph-width graph a))))
                                       literals)
             (synth-width-error (e)
               ;; From an argument too narrow; when that argument depends on
               ;; an :expand nil input of the ugen being compiled, it is a
               ;; width error of that ugen too.
               (return-from inline-ugen
                 (compile-width-error graph (loop for a in flat for e in expands
                                                  when (and a (not e)) collect a)
                                      form "~A" (princ-to-string e))))
             (synth-compile-error (e)
               (if (string= (synth-compile-error-kind e) "ugen")
                   (compile-error form "~A" (princ-to-string e))
                   (error e))))))
    (when (and *newton-function* (template-memory-p template))
      (memory-error form (symbol-name (ugen-name ugen))))
    (dolist (name (cons (symbol-name (ugen-name ugen)) (template-ugens template)))
      (pushnew name *ugens-used* :test #'string=))
    (mapc #'note-held-default (template-held-defaults template))
    (when (> width 1)
      (check-loop-counts-one-channel graph ugen form template flat input-expands))
    (check-load-check-inputs graph ugen form template flat)
    (values
     (cond ((= width 1)
            (replay-template template graph flat nil ugen delay-max))
           ;; (A random ugen has one call, so one stream, per channel.)
           ((and (template-widenable template) (not (template-random-p template))
                 (not (once-per-channel-p graph template flat expands)))
            (let ((value (replay-template template graph
                                          (loop for a in flat for e in expands
                                                collect (if e (repack graph a width) a))
                                          width ugen delay-max)))
              ;; An output that depends on no expanding input is the same
              ;; on every channel.
              (if (= (graph-width graph value) 1)
                  (add-node graph :pack (make-list width :initial-element value))
                  value)))
           (t
            ;; One instance per channel.
            (list-value graph
                        (loop for k below width
                              collect (replay-template
                                       template graph
                                       (loop for a in flat for e in expands
                                             collect (if e
                                                         (value-channel graph a (mod k (graph-width graph a)))
                                                         a))
                                       nil ugen delay-max))
                        :form form)))
     (template-random-p template))))

(defun literal-values-text (input)
  "The values of the literal INPUT for a message, as in :PLAIN, :X4."
  (format nil "~{~S~^, ~}" (input-one-of input)))

(defun literal-argument (graph form ugen input arg)
  "What ARG, the argument of the literal INPUT in FORM, a call of UGEN, is known
to be: (values value narrow placeholder), VALUE as the input's :one-of has it
and NARROW true when a call's width chose it. When it is none of them a compile
error or, while checking a body, when a call's width decides it, PLACEHOLDER, a
value that stands for the call's (COMPILE-WIDTH-ERROR). ARG is a literal, or a
variable that conditions know."
  (let ((name (symbol-name (input-name input)))
        (ugen-name (symbol-name (ugen-name ugen)))
        (*print-pretty* nil))
    (labels ((not-allowed (narrow value)
               (let ((*choice-narrow* narrow))
                 (compile-width-error graph '() form "Input ~A of ~A takes one of ~A, not ~S~:[, ~
                                                      which is ~S~;~]."
                                      name ugen-name (literal-values-text input) arg (eql arg value) value)))
             (not-literal (culprit why)
               (compile-error form "Input ~A of ~A is literal, one of ~A: give it one of them, a variable ~
                                    that LET binds to one, or a literal input of the ugen being defined, ~
                                    not ~S~@[~A~]~@[, which is ~A~]."
                              name ugen-name (literal-values-text input) arg
                              (and why (not (eq culprit arg)) (format nil ", as it depends on ~S" culprit))
                              why)))
      (cond ((and (realp arg) (not (finite-number-p arg)))
             (not-allowed nil arg))
            ((and (symbolp arg) (not (known-symbol-p graph arg)))
             (not-literal arg "not bound"))
            ((not (or (realp arg) (symbolp arg)))
             (not-literal arg nil))
            (t
             (multiple-value-bind (known known-p culprit narrow)
                 (handler-case (known-value graph arg)
                   (synth-width-error (e)
                     (if *width-check*
                         (return-from literal-argument (values nil t (width-placeholder graph)))
                         (error e))))
               (unless known-p
                 (not-literal culprit "known only as the synth runs"))
               (multiple-value-bind (value found) (one-of-value input known)
                 (if found
                     (values value narrow)
                     (values nil narrow (not-allowed narrow (if (realp arg) arg known)))))))))))

(defun check-keyword-is-input (form ugen key given)
  "A compile error when KEY, a keyword that names no input of UGEN or that no
value follows, in FORM, is a value of its literal inputs that are not GIVEN: by
position it would read as the name of an input."
  (let ((inputs (loop for input in (ugen-inputs ugen)
                      for g across given
                      when (and (not g) (member key (input-one-of input)))
                        collect (symbol-name (input-name input)))))
    (when inputs
      (compile-error form "~A: ~S is a value of input~P ~{~(~A~)~^ and ~}, and a keyword given by position ~
                           reads as the name of an input: give it by name, as ~{:~A ~S~^ or ~}."
                     (symbol-name (ugen-name ugen)) key (length inputs) inputs
                     (loop for i in inputs collect i collect key)))))

(defun ugen-call-arguments (graph form ugen)
  "The values of FORM's arguments, a call of UGEN, one per input in
declaration order: inputs positionally, then keyword arguments for the
rest; a missing input is its default (a constant), and a literal input has NIL
here. Second value: per input, whether its value is, or used, one that a call's
width chose (NOTE-CHOICE). Third value: the values of the literal inputs.
Fourth value: NIL, or a value that stands for the call's (LITERAL-ARGUMENT)."
  (let* ((literals '())
         (stand-in nil)
         (inputs (ugen-inputs ugen))
         (name (symbol-name (ugen-name ugen)))
         (args (rest form))
         (given (make-array (length inputs) :initial-element nil))
         (positional (loop while (and args (not (keywordp (first args)))) collect (pop args))))
    (when (> (length positional) (length inputs))
      (compile-error form "~A takes at most ~D input~:P (~{~(~A~)~^ ~}), got ~D."
                     name (length inputs) (mapcar #'input-name inputs) (length positional)))
    (loop for a in positional for i from 0 do (setf (aref given i) (list a)))
    (loop while args
          do (let ((key (pop args)))
               (unless (keywordp key)
                 (compile-error form "~A: ~S follows keyword arguments; inputs given by position ~
                                      come first." name key))
               (let ((i (position (symbol-name key) inputs
                                  :key (lambda (in) (symbol-name (input-name in))) :test #'string=)))
                 (unless (and i args)
                   (check-keyword-is-input form ugen key given))
                 (unless args
                   (compile-error form "~A: keyword ~S has no value." name key))
                 (unless i
                   (compile-error form "~A has no input ~S; its inputs are ~{~(~A~)~^ ~}."
                                  name key (mapcar #'input-name inputs)))
                 (when (aref given i)
                   (compile-error form "~A: input ~(~A~) is given twice." name (input-name (nth i inputs))))
                 (setf (aref given i) (list (pop args))))))
    (loop for input in inputs
          for g across given
          for narrow = nil
          collect (cond ((and g (input-one-of input))
                         (multiple-value-bind (value n placeholder)
                             (literal-argument graph form ugen input (first g))
                           (setf narrow n
                                 stand-in (or stand-in placeholder))
                           (push value literals)
                           nil))
                        ((input-one-of input)
                         (unless (nth-value 2 (get-properties (rest input) '(:default)))
                           (compile-error form "~A: input ~(~A~) is required (it has no default); it takes ~
                                                one of ~A."
                                          name (input-name input) (literal-values-text input)))
                         (push (input-literal-default input) literals)
                         nil)
                        (g (let ((v nil))
                             (setf (values v narrow)
                                   (call-noting-choice (lambda () (compile-value graph (first g)))))
                             (cond ((input-array-max input)
                                    (unless (setf v (value-array graph v))
                                      (compile-error form "Input ~A of ~A is declared :type (array ~
                                                           :max ~D): it takes an array, as in #(1 2 3) ~
                                                           or an array parameter, not ~S."
                                                     (symbol-name (input-name input)) name
                                                     (input-array-max input) (first g))))
                                   ((array-value-p v)
                                    (compile-error form "Input ~A of ~A is not declared :type (array ~
                                                         ...), so it cannot take the array ~S: an ~
                                                         array never expands. Pick elements with ~
                                                         (AREF a i), or pass (CHANNELS a)."
                                                   (symbol-name (input-name input)) name (first g))))
                             v))
                        ((input-default input) (default-node graph ugen input))
                        (t (compile-error form "~A: input ~(~A~) is required (it has no default)."
                                          name (input-name input))))
            into values
          collect narrow into narrows
          finally (return (values values narrows (nreverse literals) stand-in)))))

(defun default-node (graph ugen input)
  "The value of INPUT of UGEN in a call that leaves it out: its default, held in
its range, and noted for the warning, when some supported sample rate puts it
outside."
  (let ((default (input-default input))
        (check (input-default-check ugen input)))
    (cond (check
           (note-held-default check)
           (multiple-value-bind (lo hi) (range-bound-nodes graph (default-check-range check))
             (add-node graph :min (list (add-node graph :max (list (const-node graph default) lo)) hi))))
          (t (const-node graph default)))))

(defun array-argument (graph form ugen input array)
  "The flat value an array INPUT of UGEN receives for ARRAY: its elements as
f64, padded with zeros to the input's :max. When ARRAY holds more, a compile
error, or while checking a body, when a call's width decides ARRAY's length, a
value that stands for the call's, the second value then true (see
COMPILE-WIDTH-ERROR)."
  (let ((max (input-array-max input)))
    (if (> (array-value-max array) max)
        (let ((*choice-narrow* (array-value-narrow array))) ; not what its elements are
          (values (compile-width-error graph '() form
                                       "Input ~A of ~A holds at most ~D elements (:max ~D); the array ~
                                        given holds up to ~D."
                                       (symbol-name (input-name input)) (symbol-name (ugen-name ugen))
                                       max max (array-value-max array))
                  t))
        (list-value graph (append (mapcar (lambda (e) (convert-node graph e :f64))
                                          (array-value-elements array))
                                  (loop repeat (- max (array-value-max array))
                                        collect (const-node graph 0d0)))
                    :form form))))

(defun recursive-call-chain (name)
  "When the ugen NAME (a string), called in the body being compiled, is the
one whose body it is (the first of *INLINING*) or calls it, directly or
through others, the names from that ugen to itself in the order they call
each other; else NIL. What a ugen calls is known without inlining it, so a
call that is not inlined counts, and so does one whose template is cached. A
ugen that is only now being compiled at a width where it calls others is found
in *INLINING*."
  (let ((self (first *inlining*))
        (seen '()))
    (labels ((path (name)
               (cond ((string= name self) (list name))
                     ((member name seen :test #'string=) nil)
                     (t (push name seen)
                        (let ((ugen (gethash name *ugens*)))
                          (loop for called in (and ugen (ugen-calls ugen))
                                for path = (path called)
                                when path return (cons name path)))))))
      (let ((path (and self
                       (or (path name)
                           ;; NAME's body, being compiled, led here.
                           (let ((outer (position name *inlining* :test #'string=)))
                             (and outer (reverse (subseq *inlining* 0 (1+ outer)))))))))
        (and path (cons self path))))))

(defun check-not-recursive (form name)
  "A compile error when FORM, a call of the ugen NAME (a string), makes the
ugen being compiled call itself. (Every ugen is checked when it is defined,
under any :PROPAGATE setting and before anything is staged or installed, so
templates and propagation can rely on it.)"
  (let ((chain (recursive-call-chain name)))
    (cond ((null chain))
          ((null (cddr chain))
           (compile-error form "~A calls itself (in ~S); a ugen cannot be recursive." name form))
          (t (compile-error form "~A calls ~{~A~^, which calls ~}; a ugen cannot be recursive."
                            (first chain) (rest chain))))))

(defun compile-ugen-call (graph form ugen &key delay-max)
  "The value of FORM, a call of UGEN (see the file comment). Inputs
declared :EXPAND NIL get their whole value, which must be flat and as wide
as the :WIDTH the input declares, if any. A literal input (:one-of) has no
value here: it chooses the template. DELAY-MAX:
the :MAX of a delay ugen's call (COMPILE-DELAY-CALL)."
  (let ((name (symbol-name (ugen-name ugen))))
    (check-not-recursive form name)
    (pushnew name *ugens-called* :test #'string=)
    (multiple-value-bind (arguments narrows literals stand-in) (ugen-call-arguments graph form ugen)
      (note-choice (some #'identity narrows))
      (when stand-in
        (return-from compile-ugen-call stand-in))
      (let* ((expands (mapcar #'input-expands-p (ugen-inputs ugen)))
             (lengths '())
             ;; Ugen inputs are f64: integer arguments are converted. An array
             ;; argument becomes its elements, padded to the input's :max, and
             ;; its length, passed after the inputs.
             (values (loop for v in arguments
                           for input in (ugen-inputs ugen)
                           collect (cond ((input-one-of input) nil)
                                         ((input-array-max input)
                                          (multiple-value-bind (value placeholder)
                                              (array-argument graph form ugen input v)
                                            (when placeholder
                                              (return-from compile-ugen-call value))
                                            (push (array-value-length v) lengths)
                                            value))
                                         (t (value-to-f64 graph v))))))
        (loop for v in values
              for input in (ugen-inputs ugen)
              unless (or (input-expands-p input) (input-one-of input) (integerp v))
                do (compile-error form "Input ~A of ~A does not expand, so its value cannot be nested."
                                  (symbol-name (input-name input)) name))
        (loop for v in values
              for narrow in narrows
              for input in (ugen-inputs ugen)
              for placeholder = (and (input-width input)
                                     (let ((*choice-narrow* narrow))
                                       (check-input-width graph form ugen input v)))
              when placeholder
                do (return-from compile-ugen-call placeholder))
        ;; A call's width that gives UGEN its own may choose UGEN's value.
        (note-choice (loop for v in values
                           for input in (ugen-inputs ugen)
                             thereis (and (not (input-expands-p input)) (not (input-array-max input))
                                          (not (input-width input)) (narrow-value-p graph v))))
        (setf values (append values (reverse lengths))
              expands (append expands (make-list (length lengths))))
        (let ((*choice-narrow* (loop for narrow in narrows ; for INLINE-UGEN's width errors
                                     for input in (ugen-inputs ugen)
                                       thereis (and narrow (not (input-expands-p input))))))
          (expand-call graph values expands
                       (lambda (flat)
                         ;; Identical calls are inlined once, but each call of a
                         ;; ugen that draws random numbers has its own.
                         (let ((key (list* :call name (append (and delay-max (list :max delay-max))
                                                              (and literals (list :literals literals))
                                                              flat))))
                           ;; (Not in a SOLVE-NEWTON's function, where the
                           ;; same call outside doesn't excuse one with memory.)
                           (or (and (not *newton-function*) (gethash key (graph-table graph)))
                               (multiple-value-bind (value random)
                                   (inline-ugen graph ugen form flat :delay-max delay-max
                                                                     :literals literals)
                                 (unless random
                                   (setf (gethash key (graph-table graph)) value))
                                 value))))
                       :form form))))))

;;; Definition

(defun normalize-literal-input (ugen-name spec)
  "SPEC, (name :one-of values [:default value]), checked, as NORMALIZE-UGEN-INPUT
gives it: with :one-of, and :default, one of the values as :one-of has it, only
when given."
  (destructuring-bind (name &key one-of (default nil default-p) &allow-other-keys) spec
    (unless (valid-variable-p name)
      (error "defugen ~S: input name ~S is not a symbol." ugen-name name))
    (loop for (key) on (rest spec) by #'cddr
          unless (member key '(:one-of :default))
            do (error "defugen ~S: input ~S is literal (:one-of), so it takes no ~S, only a :DEFAULT."
                      ugen-name name key))
    (unless (and (consp one-of) (proper-list-p one-of))
      (error "defugen ~S: input ~S has :one-of ~S; expected a list of its values, as in (:plain :x4)."
             ugen-name name one-of))
    (loop for (value . more) on one-of
          for key = (literal-key value)
          do (when (consp key)
               (error "defugen ~S: input ~S has the value ~S in :one-of; a value is a keyword, T, NIL or a ~
                       finite number." ugen-name name value))
             (let ((again (find key more :key #'literal-key)))
               (when (member key more :key #'literal-key)
                 (error "defugen ~S: input ~S has the value ~S twice in :one-of~:[, the second time as ~S~;~]."
                        ugen-name name value (eql value again) again))))
    (let ((input (list name :range nil :units nil :expand nil :one-of (copy-list one-of))))
      (when default-p
        (multiple-value-bind (value found) (one-of-value input default)
          (unless found
            (error "defugen ~S: input ~S has :default ~S; expected one of its values, ~A."
                   ugen-name name default (literal-values-text input)))
          (setf input (list* name :range nil :default value (nthcdr 3 input)))))
      input)))

(defun normalize-ugen-input (ugen-name spec)
  "SPEC, NAME or (name &key range default units (expand t) type width (align
t)), checked, with every key present but :range-form, :type, :width and :align,
which are kept only when given (:range-form, the :range as written, for one
that uses the sample rate, whose :range is then its widest, see
CHECK-RATE-RANGE; :type for an array input, (array :max n), which does not
expand; :width, a positive integer, for an input declared :expand nil; :align
only when NIL), so that none changes the fingerprint of a ugen without it. An
input with :one-of is NORMALIZE-LITERAL-INPUT's."
  (let ((spec (if (symbolp spec) (list spec) spec)))
    (unless (and (proper-list-p spec) spec (evenp (length (rest spec))))
      (error "defugen ~S: input spec ~S must be NAME or (NAME &key range default units expand type ~
              width align one-of)."
             ugen-name spec))
    (loop for (key) on (rest spec) by #'cddr
          unless (member key '(:range :default :units :expand :type :width :align :one-of))
            do (error "defugen ~S: input ~S has the unknown key ~S; the keys are :RANGE :DEFAULT ~
                       :UNITS :EXPAND :TYPE :WIDTH :ALIGN :ONE-OF." ugen-name (first spec) key))
    (when (loop for (key) on (rest spec) by #'cddr thereis (eq key :one-of))
      (return-from normalize-ugen-input (normalize-literal-input ugen-name spec)))
    (destructuring-bind (name &key range default units (expand t) (type nil type-p)
                         (width nil width-p) (align t))
        spec
      (unless (member align '(t nil))
        (error "defugen ~S: input ~S has :align ~S; expected T or NIL." ugen-name name align))
      (when type-p
        (unless (array-type-spec-p type)
          (error "defugen ~S: input ~S has :type ~S; an input's type is (array :max n)."
                 ugen-name name type))
        (parse-array-type type (lambda (control &rest args)
                                 (error "defugen ~S: input ~S: ~?" ugen-name name control args))
                          :elements nil)
        (when (or range default (member :expand (rest spec)) width-p)
          (error "defugen ~S: array input ~S takes no :range, :default, :expand or :width (an ~
                  array never expands)." ugen-name name))
        (return-from normalize-ugen-input
          (list* name :range nil :default nil :units units :expand nil
                      :type (list :array :max (getf (rest type) :max))
                      (and (not align) (list :align nil)))))
      (unless (valid-variable-p name)
        (error "defugen ~S: input name ~S is not a symbol." ugen-name name))
      (when range
        (check-finite-bounds range
                             (lambda (control &rest args)
                               (error "defugen ~S: input ~S: ~?" ugen-name name control args)))
        (unless (and (consp range) (proper-list-p range) (= (length range) 2)
                     (or (notevery #'realp range) (<= (first range) (second range))))
          (error "defugen ~S: input ~S has range ~S; expected (lo hi), lo <= hi."
                 ugen-name name range)))
      (unless (or (null default) (realp default))
        (error "defugen ~S: input ~S has default ~S; expected a number." ugen-name name default))
      (unless (member expand '(t nil))
        (error "defugen ~S: input ~S has :expand ~S; expected T or NIL." ugen-name name expand))
      (when width-p
        (when expand
          (error "defugen ~S: input ~S has :width ~S but expands: :width is only for an input ~
                  declared :expand nil." ugen-name name width))
        (unless (typep width '(integer 1))
          (error "defugen ~S: input ~S has :width ~S; expected a positive integer."
                 ugen-name name width)))
      (multiple-value-bind (range range-form)
          (if (every #'realp range)
              (mapcar #'real-to-double range)
              (check-rate-range range (lambda (control &rest args)
                                        (error "defugen ~S: input ~S: ~?" ugen-name name control args))))
        (when (and range default
                   (eq :always (default-outside default (getf (rest spec) :range) range-form)))
          (error "~A" (let ((*print-pretty* nil)) ; the range on one line
                        (format nil "defugen ~S: input ~S has default ~S, outside its range ~S~
                                     ~:[~; at every supported sample rate~]."
                                ugen-name name default (getf (rest spec) :range) range-form))))
        (list* name
               :range range
               :default (and default (real-to-double default))
               :units units
               :expand expand
               (append (and range-form (list :range-form range-form))
                       (and width-p (list :width width))
                       (and (not align) (list :align nil))))))))

(defun check-literal-combinations (ugen-name inputs)
  "An error when INPUTS, UGEN-NAME's literal inputs, have too many combinations."
  (let* ((counts (mapcar (lambda (i) (length (input-one-of i))) inputs))
         (count (reduce #'* counts)))
    (when (> count *most-literal-combinations*)
      (error "defugen ~S: the literal input~:[ ~{~A~} has~;s ~{~A~^, ~} have~] ~D combinations of ~
              values~@[ (~{~D~^ x ~})~]; the body is compiled for each, and at most ~D are allowed."
             ugen-name (rest inputs) (mapcar (lambda (i) (symbol-name (input-name i))) inputs)
             count (and (rest counts) counts) *most-literal-combinations*))))

(defun register-ugen (name inputs body &key reference (latency 0) (min-block-size 1)
                                            characteristic (max-output 1d6) description
                                            (version 1) output-range)
  "Checks UGEN NAME, compiles its BODY into its template and registers it;
the function behind DEFUGEN. Returns NAME."
  (check-type name (and symbol (not null) (not keyword)))
  (when (member (symbol-name name) *reserved-operator-names* :test #'string=)
    (error "defugen: ~S names a built-in operator or IR op." name))
  (let ((inputs (mapcar (lambda (spec) (normalize-ugen-input name spec))
                        (if (proper-list-p inputs)
                            inputs
                            (error "defugen ~S: the inputs must be a list, not ~S." name inputs)))))
    (let ((names (mapcar (lambda (i) (symbol-name (input-name i))) inputs)))
      (unless (= (length names) (length (remove-duplicates names :test #'string=)))
        (error "defugen ~S: duplicate input names in ~S." name names)))
    (check-literal-combinations name (remove-if-not #'input-one-of inputs))
    (unless (or (null reference) (functionp reference))
      (error "defugen ~S: :reference must be a function or NIL." name))
    (check-type latency (integer 0))
    (check-type min-block-size (integer 1))
    (check-type version (integer 0))
    (check-type max-output (real 0))
    (unless (or (null description) (stringp description))
      (error "defugen ~S: :description must be a string." name))
    (when output-range
      (unless (and (proper-list-p output-range) (= (length output-range) 2)
                   (every #'realp output-range) (<= (first output-range) (second output-range)))
        (error "defugen ~S: :output-range ~S must be (lo hi), two numbers with lo <= hi."
               name output-range)))
    (when characteristic
      (unless (and (consp characteristic) (proper-list-p characteristic)
                   (= (length characteristic) 2)
                   (member (first characteristic) '(:fundamental :cutoff :center))
                   (symbolp (second characteristic))
                   (find (symbol-name (second characteristic)) inputs
                         :key (lambda (i) (symbol-name (input-name i))) :test #'string=))
        (error "defugen ~S: :characteristic ~S must be (:fundamental, :cutoff or :center input)."
               name characteristic))
      (when (input-one-of (find (symbol-name (second characteristic)) inputs
                                :key (lambda (i) (symbol-name (input-name i))) :test #'string=))
        (error "defugen ~S: :characteristic ~S names a literal input (:one-of), which no measurement can ~
                set." name characteristic)))
    (unless (and (proper-list-p body) body)
      (error "defugen ~S: the body needs at least one form." name))
    (let* ((state (and (state-form-p (first body)) (proper-list-p (first body))
                       (loop for spec in (rest (first body))
                             when (and (consp spec) (valid-variable-p (first spec)))
                               collect (first spec))))
           (ugen (%make-ugen :name name :inputs inputs :state state :body body
                             :reference reference :latency latency :min-block-size min-block-size
                             :characteristic characteristic
                             :max-output (coerce max-output 'double-float)
                             :description description :version version
                             :output-range (and output-range
                                                (mapcar #'real-to-double output-range)))))
      (bt2:with-recursive-lock-held (*definition-lock*)
        ;; Compiled now, so a broken body is an error here and not at a call
        ;; (but see the file comment for inputs declared :expand nil).
        (let* ((single-floats (compile-ugen-checked ugen))
               (old (gethash (symbol-name name) *ugens*))
               (unchanged (and old (equal (ugen-fingerprint old) (ugen-fingerprint ugen)))))
          ;; The same code calls the same ugens at the other widths, which
          ;; nothing compiles again now. (With :PROPAGATE :EXPLICIT, those of a
          ;; changed body are known when it is next compiled at such a width.)
          (when unchanged
            (note-calls ugen (ugen-calls old)))
          (if (and old (not unchanged) (eq (profile-setting :propagate) :auto))
              ;; Installs UGEN only if every dependent compiles and builds;
              ;; else signals, and nothing below runs.
              (propagate-change ugen)
              (install-ugens (list ugen)))
          ;; Installed: single-float literals warn once, now.
          (when single-floats
            (warn 'single-float-literal :name name :kind "Ugen" :values single-floats))))
      name)))

(defun compile-ugen-checked (ugen)
  "Compiles UGEN's body with every input one channel wide (or as wide as the
:WIDTH it declares), as at its definition (see the file comment), with the
ugens of *UGENS*, for every combination of its literal inputs' values; caches
each template unless it is width-limited and records the ugens it calls
(UGEN-CALLS). Signals SYNTH-COMPILE-ERROR; returns the single-float literals,
each once when several combinations have it."
  (let ((widths (ugen-base-widths ugen))
        (combinations (ugen-literal-combinations ugen))
        (single-floats '()))
    (dolist (literals combinations single-floats)
      (multiple-value-bind (template floats width-limited)
          (compile-template ugen widths literals :check (ugen-narrow-inputs-p ugen))
        (unless width-limited
          (setf (gethash (cons widths literals) (ugen-templates ugen)) template))
        (note-template-calls ugen template)
        (setf single-floats (if (rest combinations)
                                (append single-floats (remove-if (lambda (x) (member x single-floats)) floats))
                                floats))))))

(defun install-ugens (ugens)
  "Puts UGENS in the registry, replacing those of their names, and empties
every other ugen's template cache: templates hold the ugens they call
inlined, so they are compiled again on use."
  (bt2:with-lock-held (*ugens-lock*)
    (loop for other being the hash-values of *ugens*
          do (clrhash (ugen-templates other)))
    (dolist (ugen ugens)
      (setf (gethash (symbol-name (ugen-name ugen)) *ugens*) ugen))))

(defmacro defugen (name (&rest inputs) &body options-and-body)
  "Defines ugen NAME, usable in DEFSYNTH and DEFUGEN bodies as (NAME input
...): inputs by position, then keyword arguments for the rest, as in (lpf x
:q 2). A missing input takes its default; an input without a default is
required. Returns NAME.

  (defugen name (input-spec ...)
    [:description string] [:version n] [:latency n] [:characteristic (kind input)]
    [:max-output x] [:min-block-size n] [:reference fn] [:output-range (lo hi)]
    form ...)

An INPUT-SPEC is NAME, (NAME &key range default units (expand t) type width
(align t)) or, for a literal input, (NAME :one-of values [:default value]):
RANGE is (lo hi), each bound a number or an expression of numbers and
(sample-rate), as in (0 (:nyquist 1)) (see RANGE-AT); DEFAULT is a number.
A default outside RANGE at every supported sample rate (8, 44.1, 48, 88.2, 96,
176.4 and 192 kHz) is an error; one outside it only at some rates is held in it,
in a call that leaves the input out, when the synth is loaded at such a rate, with
a warning (DEFAULT-CLAMPED). An
input declared :EXPAND NIL takes no part
in multichannel expansion: the body gets its whole value, and is compiled for
its width at each call (a body that needs it wider than one channel is checked
there, not at definition). In the body, (length x) of
such an input X is its number of channels, an i64 constant (F64 converts
it, as integer division truncates); of an input that expands it is 1, as
each channel is an instance of its own. So IF, CASE and their like (see
DEFSYNTH) can choose by it. The errors of a branch that only another width
chooses are found when the ugen is first compiled at that width, not at its
definition; so is a branch through which the ugen would call itself, and
that may be at a later call, or at the definition of a ugen making one. A
LOOP over (length x) needs no :MAX, but is a runtime loop, not one of
constant count, with a runtime loop's limits: no random ugen, delay line or
other runtime loop in its body, for example. CHAN takes a literal index, so
not (length x). An :EXPAND NIL input may declare :WIDTH n, a positive
integer: every call must give it exactly n channels,
else a compile error names the input and both widths, and the body is
compiled at that width at definition. With N above 1 every call must give
the input, as its DEFAULT, one number, is one channel. An input declared :TYPE
(array :max n) takes an array whole (see DEFSYNTH, Arrays): in the body it
is an array of N f64 elements and its current length, padded with zeros
past the array given; it has no range, default or expansion, and any
other value there is a compile error, as is an array given to an input
not declared so.

An input declared :ONE-OF (value ...) is literal: each VALUE is a keyword, T,
NIL or a finite number, all different, and DEFAULT, if given, is one of them;
it takes no other key. A call must give one of the values: as a literal, as a
variable that LET or LET* binds to one, or as a literal input of the ugen the
call is in. Anything else, such as a parameter, is a compile error naming the
input and its values. Numbers match when they are equal, a float as the double
it stands for. A keyword is given by name, (shaper x :mode :x4), as by position
it would read as the name of an input. The body is compiled separately for each
combination of values of the literal inputs, and in it each is a variable bound
to its value, as VALUES has it: IF, CASE and their like can choose by it, and a
number counts as if it were written there, for instance as a LOOP's constant
count or its :MAX, or as the index of CHAN. A literal input is no signal and no
parameter, and takes no part in expansion. Every combination is compiled at the
definition, at most 64, so an error in any is found then, and names the values;
and a redefinition that takes away a value in use is refused like any other
that breaks a dependent (below).

An input declared :ALIGN NIL is not delay-compensated, as :ALIGN NIL means on
a bus: the ugen delays it on purpose (an echo that gives only the delayed
sound, a delayed sidechain key) or reads it ahead of the others, so its
timing against them is part of the effect. Until the compiler compensates
delays, this affects only the contract tests, which don't check that its
latency is LATENCY. Any other input must reach the output LATENCY samples
later (see NAMI-ENGINE/MEASURE:DEFINE-CONTRACT-TESTS).

The body is the language of DEFSYNTH bodies (without OUT), plus (state
(var init) ...) as its first form, per-instance and per-channel variables
starting at INIT (a constant or init-rate expression: constants and
(sample-rate) only; (var init :type u32) gives the variable a numeric type,
f64 or an integer type, else it has INIT's), and (setf var expr) at the
body's top level (or in the body of a LET or LET* there, or a form that an
IF, WHEN, UNLESS, COND, CASE or ECASE chooses there, but not in an argument,
such as SELECT's, or a binding's value), after which later forms of the same
sample see the new value, and so does the next sample (EXPR must have the
variable's type: an integer literal takes it, and an integer given to an f64
variable is converted). A state array, (var #(init ...)) (with
:type as for a variable; the inits are literal numbers), is a variable per
element, read as an array of their current values (AREF, LENGTH,
CHANNELS) and set an element at a time with (setf (aref var i) expr), I
clamped to the array's indices like AREF's; a literal I sets one element,
any other sets the element it selects. (setf var vector) sets the whole array
from a vector (see DEFSYNTH) or another array of its length, every element of
which is computed before any is set. SETF of state is also allowed in
the forms of a LOOP's DO (docs/spec.md, Arrays and loops). A stability check,
(load-check test message argument ...) (see DEFSYNTH), goes before the last form,
after STATE. It may read the ugen's inputs; then each call must give those only
numbers, (sample-rate) and values computed from them, else it is a compile error
naming the input. The value of
the last form is the ugen's output. Its inputs are f64. A ugen may call the ugens defined before it,
but not itself, nor one that calls it, directly or through others. The body is compiled when the DEFUGEN
form is evaluated (an error then is a SYNTH-COMPILE-ERROR naming the ugen)
into an IR template, inlined at each call with fresh state; a multichannel
call is one instance per channel. A runtime LOOP's count is one channel, so
a multichannel call in which a count depends on an expanding input given
more than one channel is a compile error naming the input; declare that
input :EXPAND NIL to share one count.

Redefining a ugen with a new fingerprint (name, :VERSION, inputs, body or
:OUTPUT-RANGE) under the profile setting :PROPAGATE :AUTO (the :LIVE profile) compiles
again every ugen and synthdef that uses it, directly or through other ugens,
and builds the synthdefs; only if all of them succeed does it replace them
all, with the ugen, and load them again on each server where any is loaded.
Otherwise nothing changes and it signals UGEN-PROPAGATION-ERROR, naming each
failure and its call sites (see PROPAGATE-UGEN). Under :PROPAGATE :EXPLICIT
(the :INSTALLATION profile) it only records the new ugen; PROPAGATE-UGEN
does the rest. The :PROPAGATE setting used is that of *SERVER*'s profile
(PROFILE-SETTING, or *DEFAULT-PROFILE* with no server); a propagation loads
the new synthdefs on every live server where any of them is loaded, whatever
that server's profile. Definitions are serialised: concurrent DEFUGEN and
DEFSYNTH forms run one at a time.

DESCRIPTION is the ugen's documentation, (DOCUMENTATION name 'UGEN) (see
UGEN): a redefinition without it clears it.

Metadata, for the test framework (nami-engine/measure): DESCRIPTION; VERSION,
part of the hash of every synthdef using the ugen; LATENCY in samples;
CHARACTERISTIC, NIL or (:fundamental input), (:cutoff input) or (:center
input), not a literal one; MAX-OUTPUT, the bound on |output| (default 1e6);
MIN-BLOCK-SIZE, the smallest block size it allows (default 1); REFERENCE, NIL
or (lambda (sample-rate) -> (lambda (inputs) -> y)): a fresh closure per run
taking the list of every input's value at one sample, in declaration order, and
computing the same equations in the same order as the body. An :EXPAND NIL
input of W channels, W above 1, is a list of W values there, an array input a
vector of its current elements, 0 to :max of them, and a literal input its
value, as :ONE-OF has it. The closure returns a number, or a list of K numbers
for K output channels. The contract tests compare it with the compiled output
bit for bit, but for the sign of a zero: the output is read from a bus, which
turns -0.0 into 0.0.

OUTPUT-RANGE, (lo hi), declares that every output sample lies in [lo, hi]
when every input is finite. Range analysis (SYNTHDEF-VALUE-RANGE,
IR-RANGES) takes it as given for each call, instead of the range of the
inlined body, which is unbounded when it reads a state variable; a call
with an unbounded input is unbounded. It changes emitted code only where a
range sizes something, such as a delay line fed from the output. The
built-in oscillators sin-osc, lf-saw and lf-pulse declare (-1 1), and the
band-limited saw and pulse, whose edges ring, (-2.4 2.4). It is a promise
about the output value, which is attached to the node holding it; identical
nodes are shared, so a ugen that returns its input unchanged gives that
input the declared range everywhere it is used.

Examples:
(defugen doc-double (x) (* 2 x))
=> DOC-DOUBLE
(defsynth doc-doubled ((freq 100)) (out 0 (doc-double (sin-osc freq))))
(synthdef-dependencies 'doc-doubled)
=> (DOC-DOUBLE NAMI::SIN-OSC)
(defugen doc-ramp ((rate :range (0 1) :default 1/100))
  :description \"A ramp from 0 to 1 that wraps.\"
  (state (phase 0))
  (setf phase (let ((p (+ phase rate))) (- p (floor p))))
  phase)
=> DOC-RAMP
(getf (ugen-metadata 'doc-ramp) :state)
=> (PHASE)
(handler-case (defugen doc-dull (x (freq :range (20 (:nyquist 1)) :default 100000)) (lpf x freq))
  (error (c) (princ-to-string c)))
=> \"defugen DOC-DULL: input FREQ has default 100000, outside its range (20 (:NYQUIST 1)) at every supported sample rate.\"
(defugen doc-lfsr ()
  :description \"A 17-bit LFSR, taps 17 and 14, from 1 to 131071.\"
  (state (s 1 :type u32))
  (let ((y (f64 s)))
    (setf s (wrap-bits (logior (ash s 1) (logand (logxor (ash s -16) (ash s -13)) 1)) 17))
    y))
=> DOC-LFSR
(defugen doc-sum ((xs :type (array :max 8))) (mix (channels xs)))
=> DOC-SUM
(defugen doc-remove-mean ((x :expand nil))
  :description \"The channels of X, less their mean.\"
  (- x (/ (mix x) (f64 (length x)))))
(defsynth doc-centred () (out 0 (doc-remove-mean (list 1 2 6))))
(synthdef-num-outputs 'doc-centred)
=> 3
(defugen doc-average ((x :expand nil))
  :description \"The mean of X's channels; X itself when it has one.\"
  (if (= (length x) 1) x (/ (mix x) (f64 (length x)))))
=> DOC-AVERAGE
(defsynth doc-averages () (out 0 (list (doc-average 5) (doc-average (list 1 2 6)))))
(synthdef-num-outputs 'doc-averages)
=> 2
(defugen doc-mid-side ((x :expand nil :width 2))
  :description \"Mid and side of a stereo pair.\"
  (list (+ (chan x 0) (chan x 1)) (- (chan x 0) (chan x 1))))
(handler-case (defsynth doc-ms () (out 0 (doc-mid-side (list 1 2 3))))
  (synth-compile-error (c) (synth-compile-error-message c)))
=> \"Input X of DOC-MID-SIDE is declared :width 2: every call must give it exactly 2 channels, and this one gives it 3.\"
(defugen doc-power (x (n :one-of (2 3)) (sign :one-of (:keep :drop) :default :keep))
  :description \"X to the N, with X's sign or without.\"
  (let ((y (if (= n 2) (* x (abs x)) (* x x x))))
    (if (eq sign :keep) y (abs y))))
=> DOC-POWER
(defsynth doc-powers () (out 0 (list (doc-power -2 2) (doc-power -2 3 :sign :drop))))
(synthdef-num-outputs 'doc-powers)
=> 2
(handler-case (defsynth doc-power-4 () (out 0 (doc-power -2 4)))
  (synth-compile-error (c) (synth-compile-error-message c)))
=> \"Input N of DOC-POWER takes one of 2, 3, not 4.\"
(defugen doc-delay4 (x)
  :description \"X four samples late: a state array as a ring buffer.\"
  (state (buf #(0 0 0 0)) (pos 0 :type i64))
  (let ((y (aref buf pos)))
    (setf (aref buf pos) x)
    (setf pos (mod (+ pos 1) 4))
    y))
=> DOC-DELAY4
(defugen doc-resonator (in)
  :description \"A two-variable linear system: x becomes A x + B in; the output is C x.\"
  (state (x #(0 0)))
  (setf x (+ (mat* (mat (9/10 -1/5) (1/5 9/10)) x) (* #(1 0) in)))
  (dot x #(1 1/2)))
=> DOC-RESONATOR
(defugen doc-ducker (in (key :align nil) (time :range (1/1000 1/100) :default 1/200))
  :description \"IN, turned down by KEY, which arrives TIME seconds late.\"
  (* in (- 1 (min 1 (abs (delay-l key time :max 1/100))))))
(second (getf (ugen-metadata 'doc-ducker) :inputs))
=> (KEY :RANGE NIL :DEFAULT NIL :UNITS NIL :EXPAND T :ALIGN NIL)
(defugen doc-phase ((rate :range (0 1) :default 1/100))
  :output-range (0 1)
  (state (phase 0))
  (setf phase (let ((p (+ phase rate))) (- p (floor p))))
  phase)
(defsynth doc-phases ((rate :range (0 1/2))) (out 0 (doc-phase rate)))
(multiple-value-list (synthdef-value-range 'doc-phases '(doc-phase rate)))
=> (0.0d0 1.0d0 NIL)"
  (let ((options '())
        (body options-and-body))
    (loop while (and body (keywordp (first body)))
          do (let ((key (pop body)))
               (unless (member key '(:description :version :latency :characteristic
                                     :max-output :min-block-size :reference :output-range))
                 (error "defugen ~S: unknown option ~S." name key))
               (unless body
                 (error "defugen ~S: option ~S has no value." name key))
               (when (getf options key)
                 (error "defugen ~S: option ~S is given twice." name key))
               (setf (getf options key) (list (pop body)))))
    (flet ((option (key default) (if (getf options key) (first (getf options key)) default)))
      `(register-ugen ',name ',inputs ',body
                      :reference ,(option :reference nil)
                      :latency ,(option :latency 0)
                      :min-block-size ,(option :min-block-size 1)
                      :characteristic ',(option :characteristic nil)
                      :max-output ,(option :max-output 1d6)
                      :description ,(option :description nil)
                      :version ,(option :version 1)
                      :output-range ',(option :output-range nil)))))
