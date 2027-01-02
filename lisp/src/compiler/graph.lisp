(in-package #:nami)

;;;; The graph IR: a defsynth body becomes a list of nodes (id op . operands)
;;;; in topological order (every node's inputs have smaller ids). Ops:
;;;;
;;;;   (id :param index name default)  parameter INDEX (ids 0..n-1, declaration order)
;;;;   (id :param index name default min max)  the same, with a range (an internal
;;;;                                    synthdef's, or a typed parameter's; params.lisp)
;;;;   (id :param index name default min max kind)  a parameter of KIND :int, :bool or
;;;;                                    :enum (min and max infinite without a range)
;;;;   (id :const value)                a double-float constant
;;;;   (id :input k)                    audio input channel K (internal synthdefs: (%input k))
;;;;   (id :+ a b)  (id :* a b)         n-ary + and * fold left into binary nodes
;;;;   (id :- a b)                      n-ary - (two or more arguments) folds left too
;;;;   (id :neg a)                      unary -, a sign flip (not 0 - a: (- 0d0) is -0d0)
;;;;   (id :/ a b)                      binary /; a divisor that is the constant 0 is an error
;;;;   (id :/ c a)                      unary / is the reciprocal: c is the constant 1d0
;;;;   (id :min a b)  (id :max a b)     binary min and max
;;;;   (id :abs a)                      absolute value
;;;;   (id :floor a)  (id :sqrt a) ...  libm functions of one operand: :floor :sqrt :sin :cos
;;;;                                    :tan :exp :log (emitted as calls of m_floor, ...)
;;;;   (id :< a b) ...                  comparisons :< :<= :> :>= := :/=, giving 1d0 or 0d0
;;;;   (id :if c a b)                   (select c a b): a where c /= 0 (NaN included) else b, per
;;;;                                    sample; both are computed (see *EXPRESSION-OPERATORS*)
;;;;   (id :sample-rate)                the sample rate
;;;;   (id :sample-time)                the engine's sample counter at this sample, an i64
;;;;   (id :node-elapsed)               the samples since the node's exact start, 0 at its first
;;;;                                    sample (state, once per synthdef: the start, kept by
;;;;                                    PROCESS; see emit.lisp)
;;;;   (id :pack a b ...)               a width-N value whose channels are the width-1 nodes
;;;;                                    a, b, ... (N of them, N >= 2)
;;;;   (id :chan a k)                   channel K (a literal) of the node A, of width > 1
;;;;   (id :param-range index lo hi)    parameter INDEX is clamped to LO and HI, constants, or
;;;;                                    init-rate nodes, kept in Shared, for a range that uses
;;;;                                    the sample rate (rate-ranges.lisp). It has no value,
;;;;                                    and comes after the body's nodes
;;;;   (id :param-default index lo hi)  the same for a parameter that is not clamped, but whose
;;;;                                    default is held between LO and HI, in LOAD
;;;;   (id :load-check test control arg ...)  a stability check (load-check): LOAD refuses the
;;;;                                    synthdef when TEST is 0 or NaN, with the message that
;;;;                                    CONTROL, a literal string, makes of the ARGs. The test
;;;;                                    and the ARGs are one-channel f64 constants or init-rate
;;;;                                    nodes. It has no value, and is live for its effect
;;;;   (id :out bus value ...)          BUS is a literal integer; the values are node ids,
;;;;                                    each writing as many consecutive channels as its width;
;;;;                                    every one is f64 (an integer value is converted first)
;;;;   (id :const n element)            an integer constant of the integer type ELEMENT
;;;;   (id :convert element a)  (id :mod a b)  (id :rem a b)  (id :logand a b)  (id :logior a b)
;;;;   (id :logxor a b)  (id :lognot a)  (id :ash a n)  (id :wrap-bits a n)
;;;;                                    numeric types and integer operations (types.lisp);
;;;;                                    the n of :wrap-bits is a literal
;;;;   (id :z1 x)                       the previous sample's value of X, 0 before the node's
;;;;                                    first sample (state, per channel)
;;;;   (id :fb-var w)                   the variable of an fb form, W channels (a literal): the
;;;;                                    form's value one sample earlier, 0 at the first sample
;;;;                                    (state, per channel); never interned, so each fb form
;;;;                                    has its own
;;;;   (id :fb-var w init)              a state variable of an inlined ugen (defugen.lisp): the
;;;;                                    same, but INIT (the id of a one-channel constant or
;;;;                                    init-rate node) at the first sample, on every channel
;;;;   (id :fb var expr)                the value of EXPR, which is also stored into VAR (an
;;;;                                    :fb-var node of EXPR's width, or of width W when EXPR
;;;;                                    is one channel) for the next sample. Every node
;;;;                                    reading VAR comes between VAR and this node
;;;;   (id :delay kind in time max)     a delay line on each channel (delays.lisp): IN
;;;;                                    delayed by TIME seconds, at most MAX; KIND (:n, :l or
;;;;                                    :c) and MAX are literals
;;;;   (id :lfb-var w d)                the variable of a local-feedback form (delays.lisp), W
;;;;                                    channels: the form's value D samples earlier (D a
;;;;                                    literal integer of 2 or more, or :block, the block
;;;;                                    size), 0 before the node has run that long (state: a
;;;;                                    line of D samples per channel); never interned
;;;;   (id :lfb var expr)               the value of EXPR, also stored into VAR (an :lfb-var
;;;;                                    node) for D samples later; as :fb, every node reading
;;;;                                    VAR comes between VAR and this node
;;;;   (id :rng-seed k j)               word J (0 to 3) of the initial state of random call K's
;;;;                                    generator, a u64: the splitmix64 output J + 1 of the
;;;;                                    node's seed + K (K and J are literals). Only the INIT
;;;;                                    of a u64 :fb-var, set in START (emit.lisp); see
;;;;                                    COMPILE-RANDOM-BITS
;;;;
;;;; A ugen call (defugen.lisp) is not a node: the ugen's IR template is
;;;; inlined, each state variable a fresh :fb-var. Templates have one more op,
;;;; (id :arg i w), input I of the ugen, W channels wide; it is replaced by the
;;;; argument's value when the template is inlined, so no synthdef IR holds it.
;;;;
;;;; Multichannel expansion (spec, compiler stage 1; SuperCollider's rules).
;;;; Every node has a type, a VALUE-TYPE: its width (channel count), its
;;;; element type (:f64 or an integer type, NODE-ELEMENT in types.lisp, the
;;;; same on every channel) and a layout, reserved for channel layouts
;;;; (spec, Spatial audio) and always NIL. The width follows from the node
;;;; (NODE-WIDTH): 1 for :const, :param, :input, :sample-rate, :sample-time,
;;;; :node-elapsed and :chan; N for a :pack of N; otherwise the widest
;;;; of the operands. An expanded operation is ONE node of width N whose
;;;; operands are width N or width 1 (used on every channel), not N nodes: an
;;;; operand of another width is repacked to width N first, by a :pack of its
;;;; channels, wrapping. An expanded ugen call is its template inlined once
;;;; with nodes of width N where it can be (see INLINE-UGEN). :pack and :chan
;;;; compute nothing: they name channels of other nodes.
;;;;
;;;; While compiling, a value is a node id (a flat value) or a nested value:
;;;; a list of values, of which at least one is not width 1. (list a b ...)
;;;; of width-1 values is a flat value (a :pack, or a itself when alone);
;;;; otherwise it is nested. A call with a nested argument expands into one
;;;; call per element (lists of different lengths wrap the shorter; any other
;;;; argument is used by every call), recursively, and its value is the list
;;;; of the results. Only flat values become nodes.
;;;;
;;;; let and let* create no nodes: a variable is another name for its value
;;;; (and pi is the constant pi, like any literal). Nor do if, when, unless,
;;;; cond, case and ecase: the forms they choose are compiled in their place
;;;; (conditions.lisp).
;;;;
;;;; Identical subexpressions are shared: every node but :out is interned on
;;;; (op . operands). Operand order is kept as written (no reassociation), so
;;;; the arithmetic is exactly what the body says.

(defvar *graph-literals* '()
  "The values of the literal inputs that the ugen being compiled is compiled
for, (:mode :x4 ...), for errors.")

(define-condition synth-compile-error (error)
  ((name :initarg :name :initform nil :reader synth-compile-error-name)
   (kind :initarg :kind :initform "synthdef" :reader synth-compile-error-kind)
   (form :initarg :form :initform nil :reader synth-compile-error-form)
   (message :initarg :message :reader synth-compile-error-message)
   ;; The values of the ugen's literal inputs, a plist, for the report.
   (literals :initform *graph-literals* :reader synth-compile-error-literals))
  (:documentation "Signalled when a DEFSYNTH or DEFUGEN body cannot be compiled.
SYNTH-COMPILE-ERROR-NAME is the synthdef or ugen, SYNTH-COMPILE-ERROR-FORM
the offending form (or NIL) and SYNTH-COMPILE-ERROR-MESSAGE says what is
wrong.

Examples:
(handler-case (defsynth doc-bad () (out 0 (nope 1)))
  (synth-compile-error (c) (synth-compile-error-message c)))
=> \"Unknown operator NOPE.\"")
  (:report (lambda (c s)
             (format s "Cannot compile ~A ~S~@[ with~{ ~S~}~]: ~A~@[~%  in: ~S~]"
                     (synth-compile-error-kind c)
                     (synth-compile-error-name c)
                     (synth-compile-error-literals c)
                     (synth-compile-error-message c)
                     (synth-compile-error-form c)))))

(setf (documentation 'synth-compile-error-name 'function)
      "Returns the name (a symbol) of the synthdef or ugen that failed to
compile, from the SYNTH-COMPILE-ERROR C.

Examples:
(handler-case (defsynth doc-bad () (out 0 (nope 1)))
  (synth-compile-error (c) (synth-compile-error-name c)))
=> DOC-BAD"
      (documentation 'synth-compile-error-form 'function)
      "Returns the form that could not be compiled, or NIL, from the
SYNTH-COMPILE-ERROR C.

Examples:
(handler-case (defsynth doc-bad () (out 0 (nope 1)))
  (synth-compile-error (c) (synth-compile-error-form c)))
=> (NOPE 1)"
      (documentation 'synth-compile-error-message 'function)
      "Returns what is wrong, a string, from the SYNTH-COMPILE-ERROR C.

Examples:
(handler-case (defsynth doc-bad () (out 0 (nope 1)))
  (synth-compile-error (c) (synth-compile-error-message c)))
=> \"Unknown operator NOPE.\"")

(define-condition synth-width-error (synth-compile-error) ()
  (:documentation "A compile error in a ugen body that comes from the width of
an input declared :EXPAND NIL (defugen.lisp): CHAN past its last channel, or a
condition on the width, or a form it chose, that is an error at this one.
Another width of that input may compile."))

(define-condition single-float-literal (style-warning)
  ((name :initarg :name :reader single-float-literal-name)
   (values :initarg :values :reader single-float-literal-values)
   ;; What NAME names, for the report: "Synthdef", "Ugen" or "Parameter type".
   (kind :initarg :kind :initform "Synthdef" :reader single-float-literal-kind))
  (:documentation "A style warning signalled by DEFSYNTH and DEFUGEN for a body
holding single-float literals, such as 0.5 read with the default
*READ-DEFAULT-FLOAT-FORMAT*, and by DEFSYNTH and DEFPARAM-TYPE for a
parameter's default or range holding them (DEFPARAM-TYPE warns only once the
definition is valid). Each is converted to a double-float through its
printed form, so 0.707 becomes 0.707d0. Write 0.5d0 or 1/2, or bind
*READ-DEFAULT-FLOAT-FORMAT* to DOUBLE-FLOAT, to avoid it. The report begins
with what is being defined: \"Synthdef NAME:\", \"Ugen NAME:\" or
\"Parameter type NAME:\".

Examples:
(handler-bind ((single-float-literal #'muffle-warning))
  (defsynth doc-half () (out 0 0.5))
  (synthdef-ir 'doc-half))
=> ((0 :CONST 0.5d0) (1 :OUT 0 0))")
  (:report (lambda (c s)
             (let ((values (single-float-literal-values c)))
               (format s "~A ~S: single-float literal~P ~{~S~^, ~} converted to ~
                          double-float through ~:[its~;their~] printed form. To read ~
                          literals as doubles, (setf ~S '~S)."
                       (single-float-literal-kind c) (single-float-literal-name c)
                       (length values) values (rest values)
                       '*read-default-float-format* 'double-float)))))

(defvar *graph-name*)                   ; the synthdef (or ugen) being compiled, for errors
(defvar *graph-kind* "synthdef")        ; "synthdef" or "ugen", for errors
(defvar *statement* nil)                ; true for a form where SETF is allowed (defugen.lisp)
(defvar *ugens-used* '())               ; names (strings) of the ugens inlined so far
(defvar *ugens-called* '())             ; names (strings) of the ugens the body itself calls
(defvar *held-defaults* '())            ; DEFAULT-CHECKs of the ugen inputs left out so far whose
                                        ; default is held in the range (rate-ranges.lisp)
(defvar *inlining* '())                 ; names of the ugens whose bodies are being compiled
(defvar *single-floats*)                ; single-float literals seen, for the warning
(defvar *internal-ops* nil)             ; true while compiling an internal synthdef (wrap.lisp)
(defvar *narrow-args* '())              ; ids of the nodes whose width a call may change (NARROW-VALUE-P)
(defvar *choice-narrow* nil)            ; true once the form being compiled used a value such a width chose (NOTE-CHOICE)
(defvar *choice-bindings* '())          ; GRAPH-PARAMS entries of LET variables bound to such values
(defvar *width-check* nil)              ; a cons whose car is set on a width error, while checking
(defvar *let-literals* '())             ; (binding . number): GRAPH-PARAMS entries of LET variables and literal inputs that are numbers
(defvar *let-known* '())                ; (binding . known): GRAPH-PARAMS entries of LET-bound known forms (conditions.lisp) and literal inputs
(defvar *value-dropped* nil)            ; true while compiling a form whose value nothing uses (COMPILE-FORMS)
(defvar *array-allowed* nil)            ; true while compiling a form whose value may be an array, :MATRIX
                                        ; when it may be a matrix too (COMPILE-VALUE)
(defvar *newton-function* '())          ; the :loop ids of the SOLVE-NEWTONs whose function or derivative
                                        ; is being compiled, which have no memory (newton.lisp), the
                                        ; innermost first
(defvar *setf-log* nil)                 ; NIL, or a cons whose car collects the state bindings SETF sets
(defvar *loop-choices* nil)             ; NIL, or while the body of a constant LOOP is tried (EXPANDS-P,
                                        ; loops.lisp) or compiled as the trial did (EXPANDED-ITERATIONS),
                                        ; (:record . choices) or (:replay . choices): whether
                                        ; each constant LOOP in it compiles its own body once, the last
                                        ; first when recording, the next first when replaying

(declaim (ftype function node-element node-operand-ids typed-flat-call unify-operands
                convert-node value-to-f64 literal-number literal-integer literal-integers written-number
                written-number-advice integer-operator-p
                compile-integer-form chosen-value-advice) ; types.lisp
         (ftype function matrix-value-p matrix-error elementwise-op linalg-operator-p
                compile-linalg-form compile-operand) ; linalg.lisp
         (ftype function compile-solve-newton memory-error newton-in-loop-error) ; newton.lisp
         (ftype function state-array-p state-array-value constant-or-init-p) ; defugen.lisp
         (ftype function width-decides-p known-p known-as-signal-error conditional-form-p chosen-form
                compile-conditional compile-let-value) ; conditions.lisp
         (notinline state-array-p known-p matrix-value-p)
         (ftype function compile-loop) ; loops.lisp
         (ftype function delay-kind-of compile-delay-call compile-delay-line
                resolve-delay-maxima compile-local-feedback check-local-feedback)) ; delays.lisp

(defun narrow-value-p (graph value)
  "True when VALUE (a node id or a nested list of them) depends on an
:expand nil input of the ugen being compiled that declares no :width, or on
the placeholder of a ugen call that needs one wider (*NARROW-ARGS*): its
width may change with that input's."
  (and *narrow-args*
       (let ((seen (make-hash-table)))
         (labels ((walk (id)
                    (multiple-value-bind (known found) (gethash id seen)
                      (if found
                          known
                          (setf (gethash id seen)
                                (destructuring-bind (op &rest operands) (rest (graph-node graph id))
                                  (case op
                                    ((:arg :const) (member id *narrow-args*))
                                    ((:sample-rate :sample-time :node-elapsed :param :param-elt :param-len :input
                                      :fb-var :lfb-var :rng-seed)
                                     nil)
                                    (:chan (walk (first operands)))
                                    (t (some #'walk (node-operand-ids op operands)))))))))
                  (value (v) (if (listp v) (some #'value v) (walk v))))
           (value value)))))

;;; A value that an IF or its like chose by a call's width (conditions.lisp)
;;; may be another one at another width, of any width or length of its own,
;;; which its nodes don't show: the value 5, say. So each form knows whether it
;;; used one (*CHOICE-NARROW*), and so does each LET variable; the same node
;;; used in another form is not concerned.

(defun note-choice (narrow)
  "When NARROW, notes that the form being compiled used a value that a call's
width chose."
  (when narrow (setf *choice-narrow* t)))

(defun call-noting-choice (fn)
  "(values v narrow): the value of FN, and whether it used a value that a
call's width chose, which is not noted for the form being compiled."
  (let* ((*choice-narrow* nil)
         (value (funcall fn)))
    (values value *choice-narrow*)))

(defun width-placeholder (graph &key chosen)
  "Marks the check of a ugen's body at definition as limited by the width of an
:expand nil input; returns the one-channel 0 that stands for a value only a
call can give. That 0 is a node of its own, in *NARROW-ARGS*: it is no literal
(ZERO-DIVISOR-CHECK), and its width may change, as a call at another width may
have several channels. CHOSEN: true for what a conditional chooses (STAND-IN-P)."
  (setf (car *width-check*) t)
  (note-choice t)
  (let ((placeholder (add-node graph :const (list 0d0) :intern nil)))
    (push placeholder *narrow-args*)
    (when chosen
      (note-stand-in graph placeholder))
    placeholder))

(defun compile-width-error (graph value form control &rest args)
  "An error from the width of VALUE: a SYNTH-WIDTH-ERROR when VALUE depends
on an :expand nil input, or the form being compiled used a value that such an
input's width chose (while checking a ugen's body at definition, no
error: a WIDTH-PLACEHOLDER stands for the result), else an ordinary compile
error."
  (cond ((not (or *choice-narrow* (narrow-value-p graph value)))
         (apply #'compile-error form control args))
        (*width-check* (width-placeholder graph))
        (t
         (error 'synth-width-error :name *graph-name* :kind *graph-kind* :form form
                                   :message (apply #'format nil control args)))))

(defun compile-error (form control &rest args)
  (error 'synth-compile-error :name *graph-name* :kind *graph-kind* :form form
                              :message (apply #'format nil control args)))

(defun real-to-double (x)
  "The real X as a double-float. Single floats go through their printed form,
so 440.1 becomes 440.1d0 (not 440.1000061035156d0). Signals an
ARITHMETIC-ERROR if X does not fit."
  (etypecase x
    (double-float x)
    (single-float
     (if (or (sb-ext:float-infinity-p x) (sb-ext:float-nan-p x))
         (coerce x 'double-float)
         (let ((printed (with-standard-io-syntax
                          (let ((*read-default-float-format* 'single-float))
                            (prin1-to-string x)))))
           (with-standard-io-syntax
             (let ((*read-default-float-format* 'double-float)
                   (*read-eval* nil))
               (coerce (read-from-string printed) 'double-float))))))
    (rational (coerce x 'double-float))))

(defun literal-double (x form)
  "The real X as a double-float (see REAL-TO-DOUBLE). Single floats are
recorded for the style warning."
  (when (typep x 'single-float)
    (push x *single-floats*))
  (handler-case (real-to-double x)
    (arithmetic-error ()
      (compile-error form "~S does not fit in a double-float." x))))

;;; Types

(defstruct (value-type (:constructor make-value-type (width &optional layout (element :f64))))
  (width 1 :type (integer 1) :read-only t)  ; the number of channels
  (layout nil :read-only t)                 ; reserved for a channel layout: always NIL
  (element :f64 :read-only t))              ; :f64 or an integer type (types.lisp)

(defun node-width (op operands width-of)
  "The width of the node (id OP . OPERANDS), WIDTH-OF giving the width of an
operand id; NIL for :out, :param-range and :load-check."
  (case op
    ((:const :param :param-elt :param-len :input :sample-rate :sample-time :node-elapsed :rng-seed
      :chan)
     1)
    (:pack (length operands))
    ((:fb-var :lfb-var) (first operands))
    (:arg (second operands))
    ((:out :param-range :param-default :load-check) nil)
    ;; Loops (loops.lisp).
    ((:loop :loop-collect :loop-do :loop-newton :loop-elt :loop-len :param-at :array-at) 1)
    ;; The widest of its term and its WHEN test: each channel folds its own term
    ;; where its own test holds. (What else its body reads does not widen it.)
    (:loop-reduce (max (funcall width-of (third operands))
                       (if (fourth operands) (funcall width-of (fourth operands)) 1)))
    (:loop-carry (third operands))
    ((:loop-next :loop-final) (funcall width-of (first operands)))
    (t (reduce #'max (node-operand-ids op operands) :key width-of :initial-value 1))))

(defun ir-value-types (ir)
  "A vector of the VALUE-TYPE of each node of IR, by id (NIL for :out,
:param-range and :load-check): its width and element type."
  (let ((widths (make-array (length ir)))
        (elements (make-array (length ir))))
    (dolist (node ir)
      (destructuring-bind (id op &rest operands) node
        (setf (aref widths id) (node-width op operands (lambda (i) (aref widths i)))
              (aref elements id) (node-element op operands (lambda (i) (aref elements i))))))
    (map 'vector (lambda (w e) (and w (make-value-type w nil e))) widths elements)))

;;; The graph under construction

(defstruct (graph (:constructor make-graph ()) (:copier nil))   ; COPY-GRAPH is below
  (nodes (make-array 16 :adjustable t :fill-pointer 0))
  (widths (make-array 16 :adjustable t :fill-pointer 0))  ; by id (NODE-WIDTH)
  (elements (make-array 16 :adjustable t :fill-pointer 0))  ; by id (NODE-ELEMENT)
  (table (make-hash-table :test 'equal))
  (params '())                          ; ((symbol . value) ...)
  ;; For range analysis (ranges.lisp) and, INNER, for the choice of SIMD
  ;; (SIMD-REGION-P); none of it changes the IR.
  (forms (make-hash-table))             ; id -> the form that first created the node
  (declared (make-hash-table))          ; id -> (lo hi arg-ids): the output of a call of a
                                        ; ugen with an :output-range, on those arguments
  (owners (make-hash-table))            ; :fb-var id -> the symbol of the ugen whose state it is
  (inner (make-hash-table))             ; :fb-var id -> T: a vector inside one channel, as wide
                                        ; in every call (TEMPLATE-INNER)
  (random-calls 0)                      ; random calls numbered so far (COMPILE-RANDOM-BITS)
  ;; While checking a ugen's body at its definition: the ids of the nodes that
  ;; stand for what a conditional chooses in a call (STAND-IN-P).
  (stand-ins '()))

(defun graph-range-notes (graph)
  "What range analysis and LOWER-TO-LOOP-IR need to know about GRAPH beyond its
IR: a plist (:forms :declared :owners :inner) of its tables (see the GRAPH
structure)."
  (list :forms (graph-forms graph) :declared (graph-declared graph) :owners (graph-owners graph)
        :inner (graph-inner graph)))

(defun note-stand-in (graph id)
  (push id (graph-stand-ins graph)))

(defun stand-in-p (graph value)
  "True when VALUE, a value of GRAPH, is the WIDTH-PLACEHOLDER of what a
conditional chooses by a call's width: a signal of any type, or an array."
  (and (integerp value) (member value (graph-stand-ins graph)) t))

(defun plain-signal (graph id)
  "The flat value ID as the result of an operation: ID itself, or a placeholder
that stands for no array when ID may (STAND-IN-P)."
  (if (stand-in-p graph id) (width-placeholder graph) id))

(defun note-forms (graph start form)
  "Records FORM as the form of each node of GRAPH from id START on that has
none (COMPILE-EXPRESSION records the innermost form first)."
  (loop with forms = (graph-forms graph)
        for id from start below (fill-pointer (graph-nodes graph))
        unless (nth-value 1 (gethash id forms))
          do (setf (gethash id forms) form)))

(defun add-node (graph op operands &key (intern t))
  "The id of the node (OP . OPERANDS), creating it unless an identical one
exists (when INTERN)."
  (let ((key (cons op operands)))
    (or (and intern (gethash key (graph-table graph)))
        (let ((id (fill-pointer (graph-nodes graph))))
          (vector-push-extend (list* id op operands) (graph-nodes graph))
          (vector-push-extend (node-width op operands (lambda (i) (graph-width graph i)))
                              (graph-widths graph))
          (vector-push-extend (node-element op operands (lambda (i) (graph-element graph i)))
                              (graph-elements graph))
          (when intern (setf (gethash key (graph-table graph)) id))
          id))))

(defun graph-node (graph id) (aref (graph-nodes graph) id))
(defun graph-width (graph id) (aref (graph-widths graph) id))
(defun graph-element (graph id) (aref (graph-elements graph) id))

(defun const-node (graph x)
  (add-node graph :const (list (coerce x 'double-float))))

;;; Values and multichannel expansion

(defun flat-width-1-p (graph value)
  (and (integerp value) (= (graph-width graph value) 1)))

(defun list-value (graph values &key form literals)
  "The value of (list . VALUES): one flat value of their channels in order
when every one is width 1 (the value itself when alone), else the nested
value VALUES. The channels of a flat value have one element type: they
combine as the operands of an operation do (UNIFY-OPERANDS, with LITERALS,
naming FORM)."
  (cond ((notevery (lambda (v) (flat-width-1-p graph v)) values) values)
        ((rest values)
         (add-node graph :pack (unify-operands graph form :list values
                                               (or literals (make-list (length values))))))
        (t (first values))))

(defun value-channel (graph id k)
  "Channel K (below its width) of the flat value ID, as a width-1 node."
  (let ((node (graph-node graph id)))
    (cond ((= (graph-width graph id) 1) id)
          ((eq (second node) :pack) (nth k (cddr node)))
          (t (add-node graph :chan (list id k))))))

(defun value-channels (graph id)
  (loop for k below (graph-width graph id) collect (value-channel graph id k)))

(defun repack (graph id width)
  "The flat value ID as an operand of a width-WIDTH node: ID itself when it is
width 1 or WIDTH, else a :pack of WIDTH of its channels, wrapping."
  (let ((w (graph-width graph id)))
    (if (or (= w 1) (= w width))
        id
        (add-node graph :pack (loop for k below width
                                    collect (value-channel graph id (mod k w)))))))

(defun expand-call (graph args expands build &key form)
  "SuperCollider's multichannel expansion of a call on the values ARGS:
BUILD (a function of a list of values, flat where the argument expands)
called once when no expanding argument is nested; else once per element,
recursively, every expanding argument that is nested or flat and wider than
1 being taken as the list of its elements (a flat value's channels), the
shorter wrapping, and width-1 arguments used by every call. Returns the
value (LIST-VALUE of the results when it expanded, its errors naming FORM).
EXPANDS gives, per argument, whether it expands."
  (if (loop for a in args for e in expands thereis (and e (consp a)))
      (flet ((elements (a e)
               ;; The elements of argument A, or NIL when every call uses it whole.
               (cond ((not e) nil)
                     ((consp a) a)
                     ((> (graph-width graph a) 1) (value-channels graph a)))))
        (let ((lists (loop for a in args for e in expands collect (elements a e))))
          (list-value graph
                      (loop for i below (reduce #'max lists :key #'length)
                            collect (expand-call graph
                                                 (loop for a in args
                                                       for l in lists
                                                       collect (if l (nth (mod i (length l)) l) a))
                                                 expands build :form form))
                      :form form)))
      (funcall build args)))

(defun flat-call (graph op args expands)
  "The node OP of the flat values ARGS: width N, the widest expanding
argument, with each expanding argument repacked for width N."
  (let ((width (reduce #'max (loop for a in args
                                   for e in expands
                                   when e collect (graph-width graph a))
                       :initial-value 1)))
    (add-node graph op (loop for a in args
                             for e in expands
                             collect (if e (repack graph a width) a)))))

(defun apply-op (graph op args &key form literals)
  "The value of the arithmetic or expression-language op OP on the values
ARGS, every argument expanding, typed by TYPED-FLAT-CALL (types.lisp):
LITERALS gives, per argument, the integer literal it was written as, or
NIL; compile errors name FORM. An f64 divisor channel that is the constant
0 is an error."
  (let ((expands (make-list (length args) :initial-element t))
        (literals (or literals (make-list (length args)))))
    (expand-call graph args expands
                 (lambda (flat) (typed-flat-call graph form op flat literals))
                 :form form)))

(defun fold-op (graph form op values literals)
  "VALUES combined left to right by the binary op OP: (op (op v0 v1) v2)
...; LITERALS as for APPLY-OP. Vectors and matrices combine element by element
(ELEMENTWISE-OP)."
  (let ((acc (first values))
        (literal (first literals)))
    (loop for v in (rest values)
          for l in (rest literals)
          do (setf acc (elementwise-op graph op (list acc v) :form form :literals (list literal l))
                   literal nil))
    acc))

(defun mix-value (graph value)
  "The channels of VALUE summed left to right (width 1 for a flat value); the
elements of a nested value summed left to right, expanding."
  (if (consp value)
      (reduce (lambda (a b) (apply-op graph :+ (list a b))) value)
      (plain-signal graph (reduce (lambda (a b) (add-node graph :+ (list a b)))
                                  (value-channels graph value)))))

(defun copy-graph (graph)
  "A copy of GRAPH that can be added to without changing GRAPH."
  (flet ((copy-vector (v)
           (let ((new (make-array (array-dimension v 0) :adjustable t :fill-pointer (fill-pointer v))))
             (replace new v)
             new)))
    (flet ((copy-table (old new)
             (maphash (lambda (k v) (setf (gethash k new) v)) old)
             new))
      (let ((new (make-graph)))
        (setf (graph-nodes new) (copy-vector (graph-nodes graph))
              (graph-widths new) (copy-vector (graph-widths graph))
              (graph-elements new) (copy-vector (graph-elements graph))
              (graph-table new) (copy-table (graph-table graph) (make-hash-table :test 'equal))
              (graph-params new) (graph-params graph)
              (graph-forms new) (copy-table (graph-forms graph) (make-hash-table))
              (graph-declared new) (copy-table (graph-declared graph) (make-hash-table))
              (graph-owners new) (copy-table (graph-owners graph) (make-hash-table))
              (graph-inner new) (copy-table (graph-inner graph) (make-hash-table))
              (graph-random-calls new) (graph-random-calls graph)
              (graph-stand-ins new) (graph-stand-ins graph))
        new))))

(defun proper-list-p (x)
  (handler-case (list-length x) (error () nil)))

(defun valid-variable-p (x)
  "True when X can name a variable: a symbol other than NIL, T or a keyword."
  (and (symbolp x) x (not (eq x t)) (not (keywordp x))))

;;; Arrays (spec, "Arrays"). An array is one value of up to MAX elements
;;; and a current length: a vector literal #(400 800 1200) (MAX its length,
;;; every element a constant), an array parameter (params.lisp), or a ugen
;;; input declared :type (array :max n) (defugen.lisp). It is not a signal:
;;; it never expands, and only LET (and LET*) bindings, AREF, LENGTH,
;;; CHANNELS, LOOP's ACROSS, array ugen inputs and SETF of a state array take
;;; one, and + - * / and linear algebra when its length is a constant from 2 to
;;; 8: a vector (linalg.lisp). Anywhere else it is a compile error. Its elements
;;; at or past the current length are 0.
;;;
;;;   (aref a i)    element I, I an integer literal or an integer value,
;;;                 clamped to [0, length - 1]; 0 when A is empty. A literal
;;;                 index into a literal array is picked at compile time;
;;;                 otherwise the index (as i64) is clamped and selects with
;;;                 a chain of :if nodes, as SELECT-NTH does (SELECT-BY-INDEX),
;;;                 so nothing is read out of bounds.
;;;   (length a)    the current length, an i64; LENGTH also takes a flat
;;;                 signal, giving its width (COMPILE-LENGTH)
;;;   (channels a)  a flat value of MAX channels, the elements

(defstruct (array-value (:constructor make-array-value (elements length max element literal-length
                                                        &optional narrow)))
  (elements '() :read-only t)           ; MAX width-1 node ids, of type ELEMENT
  (length nil :read-only t)             ; the node of the current length, i64
  (max 0 :read-only t)                  ; the most elements
  (element :f64 :read-only t)           ; :f64 or an integer type
  (literal-length nil :read-only t)     ; the length when known at compile time (a literal)
  (narrow nil))                         ; true when a call's width decides MAX (see NOTE-CHOICE)

(defun literal-array (graph form)
  "The ARRAY-VALUE of the vector literal FORM: its elements as constants
(f64, an integer element taking the type of the integer it meets like any
literal: here f64), its length a constant i64."
  (let ((elements (loop for x across form
                        collect (if (realp x)
                                    (add-node graph :const (list (literal-double x form)))
                                    (compile-error form "The elements of an array literal must be ~
                                                         numbers, not ~S." x)))))
    (make-array-value elements (add-node graph :const (list (length form) :i64))
                      (length form) :f64 (length form))))

(defun array-error (form)
  (compile-error form "~S is an array, which is not a signal: take an element with (AREF a i), ~
                       its length with (LENGTH a) or its elements as channels with (CHANNELS a), ~
                       or pass it to a ugen input declared :type (array :max n)." form))

(defun compile-value (graph form &optional (allowed t))
  "As COMPILE-EXPRESSION, but FORM's value may be an ARRAY-VALUE, or with ALLOWED
:MATRIX a MATRIX-VALUE (linalg.lisp) too."
  (let ((*array-allowed* allowed))
    (compile-expression graph form)))

(defun value-array (graph value)
  "VALUE when it is an array; one of a single element when it stands for what a
conditional chooses, which may be an array (STAND-IN-P); else NIL."
  (cond ((array-value-p value) value)
        ((stand-in-p graph value)
         (make-array-value (list (plain-signal graph value))
                           (add-node graph :const (list 1 :i64)) 1 :f64 1 t))))

(defun compile-array (graph form operator)
  "The ARRAY-VALUE of FORM, the array argument of OPERATOR (a string)."
  (let ((v (value-array graph (compile-value graph form))))
    (unless v
      (compile-error form "~A takes an array (a vector literal such as #(1 2 3), an array ~
                           parameter or an array input), not ~S." operator form))
    v))

(defun compile-aref (graph form)
  "(aref a i): see the comment above."
  (unless (and (proper-list-p form) (= (length form) 3))
    (compile-error form "AREF takes 2 arguments (an array and an index), got ~D." (1- (length form))))
  (let* ((array (compile-array graph (second form) "AREF"))
         (elements (array-value-elements array))
         (literal (literal-integer graph (third form))))
    (cond
      ((null elements)
       ;; An empty literal: 0. (Its index is still checked.)
       (unless literal (compile-aref-index graph form))
       (const-node graph 0d0))
      ((and literal (array-value-literal-length array))
       (nth (max 0 (min literal (1- (array-value-literal-length array)))) elements))
      ((null (rest elements)) (unless literal (compile-aref-index graph form)) (first elements))
      (t
       (select-by-index graph form
                        (if literal
                            (integer-literal-node graph form
                                                  (max (element-min :i64) (min literal (element-max :i64)))
                                                  :i64)
                            (compile-aref-index graph form))
                        (array-value-length array) elements)))))

(defun select-by-index (graph form index length values)
  "The one of VALUES (flat values of one element type) that INDEX, an i64
node, picks after clamping to [0, LENGTH - 1]: a chain of :if nodes, so every
value is computed. The rule of AREF and SELECT-NTH. LENGTH, an i64 node, is at
most the number of VALUES; at 0 the first is picked."
  (let* ((zero (add-node graph :const (list 0 :i64)))
         (one (add-node graph :const (list 1 :i64)))
         (hi (add-node graph :- (list length one)))
         (k (add-node graph :max (list zero (add-node graph :min (list index hi)))))
         (value (car (last values))))
    (loop for j from (- (length values) 2) downto 0
          do (setf value (typed-flat-call graph form :if
                                          (list (add-node graph := (list k (add-node graph :const (list j :i64))))
                                                (nth j values) value)
                                          '(nil nil nil))))
    value))

(defun index-to-i64 (graph index)
  "The flat value INDEX as an i64: an f64 truncated toward zero, saturated,
NaN 0. A u64 is first clamped, in u64, to the i64 maximum, so a large one
stays large (and selects the last element) instead of wrapping to a negative
i64."
  (convert-node graph
                (if (eq (graph-element graph index) :u64)
                    (add-node graph :min (list index (add-node graph :const (list (element-max :i64) :u64))))
                    index)
                :i64))

(defun compile-select-nth (graph form)
  "(select-nth i a b ...): the value I picks (SELECT-BY-INDEX), I of any type
and all the arguments expanding, as one call on the widest."
  (let ((count (max 0 (1- (length (rest form))))))
    (unless (<= 2 count 64)
      (compile-error form "SELECT-NTH takes an index and 2 to 64 values, got ~D value~:P." count))
    (expand-call graph (mapcar (lambda (a) (compile-expression graph a)) (rest form))
                 (make-list (1+ count) :initial-element t)
                 (lambda (flat)
                   (let* ((width (reduce #'max flat :key (lambda (v) (graph-width graph v))))
                          (values (unify-operands graph form :select-nth (rest flat)
                                                  (literal-integers graph (cddr form))))
                          (length (add-node graph :const (list count :i64))))
                     (select-by-index graph form (index-to-i64 graph (first flat)) length
                                      (mapcar (lambda (v) (repack graph v width)) values))))
                 :form form)))

(defun length-argument (graph form)
  "The value of X in FORM, (length x): an array or a flat value. A nested value
is an error: it has elements, not channels."
  (unless (= (length form) 2)
    (compile-error form "LENGTH takes 1 argument, got ~D." (1- (length form))))
  (let* ((x (second form))
         (value (compile-value graph x)))
    (cond ((array-value-p value) value)
          ((realp x)
           (compile-error form "LENGTH takes an array (as in #(1 2 3)) or a multichannel value (as ~
                                in (list a b)), not the number ~S." x))
          ((consp value)
           (compile-error form "LENGTH takes a flat value, not a nested one: ~S has ~D elements, not ~
                                all one channel wide; pick one with CHAN." x (length value)))
          (t value))))

(defun compile-length (graph form)
  "(length x): the current length of the array X, or the number of channels
of the flat value X, a constant; an i64 either way. In a template (defugen.lisp)
an :expand nil input has the width of the call, so its length is a constant
there too."
  (let ((value (length-argument graph form)))
    (if (array-value-p value)
        (array-value-length value)
        (add-node graph :const (list (graph-width graph value) :i64)))))

(defun compile-aref-index (graph form)
  "The index of (aref a i), not a literal: one channel of an integer type,
as an i64 (INDEX-TO-I64)."
  (let ((index (compile-expression graph (third form))))
    (unless (flat-width-1-p graph index)
      (compile-error form "The index of AREF must be one channel, not ~S." (third form)))
    (unless (integer-element-p (graph-element graph index))
      (compile-error form "The index of AREF must be an integer (a literal, or a value such as ~
                           (i32 x)), not the f64 ~S.~A"
                     (third form) (chosen-value-advice graph (list index))))
    (index-to-i64 graph index)))

(defun compile-expression (graph form)
  "Adds FORM's nodes to GRAPH; returns its value: a node id, or a nested
value (a list of values; see the file comment), or an ARRAY-VALUE or a
MATRIX-VALUE when *ARRAY-ALLOWED* lets it (COMPILE-VALUE). SETF is allowed in
FORM itself only when *STATEMENT* is true (and then in the body of a LET there),
never in its arguments; an array or a matrix likewise only in FORM itself (and
the last form of a LET body there). NIL for a conditional that chooses no form and for a
LOAD-CHECK, which are allowed only when *VALUE-DROPPED* is true."
  (let ((statement *statement*)
        (allowed *array-allowed*)
        (dropped *value-dropped*)
        (*statement* nil)
        (*array-allowed* nil)
        (*value-dropped* nil)
        (start (fill-pointer (graph-nodes graph))))
    (multiple-value-bind (value narrow)
        (call-noting-choice (lambda () (compile-form graph form statement allowed dropped)))
      (note-choice narrow)
      (when (and (array-value-p value) (not allowed))
        (array-error form))
      (when (and (matrix-value-p value) (not (eq allowed :matrix)))
        (matrix-error form))
      (note-forms graph start form)
      value)))

(defun compile-forms (graph forms statement &optional array-allowed dropped)
  "Compiles FORMS in order, as a body; returns the last one's value, an array or
a matrix only when ARRAY-ALLOWED lets it (*ARRAY-ALLOWED*). They are statements
(SETF is allowed in them) when STATEMENT is true. Only the last one's value is
used, or none when DROPPED."
  (let ((value nil)
        (narrow nil))
    (loop for (form . more) on forms
          do (multiple-value-setq (value narrow)
               (let ((*statement* statement)
                     (*array-allowed* (and (null more) array-allowed))
                     (*value-dropped* (or dropped (and more t))))
                 (call-noting-choice (lambda () (compile-expression graph form))))))
    (note-choice narrow)
    value))

(defun unbound-variable-error (symbol)
  (compile-error symbol "~S is not bound: it is neither a parameter nor a let variable." symbol))

(defun compile-form (graph form statement &optional array-allowed dropped)
  (cond
    ((realp form)
     (add-node graph :const (list (literal-double form form))))
    ((and (vectorp form) (not (stringp form)))
     (literal-array graph form))
    ((valid-variable-p form)
     (let ((p (assoc form (graph-params graph))))
       (note-choice (member p *choice-bindings* :test #'eq))
       (cond ((and p (state-array-p (cdr p))) (state-array-value graph (cdr p)))
             ((and p (known-p (cdr p))) (known-as-signal-error form (cdr p)))
             (p (binding-value (cdr p)))
             ((string= (symbol-name form) "PI") (add-node graph :const (list pi)))
             (t (unbound-variable-error form)))))
    ((not (consp form))
     (compile-error form "~S is not a valid synth expression." form))
    ((not (proper-list-p form))
     (compile-error form "~S is not a proper list." form))
    ((not (symbolp (car form)))
     (compile-error form "~S is not an operator." (car form)))
    (t
     (let* ((op (car form))
            (args (cdr form))
            (name (symbol-name op)))
       (cond
         ((and *newton-function*
               (member name '("Z1" "FB" "LOCAL-FEEDBACK" "SETF" "%DELAY-LINE" "%RANDOM-BITS") :test #'string=))
          (memory-error form name))
         ((or (string= name "+") (string= name "*"))
          (when (null args)
            (compile-error form "~A needs at least one argument." name))
          (let ((values (mapcar (lambda (a) (compile-operand graph form name a)) args))
                (kop (if (string= name "+") :+ :*)))
            (fold-op graph form kop values (literal-integers graph args))))
         ((string= name "-")
          (when (null args)
            (compile-error form "- needs at least one argument."))
          (let ((values (mapcar (lambda (a) (compile-operand graph form name a)) args)))
            (if (rest values)
                (fold-op graph form :- values (literal-integers graph args))
                (elementwise-op graph :neg values :form form))))
         ((string= name "/")
          (unless (<= 1 (length args) 2)
            (compile-error form "/ takes 1 or 2 arguments, got ~D." (length args)))
          (let ((values (mapcar (lambda (a) (compile-operand graph form name a)) args))
                (literals (literal-integers graph args)))
            ;; (/ x) is 1 / x: the numerator is the constant 1d0, or the
            ;; integer 1 of x's type.
            (when (null (rest values))
              (setf values (list (const-node graph 1d0) (first values))
                    literals (list 1 (first literals))))
            (elementwise-op graph :/ values :form form :literals literals)))
         ((or (string= name "LET") (string= name "LET*"))
          (compile-let graph form (string= name "LET*") statement array-allowed dropped))
         ((conditional-form-p form)
          (compile-conditional graph form statement array-allowed dropped))
         ((string= name "AREF")
          (compile-aref graph form))
         ((string= name "SELECT-NTH")
          (compile-select-nth graph form))
         ((string= name "LENGTH")
          (compile-length graph form))
         ((member name '("SAMPLE-TIME" "SESSION-SECONDS" "NODE-ELAPSED") :test #'string=)
          (compile-time-value graph form name args))
         ((string= name "CHANNELS")
          (unless (= (length args) 1)
            (compile-error form "CHANNELS takes 1 argument, got ~D." (length args)))
          (let ((array (compile-array graph (first args) "CHANNELS")))
            (unless (array-value-elements array)
              (compile-error form "CHANNELS of an empty array has no channels."))
            (list-value graph (array-value-elements array) :form form)))
         ((linalg-operator-p name)
          (compile-linalg-form graph form name args))
         ((string= name "SOLVE-NEWTON")
          (compile-solve-newton graph form))
         ((string= name "SETF")
          (let ((value (compile-setf graph form statement)))
            ;; Nothing uses the array that a whole state array is set to.
            (if (and dropped (array-value-p value)) nil value)))
         ((string= name "LOOP")
          (compile-loop graph form statement))
         ((string= name "LOAD-CHECK")
          (compile-load-check graph form dropped))
         ((string= name "STATE")
          (compile-error form "STATE is only valid as the first form of a DEFUGEN body."))
         ((find name *expression-operators* :key #'first :test #'string=)
          (destructuring-bind (op-name arity kop)
              (find name *expression-operators* :key #'first :test #'string=)
            (unless (= (length args) arity)
              (compile-error form "~A takes ~D argument~:P, got ~D." op-name arity (length args)))
            (apply-op graph kop (mapcar (lambda (a) (compile-expression graph a)) args)
                      :form form :literals (literal-integers graph args))))
         ((integer-operator-p name)
          (compile-integer-form graph form name args))
         ((and (find-ugen op) (delay-kind-of name))
          (compile-delay-call graph form (find-ugen op)))
         ((find-ugen op)
          (compile-ugen-call graph form (find-ugen op)))
         ((string= name "%DELAY-LINE")
          (compile-delay-line graph form))
         ((string= name "%RANDOM-BITS")
          (compile-random-bits graph form))
         ((and *internal-ops* (string= name "%INPUT"))
          (unless (and (= (length args) 1) (typep (first args) '(integer 0 1023)))
            (compile-error form "%INPUT takes one literal channel number, 0 to 1023."))
          (add-node graph :input (list (first args))))
         ((string= name "LIST")
          (when (null args)
            (compile-error form "(LIST) needs at least one value."))
          (list-value graph (mapcar (lambda (a) (compile-expression graph a)) args)
                      :form form :literals (literal-integers graph args)))
         ((string= name "CHAN")
          (compile-chan graph form))
         ((string= name "MIX")
          (unless (= (length args) 1)
            (compile-error form "MIX takes 1 argument, got ~D." (length args)))
          (mix-value graph (compile-expression graph (first args))))
         ((string= name "SPLAY")
          (compile-splay graph form))
         ((string= name "Z1")
          (unless (= (length args) 1)
            (compile-error form "Z1 takes 1 argument, got ~D." (length args)))
          (apply-op graph :z1 (list (compile-expression graph (first args))) :form form))
         ((string= name "FB")
          (compile-fb graph form))
         ((string= name "LOCAL-FEEDBACK")
          (compile-local-feedback graph form))
         ((string= name "OUT")
          (compile-error form "OUT is only valid as a top-level form of the body."))
         (t
          (compile-error form "Unknown operator ~S.~:[~; A ugen can call only the ugens ~
                               defined before it.~]"
                         op (string= *graph-kind* "ugen"))))))))

;;; Time values (spec, "Time inside synths").

(defun compile-time-value (graph form name args)
  "The value of FORM, a call of NAME (a string) on ARGS: (sample-time), an i64;
(session-seconds), it over the sample rate; or (node-elapsed [unit]), UNIT the
keyword :SECONDS (the default) or :SAMPLES."
  (flet ((node (op &rest operands) (add-node graph op operands)))
    (if (string= name "NODE-ELAPSED")
        (let ((unit (if args (first args) :seconds)))
          ;; Before the count: those units will take arguments of their own.
          (when (member unit '(:beats :bars))
            (compile-error form "The unit ~S of NODE-ELAPSED arrives with plan 5 (clocks); for now it ~
                                 is :SECONDS or :SAMPLES." unit))
          (when (rest args)
            (compile-error form "NODE-ELAPSED takes at most 1 argument, got ~D." (length args)))
          (case unit
            (:samples (node :node-elapsed))
            (:seconds (node :/ (node :node-elapsed) (node :sample-rate)))
            (t (compile-error form "The unit of NODE-ELAPSED must be :SECONDS or :SAMPLES, not ~S." unit))))
        (progn
          (when args
            (compile-error form "~A takes 0 arguments, got ~D." name (length args)))
          (if (string= name "SAMPLE-TIME")
              (node :sample-time)
              (node :/ (convert-node graph (node :sample-time) :f64) (node :sample-rate)))))))

;;; Stability checks (spec, "Stability checks").

(defconstant +max-check-arguments+ 8
  "The most arguments of a LOAD-CHECK: abi.MAX_CHECK_ARGS.")

(defun check-message-arguments (form control)
  "The number of ~A directives in CONTROL, the message of FORM, a LOAD-CHECK; a
compile error for one that is neither ~A nor ~~."
  (let ((count 0)
        (start 0))
    (loop
      (let ((tilde (position #\~ control :start start)))
        (unless tilde (return count))
        (case (and (< (1+ tilde) (length control)) (char control (1+ tilde)))
          (#\A (incf count))
          (#\~)
          (t (compile-error form "The message of LOAD-CHECK takes the directives ~~A and ~~~~ only, not ~S."
                            (subseq control tilde (min (+ tilde 2) (length control))))))
        (setf start (+ tilde 2))))))

(defun add-load-checks (graph test control args)
  "Adds a :load-check node per channel of the flat f64 values TEST and ARGS,
the narrower ones wrapping; one equal to an earlier check is that check. Returns
their ids."
  (loop for k below (reduce #'max (cons test args) :key (lambda (v) (graph-width graph v)))
        collect (flet ((channel (v) (value-channel graph v (mod k (graph-width graph v)))))
                  (add-node graph :load-check (list* (channel test) control (mapcar #'channel args))))))

(defun compile-load-check (graph form dropped)
  "Compiles FORM, (load-check test control arg ...), a statement: its value must
be DROPPED. The test and the arguments expand like a call's. Returns NIL."
  (unless dropped
    (compile-error form "LOAD-CHECK has no value: it is a form of a DEFSYNTH's body, or one before the last ~
                         in the body of a DEFUGEN or a LET, not ~S as a value." form))
  (destructuring-bind (&optional (test nil test-p) (control nil control-p) &rest args
                       &aux (*print-pretty* nil))
      (rest form)
    (unless (and test-p control-p)
      (compile-error form "LOAD-CHECK takes a test, a message and the message's arguments, as in ~
                           (LOAD-CHECK (< c dx) \"~~A is not below ~~A\" c dx)."))
    (unless (stringp control)
      (compile-error form "The message of LOAD-CHECK must be a literal string, not ~S." control))
    (when (find (code-char 0) control)
      (compile-error form "The message of LOAD-CHECK cannot hold a null character."))
    (when (> (length args) +max-check-arguments+)
      (compile-error form "LOAD-CHECK takes at most ~D arguments after its message, got ~D."
                     +max-check-arguments+ (length args)))
    (let ((directives (check-message-arguments form control)))
      (unless (= directives (length args))
        (compile-error form "The message of LOAD-CHECK has ~D ~~A, but ~D argument~:P follow~:*~[~;s~:;~] it."
                       directives (length args))))
    (flet ((value (what x)
             (let ((value (compile-expression graph x)))
               (labels ((load-known-p (v)
                          (if (consp v) (every #'load-known-p v) (constant-or-init-p graph v :inputs t))))
                 (unless (load-known-p value)
                   (compile-error form "The ~A ~S of LOAD-CHECK is not known when the synthdef is loaded: it ~
                                        may use only numbers, (sample-rate) and values computed from ~
                                        them~:[~;, and the ugen's inputs~]."
                                  what x (string= *graph-kind* "ugen"))))
               (value-to-f64 graph value))))
      (let ((values (cons (value "test" test)
                          (mapcar (lambda (x) (value "argument" x)) args))))
        (expand-call graph values (mapcar (constantly t) values)
                     (lambda (flat)
                       (add-load-checks graph (first flat) control (rest flat))
                       nil)             ; no value
                     :form form)
        nil))))

;;; Random numbers (spec, "Random numbers"; ugen-library-random.lisp).

(defun next-random-call (graph)
  "The number of the next random call of GRAPH, from 0."
  (prog1 (graph-random-calls graph)
    (incf (graph-random-calls graph))))

(defun compile-random-bits (graph form)
  "(%random-bits), in ugen bodies only: a new random call, one u64 a sample
from a xoshiro256** generator of its own (Blackman and Vigna, public
domain), in the operations of nami-engine/measure's WHITE-NOISE. Call K's
four state words start at the first four splitmix64 outputs of the node's
seed + K (the :rng-seed nodes)."
  (unless (and (equal *graph-kind* "ugen") (null (rest form)))
    (compile-error form "Unknown operator ~S." (first form)))
  (let ((call (next-random-call graph)))
    (labels ((node (op &rest operands) (add-node graph op operands))
             (word (n) (node :const n :u64))
             (shift (x n) (node :ash x (node :const n :i64)))
             (rotate-left (x n) (node :logior (shift x n) (shift x (- n 64)))))
      (destructuring-bind (s0 s1 s2 s3)
          (loop for j below 4
                collect (add-node graph :fb-var (list 1 (node :rng-seed call j)) :intern nil))
        (let* ((result (node :* (rotate-left (node :* s1 (word 5)) 7) (word 9)))
               (n2 (node :logxor s2 s0))
               (n3 (node :logxor s3 s1))
               (n1 (node :logxor s1 n2))
               (n0 (node :logxor s0 n3)))
          (node :fb s0 n0)
          (node :fb s1 n1)
          (node :fb s2 (node :logxor n2 (shift s1 17)))
          (node :fb s3 (rotate-left n3 45))
          result)))))

(defun compile-chan (graph form)
  "(chan value i), I a literal (WRITTEN-NUMBER): element I of a nested value,
channel I of a flat one."
  (unless (and (proper-list-p form) (= (length form) 3))
    (compile-error form "CHAN takes 2 arguments (a value and a literal index), got ~D."
                   (1- (length form))))
  (let ((index (written-number graph (third form))))
    (unless (typep index '(integer 0 #.most-positive-fixnum))
      (compile-error form "The index of CHAN must be a literal non-negative integer, not ~S.~A"
                     index (written-number-advice graph index)))
    (let* ((value (compile-expression graph (second form)))
           (count (if (consp value) (length value) (graph-width graph value))))
      (cond ((>= index count)
             (compile-width-error graph value form
                                  "~S has ~D ~:[channel~;element~]~:P; index ~D is out of range."
                                  (second form) count (consp value) index))
            ((consp value) (nth index value))
            (t (plain-signal graph (value-channel graph value index)))))))

(defun compile-splay (graph form)
  "(splay value &key (spread 1) (level 1) (center 0) (level-comp t)): VALUE's
N channels spread across a width-2 value, as SuperCollider's Splay.ar.
Channel i is at position (i * (2 / (N - 1)) - 1) * spread + center (center
when N = 1), in SuperCollider's order, clipped to [-1, 1] as max then min
(as Pan2 clips), and panned equal-power to cos(((pos + 1) * pi) / 4) on
the left and sin(((pos + 1) * pi) / 4) on the right; each side is summed
left to right and multiplied by level * sqrt(1 / N) with LEVEL-COMP, else
by level. SPREAD, LEVEL and CENTER are single channels; LEVEL-COMP is the
literal T or NIL. Every operation is a node, in the order given."
  (unless (and (proper-list-p form) (cdr form) (evenp (length (cddr form))))
    (compile-error form "SPLAY takes a value and keyword options :SPREAD :LEVEL :CENTER :LEVEL-COMP."))
  (let ((options (cddr form)))
    (loop for (key) on options by #'cddr
          for seen = (list key) then (cons key seen)
          do (unless (member key '(:spread :level :center :level-comp))
               (compile-error form "~S is not an option of SPLAY (:SPREAD :LEVEL :CENTER :LEVEL-COMP)."
                              key))
             (when (member key (rest seen))
               (compile-error form "Option ~S of SPLAY is given twice." key)))
    (let ((level-comp (getf options :level-comp t)))
      (unless (member level-comp '(t nil))
        (compile-error form ":LEVEL-COMP of SPLAY must be the literal T or NIL, not ~S." level-comp))
      (let ((value (compile-expression graph (second form))))
        (when (consp value)
          (compile-error form "SPLAY needs a flat value, not a nested one; pick one with CHAN."))
        (flet ((option (key default)
                 (let ((v (compile-expression graph (getf options key default))))
                   (unless (flat-width-1-p graph v)
                     (compile-error form ":~A of SPLAY must be one channel." (symbol-name key)))
                   v))
               (op (kop &rest args) (apply-op graph kop args))
               (const (x) (const-node graph x)))
          (let* ((n (graph-width graph value))
                 (spread (option :spread 1))
                 (level (option :level 1))
                 (center (option :center 0))
                 (position
                   (if (= n 1)
                       center
                       (let ((indices (list-value graph (loop for i below n collect (const i)))))
                         (op :+ (op :* (op :- (op :* indices (op :/ (const 2) (const (1- n))))
                                           (const 1))
                                       spread)
                             center))))
                 (clipped (op :min (op :max position (const -1)) (const 1)))
                 (angle (op :/ (op :* (op :+ clipped (const 1)) (const pi)) (const 4)))
                 (left (mix-value graph (op :* value (op :cos angle))))
                 (right (mix-value graph (op :* value (op :sin angle))))
                 (scale (if level-comp
                            (op :* level (op :sqrt (op :/ (const 1) (const n))))
                            level)))
            (op :* (list-value graph (list left right)) scale)))))))

(defun compile-fb (graph form)
  "(fb (y) body...): the value of the last BODY form, in which Y names that
value one sample earlier (0 at the first sample), on each channel. Y is
bound only inside the form. The value must be flat; Y has its width, found
by compiling the body on a copy of GRAPH: with Y one channel wide, then
with Y as wide as that gives (see COMPILE-FEEDBACK)."
  (unless (and (proper-list-p form) (>= (length form) 3)
               (proper-list-p (second form)) (= (length (second form)) 1))
    (compile-error form "FB takes a list of one variable and a body: (FB (y) expr)."))
  (let ((variable (first (second form))))
    (unless (valid-variable-p variable)
      (compile-error form "The variable of FB must be a symbol, not ~S." variable))
    (compile-feedback graph form "FB" variable (cddr form) :fb
                      (lambda (graph width) (add-node graph :fb-var (list width) :intern nil)))))

(defun compile-feedback (graph form operator variable body store make-var)
  "The value of the feedback form FORM, OPERATOR (a string) naming it in
errors: the value of the last BODY form, stored into a variable by a STORE
node (:fb, or :lfb for local-feedback), VARIABLE naming the variable in
BODY. (FUNCALL MAKE-VAR graph width) adds the variable node, WIDTH channels
wide, to GRAPH and returns its id. The value must be flat; the variable
has its width, found by compiling the body on a copy of GRAPH: with the
variable one channel wide, then with it as wide as that gives."
  (labels ((compile-body (graph width)
             ;; (values var-id value) with VARIABLE bound to a new variable of WIDTH.
             (let ((var (funcall make-var graph width))
                   (outer (graph-params graph))
                   (value nil))
               (push (cons variable var) (graph-params graph))
               (unwind-protect
                    (setf value (compile-forms graph body nil))
                 (setf (graph-params graph) outer))
               (when (consp value)
                 (compile-error form "~A needs a flat value, not a nested one; pick one with CHAN."
                                operator))
               ;; The variable is f64: an integer value is converted.
               (values var (convert-node graph value :f64)))))
    (let ((width
            (flet ((trial (width)
                     ;; The value's width with the variable WIDTH wide, on a
                     ;; copy of GRAPH, or (values NIL error) if that is a
                     ;; compile error.
                     (handler-case
                         (let ((*single-floats* *single-floats*) ; warned once, by the real compile
                               (*narrow-args* *narrow-args*) ; its placeholders are the trial's
                               (trial (copy-graph graph)))
                           (graph-width trial (nth-value 1 (compile-body trial width))))
                       (synth-compile-error (e) (values nil e)))))
              ;; One channel wide gives the value's width, unless the body
              ;; needs a wider variable (it picks its channel 1, say): then
              ;; the narrowest width up to 64 that compiles to itself.
              (multiple-value-bind (first error) (trial 1)
                (cond ((eql first 1) 1)
                      ((and first (eql (trial first) first)) first)
                      ((loop for w from 2 to 64 when (eql (trial w) w) return w))
                      ;; None. An error that the variable's width does not
                      ;; change is the body's own: report it as it is.
                      ((and error
                            (let ((wide (nth-value 1 (trial 64))))
                              (and wide (string= (synth-compile-error-message error)
                                                 (synth-compile-error-message wide)))))
                       (error error))
                      (t (compile-error form "~A found no width for ~S from 1 to 64 channels at ~
                                              which its body's value has that width~@[ (with ~S ~
                                              one channel wide: ~A)~]."
                                        operator variable (and error variable)
                                        (and error (synth-compile-error-message error)))))))))
      (multiple-value-bind (var value) (compile-body graph width)
        (unless (= (graph-width graph value) width)
          (compile-error form "The width of ~A's value depends on the width of its variable." operator))
        (add-node graph store (list var value))))))

(defun compile-let (graph form sequential &optional statement array-allowed dropped)
  "Compiles (let ((name value) ...) body...), or let* when SEQUENTIAL; returns
the id of the last body form. A variable names the node of its value, so
no node is created for the binding itself. let values see the names bound
outside; let* values see the earlier bindings too. The body forms are
statements (SETF is allowed in them) when STATEMENT is true. A value may
be an array or a matrix; the last body form's may be one when ARRAY-ALLOWED
lets it (*ARRAY-ALLOWED*), and may be missing (NIL) when DROPPED (see
COMPILE-FORMS). A variable whose value conditions can compute is known to them
(COMPILE-LET-VALUE, conditions.lisp)."
  (let ((operator (symbol-name (car form))))
    (unless (and (cdr form) (proper-list-p (second form)))
      (compile-error form "~A needs a list of (name value) bindings." operator))
    (unless (cddr form)
      (compile-error form "~A needs at least one body form." operator))
    (let ((outer (graph-params graph))
          (bound '()))
      (dolist (binding (second form))
        (unless (and (consp binding) (proper-list-p binding) (= (length binding) 2)
                     (valid-variable-p (first binding)))
          (compile-error form "A ~A binding must be (name value), not ~S." operator binding))
        (when (and (not sequential) (member (first binding) bound))
          (compile-error form "~S is bound twice in one ~A." (first binding) operator))
        (push (first binding) bound))
      (let ((new '())
            (*let-literals* *let-literals*)
            (*let-known* *let-known*)
            (*choice-bindings* *choice-bindings*))
        (dolist (binding (second form))
          (let ((entry (list (first binding)))
                (known nil)
                (literal nil))
            (when (nth-value 1 (call-noting-choice
                                (lambda ()
                                  (setf (values (cdr entry) known) (compile-let-value graph (second binding))
                                        ;; A variable bound to a literal number
                                        ;; counts as that number (LITERAL-NUMBER).
                                        literal (literal-number graph (second binding))))))
              (push entry *choice-bindings*))
            (when literal
              (push (cons entry literal) *let-literals*))
            (when known
              (push (cons entry known) *let-known*))
            (if sequential
                (push entry (graph-params graph))
                (push entry new))))
        (dolist (b (reverse new)) (push b (graph-params graph)))
        (prog1 (compile-forms graph (cddr form) statement array-allowed dropped)
          (setf (graph-params graph) outer))))))

(defun load-check-form-p (form)
  (and (consp form) (symbolp (car form)) (string= (symbol-name (car form)) "LOAD-CHECK")))

(defun compile-out (graph form)
  "Adds the top-level FORM, which must be (out bus value); returns the number
of channels. The value must be flat; its WIDTH channels go to consecutive
channels from BUS. (out bus (list a b ...)) of width-1 values writes a, b,
... with no :pack node."
  (unless (and (consp form) (proper-list-p form) (symbolp (car form))
               (string= (symbol-name (car form)) "OUT"))
    (compile-error form "A top-level body form must be (OUT bus signal) or (LOAD-CHECK test message ~
                         argument ...), not ~S." form))
  (unless (= (length form) 3)
    (compile-error form "OUT takes 2 arguments (a bus and a signal or a (LIST ...)), got ~D."
                   (1- (length form))))
  (destructuring-bind (bus signal) (cdr form)
    (unless (typep bus '(integer 0 #.most-positive-fixnum))
      (compile-error form "The bus of OUT must be a literal non-negative integer, not ~S." bus))
    (setf signal (chosen-form graph signal))
    (let ((values
            (if (and (consp signal) (symbolp (car signal))
                     (string= (symbol-name (car signal)) "LIST")
                     (proper-list-p signal) (rest signal))
                (let ((elements (mapcar (lambda (s) (compile-expression graph s)) (rest signal))))
                  (if (every (lambda (v) (flat-width-1-p graph v)) elements)
                      elements
                      (list elements)))
                (list (compile-expression graph signal)))))
      (when (consp (first values))
        (compile-error form "OUT cannot write a nested value: a bus takes a flat one. Pick ~
                             its elements with (CHAN value i), each in its own OUT."))
      ;; A bus is f64: integer values are converted.
      (setf values (mapcar (lambda (v) (convert-node graph v :f64)) values))
      (add-node graph :out (list* bus values) :intern nil)
      (reduce #'+ values :key (lambda (v) (graph-width graph v))))))

(declaim (ftype function parse-param param-node-operands param-value-node)) ; params.lisp

(defun parse-params (params)
  "PARAMS as a list of (symbol default-double info), checked (see
PARSE-PARAM, params.lisp)."
  (unless (proper-list-p params)
    (compile-error params "The parameter list must be a list of (name default) or (name &key ...)."))
  (let ((seen '()))
    (loop for p in params
          collect (let ((parsed (parse-param p)))
                    (when (member (symbol-name (first parsed)) seen :test #'string=)
                      (compile-error p "Parameter ~S is declared twice." (first parsed)))
                    (push (symbol-name (first parsed)) seen)
                    parsed))))

(defmacro with-synth-compilation ((name &key internal) &body body)
  "Runs BODY with the compiler's special variables bound for compiling
synthdef NAME (INTERNAL: the internal ops are allowed)."
  `(let ((*graph-name* ,name)
         (*graph-kind* "synthdef")
         (*single-floats* '())
         (*internal-ops* ,internal)
         (*statement* nil)
         (*inlining* '())
         (*ugens-used* '())
         (*ugens-called* '())
         (*held-defaults* '()))
     ,@body))

(defun start-graph (params-forms params param-ranges)
  "A new graph holding the :param nodes of PARAMS (parsed from
PARAMS-FORMS, see PARSE-PARAMS), ids 0 to n-1, and binding each name to its
value (a conversion, for some typed parameters). PARAM-RANGES as for
BUILD-GRAPH."
  (let ((graph (make-graph)))
    (loop for (symbol default info) in params
          for index from 0
          for range = (param-range-given symbol info param-ranges)
          do (add-node graph :param (param-node-operands index (string-downcase (symbol-name symbol))
                                                         default info range)))
    (loop for (symbol nil info) in params
          for p in params-forms
          for id from 0
          do (let ((start (fill-pointer (graph-nodes graph))))
               (push (cons symbol (param-value-node graph id info p)) (graph-params graph))
               (note-forms graph start symbol)))
    graph))

(defun build-graph (name params body &key param-ranges internal)
  "Compiles a defsynth's PARAMS and BODY forms. Returns (values ir params
num-outputs ugens notes held), where PARAMS is ((symbol default info) ...) (see
PARSE-PARAM), NUM-OUTPUTS counts
the channels of the OUT values, UGENS names (strings, sorted) the ugens
inlined, directly or through other ugens, NOTES is GRAPH-RANGE-NOTES of
the graph, and HELD the DEFAULT-CHECKs of its ugens' inputs. Signals
SYNTH-COMPILE-ERROR, and one SINGLE-FLOAT-LITERAL style warning if the
definition has single-float literals.

Internal synthdefs only: PARAM-RANGES is an alist (symbol lo hi [check]) giving
parameters a range, its bounds as written, in which only their default is held, as
in a call that leaves the input out (DEFAULT-NODE), with CHECK its DEFAULT-CHECK
if it has one. INTERNAL allows the internal op (%INPUT k)."
  (with-synth-compilation (name :internal internal)
    (let* ((params-forms params)
           (params (parse-params params))
           (graph (start-graph params-forms params param-ranges))
           (num-outputs 0))
      (unless (and (proper-list-p body) (notevery #'load-check-form-p body))
        (compile-error body "The body needs at least one (OUT bus signal) form."))
      (dolist (form body)
        (if (load-check-form-p form)
            (let ((*value-dropped* t)) (compile-expression graph form))
            (incf num-outputs (compile-out graph form))))
      ;; Delay lines take their maxima from the whole synthdef's ranges.
      (resolve-delay-maxima graph)
      (check-local-feedback graph)
      ;; Last, so that clamping only adds nodes.
      (loop for (symbol default info) in params
            for index from 0
            for given = (rest (assoc symbol param-ranges))
            do (cond (given
                      (destructuring-bind (lo hi &optional check) given
                        (when (default-held-p default (list lo hi))
                          (add-range-nodes graph index (list lo hi) :default-only t)
                          (when check (note-held-default check)))))
                     ((or (getf info :clamp) (member (getf info :kind) '(:bool :enum)))
                      (add-range-nodes graph index (or (getf info :range-form) (getf info :range))))
                     ;; Nobody wrote this default, so it is in the range at any rate.
                     ((and (getf info :range-form) (not (getf info :default-declared)))
                      (add-range-nodes graph index (getf info :range-form) :default-only t))))
      (when *single-floats*
        (warn 'single-float-literal :name name :values (reverse *single-floats*)))
      (values (coerce (graph-nodes graph) 'list) params num-outputs
              (sort (copy-list *ugens-used*) #'string<)
              (graph-range-notes graph)
              (reverse *held-defaults*)))))
