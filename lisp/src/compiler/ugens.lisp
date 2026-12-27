(in-package #:nami)

;;;; The ugen registry. A ugen is defined with DEFUGEN (defugen.lisp): its
;;;; inputs (with ranges and defaults), a body in the synth language, which is
;;;; compiled once into an IR template and inlined at each call, an optional
;;;; pure-Lisp reference implementation, and metadata the test framework
;;;; reads (latency, characteristic frequency, ...). The built-in ugens are in
;;;; ugen-library.lisp. Every ugen input is f64 (an integer argument is
;;;; converted), and the operation order of a built-in's body is the
;;;; contract with its reference: change neither without changing both (and
;;;; the ugen's :VERSION).
;;;;
;;;; libm functions are declared as foreign procs (m_<name>): they are the same
;;;; functions SBCL's TAN, SIN, ... call for a double, so references can match
;;;; bit for bit.

(defparameter *compiler-version* "0.40.0"
  "The version of the defsynth compiler, a string; part of every synthdef
hash, so a new compiler rebuilds every synthdef.

Examples:
(stringp *compiler-version*)
=> T")

(defvar *vectorize-across-time* t
  "True (the default) to emit each stateless (:vector) region of a synthdef
as a #simd[4]f64 loop across time, between scalar prologue and epilogue
loops; NIL to emit every region as one scalar loop. Part of the synthdef
hash, so the two builds are cached apart; read when the hash is computed
and the source emitted, in the same thread.

Examples:
(defsynth doc-gain ((amp 1/2)) (out 0 (* amp 3)))
(string= (synthdef-hash 'doc-gain 64)
         (let ((*vectorize-across-time* nil)) (synthdef-hash 'doc-gain 64)))
=> NIL")

(defvar *simd* t
  "The default of BUILD-SYNTHDEF's :SIMD option, read when the hash is
computed and the source emitted, in the same thread. True (the default):
a :per-sample region of width N >= 2 computes its values and state in
#simd[W]f64 lanes (SIMD across channels; see EMIT-SYNTHDEF-BODY), and
:vector regions are vectorised across time when *VECTORIZE-ACROSS-TIME*.
A region with a delay line, a runtime loop or a local-feedback is computed in
lanes only when it is wide because of a vector at least 32 wide inside one
channel, as SAW's is, not because of its many channels (see SYNTHDEF-REGIONS).
NIL: no SIMD at all; every channel is scalar code. Part of the synthdef
hash.

Examples:
(defsynth doc-gain ((amp 1/2)) (out 0 (* amp 3)))
(string= (synthdef-hash 'doc-gain 64)
         (let ((*simd* nil)) (synthdef-hash 'doc-gain 64)))
=> NIL")

;;; Odin text helpers

(defun odin-f64 (x)
  "An exact Odin f64 literal for the double X (a hex bit pattern)."
  (format nil "f64(0h~16,'0X)" (double-bits x)))

(defun odin-string-literal (string)
  "STRING as an Odin string literal."
  (with-output-to-string (s)
    (write-char #\" s)
    (loop for ch across string
          for code = (char-code ch)
          do (cond ((char= ch #\") (write-string "\\\"" s))
                   ((char= ch #\\) (write-string "\\\\" s))
                   ((or (< code 32) (= code 127)) (format s "\\x~2,'0X" code))
                   (t (write-char ch s))))
    (write-char #\" s)))

(defun odin-identifier (string)
  "STRING mapped to a valid Odin identifier: anything but ASCII letters and
digits becomes _, and a leading digit gets a s_ prefix."
  (let ((id (map 'string (lambda (ch)
                           (if (and (< (char-code ch) 128) (alphanumericp ch))
                               (char-downcase ch)
                               #\_))
                 string)))
    (if (or (zerop (length id)) (digit-char-p (char id 0)))
        (concatenate 'string "s_" id)
        id)))

;;; The operators of the expression language: (symbol-name arity IR-op). Each
;;; becomes one node (id op . operand-ids), emitted by EXPRESSION-CODE
;;; (emit.lisp). SELECT takes both values as ordinary operands, so both are
;;; computed on every sample (as SuperCollider's Select). SELECT-NTH, of any
;;; number of values, is COMPILE-SELECT-NTH (graph.lisp).

(defparameter *expression-operators*
  '(("MIN" 2 :min) ("MAX" 2 :max) ("ABS" 1 :abs)
    ("FLOOR" 1 :floor) ("SQRT" 1 :sqrt) ("SIN" 1 :sin) ("COS" 1 :cos)
    ("TAN" 1 :tan) ("EXP" 1 :exp) ("LOG" 1 :log)
    ("<" 2 :<) ("<=" 2 :<=) (">" 2 :>) (">=" 2 :>=) ("=" 2 :=) ("/=" 2 :/=)
    ("SELECT" 3 :if)
    ("SAMPLE-RATE" 0 :sample-rate)))

(defparameter *reserved-operator-names*
  (append '("+" "-" "*" "/" "OUT" "LIST" "PARAM" "CONST" "INPUT" "%INPUT" "LET" "LET*" "PI"
            "CHAN" "MIX" "SPLAY" "PACK" "Z1" "FB" "FB-VAR" "STATE" "SETF" "ARG"
            ;; Numeric types and integer operations (types.lisp).
            "MOD" "REM" "LOGAND" "LOGIOR" "LOGXOR" "LOGNOT" "ASH" "WRAP-BITS" "CONVERT"
            "F64" "I8" "I16" "I32" "I64" "U8" "U16" "U32" "U64"
            ;; Arrays (graph.lisp) and their IR ops.
            "AREF" "LENGTH" "CHANNELS" "PARAM-ELT" "PARAM-LEN" "PARAM-RANGE"
            ;; Vectors and matrices (linalg.lisp).
            "VEC" "MAT" "MREF" "IDENTITY-MAT" "DOT" "MAT*" "TRANSPOSE" "SOLVE"
            ;; SOLVE-NEWTON (newton.lisp) and its IR op.
            "SOLVE-NEWTON" "LOOP-NEWTON"
            ;; Loops (loops.lisp) and their IR ops.
            "LOOP" "LOOP-REDUCE" "LOOP-COLLECT" "LOOP-DO" "LOOP-ELT" "LOOP-LEN" "LOOP-CARRY"
            "LOOP-NEXT" "LOOP-FINAL" "PARAM-AT" "ARRAY-AT"
            ;; Delay lines (delays.lisp) and their IR op.
            "%DELAY-LINE" "DELAY"
            ;; local-feedback (delays.lisp) and its IR ops.
            "LOCAL-FEEDBACK" "LFB-VAR" "LFB"
            ;; SELECT-NTH (graph.lisp).
            "SELECT-NTH"
            ;; Time values (graph.lisp).
            "SAMPLE-TIME" "SESSION-SECONDS" "NODE-ELAPSED"
            ;; Stability checks (graph.lisp) and their IR op.
            "LOAD-CHECK"
            ;; The forms that choose as the body compiles (conditions.lisp).
            "IF" "WHEN" "UNLESS" "COND" "CASE" "ECASE"
            ;; The operators of their conditions that are none here otherwise.
            "AND" "OR" "NOT" "EQ" "EQL"
            ;; Random numbers (graph.lisp) and their IR op.
            "%RANDOM-BITS" "RNG-SEED")
          (mapcar #'first *expression-operators*))
  "Names a ugen cannot take (see DEFUGEN).")

;;; The registry

(defstruct (ugen (:constructor %make-ugen))
  "A ugen defined by DEFUGEN. NAMI:UGEN is also a documentation type: (DOCUMENTATION
name 'UGEN) is the :DESCRIPTION of the ugen NAME names (matched by name, as in
DEFSYNTH bodies), or NIL when it has none or NAME names no ugen; a ugen is not
a Lisp function, and a function of the same name keeps its own docstring.
Redefining a ugen replaces its documentation with the new definition's
:DESCRIPTION. (SETF (DOCUMENTATION name 'UGEN) string-or-nil) sets it for
the ugen as defined now, and returns the new value; it is an error when NAME
names no ugen. The documentation is metadata: it does not change the ugen's
code or content hash.

Examples:
(documentation 'lf-saw 'ugen)
=> \"Naive (aliasing) sawtooth from -1 to 1, rising, for modulation; SAW is the band-limited one.\"
(defugen doc-thrice (x) :description \"Triples X.\" (* 3 x))
=> DOC-THRICE
(documentation 'doc-thrice 'ugen)
=> \"Triples X.\"
(setf (documentation 'doc-thrice 'ugen) \"Thrice X.\")
=> \"Thrice X.\"
(getf (ugen-metadata 'doc-thrice) :description)
=> \"Thrice X.\"
(documentation 'no-such-ugen 'ugen)
=> NIL"
  (name nil :type symbol :read-only t)
  (inputs '() :read-only t)                  ; ((name :range r :default d :units u :expand e
                                             ;;   [:range-form r] [:type array-type] [:width n]) ...)
  (state '() :read-only t)                   ; the names of the body's state variables
  (body '() :read-only t)                    ; the body forms, as written
  (reference nil :read-only t)               ; NIL or (lambda (sample-rate) -> (lambda (inputs) -> y))
  (latency 0 :read-only t)
  (min-block-size 1 :read-only t)
  (characteristic nil :read-only t)
  (max-output 1d6 :read-only t)
  (description nil)                          ; (documentation name 'ugen); not in the fingerprint
  (version 1 :read-only t)
  (output-range nil :read-only t)            ; NIL or (lo hi) in doubles, the declared output range
  ;; Compiled IR templates (defugen.lisp) by (widths . literals), the widths
  ;; of the inputs that do not expand and the values of the literal ones;
  ;; emptied whenever any ugen is defined, as a template holds the ugens its
  ;; body calls inlined. Not read-only only so that FRESH-UGEN
  ;; (propagate.lisp) can give a COPY-UGEN its own table.
  (templates (make-hash-table :test 'equal))
  ;; The names (strings, sorted) of the ugens its body calls itself, in any
  ;; template compiled so far (NOTE-TEMPLATE-CALLS): for every value of its
  ;; literal inputs at the widths of its definition, and at those of its calls,
  ;; where a condition may choose another branch. See UGEN-USES.
  (calls '()))

;; A ugen's body compiled (defugen.lisp).
(defstruct (template (:constructor %make-template))
  (nodes '() :read-only t)              ; graph IR; (id :arg i w) for each input i
  (output nil :read-only t)             ; the id of the ugen's value
  (expands '() :read-only t)            ; per input, whether it expands
  (widths #() :read-only t)             ; node widths, by id
  (dependent #() :read-only t)          ; by id: depends on an expanding input, or on state that does
  (widenable nil :read-only t)          ; true when every dependent node, and the output, is 1 wide
  (ugens '() :read-only t)              ; names of the ugens it inlines, transitively
  (calls '() :read-only t)              ; names of the ugens the body itself calls, inlined or not
  (held-defaults '() :read-only t)      ; *HELD-DEFAULTS* of its body and the ugens it inlines
  (checks '() :read-only t)             ; (id . form): its :load-check nodes and the LOAD-CHECK
                                        ; form of each, its own or an inlined ugen's
  (declared '() :read-only t)           ; (id lo hi arg-ids): the outputs of calls in it of ugens
                                        ; with an :output-range, for range analysis (ranges.lisp)
  (inner '() :read-only t))             ; ids of its state variables wider than one channel whose
                                        ; width is a ugen's own, not that of a value given to it:
                                        ; for the choice of SIMD (SIMD-REGION-P)

(defvar *ugens* (make-hash-table :test 'equal :synchronized t)
  "Ugens by symbol name. Operators in a body are matched by symbol name, so
they work from any package. Synchronized: read from any thread (PLAY);
written only under *DEFINITION-LOCK*.")

(defvar *ugens-lock* (bt2:make-lock :name "nami ugen registry")
  "Held while the registry or a template cache changes.")

(defvar *definition-lock* (bt2:make-recursive-lock :name "nami definitions")
  "Serialises definitions: DEFUGEN (with the propagation it starts),
DEFSYNTH and PROPAGATE-UGEN each hold it from start to end, so each sees the
registries as the one before left them. Taken before *UGENS-LOCK* and a
server's load lock. A propagation holds it while it awaits the engine's
replies to its LOADs, which the receiver thread delivers; so code running
on the receiver thread (*NOTIFICATION-HOOK*) must not define ugens or
synthdefs, or it waits for the LOAD it is holding up.")

(defun find-ugen (symbol)
  "The ugen named by SYMBOL's name, or NIL."
  (and (symbolp symbol) symbol
       (values (gethash (symbol-name symbol) *ugens*))))

(defun ugen-uses (ugen)
  "The names (strings, sorted) of the ugens UGEN's body calls, directly or
through other ugens, by what each one in the registry calls now (at the widths
it has been compiled for). So a redefinition counts at once, whether or not the
ugens that use the one redefined have been compiled again."
  (let ((uses '()))
    (labels ((walk (names)
               (dolist (name names)
                 (unless (member name uses :test #'string=)
                   (push name uses)
                   (let ((u (gethash name *ugens*)))
                     (when u (walk (ugen-calls u))))))))
      (walk (ugen-calls ugen)))
    (sort uses #'string<)))

(defmethod documentation ((name symbol) (doc-type (eql 'ugen)))
  (let ((u (find-ugen name)))
    (and u (ugen-description u))))

(defmethod (setf documentation) (new-value (name symbol) (doc-type (eql 'ugen)))
  (unless (or (null new-value) (stringp new-value))
    (error "The documentation of ugen ~S must be a string or NIL, not ~S." name new-value))
  (bt2:with-recursive-lock-held (*definition-lock*)
    (let ((u (find-ugen name)))
      (unless u
        (error "~S names no ugen, so it has no ugen documentation to set." name))
      (setf (ugen-description u) new-value))))

(defun input-name (input) (first input))
(defun input-range (input)
  "INPUT's range, (lo hi) in doubles, at its widest over the supported sample
rates when it uses the rate, or NIL."
  (getf (rest input) :range))
(defun input-range-form (input)
  "INPUT's range as written when it uses the sample rate, else INPUT-RANGE."
  (or (getf (rest input) :range-form) (input-range input)))
(defun input-default (input) (getf (rest input) :default))
(defun input-expands-p (input) (getf (rest input) :expand))
(defun input-width (input)
  "The :width INPUT, declared :expand nil, declares, or NIL."
  (getf (rest input) :width))
(defun input-array-max (input)
  "The :max of INPUT when it is declared :type (array :max n), else NIL."
  (let ((type (getf (rest input) :type)))
    (and type (getf (rest type) :max))))

(defun input-aligned-p (input)
  "Whether INPUT is delay-compensated: true unless it is declared :align nil."
  (getf (rest input) :align t))

(declaim (ftype function finite-number-p)) ; conditions.lisp

;;; Literal inputs, (mode :one-of (:plain :x4) :default :plain): the body is
;;; compiled for each combination of their values (defugen.lisp), given as a list
;;; of one value per literal input, in the order they are declared.

(defparameter *most-literal-combinations* 64
  "The most combinations of values that the literal inputs of a ugen can have.")

(defun input-one-of (input)
  "The values that INPUT, declared :one-of, allows; NIL for any other input."
  (getf (rest input) :one-of))

(defun literal-key (x)
  "What the value X of a literal input is compared by, with EQL: a number as in
conditions, exactly, a float as the double the compiler would emit. What no
literal input can have is equal to nothing: a fresh list."
  (typecase x
    ((or keyword boolean) x)
    (rational x)
    (float (if (finite-number-p x) (rational (real-to-double x)) (list x)))
    (t (list x))))

(defun one-of-value (input x)
  "(values value found): the value of the literal INPUT that X is, as its
:one-of has it."
  (let ((found (member (literal-key x) (input-one-of input) :key #'literal-key)))
    (values (first found) (and found t))))

(defun input-literal-default (input)
  "The default of the literal INPUT, or its first value when it has none, for
where nothing gives one: UGEN-METADATA and tests."
  (getf (rest input) :default (first (input-one-of input))))

(defun input-keyword (input)
  "INPUT's name as a keyword, as a call or a plist gives it."
  (intern (symbol-name (input-name input)) :keyword))

(defun ugen-literal-inputs (ugen)
  (remove-if-not #'input-one-of (ugen-inputs ugen)))

(defun ugen-base-literals (ugen)
  "The values of UGEN's literal inputs where nothing gives them."
  (mapcar #'input-literal-default (ugen-literal-inputs ugen)))

(defun ugen-literal-combinations (ugen)
  "Every combination of values of UGEN's literal inputs; (NIL), the empty one,
when it has none."
  (reduce (lambda (input rest)
            (loop for value in (input-one-of input)
                  append (mapcar (lambda (r) (cons value r)) rest)))
          (ugen-literal-inputs ugen) :from-end t :initial-value (list '())))

(defun literals-plist (ugen literals)
  "LITERALS, values of UGEN's literal inputs, as (:mode :x4 ...)."
  (loop for input in (ugen-literal-inputs ugen)
        for value in literals
        collect (input-keyword input) collect value))

(defun ugen-metadata (name)
  "A plist describing ugen NAME (a symbol, matched by name), or NIL: :NAME
:INPUTS (each (name :range :default :units :expand), :RANGE in double-floats,
at its widest over the supported sample rates when it uses the rate, and then
the range as written follows as :RANGE-FORM; then :TYPE or :WIDTH when
declared, and :ALIGN NIL when declared so; a literal input has :ONE-OF, its
values, and :DEFAULT only when it has one, as NIL may be a value) :STATE
(the state variables' names) :TEMPLATE (the IR template with every input one
channel wide, or as wide as the :WIDTH it declares, see TEMPLATE-FORM; NIL for
a ugen whose :EXPAND NIL input declares no :WIDTH and must be wider; a literal
input is its default there, or its first value when it has none) :REFERENCE
:LATENCY :MIN-BLOCK-SIZE :CHARACTERISTIC :MAX-OUTPUT :DESCRIPTION :VERSION
:LIBM (the libm functions the template calls, in order of first use)
:OUTPUT-RANGE (NIL, or the declared (lo hi) in double-floats; see DEFUGEN). An
input's range says what the ugen accepts; a call's argument is not clamped to it,
so no input has the :CLAMP of a parameter (SYNTHDEF-PARAM-INFO).

Examples:
(getf (ugen-metadata 'lpf) :characteristic)
=> (:CUTOFF NAMI::FREQ)
(getf (ugen-metadata 'lf-saw) :output-range)
=> (-1.0d0 1.0d0)
(first (getf (ugen-metadata 'lf-saw) :inputs))
=> (NAMI::FREQ :RANGE (0.0d0 96000.0d0) :DEFAULT 440.0d0 :UNITS \"Hz\" :EXPAND T :RANGE-FORM (0 (:NYQUIST 1)))
(defugen doc-sign ((of :one-of (:plus :minus) :default :plus) x)
  (if (eq of :plus) x (- x)))
(first (getf (ugen-metadata 'doc-sign) :inputs))
=> (OF :RANGE NIL :DEFAULT :PLUS :UNITS NIL :EXPAND NIL :ONE-OF (:PLUS :MINUS))
(ugen-metadata 'no-such-ugen)
=> NIL"
  (let ((u (find-ugen name)))
    (and u
         (let ((template (ugen-base-template u)))
           (list :name (ugen-name u) :inputs (ugen-inputs u) :state (ugen-state u)
                 :template (and template (template-form template))
                 :reference (ugen-reference u) :latency (ugen-latency u)
                 :min-block-size (ugen-min-block-size u) :characteristic (ugen-characteristic u)
                 :max-output (ugen-max-output u) :description (ugen-description u)
                 :version (ugen-version u)
                 :libm (and template (libm-functions-in (template-nodes template)))
                 :output-range (ugen-output-range u))))))

(defun canonical-forms (forms)
  "FORMS with every symbol but NIL, T and keywords replaced by its name (the
compiler matches operators by name; the package a body was read in does not
change it), and each uninterned symbol (a macro's gensym) by (:uninterned n),
n counting them in order of first appearance, so a fingerprint prints the
same in every session; and each vector (an array literal) by (:vector
element ...), so fingerprints compare with EQUAL."
  (let ((uninterned '()))
    (labels ((walk (x)
               (cond ((consp x) (cons (walk (car x)) (walk (cdr x))))
                     ;; A vector literal (an array) as a list, so fingerprints
                     ;; compare with EQUAL.
                     ((and (vectorp x) (not (stringp x))) (list* :vector (map 'list #'walk x)))
                     ((or (null x) (eq x t) (keywordp x) (not (symbolp x))) x)
                     ((symbol-package x) (symbol-name x))
                     (t (list :uninterned
                              (or (position x uninterned)
                                  (progn (setf uninterned (append uninterned (list x)))
                                         (1- (length uninterned)))))))))
      (walk forms))))

(defun ugen-fingerprint (ugen)
  "What identifies UGEN's code, for the content hash: its name, :VERSION,
inputs and body forms, canonical (CANONICAL-FORMS), then (:output-range (lo
hi)) when it declares one, as range analysis sizes delay lines from it
(delays.lisp); the ugens it calls have their own fingerprints."
  (list* (symbol-name (ugen-name ugen)) (ugen-version ugen)
         (canonical-forms (list :inputs (ugen-inputs ugen) :body (ugen-body ugen)))
         (and (ugen-output-range ugen)
              (list (list :output-range (ugen-output-range ugen))))))

(defun libm-functions-in (ir)
  "The names of the libm functions the nodes of IR call, in order of first use."
  (let ((names '()))
    (dolist (node ir (nreverse names))
      (let ((f (libm-function-of-op (second node))))
        (when f (pushnew (string-downcase (symbol-name f)) names :test #'string=))))))

(defun libm-functions-used (ir)
  "The names of the libm functions the nodes of IR use, sorted."
  (sort (libm-functions-in ir) #'string<))
