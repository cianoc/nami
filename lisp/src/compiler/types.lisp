(in-package #:nami)

;;;; Numeric types (spec, "Numeric types"). Every node has an element type
;;;; beside its width (VALUE-TYPE, graph.lisp): :f64, or one of the integer
;;;; types :i8 :i16 :i32 :i64 :u8 :u16 :u32 :u64. Parameters, inputs, the
;;;; sample rate and f64 literals are :f64; so is every ugen input and every
;;;; value written by OUT (an integer reaching one is converted).
;;;;
;;;; Integer semantics, in scalar and SIMD code alike:
;;;;
;;;;   + - * neg abs     wrap on overflow (two's complement for signed types)
;;;;   /                 truncates toward zero; a divisor that is 0 at run time
;;;;                     gives 0 (a literal 0 is a compile error, as for f64),
;;;;                     and for a signed type MIN / -1 wraps to MIN
;;;;   mod, rem          mod has the sign of the divisor (as CL's MOD), rem
;;;;                     that of the dividend; by 0 at run time (a literal 0 is
;;;;                     a compile error), and MIN by -1, they give 0
;;;;   ash x n           left for n > 0, right for n < 0 (arithmetic for a
;;;;                     signed type, logical for an unsigned one); a shift of
;;;;                     the type's width or more gives 0, or -1 for a negative
;;;;                     signed value shifted right
;;;;   wrap-bits x n     the low N bits (N a literal 1 to 64), sign-extended
;;;;                     for a signed type; x itself when N >= the width
;;;;   (i32 x) ...       from f64: truncation toward zero, saturated at the
;;;;                     type's limits, NaN 0; from another integer type: its
;;;;                     low bits (wrapping); to f64: the nearest f64, ties
;;;;                     to even
;;;;
;;;; The emitted code never divides by 0 or, for a signed type, by -1 (where
;;;; x86 traps on MIN / -1), never shifts by the width or more, and never
;;;; converts an out-of-range float or a NaN to an integer (undefined in
;;;; LLVM): the helpers EMIT-INTEGER-HELPERS writes test those cases first.
;;;;
;;;; Combining (D2, spec "Numeric types"): an integer literal, or a variable
;;;; bound to one by LET or LET*, takes the type of the integer operand it
;;;; meets, and is a compile error if it does not fit; an integer and a
;;;; float combine as floats (the integer converted to f64); two different
;;;; integer types combine only through an explicit conversion. Comparisons
;;;; give f64 1 or 0, comparing integers of one type as integers and an
;;;; integer and a float as floats. Nothing is folded in Lisp: a constant
;;;; expression is init-rate, computed by the emitted helpers in LOAD.
;;;;
;;;; IR ops (beside the arithmetic ops, which take the element type of their
;;;; operands): (:convert element a), (:mod a b), (:rem a b), (:logand a b),
;;;; (:logior a b), (:logxor a b), (:lognot a), (:ash a n), (:wrap-bits a n)
;;;; with N a literal; an integer constant is (:const n element).

(defparameter *element-types*
  '((:f64 64 nil) (:i8 8 t) (:i16 16 t) (:i32 32 t) (:i64 64 t)
    (:u8 8 nil) (:u16 16 nil) (:u32 32 nil) (:u64 64 nil))
  "The element types: (element bits signed).")

(defun integer-element-p (element)
  "True when ELEMENT is an integer element type."
  (and (not (eq element :f64)) (assoc element *element-types*) t))

(defun element-bits (element) (second (assoc element *element-types*)))
(defun element-signed-p (element) (third (assoc element *element-types*)))

(defun element-min (element)
  "The least value of the integer type ELEMENT."
  (if (element-signed-p element) (- (ash 1 (1- (element-bits element)))) 0))

(defun element-max (element)
  "The greatest value of the integer type ELEMENT."
  (1- (ash 1 (if (element-signed-p element) (1- (element-bits element)) (element-bits element)))))

(defun element-odin-type (element)
  "The Odin type of ELEMENT: f64, i32, u8, ..."
  (string-downcase (symbol-name element)))

(defun element-named (x)
  "The element type named by X, a symbol matched by name (I32, :u8, F64) or
a string (\"I32\"), or NIL."
  (and (or (stringp x) (and (symbolp x) x))
       (first (find (string x) *element-types*
                    :key (lambda (e) (symbol-name (first e))) :test #'string=))))

(defparameter *integer-op-names*
  '("MOD" "REM" "LOGAND" "LOGIOR" "LOGXOR" "LOGNOT" "ASH" "WRAP-BITS" "CONVERT"
    "F64" "I8" "I16" "I32" "I64" "U8" "U16" "U32" "U64")
  "The operators of this file and their IR op names, which a ugen cannot take.")

;;; The IR

(defun node-operand-ids (op operands)
  "The node ids among OPERANDS of a node (op . operands) computed from its
operands: all of them, but the element of :convert and the bit count of
:wrap-bits, which are literals."
  (case op
    (:convert (list (second operands)))
    (:wrap-bits (list (first operands)))
    ;; Loops (loops.lisp): the literal max, reduction op, test NIL and
    ;; carry width are not node ids.
    (:loop (list (first operands)))
    (:loop-reduce (append (remove nil (subseq operands 1 4)) (nthcdr 4 operands)))
    (:loop-collect (append (remove nil (subseq operands 0 3)) (nthcdr 3 operands)))
    (:loop-elt (list (first operands)))
    (:loop-carry (list (first operands) (second operands)))
    ;; Delay lines (delays.lisp): the kind and maximum are literals.
    (:delay (list (second operands) (third operands)))
    ;; local-feedback's variable (delays.lisp): its width and delay are literals.
    (:lfb-var '())
    ;; A random call's state word (graph.lisp): its numbers are literals.
    (:rng-seed '())
    (t operands)))

(defun node-element (op operands element-of)
  "The element type of the node (OP . OPERANDS), ELEMENT-OF giving that of
an operand id; NIL for :out. A state variable (:fb-var w init) has its
INIT's type; an fb form's variable, without init, is :f64."
  (flet ((of (id) (funcall element-of id)))
    (case op
      (:const (or (second operands) :f64))
      ((:param :param-elt :input :sample-rate) :f64)
      (:param-len :i64)
      (:rng-seed :u64)
      ;; An array input's length placeholder is (:arg i 1 :i64).
      (:arg (or (third operands) :f64))
      (:out nil)
      (:convert (first operands))
      ((:< :<= :> :>= := :/= :floor :sqrt :sin :cos :tan :exp :log) :f64)
      (:if (of (second operands)))
      (:fb-var (if (second operands) (of (second operands)) :f64))
      ;; Loops (loops.lisp).
      ((:loop :loop-len) :i64)
      (:loop-reduce (of (third operands)))
      ((:loop-collect :loop-carry) (of (second operands)))
      (:loop-do :f64)
      ((:loop-elt :loop-next :loop-final) (of (first operands)))
      (:param-at :f64)
      (:array-at (of (second operands)))
      ((:delay :lfb-var) :f64)
      (t (if operands (of (first operands)) :f64)))))

(defun ir-integer-elements (types)
  "The integer element types among TYPES (a vector of VALUE-TYPEs or NILs),
in the order of *ELEMENT-TYPES*."
  (loop for (e) in *element-types*
        when (and (integer-element-p e)
                  (some (lambda (vt) (and vt (eq (value-type-element vt) e))) types))
          collect e))

;;; Compiling (graph.lisp calls these from COMPILE-FORM)

(defun op-name (op)
  "The name in the synth language of the IR op OP, for errors."
  (if (eq op :if) "select" (string-downcase (symbol-name op))))

(defun literal-integer (graph form)
  "The integer FORM stands for as a literal, else NIL: FORM itself when it is
an integer literal, the literal a variable FORM was bound to by LET or LET*
(see *LET-LITERALS*), or the one a conditional FORM chooses (CHOSEN-FORM), so
that naming or choosing a constant never changes the arithmetic."
  (cond ((integerp form) form)
        ((conditional-form-p form)
         (let* ((*single-floats* *single-floats*) ; warned when FORM is compiled
                (chosen (chosen-form graph form)))
           (and (not (eq chosen form)) (literal-integer graph chosen))))
        ((and form (symbolp form))
         (let* ((binding (assoc form (graph-params graph)))
                (literal (and binding (cdr (assoc binding *let-literals* :test #'eq)))))
           (note-choice (and literal (member binding *choice-bindings* :test #'eq)))
           literal))))

(defun literal-integers (graph forms)
  "LITERAL-INTEGER of each of FORMS."
  (mapcar (lambda (f) (literal-integer graph f)) forms))

(defun integer-literal-node (graph form n element)
  "The constant N of the integer type ELEMENT; a compile error naming FORM
when N does not fit."
  (unless (<= (element-min element) n (element-max element))
    (compile-error form "The literal ~D does not fit in ~(~A~) (~D to ~D)."
                   n element (element-min element) (element-max element)))
  (add-node graph :const (list n element)))

(defun convert-node (graph id element)
  "The flat value ID as ELEMENT: ID itself when it has that type, else a
:convert node of its width."
  (cond ((not (eq (graph-element graph id) element))
         (add-node graph :convert (list element id)))
        ;; No longer a value of any type.
        ((stand-in-kind graph id) (width-placeholder graph :element element))
        (t id)))

(defun value-to-f64 (graph value)
  "VALUE (flat or nested) with every flat value converted to f64."
  (if (consp value)
      (mapcar (lambda (v) (value-to-f64 graph v)) value)
      (convert-node graph value :f64)))

(defun unify-operands (graph form op flat literals)
  "The operands FLAT (flat values) of OP, combined under D2 (see the file
comment): (values operands element). LITERALS gives, per operand, the
integer it was written as, or NIL; such an operand is an f64 constant, and
becomes a constant of the integer type it meets."
  (let ((ints (remove-duplicates
               (loop for v in flat
                     for l in literals
                     for e = (graph-element graph v)
                     when (and (not l) (integer-element-p e)) collect e)))
        (float (loop for v in flat
                     for l in literals
                     thereis (and (not l) (eq (graph-element graph v) :f64)))))
    (when (rest ints)
      (compile-error form "~A combines ~(~A~) and ~(~A~): two integer types combine only through ~
                           an explicit conversion, as in (~(~A~) x)."
                     (string-upcase (op-name op)) (first ints) (second ints) (first ints)))
    (cond ((null ints) (values flat :f64))
          (float (values (mapcar (lambda (v) (convert-node graph v :f64)) flat) :f64))
          (t (let ((e (first ints)))
               (values (loop for v in flat
                             for l in literals
                             collect (if l (integer-literal-node graph form l e) v))
                       e))))))

(defun require-integer (graph form op id &optional literal)
  "A compile error unless the flat value ID, an operand of OP, is an
integer. LITERAL is the integer ID was written as, or NIL (see
LITERALS-ONLY-ERROR)."
  (unless (integer-element-p (graph-element graph id))
    (when literal
      (literals-only-error form op literal))
    (compile-error form "~A takes an integer, not an f64; convert it, as in (i32 x)."
                   (string-upcase (op-name op)))))

(defun literals-only-error (form op literal)
  "The compile error of the integer operation OP when every operand is an
integer literal, LITERAL the first: a literal is f64 unless it meets an
integer value (D2), so OP needs one operand given an integer type."
  (compile-error form "~A needs an integer type, but its operands are all integer literals, ~
                       which are f64 unless they meet an integer value; give one a type, as ~
                       in (i32 ~D)."
                 (string-upcase (op-name op)) literal))

(defun zero-divisor-check (graph form op divisor)
  "A compile error when a channel of DIVISOR, the divisor of OP (:/, :mod or
:rem), is the constant 0: a literal 0 (f64 or integer), or for f64 a value
folded to 0. A computed integer 0 gives 0 at run time instead. The 0 that
stands for a value whose width a call decides (*NARROW-ARGS*,
COMPILE-WIDTH-ERROR) is no literal."
  (flet ((zero-constant-p (id)
           (let ((node (graph-node graph id)))
             (and (eq (second node) :const) (zerop (third node))
                  (not (member id *narrow-args*))))))
    (let ((node (graph-node graph divisor)))
      (when (or (zero-constant-p divisor)
                (and (eq (second node) :pack) (some #'zero-constant-p (cddr node))))
        (if (eq op :/)
            (compile-error form "Division by zero in ~S." form)
            (compile-error form "~A by zero in ~S." (string-upcase (op-name op)) form))))))

(defun typed-flat-call (graph form op flat literals)
  "The node of OP on the flat values FLAT, typed by D2 (see the file
comment). LITERALS gives, per operand, the integer literal it was written
as, or NIL. The f64 operations give the node they gave before numeric
types. An operand whose type only a call gives (STAND-IN-KIND) takes one that OP
accepts, and OP's value then stands for one too, unless its type is certain."
  (if (notany (lambda (v) (stand-in-kind graph v)) flat)
      (typed-operands-call graph form op flat literals)
      (multiple-value-bind (typed certain) (type-stand-ins graph op flat literals)
        (let ((id (typed-operands-call graph form op typed literals)))
          (unless certain
            (note-stand-in graph id :signal))
          id))))

(defun type-stand-ins (graph op flat literals)
  "TYPED-FLAT-CALL's operands FLAT with a type for each that stands for a value
of any: the integer type of the others, if they have one, or i64 where OP takes
only integers. The second value is true when the type of OP's value is certain."
  (let* ((integers-only (member op '(:mod :rem :logand :logior :logxor :lognot :ash)))
         ;; The operand that does not give OP's value its type: SELECT's
         ;; condition, ASH's count.
         (other (case op (:if 0) (:ash 1)))
         (open nil)
         (elements (loop for v in flat
                         for l in literals
                         for i from 0
                         unless (or l (eql i other))
                           if (stand-in-kind graph v)
                             do (setf open t)
                           else
                             collect (graph-element graph v)))
         (float (member :f64 elements))
         (integer (cond ((find-if #'integer-element-p elements))
                        ((and integers-only (not float))
                         (if (some (lambda (l) (and l (> l (element-max :i64)))) literals) :u64 :i64)))))
    (values (loop for v in flat
                  for i from 0
                  collect (if (and integer (stand-in-kind graph v) (not (and (eq op :if) (eql i 0)))
                                   (not (eq (graph-element graph v) integer)))
                              (width-placeholder graph :element integer)
                              v))
            (or float
                (if integers-only
                    (some #'integer-element-p elements)
                    (or (not open)
                        (member op '(:< :<= :> :>= := :/= :floor :sqrt :sin :cos :tan :exp :log))))))))

(defun typed-operands-call (graph form op flat literals)
  "TYPED-FLAT-CALL, every operand of a known type."
  (flet ((call (operands)
           (flat-call graph op operands (make-list (length operands) :initial-element t))))
    (case op
      ((:z1 :neg :abs :sample-rate) (call flat))
      ((:floor :sqrt :sin :cos :tan :exp :log)
       (call (mapcar (lambda (v) (convert-node graph v :f64)) flat)))
      (:lognot
       (require-integer graph form op (first flat) (first literals))
       (call flat))
      (:if
       (call (cons (first flat) (unify-operands graph form op (rest flat) (rest literals)))))
      (:ash
       (destructuring-bind (x n) flat
         (destructuring-bind (lx ln) literals
           (when (and lx ln)
             (literals-only-error form op lx))
           (let* ((n (cond (ln (integer-literal-node graph form ln :i64))
                           ((integer-element-p (graph-element graph n)) n)
                           (t (compile-error form "The shift count of ASH must be an integer, not ~
                                                   an f64; convert it, as in (i32 n)."))))
                  (x (cond ((and lx (not ln)) (integer-literal-node graph form lx (graph-element graph n)))
                           ((integer-element-p (graph-element graph x)) x)
                           (t (compile-error form "ASH shifts an integer, not an f64; convert it, ~
                                                   as in (i32 x).")))))
             (call (list x n))))))
      (t
       (multiple-value-bind (operands element) (unify-operands graph form op flat literals)
         (when (eq element :f64)
           (when (member op '(:mod :rem :logand :logior :logxor))
             (when (every #'identity literals)
               (literals-only-error form op (first literals)))
             (compile-error form "~A takes integers, not f64 values; convert them, as in (i32 x)."
                            (string-upcase (op-name op))))
           (when (eq op :/)
             (zero-divisor-check graph form op (second operands))))
         ;; An integer divisor that is a literal 0 is an error too.
         (when (and (integer-element-p element) (member op '(:/ :mod :rem)))
           (zero-divisor-check graph form op (second operands)))
         (call operands))))))

(defun integer-operator-p (name)
  "True when NAME (a string) names an operator of this file."
  (and (member name *integer-op-names* :test #'string=) (string/= name "CONVERT")))

(defun compile-integer-form (graph form name args)
  "The value of FORM, a call of NAME (a string, INTEGER-OPERATOR-P) on ARGS:
a conversion, MOD, REM, ASH, LOGAND, LOGIOR, LOGXOR (two or more
arguments, folded left), LOGNOT or WRAP-BITS."
  (flet ((arity (n)
           (unless (= (length args) n)
             (compile-error form "~A takes ~D argument~:P, got ~D." name n (length args))))
         (compile-args ()
           (mapcar (lambda (a) (compile-expression graph a)) args)))
    (let ((element (element-named name)))
      (cond
        (element
         (arity 1)
         (let ((arg (first args)))
           (if (and (literal-integer graph arg) (integer-element-p element))
               ;; An integer literal is a constant of the type, if it fits.
               (integer-literal-node graph form (literal-integer graph arg) element)
               (expand-call graph (list (compile-expression graph arg)) '(t)
                            (lambda (flat) (convert-node graph (first flat) element))
                            :form form))))
        ((member name '("MOD" "REM" "ASH") :test #'string=)
         (arity 2)
         (apply-op graph (intern name :keyword) (compile-args)
                   :form form :literals (literal-integers graph args)))
        ((member name '("LOGAND" "LOGIOR" "LOGXOR") :test #'string=)
         (when (< (length args) 2)
           (compile-error form "~A takes at least 2 arguments, got ~D." name (length args)))
         (fold-op graph form (intern name :keyword) (compile-args) (literal-integers graph args)))
        ((string= name "LOGNOT")
         (arity 1)
         (apply-op graph :lognot (compile-args) :form form :literals (literal-integers graph args)))
        (t                              ; WRAP-BITS
         (arity 2)
         (let ((n (or (literal-integer graph (second args)) (second args))))
           (when (and *width-check* (not (realp n))
                      (stand-in-kind graph (compile-expression graph n)))
             (setf n 1))                ; a call's width chooses it
           (unless (typep n '(integer 1 64))
             (compile-error form "The bit count of WRAP-BITS must be a literal integer from 1 to 64, ~
                                  not ~S." n))
           (expand-call graph (list (compile-expression graph (first args))) '(t)
                        (lambda (flat)
                          (if (stand-in-kind graph (first flat))
                              (width-placeholder graph :kind :signal)
                              (progn
                                (require-integer graph form :wrap-bits (first flat)
                                                 (literal-integer graph (first args)))
                                (add-node graph :wrap-bits (list (first flat) n)))))
                        :form form)))))))

;;; Odin

(defun vector-type (element lanes)
  "The Odin type of LANES lanes of ELEMENT: f64x4, i32x2, ... (declared by
EMIT-HEADER)."
  (format nil "~Ax~D" (element-odin-type element) lanes))

(defun odin-integer (n element)
  "An Odin constant of the integer type ELEMENT with the value N."
  (format nil "~A(~D)" (element-odin-type element) n))

(defun odin-f64-bound (n)
  "N (a power of two, or its negation, or 0) as an exact Odin f64 literal."
  (odin-f64 (coerce n 'double-float)))

(defun emit-integer-helpers (stream elements)
  "Writes the Odin types and helpers of the integer types ELEMENTS (see the
file comment): the alias <t>_t, vectors of 2 and 4 lanes, opaque_<t> (see
EMIT-HEADER),
div_<t>, rem_<t>, mod_<t>, ash_<t> (the count an i64) and cvt_<t> (from
f64)."
  ;; <type>_t aliases each integer type (and i64, the shift count's) for the
  ;; procs of a synthdef, whose input locals i8, i16, i32 and i64 shadow the
  ;; types' own names.
  (when elements
    (dolist (e (if (member :i64 elements) elements (cons :i64 elements)))
      (format stream "~A_t :: ~A~%" (element-odin-type e) (element-odin-type e)))
    (terpri stream))
  (dolist (e elements)
    (let* ((ty (element-odin-type e))
           (bits (element-bits e))
           (signed (element-signed-p e))
           ;; The divisors the hardware never sees: 0, and -1 when signed.
           (bad (if signed "b == 0 || b == -1" "b == 0")))
      (dolist (lanes '(4 2))
        (format stream "~A :: #simd[~D]~A~%~%" (vector-type e lanes) lanes ty))
      (format stream "opaque_~A :: #force_inline proc \"contextless\" (x: ~A) -> ~A {~%" ty ty ty)
      (format stream "	y := x~%	return intrinsics.volatile_load(&y)~%}~%~%")
      ;; a / 0 = 0; a / -1 = -a, wrapping (MIN / -1 = MIN).
      (format stream "div_~A :: #force_inline proc \"contextless\" (a, b: ~A) -> ~A {~%" ty ty ty)
      (format stream "	d := ~A(1) if (~A) else b~%	q := a / d~%" ty bad)
      (if signed
          (format stream "	return ~A(0) if b == 0 else ((0 - a) if b == -1 else q)~%}~%~%" ty)
          (format stream "	return ~A(0) if b == 0 else q~%}~%~%" ty))
      ;; rem: the sign of a; by 0 or -1, 0.
      (format stream "rem_~A :: #force_inline proc \"contextless\" (a, b: ~A) -> ~A {~%" ty ty ty)
      (format stream "	d := ~A(1) if (~A) else b~%	r := a % d~%	return ~A(0) if (~A) else r~%}~%~%"
              ty bad ty bad)
      ;; mod: the sign of b (r + d cannot overflow: r and d differ in sign).
      (format stream "mod_~A :: #force_inline proc \"contextless\" (a, b: ~A) -> ~A {~%" ty ty ty)
      (format stream "	d := ~A(1) if (~A) else b~%	r := a % d~%" ty bad)
      (when signed
        (format stream "	r = (r + d) if (r != 0 && ((r < 0) != (d < 0))) else r~%"))
      (format stream "	return ~A(0) if (~A) else r~%}~%~%" ty bad)
      ;; ash: left for n > 0, right for n < 0; the width or more gives 0
      ;; (or the sign, shifting a signed value right).
      (format stream "ash_~A :: #force_inline proc \"contextless\" (x: ~A, n: i64) -> ~A {~%" ty ty ty)
      (format stream "	if n >= ~D {return 0}~%	if n >= 0 {return x << uint(n)}~%" bits)
      (format stream "	if n <= -~D {return ~A}~%" bits (if signed (format nil "x >> ~D" (1- bits)) "0"))
      (format stream "	return x >> uint(-n)~%}~%~%")
      ;; From f64: NaN 0, saturated, truncated toward zero. Every bound is a
      ;; power of two (or 0), exact in f64; the cast sees only values that fit.
      (format stream "cvt_~A :: #force_inline proc \"contextless\" (x: f64) -> ~A {~%" ty ty)
      (format stream "	if x != x {return 0}~%")
      (format stream "	if x >= ~A {return ~A}~%" (odin-f64-bound (1+ (element-max e))) (odin-integer (element-max e) e))
      (format stream "	if x < ~A {return ~A}~%" (odin-f64-bound (element-min e)) (odin-integer (element-min e) e))
      (format stream "	return ~A(x)~%}~%~%" ty))))
