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
;;;; LLVM): the helpers EMIT-INTEGER-HELPERS writes test those cases first, or
;;;; in vectors replace those lanes' operands, and their results afterwards.
;;;; On amd64 as on arm64, no result then depends on what the hardware does
;;;; in those cases.
;;;;
;;;; In SIMD code a division, mod or rem of 8 to 32 bits goes through f64
;;;; vectors (neither architecture divides integer vectors). That is exact:
;;;; for |a| and |b| up to 2^32, a quotient a/b that isn't an integer is at
;;;; least 1/|b| away from the next one, and rounding to f64 moves it by at
;;;; most 2^-53 |a/b|, which is less; so truncating gives the same integer.
;;;; 64-bit division and remainders, and shifts by a computed amount, run the
;;;; scalar helper on each lane.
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
operands: all of them, but the element of :convert, the bit count of
:wrap-bits and the message of :load-check, which are literals."
  (case op
    (:convert (list (second operands)))
    (:wrap-bits (list (first operands)))
    (:load-check (cons (first operands) (nthcdr 2 operands)))
    ;; Loops (loops.lisp): the literal max, reduction op, test NIL and
    ;; carry width are not node ids.
    (:loop (list (first operands)))
    (:loop-reduce (append (remove nil (subseq operands 1 4)) (nthcdr 4 operands)))
    (:loop-collect (append (remove nil (subseq operands 0 3)) (nthcdr 3 operands)))
    (:loop-elt (list (first operands)))
    (:loop-carry (list (first operands) (second operands)))
    ;; SOLVE-NEWTON (newton.lisp): the number of elements is a literal.
    (:loop-newton (list* (first operands) (second operands) (nthcdr 3 operands)))
    ;; Delay lines (delays.lisp): the kind and maximum are literals.
    (:delay (list (second operands) (third operands)))
    ;; local-feedback's variable (delays.lisp): its width and delay are literals.
    (:lfb-var '())
    ;; A random call's state word (graph.lisp): its numbers are literals.
    (:rng-seed '())
    (t operands)))

(defun node-element (op operands element-of)
  "The element type of the node (OP . OPERANDS), ELEMENT-OF giving that of
an operand id; NIL for :out, :param-range and :load-check. A state variable (:fb-var w init) has its
INIT's type; an fb form's variable, without init, is :f64."
  (flet ((of (id) (funcall element-of id)))
    (case op
      (:const (or (second operands) :f64))
      ((:param :param-elt :input :sample-rate :node-elapsed) :f64)
      (:sample-time :i64)
      (:param-len :i64)
      (:rng-seed :u64)
      ;; An array input's length placeholder is (:arg i 1 :i64).
      (:arg (or (third operands) :f64))
      ((:out :param-range :param-default :load-check) nil)
      (:convert (first operands))
      ((:< :<= :> :>= := :/= :floor :sqrt :sin :cos :tan :exp :log) :f64)
      (:if (of (second operands)))
      (:fb-var (if (second operands) (of (second operands)) :f64))
      ;; Loops (loops.lisp).
      ((:loop :loop-len) :i64)
      (:loop-reduce (of (third operands)))
      ((:loop-collect :loop-carry) (of (second operands)))
      ((:loop-do :loop-newton) :f64)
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

(defun literal-number (graph form)
  "The number FORM stands for as a literal, else NIL: FORM itself when it is a
number, the one a variable FORM was bound to by LET or LET* or, for a literal
input, by the call (see *LET-LITERALS*), or the one a conditional FORM chooses
(CHOSEN-FORM), so that naming or choosing a constant never changes the
arithmetic."
  (cond ((realp form) form)
        ((conditional-form-p form)
         (let* ((*single-floats* *single-floats*) ; warned when FORM is compiled
                (chosen (chosen-form graph form)))
           (and (not (eq chosen form)) (literal-number graph chosen))))
        ((and form (symbolp form))
         (let* ((binding (assoc form (graph-params graph)))
                (literal (and binding (cdr (assoc binding *let-literals* :test #'eq)))))
           (note-choice (and literal (member binding *choice-bindings* :test #'eq)))
           literal))))

(defun literal-integer (graph form)
  "LITERAL-NUMBER of FORM when it is an integer, else NIL."
  (let ((n (literal-number graph form)))
    (and (integerp n) n)))

(defun written-number (graph form)
  "What FORM counts as where only a written number will do, such as the index of
CHAN: its LITERAL-NUMBER, else FORM itself, which is none."
  (or (literal-number graph form) form))

(defun written-number-advice (graph form)
  "What the error that FORM is no written number adds: CHOSEN-VALUE-ADVICE, or
an empty string when FORM is no signal, such as a variable bound to a keyword."
  (if (and *width-check* (or (conditional-form-p form) (assoc form (graph-params graph))))
      (handler-case (chosen-value-advice graph (list (compile-value graph form)) nil)
        (synth-compile-error () ""))
      ""))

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
  (if (eq (graph-element graph id) element)
      (plain-signal graph id)
      (add-node graph :convert (list element id))))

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

(defun chosen-value-advice (graph ids &optional (convertible t))
  "What the error that an integer is required adds when one of IDS stands for
the value that a conditional chooses by a call's width (STAND-IN-P), whose type
the definition doesn't know; else an empty string. CONVERTIBLE: false where only
a literal will do."
  (if (some (lambda (id) (stand-in-p graph id)) ids)
      (format nil " At the definition, where the input is one channel wide, no value is chosen: ~
                   add a clause for one channel~:[~;, or convert it, as in (i32 (ecase ...))~]."
              convertible)
      ""))

(defun require-integer (graph form op id &optional literal)
  "A compile error unless the flat value ID, an operand of OP, is an
integer. LITERAL is the integer ID was written as, or NIL (see
LITERALS-ONLY-ERROR)."
  (unless (integer-element-p (graph-element graph id))
    (when literal
      (literals-only-error form op literal))
    (compile-error form "~A takes an integer, not an f64; convert it, as in (i32 x).~A"
                   (string-upcase (op-name op)) (chosen-value-advice graph (list id)))))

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
types."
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
                                                   an f64; convert it, as in (i32 n).~A"
                                             (chosen-value-advice graph (list n))))))
                  (x (cond ((and lx (not ln)) (integer-literal-node graph form lx (graph-element graph n)))
                           ((integer-element-p (graph-element graph x)) x)
                           (t (compile-error form "ASH shifts an integer, not an f64; convert it, ~
                                                   as in (i32 x).~A"
                                             (chosen-value-advice graph (list x)))))))
             (call (list x n))))))
      (t
       (multiple-value-bind (operands element) (unify-operands graph form op flat literals)
         (when (eq element :f64)
           (when (member op '(:mod :rem :logand :logior :logxor))
             (when (every #'identity literals)
               (literals-only-error form op (first literals)))
             (compile-error form "~A takes integers, not f64 values; convert them, as in (i32 x).~A"
                            (string-upcase (op-name op)) (chosen-value-advice graph flat)))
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
         (let ((n (written-number graph (second args))))
           (unless (typep n '(integer 1 64))
             (compile-error form "The bit count of WRAP-BITS must be a literal integer from 1 to 64, ~
                                  not ~S.~A" n (written-number-advice graph n)))
           (expand-call graph (list (compile-expression graph (first args))) '(t)
                        (lambda (flat)
                          (require-integer graph form :wrap-bits (first flat)
                                           (literal-integer graph (first args)))
                          (add-node graph :wrap-bits (list (first flat) n)))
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

(defvar *integer-helpers*)
(setf (documentation '*integer-helpers* 'variable)
      "The integer helpers that the code of a library calls: (name element lanes)
each, LANES NIL for a scalar one. Bound to NIL before the code is emitted;
INTEGER-HELPER-CALL adds to it, and EMIT-INTEGER-HELPERS writes those in it.")

(defun integer-helper-name (name element lanes)
  "The Odin name of the integer helper NAME (\"div\", \"cvt\", ...) of ELEMENT:
div_i32, or for vectors of LANES lanes div_i32x4."
  (format nil "~A_~A" name (if lanes (vector-type element lanes) (element-odin-type element))))

(defun integer-helper-call (name element lanes &rest args)
  "The Odin call of the integer helper NAME of ELEMENT, on vectors of LANES
lanes or scalars (LANES NIL), over the operand expressions ARGS."
  (pushnew (list name element lanes) *integer-helpers* :test #'equal)
  (format nil "~A(~{~A~^, ~})" (integer-helper-name name element lanes) args))

(defun emit-integer-helpers (stream elements helpers)
  "Writes the Odin types of the integer types ELEMENTS, the alias <t>_t and
vectors of 2 and 4 lanes, and those of their helpers that are in HELPERS (see
*INTEGER-HELPERS*): opaque_<t> (see EMIT-HEADER), div_<t>, rem_<t>, mod_<t>,
ash_<t> (the count an i64) and cvt_<t> (from f64); and of div, rem, mod (up to
32 bits) and cvt the vector versions, div_<t>x4 and so on."
  ;; <type>_t aliases each integer type (and i64, the shift count's) for the
  ;; procs of a synthdef, whose input locals i8, i16 and i32 (INPUT-LOCAL)
  ;; shadow the types' own names.
  (when elements
    (dolist (e (if (member :i64 elements) elements (cons :i64 elements)))
      (format stream "~A_t :: ~A~%" (element-odin-type e) (element-odin-type e)))
    (terpri stream))
  (dolist (e elements)
    (dolist (lanes '(4 2))
      (format stream "~A :: #simd[~D]~A~%~%" (vector-type e lanes) lanes (element-odin-type e)))
    (dolist (lanes '(nil 4 2))
      (dolist (name '("opaque" "div" "rem" "mod" "ash" "cvt"))
        (when (member (list name e lanes) helpers :test #'equal)
          (if lanes
              (emit-vector-integer-helper stream name e lanes)
              (emit-scalar-integer-helper stream name e)))))))

(defun emit-scalar-integer-helper (stream name element)
  "Writes the helper NAME of the integer type ELEMENT (see EMIT-INTEGER-HELPERS)."
  (let* ((ty (element-odin-type element))
         (bits (element-bits element))
         (signed (element-signed-p element))
         ;; The divisors the hardware never sees: 0, and -1 when signed.
         (bad (if signed "b == 0 || b == -1" "b == 0")))
    (flet ((begin (parameters)
             (format stream "~A :: #force_inline proc \"contextless\" (~A) -> ~A {~%"
                     (integer-helper-name name element nil) parameters ty))
           (operands () (format nil "a, b: ~A" ty)))
      (cond
        ((string= name "opaque")
         (begin (format nil "x: ~A" ty))
         (format stream "	y := x~%	return intrinsics.volatile_load(&y)~%}~%~%"))
        ;; a / 0 = 0; a / -1 = -a, wrapping (MIN / -1 = MIN).
        ((string= name "div")
         (begin (operands))
         (format stream "	d := ~A(1) if (~A) else b~%	q := a / d~%" ty bad)
         (if signed
             (format stream "	return ~A(0) if b == 0 else ((0 - a) if b == -1 else q)~%}~%~%" ty)
             (format stream "	return ~A(0) if b == 0 else q~%}~%~%" ty)))
        ;; rem: the sign of a; by 0 or -1, 0.
        ((string= name "rem")
         (begin (operands))
         (format stream "	d := ~A(1) if (~A) else b~%	r := a % d~%	return ~A(0) if (~A) else r~%}~%~%"
                 ty bad ty bad))
        ;; mod: the sign of b (r + d cannot overflow: r and d differ in sign).
        ((string= name "mod")
         (begin (operands))
         (format stream "	d := ~A(1) if (~A) else b~%	r := a % d~%" ty bad)
         (when signed
           (format stream "	r = (r + d) if (r != 0 && ((r < 0) != (d < 0))) else r~%"))
         (format stream "	return ~A(0) if (~A) else r~%}~%~%" ty bad))
        ;; ash: left for n > 0, right for n < 0; the width or more gives 0
        ;; (or the sign, shifting a signed value right).
        ((string= name "ash")
         (begin (format nil "x: ~A, n: i64" ty))
         (format stream "	if n >= ~D {return 0}~%	if n >= 0 {return x << uint(n)}~%" bits)
         (format stream "	if n <= -~D {return ~A}~%" bits (if signed (format nil "x >> ~D" (1- bits)) "0"))
         (format stream "	return x >> uint(-n)~%}~%~%"))
        ;; From f64: NaN 0, saturated, truncated toward zero. Every bound is a
        ;; power of two (or 0), exact in f64; the cast sees only values that fit.
        (t
         (begin "x: f64")
         (format stream "	if x != x {return 0}~%")
         (format stream "	if x >= ~A {return ~A}~%" (odin-f64-bound (1+ (element-max element)))
                 (odin-integer (element-max element) element))
         (format stream "	if x < ~A {return ~A}~%" (odin-f64-bound (element-min element))
                 (odin-integer (element-min element) element))
         (format stream "	return ~A(x)~%}~%~%" ty))))))

(defun emit-vector-integer-helper (stream name element lanes)
  "Writes the helper NAME (div, rem, mod or cvt) of the integer type ELEMENT on
vectors of LANES lanes, in every lane the scalar helper's result: selects take
the place of its tests."
  (let ((type (vector-type element lanes))
        (floats (vector-type :f64 lanes))
        (signed (element-signed-p element)))
    (flet ((line (control &rest args)
             (format stream "	~?~%" control args))
           (begin (parameters)
             (format stream "~A :: #force_inline proc \"contextless\" (~A) -> ~A {~%"
                     (integer-helper-name name element lanes) parameters type)))
      (cond
        ((string= name "cvt")
         ;; The cast sees only values that fit, and 0 for the others.
         (begin (format nil "x: ~A" floats))
         (line "high := intrinsics.simd_lanes_ge(x, ~A(~A))" floats (odin-f64-bound (1+ (element-max element))))
         (line "low := intrinsics.simd_lanes_lt(x, ~A(~A))" floats (odin-f64-bound (element-min element)))
         (line "nan := intrinsics.simd_lanes_ne(x, x)")
         (line "y := cast(~A)intrinsics.simd_select(high | low | nan, ~A(0), x)" type floats)
         (line "y = intrinsics.simd_select(low, ~A(~D), y)" type (element-min element))
         (line "return intrinsics.simd_select(high, ~A(~D), y)" type (element-max element)))
        (t
         ;; The quotient q by d, b with 1 in the place of 0 and -1, computed in
         ;; f64 (see the file comment): it always fits the type.
         (begin (format nil "a, b: ~A" type))
         (line "zero := intrinsics.simd_lanes_eq(b, ~A(0))" type)
         (when signed
           (line "minus := intrinsics.simd_lanes_eq(b, ~A(-1))" type))
         (line "d := intrinsics.simd_select(zero~:[~; | minus~], ~A(1), b)" signed type)
         (line "q := cast(~A)((cast(~A)a) / (cast(~A)d))" type floats floats)
         (cond ((string= name "div")
                (when signed
                  (line "q = intrinsics.simd_select(minus, ~A(0) - a, q)" type))
                (line "return intrinsics.simd_select(zero, ~A(0), q)" type))
               ;; By 0 and -1, d is 1 and r 0.
               ((string= name "rem")
                (line "return a - q * d"))
               ((not signed)            ; mod
                (line "return a - q * d"))
               (t
                ;; Where r isn't 0 and its sign isn't d's: r + d.
                (line "r := a - q * d")
                (line "differ := intrinsics.simd_lanes_ne(r, ~A(0)) & intrinsics.simd_lanes_lt(r ~~ d, ~A(0))"
                      type type)
                (line "return intrinsics.simd_select(differ, r + d, r)")))))
      (format stream "}~%~%"))))
