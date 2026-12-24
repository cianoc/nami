(in-package #:nami)

;;;; Typed parameters (spec, "The language", Parameters; synth ABI v5).
;;;;
;;;; A defsynth parameter is (name default), an f64 without a range as
;;;; before, or (name &key type default range clamp curve units description). TYPE
;;;; is a parameter type defined with DEFPARAM-TYPE (matched by name, like
;;;; ugens), or a base: :f64, :int, :bool or (:enum key ...). The keys
;;;; override the type's.
;;;;
;;;; A parameter has a kind, its base: :f64, :int, :bool or :enum, or :array
;;;; for an array parameter (below). Every value travels as an f64. In the
;;;; synth an :int or :enum parameter is an i64, converted from the f64 by
;;;; the D2 conversion of types.lisp (truncated toward zero, saturated, NaN
;;;; 0): a :convert node, block rate like the parameter. A :bool is the f64
;;;; as sent, 1 or 0. An :enum value is its member's index. A type's
;;;; :convert ugen (one input) is inlined at the parameter, on its typed
;;;; value, so it is block rate too: it runs in UPDATE, when the parameter
;;;; changes, not every sample.
;;;;
;;;; The engine gets the kind, the range and the default, in the
;;;; parameter's Param_Desc (emit.lisp); curve, units and description stay
;;;; in Lisp (SYNTHDEF-PARAM-INFO). In the graph IR a typed parameter is
;;;; (id :param index name default min max) when it is an f64 with a range,
;;;; and (id :param index name default min max kind) for the other kinds
;;;; (min and max -inf and +inf without a range), so an untyped parameter's
;;;; node is what it was. A range whose bounds use the sample rate
;;;; (rate-ranges.lisp) is there, as in Param_Desc, at its widest over the
;;;; supported rates.
;;;;
;;;; An f64 or :int parameter with a range is clamped, unless it or its type says
;;;; :clamp nil: a (:param-range index lo hi) node names its bounds at the engine's
;;;; rate, and the code that writes its value holds it between them (emit.lisp). A
;;;; :bool, between 0 and 1, and an :enum, between its members' indices, always is,
;;;; and takes no :clamp. No other parameter has that node.
;;;;
;;;; An array parameter, (name :type (array :max n [:element e]) [:default
;;;; #(...)]), holds up to N values (1 to MAX-ARRAY-LENGTH), f64 or of the
;;;; integer type E; its current length is the length of the vector last
;;;; sent (#() without a default). Its :param node is (id :param index name
;;;; e0 -inf +inf :array n e defaults), E0 the default's first element (0
;;;; when it is empty: Param_Desc.default_value) and DEFAULTS its elements
;;;; as doubles, which LOAD writes into the initial state image. Its name
;;;; stands for an ARRAY-VALUE (graph.lisp) of (:param-elt index k) nodes,
;;;; converted to E when E is an integer type, and a (:param-len index)
;;;; node, the current length (i64); the synth keeps the elements at or past
;;;; it at 0.
;;;;
;;;; The parameter types buffer and bus wait for plan 3c, which creates
;;;; buffers and buses: using them is a compile error naming that plan.

(defstruct (param-type (:constructor %make-param-type))
  (name nil :read-only t)               ; the symbol it was defined with
  (base :f64 :read-only t)              ; :f64, :int, :bool or (:enum key ...)
  (range nil :read-only t)              ; NIL or (lo hi), doubles: the widest bounds
  (range-form nil :read-only t)         ; the range as written when it uses the sample rate, else NIL
  (clamp t :read-only t)                ; NIL when declared :clamp nil
  (curve nil :read-only t)              ; NIL, :lin, :exp or :db
  (units nil :read-only t)              ; NIL or a string
  (default nil :read-only t)            ; a double (f64), an integer (int), T or NIL, or a member
  (default-declared nil :read-only t)   ; false when it was given no :default
  (description nil :read-only t)        ; NIL or a string
  (convert nil :read-only t))           ; NIL or the symbol naming a ugen of one input

(defvar *param-types* (make-hash-table :test 'equal :synchronized t)
  "Parameter types by symbol name, so a type is found from any package (as
ugens are). Synchronized: read while compiling, in any thread.")

(defparameter *later-param-types* '(("BUFFER" . "3c") ("BUS" . "3c"))
  "Parameter type names reserved for a later plan: (name . plan).")

(defparameter *param-curves* '(nil :lin :exp :db))

(defun later-param-type (name)
  "(name . plan) when NAME (a symbol) names a parameter type reserved for a
later plan (*LATER-PARAM-TYPES*), else NIL."
  (assoc (symbol-name name) *later-param-types* :test #'string=))

(defun check-param-metadata (curve units description fail)
  "Checks CURVE (NIL, :lin, :exp or :db), UNITS and DESCRIPTION (NIL or
strings); calls FAIL with a format control and arguments otherwise."
  (unless (member curve *param-curves*)
    (funcall fail ":curve must be :lin, :exp or :db, not ~S." curve))
  (unless (or (null units) (stringp units))
    (funcall fail ":units must be a string, not ~S." units))
  (unless (or (null description) (stringp description))
    (funcall fail ":description must be a string, not ~S." description)))

(defun single-float-values (default range)
  "The single floats among DEFAULT and the numbers in RANGE (a list or
anything else), for the SINGLE-FLOAT-LITERAL warning."
  (labels ((numbers (x)
             (cond ((realp x) (list x))
                   ((and (consp x) (proper-list-p x)) (mapcan #'numbers x)))))
    (remove-if-not (lambda (x) (typep x 'single-float)) (cons default (numbers range)))))

(defconstant +max-array-length+ 1024
  "The largest :max of an array parameter or array ugen input (abi.MAX_ARRAY_LENGTH).")

(defun array-type-spec-p (type)
  "True when the parameter :type TYPE is an array type, (array ...): a list
whose first element is a symbol named ARRAY."
  (and (consp type) (symbolp (first type)) (string= (symbol-name (first type)) "ARRAY")))

(defun parse-array-type (type fail &key (elements t))
  "The array type TYPE, (array :max n [:element e]), checked: (values n e),
N from 1 to +MAX-ARRAY-LENGTH+, E :f64 (the default) or an integer element
type. ELEMENTS NIL refuses :element (a ugen input's elements are f64). FAIL
signals the error."
  (unless (and (proper-list-p type) (evenp (length (rest type)))
               (loop for (k) on (rest type) by #'cddr
                     always (member k (if elements '(:max :element) '(:max)))))
    (funcall fail "An array type is (array :max n~:[~; [:element type]~]), not ~S." elements type))
  (destructuring-bind (&key (max nil max-p) (element :f64)) (rest type)
    (unless max-p
      (funcall fail "An array type needs :MAX, its most elements, as in (array :max 16), not ~S." type))
    (unless (typep max `(integer 1 ,+max-array-length+))
      (funcall fail "The :MAX of an array must be an integer from 1 to ~D, not ~S."
               +max-array-length+ max))
    (let ((e (element-named element)))
      (unless e
        (funcall fail "The :ELEMENT of an array must be f64 or an integer type (i8, i16, i32, ~
                       i64, u8, u16, u32, u64), not ~S." element))
      (values max e))))

(defun normalize-array-default (default default-p max element fail)
  "An array parameter's DEFAULT checked: a vector of at most MAX reals (#()
without one), doubles for ELEMENT :f64, integers that fit ELEMENT otherwise."
  (cond ((not default-p) (vector))
        ((not (and (vectorp default) (not (stringp default))))
         (funcall fail "The default of an array must be a vector, as in #(400 800), not ~S." default))
        ((> (length default) max)
         (funcall fail "The default ~S has ~D elements; the array holds at most ~D (:max)."
                  default (length default) max))
        ((eq element :f64)
         (map 'vector (lambda (x)
                        (unless (realp x)
                          (funcall fail "The elements of an array's default must be numbers, not ~S." x))
                        (handler-case (real-to-double x)
                          (arithmetic-error ()
                            (funcall fail "The default element ~S does not fit in a double-float." x))))
              default))
        (t
         (map 'vector (lambda (x)
                        (unless (and (integerp x) (<= (element-min element) x (element-max element)))
                          (funcall fail "The elements of an array of ~(~A~) must be integers from ~D ~
                                         to ~D, not ~S."
                                   element (element-min element) (element-max element) x))
                        x)
              default))))

(defun parse-array-param (name type default default-p range-p curve units description fail)
  "The parsed array parameter NAME (see PARSE-PARAM and the file comment)."
  (when range-p
    (funcall fail "an array takes no :RANGE."))
  (multiple-value-bind (max element) (parse-array-type type fail)
    (let ((default (normalize-array-default default default-p max element fail)))
      (check-param-metadata curve units description fail)
      (list name
            (if (plusp (length default)) (coerce (aref default 0) 'double-float) 0d0)
            (list :kind :array :type nil :default default :range nil :curve curve :units units
                  :description description :members nil :convert nil
                  :max max :element element)))))

(defun base-kind (base)
  "The kind of the base BASE (:f64, :int, :bool or :enum), or NIL if BASE is
not a valid base."
  (cond ((member base '(:f64 :int :bool)) base)
        ((and (consp base) (eq (first base) :enum)) :enum)))

(defun check-enum-members (base fail)
  "The members of the enum base BASE, checked: one or more distinct keywords.
Calls FAIL with a format control and arguments otherwise."
  (let ((members (rest base)))
    (unless (and (proper-list-p members) members)
      (funcall fail "An :enum needs at least one member, as in (:enum :sine :saw), not ~S." base))
    (dolist (m members)
      (unless (keywordp m)
        (funcall fail "An :enum member must be a keyword, not ~S." m)))
    (loop for (m . more) on members
          when (member m more)
            do (funcall fail "The :enum member ~S appears twice." m))
    members))

(defun normalize-param-range (range kind fail)
  "RANGE, (lo hi) with lo <= hi, checked (integers for KIND :int): (values
doubles form), the bounds as doubles, at their widest when they use the sample
rate, and then RANGE, as FORM (CHECK-RATE-RANGE); else FORM is NIL. NIL for NIL."
  (when range
    (check-finite-bounds range fail)
    (unless (and (consp range) (proper-list-p range) (= (length range) 2)
                 (or (notevery #'realp range) (<= (first range) (second range))))
      (funcall fail "The range must be (lo hi) of numbers with lo <= hi, not ~S." range))
    (when (and (eq kind :int) (notevery #'integerp range))
      (funcall fail "The range of an :int must be (lo hi) of integers, not ~S." range))
    (when (member kind '(:bool :enum))
      (funcall fail "A ~(~S~) takes no range: ~A." kind
               (if (eq kind :bool) "it is 0 or 1" "its range is its members' indices")))
    (if (every #'realp range)
        (handler-case (mapcar #'real-to-double range)
          (arithmetic-error ()
            (funcall fail "The range ~S does not fit in double-floats." range)))
        (check-rate-range range fail))))

(defun check-param-clamp (clamp kind range fail)
  "Checks CLAMP, given as the :clamp of a parameter or type of KIND with RANGE."
  (when (member kind '(:bool :enum))
    (funcall fail "A ~(~S~) takes no :CLAMP: ~A." kind
             (if (eq kind :bool) "it is always held between 0 and 1"
                 "it is always clamped to its members' indices")))
  (unless (member clamp '(t nil))
    (funcall fail ":CLAMP must be T or NIL, not ~S." clamp))
  (unless range
    (funcall fail "there is no range to clamp to: :CLAMP needs a :RANGE.")))

(defun check-declared-default (default ranges type fail)
  "Calls FAIL when DEFAULT, a double or integer declared for a parameter, or by TYPE, its
PARAM-TYPE, is outside its range at every supported sample rate. RANGES are the
range's bounds and its form, as NORMALIZE-PARAM-RANGE gives them."
  (destructuring-bind (range &optional form) ranges
    (when (eq :always (default-outside default (or form range) form))
      (funcall fail "the default ~A~@[ of its type ~A~] is outside its range ~A~:[~; at every ~
                     supported sample rate~]~:[~;; give it a :DEFAULT~]."
               (if (integerp default) default (format nil "~F" default))
               (and type (param-type-name type))
               (if form (prin1-to-string form) (format nil "(~{~F~^ ~})" range)) form type))))

(defun default-in-range (default range)
  "DEFAULT, a double or an integer nobody declared for its parameter, or the nearer
end of RANGE, (lo hi) in doubles or NIL, when it is outside it."
  (cond ((null range) default)
        ((integerp default) (max (round (first range)) (min (round (second range)) default)))
        (t (max (first range) (min (second range) default)))))

(defun normalize-param-default (default default-p kind members range fail)
  "DEFAULT checked for KIND: a double for :f64, an integer for :int, T or NIL
for :bool, a member for :enum. Without one (DEFAULT-P false): 0 for :f64
and :int (the nearer end of RANGE when 0 is outside it), NIL for :bool,
the first member for :enum."
  (ecase kind
    (:f64 (cond (default-p
                 (unless (realp default)
                   (funcall fail "The default of an f64 must be a number, not ~S." default))
                 (handler-case (real-to-double default)
                   (arithmetic-error ()
                     (funcall fail "The default ~S does not fit in a double-float." default))))
                (t (default-in-range 0d0 range))))
    (:int (cond (default-p
                 (unless (integerp default)
                   (funcall fail "The default of an :int must be an integer, not ~S." default))
                 default)
                (t (default-in-range 0 range))))
    (:bool (when (and default-p (not (member default '(t nil))))
             (funcall fail "The default of a :bool must be T or NIL, not ~S." default))
           default)
    (:enum (cond ((not default-p) (first members))
                 ((member default members) default)
                 (t (funcall fail "The default ~S is not a member of ~S; the members are ~{~S~^, ~}."
                             default (cons :enum members) members))))))

(defun convert-ugen-name (convert fail)
  "The symbol naming the ugen CONVERT designates ('db->amp or #'db->amp, or
the bare symbol), checked: a defined ugen of one input, not a literal one. NIL
for NIL."
  (let ((symbol (if (and (consp convert) (member (first convert) '(quote function))
                         (proper-list-p convert) (= (length convert) 2))
                    (second convert)
                    convert)))
    (when symbol
      (let ((ugen (and (symbolp symbol) (find-ugen symbol))))
        (unless ugen
          (funcall fail ":convert ~S does not name a ugen." convert))
        (unless (= 1 (length (ugen-inputs ugen)))
          (funcall fail ":convert ~S names ~A, which takes ~D inputs; a conversion takes one."
                   convert (ugen-name ugen) (length (ugen-inputs ugen))))
        (when (ugen-literal-inputs ugen)
          (funcall fail ":convert ~S names ~A, whose input is literal (:one-of): it cannot take a ~
                         parameter's value."
                   convert (ugen-name ugen)))
        (ugen-name ugen)))))

(declaim (ftype function propagate-param-type-change)) ; propagate.lisp

(defun param-type-fields (type)
  "The fields of the PARAM-TYPE TYPE as a list, compared with EQUAL to tell
whether a redefinition changes it."
  (list (param-type-base type) (param-type-range type) (param-type-range-form type)
        (param-type-clamp type) (param-type-curve type)
        (param-type-units type) (param-type-default type) (param-type-default-declared type)
        (param-type-description type) (param-type-convert type)))

(defun register-param-type (name &key (base :f64) range (clamp t clamp-p) curve units
                                      (default nil default-p) description convert)
  "Checks and registers the parameter type NAME; the function behind
DEFPARAM-TYPE. Single floats in DEFAULT or RANGE warn (SINGLE-FLOAT-LITERAL)
once the definition is valid and installed. A changed definition under
:PROPAGATE :AUTO compiles again and builds every synthdef that uses NAME,
all or nothing (PROPAGATE-PARAM-TYPE-CHANGE). Returns NAME."
  (flet ((fail (control &rest args)
           ;; The message is formatted now, with the pretty printer off, so
           ;; a value prints on one line however the error is printed later.
           (error "~A" (let ((*print-pretty* nil))
                         (format nil "defparam-type ~S: ~?" name control args)))))
    (unless (valid-variable-p name)
      (error "~A" (let ((*print-pretty* nil))
                    (format nil "defparam-type: the name must be a symbol, not ~S." name))))
    (let ((later (later-param-type name)))
      (when later
        (fail "~(~A~) parameters arrive with plan ~A." (car later) (cdr later))))
    (let ((kind (base-kind base))
          (range-given range))          ; RANGE as written, for the warning
      (unless kind
        (fail ":base must be :f64, :int, :bool or (:enum key ...), not ~S." base))
      (let* ((members (and (eq kind :enum) (check-enum-members base #'fail)))
             (ranges (multiple-value-list (normalize-param-range range kind #'fail)))
             (range (first ranges)))
        (when clamp-p
          (check-param-clamp clamp kind range #'fail))
        (check-param-metadata curve units description #'fail)
        (when (and range default-p)
          (check-declared-default (normalize-param-default default t kind members range #'fail)
                                  ranges nil #'fail))
        (let ((type (%make-param-type
                     :name name :base (if members (cons :enum members) kind)
                     :range range :range-form (second ranges) :clamp clamp
                     :curve curve :units units :description description
                     :default (normalize-param-default default default-p kind members range #'fail)
                     :default-declared default-p
                     :convert (convert-ugen-name convert #'fail))))
          (bt2:with-recursive-lock-held (*definition-lock*)
            (let ((old (gethash (symbol-name name) *param-types*)))
              (if (and old
                       (not (equal (param-type-fields old) (param-type-fields type)))
                       (eq (profile-setting :propagate) :auto))
                  ;; Installs TYPE only if every synthdef using it compiles
                  ;; and builds; else signals, and nothing below runs.
                  (propagate-param-type-change type)
                  (setf (gethash (symbol-name name) *param-types*) type))))
          ;; Valid and installed: now the warning, if any.
          (let ((singles (single-float-values (and default-p default) range-given)))
            (when singles
              (warn 'single-float-literal :name name :kind "Parameter type" :values singles)))
          name)))))

(defmacro defparam-type (name &key (base :f64) range (clamp t clamp-p) curve units
                                   (default nil default-p) description convert)
  "Defines the parameter type NAME, for defsynth parameters written (param
:type NAME ...). Its arguments are not evaluated. BASE is :f64 (the
default), :int, :bool or (:enum key ...), keywords; RANGE is (lo hi), lo <=
hi (integers for :int; none for :bool and :enum), each bound a finite number or
an expression of numbers and (sample-rate) that follows the sample rate (see
RANGE-AT); CLAMP, only with a RANGE, is T (the default), for parameters that the
synth clamps to their range (see DEFSYNTH), or NIL for ones it takes as sent;
CURVE is :lin, :exp or :db; UNITS and DESCRIPTION are strings; DEFAULT is a
number for :f64, an integer for :int, T or NIL for :bool, a member for :enum
(without one: 0, or the nearer end of RANGE when 0 is outside it, for :f64 and
:int; NIL for :bool; the first member for :enum). The same rule gives a defsynth
parameter without a default, and without a type to take one from, its default. A
number outside RANGE at every supported sample rate is an error (see DEFSYNTH).
A parameter with a RANGE of its own takes the type's default too: one declared
here is checked against that range in the same way, one that isn't is held in it.
CONVERT designates a ugen of one input, as 'db->amp or #'db->amp: a
parameter of this type is that ugen applied to the value sent, inlined at
the parameter, so it runs when the parameter changes rather than every
sample. Types are matched by name, from any package. A new definition
replaces the old one. When it changes the type, under the profile setting
:PROPAGATE :AUTO, every synthdef that uses the type is compiled again from
its source, built and loaded where it is loaded, as a ugen's redefinition
propagates (see PROPAGATE-UGEN): all or nothing, so if any of them fails the
old definition stays and nothing changes. Under :EXPLICIT (the
:INSTALLATION profile) the new definition is for synthdefs defined after
it; the others keep the old one until they are redefined. If the change
fails, the error is a PARAM-TYPE-PROPAGATION-ERROR naming each failing
synthdef with its error; if a server's LOAD of the new synthdefs fails,
the warning PROPAGATION-LOAD-FAILED (of kind :PARAM-TYPE). Single floats in DEFAULT or
RANGE give the style warning SINGLE-FLOAT-LITERAL once the definition is
valid and installed. DEFAULT and RANGE are literals, so a single float in
them converts through its printed form, as a DEFSYNTH literal does
(docs/spec.md, \"Float literals\"): a default of 3.0e10 is 3.0d10. A value
sent at run time (PLAY, SET-PARAM) converts the same way, so a single float
always means the number it prints as. The names buffer and bus are reserved
for plan 3c. Signals an error for an invalid argument.
Returns NAME.

The built-in types: freq (20 to 20000, or to 0.98 of Nyquist where that is
lower, :exp, \"Hz\", default 440), db (-90
to 12, :db, \"dB\", default 0, converted by db->amp to an amplitude), amp (0
to 1, :lin, default 1), pan (-1 to 1, :lin, default 0), midinote (:int, 0
to 127, default 60), ms (0 to 10000, \"ms\", default 10), seconds (0 to 3600,
\"s\", default 1), beats (0 to 1024, \"beats\", default 1) and bool (:bool,
default NIL).

Examples:
(defparam-type doc-cutoff :range (20 20000) :curve :exp :units \"Hz\" :default 1000)
=> DOC-CUTOFF
(defsynth doc-filter ((cutoff :type doc-cutoff)) (out 0 (lpf (saw 110) cutoff)))
(synthdef-params 'doc-filter)
=> ((\"cutoff\" 1000.0d0))
(defparam-type doc-shape :base (:enum :sine :saw :square) :default :saw)
=> DOC-SHAPE
(defparam-type doc-cutoff :range (20 10000) :curve :exp :units \"Hz\" :default 1000)
=> DOC-CUTOFF
(getf (first (synthdef-param-info 'doc-filter)) :range)
=> (20.0d0 10000.0d0)
(defparam-type doc-below-nyquist :range (20 (:nyquist 9/10)) :curve :exp :units \"Hz\" :default 1000)
=> DOC-BELOW-NYQUIST
(defparam-type doc-any-gain :range (0 2) :clamp nil :default 1)
=> DOC-ANY-GAIN
(getf (find-param-type 'doc-any-gain) :clamp)
=> NIL"
  `(register-param-type ',name :base ',base :range ',range ,@(and clamp-p `(:clamp ',clamp))
                               :curve ',curve :units ',units
                               ,@(and default-p `(:default ',default))
                               :description ',description :convert ',convert))

(defun find-param-type (name)
  "Returns the parameter type named NAME (a symbol, matched by name) as a
plist (:name :base :range :curve :units :default :description :convert),
or NIL when there is none (see DEFPARAM-TYPE). The range is in
double-floats, at its widest over the supported sample rates when it uses the
rate; :convert is the symbol naming the conversion ugen. A type with a range has
:clamp too, T or NIL, after those, and one whose range uses the sample rate then
has :range-form, the range as written (see RANGE-AT). For any other type those
keys are left out, so GETF gives NIL.

Examples:
(getf (find-param-type 'freq) :range)
=> (20.0d0 20000.0d0)
(getf (find-param-type 'freq) :range-form)
=> (20 (MIN 20000 (:NYQUIST 0.98d0)))
(getf (find-param-type 'midinote) :base)
=> :INT
(getf (find-param-type 'midinote) :clamp)
=> T
(getf (find-param-type 'db) :convert)
=> NAMI::DB->AMP
(find-param-type 'no-such-type)
=> NIL"
  (let ((type (and (symbolp name) name (gethash (symbol-name name) *param-types*))))
    (and type
         (append (list :name (param-type-name type) :base (param-type-base type)
                       :range (param-type-range type) :curve (param-type-curve type)
                       :units (param-type-units type) :default (param-type-default type)
                       :description (param-type-description type) :convert (param-type-convert type))
                 (and (param-type-range type) (list :clamp (param-type-clamp type)))
                 (and (param-type-range-form type)
                      (list :range-form (param-type-range-form type)))))))

;;; The built-in types (spec, Parameters; D4 of plan 3b).

(defparam-type freq :range (20 (min 20000 (:nyquist 0.98d0))) :curve :exp :units "Hz" :default 440)
(defparam-type db :range (-90 12) :curve :db :units "dB" :default 0 :convert #'db->amp)
(defparam-type amp :range (0 1) :curve :lin :default 1)
(defparam-type pan :range (-1 1) :curve :lin :default 0)
(defparam-type midinote :base :int :range (0 127) :default 60)
(defparam-type ms :range (0 10000) :units "ms" :default 10)
(defparam-type seconds :range (0 3600) :units "s" :default 1)
(defparam-type beats :range (0 1024) :units "beats" :default 1)
(defparam-type bool :base :bool :default nil)

;;; Parameter specs (PARSE-PARAMS, graph.lisp)

(defun param-spec-type (type fail)
  "The PARAM-TYPE, or for a base the kind and members, of a parameter's
:type TYPE: (values param-type kind members). FAIL signals the error."
  (let ((kind (base-kind type)))
    (cond (kind (values nil kind (and (eq kind :enum) (check-enum-members type fail))))
          ((and (symbolp type) type)
           (let ((later (later-param-type type))
                 (found (gethash (symbol-name type) *param-types*)))
             (cond (later (funcall fail "~(~A~) parameters arrive with plan ~A (buffers and buses ~
                                         are created there)." (car later) (cdr later)))
                   (found (let ((base (param-type-base found)))
                            (values found (base-kind base) (and (consp base) (rest base)))))
                   (t (funcall fail "Unknown parameter type ~S; the types are ~{~(~A~)~^, ~}, or ~
                                     :f64, :int, :bool and (:enum key ...)."
                               type (sort (loop for k being the hash-keys of *param-types* collect k)
                                          #'string<))))))
          (t (funcall fail "Unknown parameter type ~S." type)))))

(defun parse-param (p)
  "The parameter spec P, (name default) or (name &key type default range clamp
curve units description), checked, as (symbol default-double info), INFO
a plist (:kind :type :default :range :range-form :curve :units :description
:members :convert): the default as written (an integer, T or NIL, or a member
for the other kinds); the range and its form as NORMALIZE-PARAM-RANGE gives them;
:convert a ugen's symbol or NIL. An f64 or :int with a range also has :clamp, T or
NIL, and :default-declared, false when neither the parameter nor its type declares
the default. That is then the type's (0 without a type), held in the parameter's
range at its widest."
  (unless (and (consp p) (proper-list-p p) (valid-variable-p (first p)))
    (compile-error p "A parameter must be (name default) or (name &key type default range ~
                      clamp curve units description), not ~S." p))
  (let ((name (first p)))
    (flet ((fail (control &rest args)
             (compile-error p "Parameter ~S: ~?" name control args)))
      (cond
        ;; (name default): an f64 without a range.
        ((and (= (length p) 2) (not (keywordp (second p))))
         (unless (realp (second p))
           (compile-error p "The default of parameter ~S must be a number, not ~S.~:[~; An array ~
                             parameter is written (~(~A~) :type (array :max n) :default #(...)).~]"
                          name (second p) (vectorp (second p)) name))
         (let ((default (literal-double (second p) p)))
           (list name default (list :kind :f64 :type nil :default default :range nil :curve nil
                                    :units nil :description nil :members nil :convert nil))))
        ((oddp (length (rest p)))
         (fail "expected (~(~A~) default) or (~(~A~) &key type default range clamp curve ~
                units description), not ~S." name name p))
        (t
         (let ((keys (rest p)))
           (loop for (key) on keys by #'cddr
                 unless (member key '(:type :default :range :clamp :curve :units :description))
                   do (fail "unknown key ~S; the keys are :TYPE :DEFAULT :RANGE :CLAMP :CURVE ~
                             :UNITS :DESCRIPTION." key))
           (loop for (key . more) on (loop for (k) on keys by #'cddr collect k)
                 when (member key more)
                   do (fail "the key ~S is given twice." key))
           (destructuring-bind (&key (type nil type-p) (default nil default-p) (range nil range-p)
                                     (clamp nil clamp-p) (curve nil curve-p) (units nil units-p)
                                     (description nil description-p))
               keys
             ;; Single floats warn as DEFSYNTH literals do (BUILD-GRAPH).
             (dolist (x (single-float-values (and default-p default) (and range-p range)))
               (push x *single-floats*))
             (when (and type-p (array-type-spec-p type))
               (when (vectorp default)
                 (loop for x across default
                       when (typep x 'single-float) do (push x *single-floats*)))
               (when clamp-p
                 (fail "an array takes no :CLAMP: its elements have no range."))
               (return-from parse-param
                 (parse-array-param name type default default-p range-p curve units description
                                    #'fail)))
             (when (and default-p (vectorp default) (not (stringp default)))
               (fail "the default ~S is a vector, but the parameter is not an array; an array ~
                      parameter is written (~(~A~) :type (array :max n) :default #(...))."
                     default name))
             (multiple-value-bind (ptype kind members)
                 (if type-p (param-spec-type type #'fail) (values nil :f64 nil))
               (let* ((ranges (cond (range-p (multiple-value-list (normalize-param-range range kind #'fail)))
                                    (ptype (list (param-type-range ptype) (param-type-range-form ptype)))))
                      (range (first ranges))
                      (clamp (cond (clamp-p (check-param-clamp clamp kind range #'fail) clamp)
                                   (ptype (param-type-clamp ptype))
                                   (t t)))
                      (type-default (and ptype (not default-p) (param-type-default-declared ptype)))
                      (declared (or default-p type-default))
                      (default (cond (type-default (param-type-default ptype))
                                     ;; The type's, which nobody declared: held in the
                                     ;; parameter's own range.
                                     ((and ptype (not default-p))
                                      (default-in-range (param-type-default ptype) range))
                                     (t (normalize-param-default default default-p kind members range
                                                                 #'fail))))
                      (curve (if curve-p curve (and ptype (param-type-curve ptype))))
                      (units (if units-p units (and ptype (param-type-units ptype))))
                      (description (if description-p description
                                       (and ptype (param-type-description ptype))))
                      (convert (and ptype (param-type-convert ptype))))
                 (check-param-metadata curve units description #'fail)
                 (list name
                       (let ((value (ecase kind
                                      (:f64 default)
                                      (:int (handler-case (real-to-double default)
                                              (arithmetic-error ()
                                                (fail "the default ~S does not fit in a double-float."
                                                      default))))
                                      (:bool (if default 1d0 0d0))
                                      (:enum (coerce (position default members) 'double-float)))))
                         (when (and range declared)
                           (check-declared-default default ranges (and type-default ptype) #'fail))
                         value)
                       (append
                        (list :kind kind :type (and ptype (param-type-name ptype)) :default default
                              :range (or range
                                         (case kind
                                           (:bool (list 0d0 1d0))
                                           (:enum (list 0d0 (coerce (1- (length members)) 'double-float)))))
                              :range-form (second ranges)
                              :curve curve :units units :description description
                              :members members :convert convert)
                        (and range (list :clamp clamp :default-declared declared)))))))))))))

(defun param-range-given (symbol info param-ranges)
  "The range of the parameter SYMBOL, as NORMALIZE-PARAM-RANGE gives it: that
of the internal PARAM-RANGES, ((symbol lo hi [check]) ...), LO and HI as written, or
its own, in INFO."
  (let ((entry (assoc symbol param-ranges)))
    (if entry
        (normalize-param-range (list (second entry) (third entry)) :f64 #'error)
        (values (getf info :range) (getf info :range-form)))))

(defun param-node-operands (index name default info range)
  "The operands of the :param node of a parameter (see the file comment):
INDEX NAME DEFAULT, then RANGE (PARAM-RANGE-GIVEN), then the kind when it is
not :f64."
  (let ((kind (getf info :kind)))
    (append (list index name default)
            (cond ((eq kind :array)
                   (list sb-ext:double-float-negative-infinity sb-ext:double-float-positive-infinity
                         :array (getf info :max) (getf info :element)
                         (map 'list (lambda (x) (coerce x 'double-float)) (getf info :default))))
                  ((not (eq kind :f64))
                   (append (or range (list sb-ext:double-float-negative-infinity
                                           sb-ext:double-float-positive-infinity))
                           (list kind)))
                  (range range)))))

(defun param-value-node (graph id info form)
  "The value a parameter's name stands for in the body, its :param node
being ID: an i64 for :int and :enum (the D2 conversion), then the type's
:convert ugen applied to it, if any; for an :array an ARRAY-VALUE (see the
file comment)."
  (when (eq (getf info :kind) :array)
    (let ((index (third (graph-node graph id)))
          (element (getf info :element)))
      (return-from param-value-node
        (make-array-value
         (loop for k below (getf info :max)
               collect (convert-node graph (add-node graph :param-elt (list index k)) element))
         (add-node graph :param-len (list index))
         (getf info :max) element nil))))
  (let* ((kind (getf info :kind))
         (value (if (member kind '(:int :enum)) (convert-node graph id :i64) id))
         (convert (getf info :convert)))
    (if convert
        (let ((ugen (find-ugen convert)))
          ;; CONVERT-UGEN-NAME checked the ugen when the type was defined,
          ;; but it may have been redefined since.
          (unless (and ugen (= 1 (length (ugen-inputs ugen))))
            (compile-error form "Parameter type ~S converts its value through ugen ~S, which ~
                                 ~:[is no longer defined~;now takes ~:*~D inputs~]; a conversion ~
                                 takes one. Define the parameter type again with a ugen of one ~
                                 input."
                           (getf info :type) convert (and ugen (length (ugen-inputs ugen)))))
          (when (ugen-literal-inputs ugen)
            (compile-error form "Parameter type ~S converts its value through ugen ~S, whose input is ~
                                 now literal (:one-of): it cannot take a parameter's value."
                           (getf info :type) convert))
          (let ((value (convert-node graph value :f64))
                (name (symbol-name (ugen-name ugen))))
            (let ((key (list :call name value)))
              (or (check-input-width graph form ugen (first (ugen-inputs ugen)) value)
                  (gethash key (graph-table graph))
                  (setf (gethash key (graph-table graph))
                        (inline-ugen graph ugen form (list value)))))))
        value)))
