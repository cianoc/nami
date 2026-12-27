(in-package #:nami)

;;;; DEFSYNTH and the synthdef registry.

(defstruct (synthdef (:constructor %make-synthdef) (:conc-name %synthdef-))
  (name nil :type symbol :read-only t)
  (ir '() :read-only t)
  (params '() :read-only t)             ; ((symbol default) ...) in index order
  (num-outputs 0 :read-only t)          ; channels, counted from the widths of the OUT values
  (ugen-fingerprints '() :read-only t)  ; UGEN-FINGERPRINT of each ugen it inlines, by name,
                                        ; taken when it was defined
  (ugens '() :read-only t)              ; the symbols naming those ugens, by name
  (source '() :read-only t)             ; (params body :param-ranges r :internal i), as
                                        ; given: what propagate.lisp compiles again
  (test-wrapper nil :read-only t)       ; true for UGEN-TEST-SYNTHDEF's wrappers, which
                                        ; propagation drops instead of compiling again
  (range-notes nil :read-only t)        ; GRAPH-RANGE-NOTES of its graph, for IR-RANGES
  (default-checks '() :read-only t)     ; DEFAULT-CHECKs, for the warning when it is loaded
  (library-name nil))                   ; SYNTHDEF-LIBRARY-NAME, made at its first use

(defvar *synthdefs* (make-hash-table :test 'eq :synchronized t)
  "Defined synthdefs by name (a symbol). Synchronized: read from any thread
(PLAY); written only under *DEFINITION-LOCK*.")

(defun find-synthdef (name &optional (errorp t))
  "The synthdef named NAME (a symbol, or a synthdef, returned as is)."
  (cond ((synthdef-p name) name)
        ((gethash name *synthdefs*))
        (errorp (error "No synthdef named ~S is defined." name))))

(defun compile-synthdef (name params body &key param-ranges internal test-wrapper)
  "Synthdef NAME compiled from its source with the ugens of *UGENS*, not
registered. Signals SYNTH-COMPILE-ERROR (see BUILD-GRAPH)."
  (multiple-value-bind (ir parsed-params num-outputs ugens range-notes held)
      (build-graph name params body :param-ranges param-ranges :internal internal)
    (let ((ugens (mapcar (lambda (u) (gethash u *ugens*)) ugens)))
      (%make-synthdef :name name :ir ir :params parsed-params :num-outputs num-outputs
                      :ugen-fingerprints (mapcar #'ugen-fingerprint ugens)
                      :ugens (mapcar #'ugen-name ugens)
                      :source (list params body :param-ranges param-ranges :internal internal)
                      :test-wrapper test-wrapper :range-notes range-notes
                      :default-checks
                      (append (loop for (symbol default info) in parsed-params
                                    when (and (getf info :clamp) (getf info :range-form)
                                              (getf info :default-declared))
                                      collect (make-default-check :parameter symbol :default default
                                                                  :range (getf info :range-form)))
                              held)))))

(declaim (ftype function read-build-environment-if-possible)) ; build.lisp

(defun define-synthdef (name params body &key param-ranges internal test-wrapper)
  "Compiles and registers synthdef NAME; the function behind DEFSYNTH.
PARAM-RANGES and INTERNAL are for internal synthdefs (see BUILD-GRAPH).
TEST-WRAPPER marks a generated test wrapper (wrap.lisp): a redefinition of a
ugen it uses drops it from the registry rather than compiling it again.
Reads the build environment (see REFRESH-BUILD-ENVIRONMENT)."
  (check-type name (and symbol (not null)))
  (read-build-environment-if-possible)
  (bt2:with-recursive-lock-held (*definition-lock*)
    (setf (gethash name *synthdefs*)
          (compile-synthdef name params body :param-ranges param-ranges :internal internal
                                             :test-wrapper test-wrapper)))
  name)

(defun synthdef-dependencies (name)
  "Returns the ugens synthdef NAME uses (symbols, sorted by name): the ones
it calls and, transitively, the ones they call, as it was last compiled.
Redefining any of them recompiles it (see DEFUGEN). A fresh list.

Examples:
(defsynth doc-pair ((freq 220)) (out 0 (list (saw freq) (z1 (saw freq)))))
(synthdef-dependencies 'doc-pair)
=> (NAMI::SAW)"
  (copy-list (%synthdef-ugens (find-synthdef name))))

(defmacro defsynth (name (&rest params) &body body)
  "Defines synthdef NAME. PARAMS lists its parameters, numbered from 0 in the
order written: (name default), a double-float without a range, or (name
&key type default range clamp curve units description), typed. TYPE is a
parameter type (DEFPARAM-TYPE; built in: freq, db, amp, pan, midinote, ms,
seconds, beats and bool) or a base: :f64, :int, :bool or (:enum key ...);
the other keys override the type's (see DEFPARAM-TYPE for their values; a
parameter with no type is an f64). In the body an :int or :enum parameter
is an i64, converted from the f64 sent (truncated toward zero, saturated,
NaN 0; an enum value is its member's index), a :bool is 1 or 0, and a type's
:convert ugen is applied to the value at the parameter, so the conversion
runs when the parameter changes, not every sample. An :f64 or :int parameter
with a range is clamped to it where its value enters the synth, at the start and
at every change, before any conversion; NaN is ignored (the parameter keeps the
value it had, its default at the start). In the same way a :bool is always held
between 0 and 1 and an :enum between its members' indices. A parameter without a
default takes its type's.
A default outside the range at every supported sample rate is a compile error;
one outside it only at some rates is clamped when loaded at those rates, with a
warning (DEFAULT-CLAMPED); one that neither the parameter nor its type declares
is held in the range without either. With :CLAMP NIL, here or in the type,
values arrive as sent, and the range is only metadata that also sizes delay
lines and loops. The engine gets each parameter's kind, range and default; the
rest is kept in Lisp (SYNTHDEF-PARAM-INFO). PLAY and SET-PARAM check values by
kind (PARAM-TYPE-ERROR). A buffer or bus type is a compile error until plan 3c.
An array parameter, (name :type (array :max n [:element type]) :default
#(...)), holds up to N (1 to 1024) values, f64 or of an integer type; its
current length is the length of the vector last sent.
The BODY forms are
(OUT bus signal), BUS a literal integer: the signal's channels go to
consecutive channels from BUS; and stability checks, (LOAD-CHECK test message
argument ...) (below). Signals are numbers, parameter names,
ugen calls such as (SAW freq), (SIN-OSC freq), (PULSE freq width), (LPF in
freq q), (HPF in freq q), (BPF in freq q) and (ONEPOLE in freq) (see
ugen-library.lisp; inputs by position, then by keyword, as (LPF x :q 2), a
missing one taking its default) or of ugens defined with DEFUGEN; the
delay lines (DELAY-N in time &key max), (DELAY-L ...) and (DELAY-C ...),
none, linear and cubic (4-point Hermite) interpolation, TIME in seconds,
each line sized when the synth is created from :MAX (a literal number of
seconds) or else TIME's range: an unbounded TIME without :MAX is a compile
error, as is a line above 2^22 samples (32 MB) at 192 kHz; at run time TIME
is clamped to [0, max] (NaN gives 0); (+ a b ...), (- a b ...), (- a) (a sign flip), (* a b ...), (/ a b) and (/ a)
(the reciprocal); (min a b), (max a b), (abs x), (floor x), (sqrt x), (sin x), (cos x),
(tan x), (exp x), (log x); the comparisons (< a b), (<= a b), (> a b), (>= a b), (= a b)
and (/= a b), giving 1 or 0; (select c a b), a where c is not 0 (NaN included) and
b otherwise, chosen per sample; (select-nth i a b ...), one of 2 to 64 values
by index, I truncated to an integer and clamped to the values given (NaN is
0): both compute every value on every sample, as SuperCollider's Select, so
stateful ugens in any of them keep advancing; (if c a b), when, unless, cond,
case and ecase, which choose as the body compiles (below); pi and
(sample-rate); and
(let ((name value) ...) body ...) and let*, which name signals (no nodes are
created for the names; a name shadows a parameter).

Choosing as the body compiles: (if c a [b]), (when c form ...), (unless c
form ...), (cond (c form ...) ...), (case key (keys form ...) ...) and ecase
choose like Lisp's, but when the definition is compiled: C must be known
then, and only the chosen forms are compiled, so the others cost nothing and
their errors are not reported. A condition is built from numbers, keywords, T
and NIL, variables LET or LET* binds to such values, a ugen's literal inputs
(:ONE-OF, see DEFUGEN), and (length x) of a fixed-size array or a flat signal,
with =, /=, <, <=, >, >=, eq, eql, not, and, or, +, -, *, /, min, max, abs,
mod, rem and floor, computed exactly, a float as the double it stands for. NIL
is false, T and keywords are true, and a number as the condition, or as an
argument that not, and or or tests (any but the last of and and or), is a
compile error: compare it, as in (/= n 0). A condition that depends on a
parameter, a signal or (sample-rate) is a compile error too; SELECT chooses by
those. When no form is chosen, or a cond clause that has only a condition,
there is no value, a compile error where one is used, and so is an ecase
without a match.

Time: (sample-time) is the engine's sample counter, an i64;
(session-seconds) is the same time in seconds. (node-elapsed), or
(node-elapsed :seconds), is the time since the node's start, and (node-elapsed
:samples) the same in samples. Both count from the exact, sub-sample start: a
node started at sample 1000.25 reads 0.75 samples at sample 1001. At its first
sample, which can lie just before the exact start, it reads 0. A node asked to
start at a time already past starts late, on a whole sample, and counts from
there, not from the time asked for. The units :beats and :bars are a compile
error until plan 5.

Stability checks: (load-check test message argument ...) runs once, when the
synthdef is loaded at the engine's sample rate, and refuses the load if TEST is 0
or NaN: PLAY signals STABILITY-CHECK-FAILED, and the version loaded before keeps
playing. Use it where a model works only at some sample rates. MESSAGE is a literal
string, in which ~A stands for the next argument and ~~ for a tilde; it takes no
other directive, and at most 8 arguments. TEST and the arguments may use only
numbers, (sample-rate) and values computed from them; anything else, such as a
parameter or the time, is a compile error. Checks run in the order written, and
the first to fail is reported. A check has no value: it is a form of the body
beside OUT, or a form before the last in the body of a LET or of a ugen, where it
runs whether or not the ugen's value is used. Equal checks, as of a ugen called
twice, run once; a multichannel test or argument makes one check per channel.

Numeric types: signals are f64 unless converted with (i8 x), (i16 x),
(i32 x), (i64 x), (u8 x), (u16 x), (u32 x), (u64 x) or back with (f64 x).
Integers wrap on overflow and take +, -, *, / (truncating), (mod a b) (the
sign of b), (rem a b) (the sign of a), min, max, abs, the comparisons,
select and select-nth, (logand a b ...), (logior a b ...), (logxor a b ...), (lognot a),
(ash a n) (left for positive n, right for negative n; n an integer) and
(wrap-bits a n) (the low N bits, N a literal from 1 to 64, sign-extended
for a signed type). Division, mod and rem by a literal 0 are compile
errors; by a 0 computed at run time they give 0. The most negative value
divided by -1 wraps to itself, and its mod and rem by -1 give 0.
Converting a float to an integer truncates toward zero and saturates at
the type's limits; NaN gives 0. Converting between integer types keeps the
low bits; converting an integer to f64 rounds to nearest, ties to even. An
integer literal, or a variable bound to one by LET or LET*, takes the type
of the integer it meets (a compile error if it does not fit), so naming a
constant never changes the arithmetic: (let ((k 3)) (* (i32 x) k)) is i32
arithmetic. An integer and a float combine as floats; two different
integer types need an explicit conversion. Comparisons give f64 1 or 0.
OUT, ugen inputs and parameters are f64: an integer reaching them is
converted.

Feedback of one sample: (z1 x) is x's value one sample earlier (0 at the
node's first sample), and (fb (y) expr) is expr's value, in which y names
that value one sample earlier (0 at the first sample; y is bound only
inside the form). Both keep their state per channel and make the code
around them run one sample at a time (see SYNTHDEF-REGIONS).

Feedback of d samples: (local-feedback (y :delay d) expr) is expr's value,
in which y names that value d samples earlier (0 before the node has run d
samples), D a literal positive integer of samples or (samples d); with d
= 1 it is fb. (local-feedback (y :block) expr) delays by the block size
the synthdef is built for, so its output depends on the block size by
design. Both count from the node's own start sample and keep their state
per channel, as fb's variable (y is bound only inside the form, and has the
value's width). The code around them runs in chunks of at most d samples,
vectorised within each chunk when nothing else in it has state (see
SYNTHDEF-REGIONS). A local-feedback inside a runtime LOOP's body is a
compile error.

Multichannel expansion follows SuperCollider: (list a b ...) of
one-channel signals is a signal of that many channels; a list holding a
wider signal is nested. A call with a multichannel argument is computed on
every channel (one-channel arguments are used by every channel, and shorter
lists wrap), and a nested argument expands the call into one per element,
recursively. (chan signal i), I a literal, is element I of a nested signal
or channel I of a flat one; (length signal) is a flat signal's number of
channels, an i64 constant; (mix signal) sums the channels left to right;
(splay signal &key (spread 1) (level 1) (center 0) (level-comp t)) spreads
the channels across two, as SuperCollider's Splay.ar. OUT takes a flat
signal only.

Where a literal number is asked for (for instance :MAX of a delay line or a
LOOP, the index of CHAN, the D of LOCAL-FEEDBACK), a variable that LET or LET*
binds to one counts as that number.

Arrays: a vector literal #(400 800 1200) is one constant array and never
expands; so is an array parameter's name. An array is taken only by LET
and LET* bindings, (aref a i) (I an integer literal or integer value,
clamped to [0, length - 1]; 0 for an empty array), (length a) (an i64),
(channels a) (a flat signal of its maximum's channels, 0 past the current
length), LOOP's ACROSS, ugen inputs declared :type (array :max n) and, when it
is a vector, the operators below; anywhere else it is a compile error.

Vectors and matrices: a vector is an array whose length is a constant from 2 to
8: (vec a b ...), of any one-channel values, a vector literal or a state array
of that length, or a COLLECT that always gives that many; an array parameter or
array input is not one. (mat (a b) (c d)) is a matrix of 1 to 8 rows and
columns, given row by row. + - * / work element by element on operands of one
shape, or with one-channel numbers. (aref v i) and (mref m i j), I and J
literals from 0, take an element; (identity-mat n), N a literal, is the N by N
identity matrix; (dot u v) is the sum of the products of two vectors; (mat* a b)
multiplies the matrix A by a matrix or a vector; (transpose m) swaps rows and
columns; (solve m v) is the vector X for which (mat* m x) is V, by Gaussian
elimination with partial pivoting. Sums run left to right, row by row. A
singular matrix has no single answer: SOLVE gives infinite or NaN values, or,
when rounding hides that it is singular, finite ones, which may be very large or
look ordinary. Shapes that do not agree are a compile error, and so is a matrix
anywhere but in a LET binding and these operators. The elements have one type,
by the rules of LIST; SOLVE computes in f64.

Equations: (solve-newton (lambda (x) form ...) x0) finds the X for which the
last form is 0, by Newton's method from X0, a number (each channel on its own) or
a vector (the form then gives a vector of its length). Options:
:MAX-ITERATIONS, a literal from 1 to 64 (default 8); :TOLERANCE, a one-channel
value (default 1d-9); and :DERIVATIVE, (lambda (x) form ...), which replaces the
derivative that the compiler works out: a number, or for a vector the matrix whose
element I J is the derivative of the form's element I by X's element J. Where a
slope jumps, the compiler takes the argument's own for ABS at 0, and the second
argument's for MIN and MAX of equal ones. One
iteration computes the form, its derivative and the step, the form divided by the
derivative (SOLVE for a vector). If the step would make an element of X infinite
or NaN it stops, and X stays as it was; otherwise it subtracts the step from X, and
stops if every element of the step is below the tolerance. The value is the last X, in f64,
converged or not: nothing tells the two apart, so choose X0 near the answer. Where
the derivative is close to 0, or its matrix close to singular, a step can be huge.
So if X0 is the last answer, kept in a state variable, clamp it, as in (max -10
(min 10 last)). Without the clamp, when the form has an EXP in it, X can stick at a
finite, wrong value for good: from a huge start the EXP can overflow at every later
sample, and then no step is taken again. The function may use any value from outside it,
but has no memory: Z1, FB, LOCAL-FEEDBACK, SETF, delays, random numbers and ugens
with any of these in it are compile errors. So are an integer operation on X
without :DERIVATIVE, a derivative that is 0 whatever X is, and a SOLVE-NEWTON in
the body of a runtime LOOP or in the function of another, when it depends on that
one's variable. Its range is unbounded: a delay time made from it needs :MAX.

The definition is compiled to the graph IR when the DEFSYNTH form is
evaluated (anything else in the body is a SYNTH-COMPILE-ERROR then);
BUILD-SYNTHDEF turns it into a library. Single-float literals are converted
through their printed form, with a style warning. The source is kept: when
a ugen it uses, directly or through other ugens, is redefined, the synthdef
is compiled again from it (see DEFUGEN and SYNTHDEF-DEPENDENCIES). Returns
NAME.

Examples:
(defsynth doc-tone ((freq 440) (amp 1/4)) (out 0 (* amp (sin-osc freq))))
=> DOC-TONE
(synthdef-params 'doc-tone)
=> ((\"freq\" 440.0d0) (\"amp\" 0.25d0))
(defsynth doc-stereo ((freq 220)) (out 0 (list (saw freq) (saw (* freq 3/2)))))
(synthdef-num-outputs 'doc-stereo)
=> 2
(defsynth doc-waves ((freq 220) (wave :type (:enum :sine :saw :pulse)))
  (out 0 (select-nth wave (sin-osc freq) (saw freq) (pulse freq))))
=> DOC-WAVES
(defsynth doc-gate ((freq 220) (open :type :bool)) (out 0 (select open (saw freq) 0)))
=> DOC-GATE
(defsynth doc-thick ((freq 220))
  (out 0 (let ((voices 2))
           (if (> voices 1) (mix (saw (list freq (* 101/100 freq)))) (saw freq)))))
=> DOC-THICK
(handler-case (defsynth doc-no-if ((x 1)) (out 0 (if (> x 0) 1 2)))
  (synth-compile-error (c) (synth-compile-error-message c)))
=> \"The condition (> X 0) of IF must be known when the body compiles, but it depends on X, which is known only as the synth runs. SELECT chooses per sample, computing every value: (SELECT c a b).\"
(defsynth doc-fade ((freq 220) (seconds 2))
  (out 0 (* (min 1 (/ (node-elapsed) seconds)) (saw freq))))
=> DOC-FADE
(handler-case (defsynth doc-beats () (out 0 (node-elapsed :beats)))
  (synth-compile-error (c) (synth-compile-error-message c)))
=> \"The unit :BEATS of NODE-ELAPSED arrives with plan 5 (clocks); for now it is :SECONDS or :SAMPLES.\"
(defsynth doc-mix-matrix ((angle 3/10))
  (out 0 (let* ((c (cos angle)) (s (sin angle))
                (rotation (mat (c (- s)) (s c))))
           (channels (mat* rotation (vec (saw 220) (saw 331)))))))
(synthdef-num-outputs 'doc-mix-matrix)
=> 2
(defsynth doc-solve ((r 2))
  (out 0 (let ((x (solve (mat (r 1) (1 3)) (vec 5 10)))) (dot x #(1/10 1/10)))))
=> DOC-SOLVE
(handler-case (defsynth doc-shapes ((x 1)) (out 0 (dot (vec x 1) #(1 2 3))))
  (synth-compile-error (c) (synth-compile-error-message c)))
=> \"DOT takes two vectors of one length, not a vector of 2 and a vector of 3.\"
(defsynth doc-clipper ((drive 4))
  (out 0 (let ((u (* drive (sin-osc 220))))
           (solve-newton (lambda (v) (+ (- v u) (* 1/100 (- (exp (* 4 v)) (exp (* -4 v))))))
                         (max -1 (min 1 u))))))
=> DOC-CLIPPER
(defsynth doc-newton-vector ((r 2))
  (out 0 (channels (solve-newton (lambda (v)
                                   (let ((x (aref v 0)) (y (aref v 1)))
                                     (vec (- (+ (* x x) (* y y)) (* r r)) (- (* x y) 1))))
                                 (vec r 1/2)))))
(synthdef-num-outputs 'doc-newton-vector)
=> 2
(handler-case (defsynth doc-newton-memory ((x 1))
                (out 0 (solve-newton (lambda (v) (- v (z1 x))) 0)))
  (synth-compile-error (c) (synth-compile-error-message c)))
=> \"The function of SOLVE-NEWTON has no memory (state, delays, feedback, random numbers), but Z1 does: compute it outside the function, and use its value there.\"
(defsynth doc-string-step ()
  (load-check (< (/ 340 (sample-rate)) 1/100) \"~A m is too long a step\" (/ 340 (sample-rate)))
  (out 0 (/ 340 (sample-rate))))
=> DOC-STRING-STEP
(handler-case (defsynth doc-bad-check ((freq 220)) (load-check (> freq 0) \"no\") (out 0 freq))
  (synth-compile-error (c) (synth-compile-error-message c)))
=> \"The test (> FREQ 0) of LOAD-CHECK is not known when the synthdef is loaded: it may use only numbers, (sample-rate) and values computed from them.\"
(defsynth doc-crush ((x 1/3)) (out 0 (/ (f64 (i16 (* x 32767))) 32767)))
=> DOC-CRUSH
(handler-case (defsynth doc-mixed ((x 1) (y 2)) (out 0 (+ (i32 x) (u8 y))))
  (synth-compile-error (c) (synth-compile-error-message c)))
=> \"+ combines i32 and u8: two integer types combine only through an explicit conversion, as in (i32 x).\"
(handler-case (defsynth doc-let-literal ((x 1)) (out 0 (let ((k 300)) (+ (u8 x) k))))
  (synth-compile-error (c) (synth-compile-error-message c)))
=> \"The literal 300 does not fit in u8 (0 to 255).\"
(defsynth doc-pad ((freq :type freq) (level :type db :default -12) (pan :type pan))
  (out 0 (* level (sin-osc freq) (list (- 1 pan) (+ 1 pan)))))
(synthdef-params 'doc-pad)
=> ((\"freq\" 440.0d0) (\"level\" -12.0d0) (\"pan\" 0.0d0))
(defsynth doc-loud ((level :type amp :default 1/2) (drive :range (1 10) :default 2 :clamp nil))
  (out 0 (* level (sin (* drive (sin-osc 220))))))
(synthdef-params 'doc-loud)
=> ((\"level\" 0.5d0) (\"drive\" 2.0d0))
(handler-case (defsynth doc-too-loud ((level :type amp :default 3)) (out 0 (sin-osc 220 level)))
  (synth-compile-error (c) (synth-compile-error-message c)))
=> \"Parameter LEVEL: the default 3.0 is outside its range (0.0 1.0).\"
(handler-case (defsynth doc-sampler ((buf :type buffer)) (out 0 buf))
  (synth-compile-error (c) (synth-compile-error-message c)))
=> \"Parameter BUF: buffer parameters arrive with plan 3c (buffers and buses are created there).\"
(defsynth doc-chord ((freqs :type (array :max 4) :default #(220 330)))
  (out 0 (list (aref freqs 1) (length freqs))))
(synthdef-num-outputs 'doc-chord)
=> 2
(defsynth doc-echo ((time :type seconds :range (0 2)))
  (out 0 (+ (saw 220) (* 1/2 (delay-l (saw 220) time)))))
=> DOC-ECHO
(handler-case (defsynth doc-unsized ((time 1/2)) (out 0 (delay-n (saw 220) time)))
  (synth-compile-error (c)
    (and (search \"parameter time has no range\" (synth-compile-error-message c)) t)))
=> T
(defsynth doc-comb ((freq 220) (feedback 1/2))
  (out 0 (local-feedback (y :delay 37) (+ (saw freq) (* feedback y)))))
=> DOC-COMB
(defsynth doc-block-echo ((freq 220))
  (out 0 (local-feedback (y :block) (+ (sin-osc freq) (* 1/4 y)))))
=> DOC-BLOCK-ECHO
(handler-case (defsynth doc-no-delay () (out 0 (local-feedback (y :delay 0) (saw 220))))
  (synth-compile-error (c)
    (and (search \"positive integer\" (synth-compile-error-message c)) t)))
=> T"
  `(define-synthdef ',name ',params ',body))

(defun synthdef-ir (name)
  "Returns the graph IR of synthdef NAME: a list of nodes (id op . operands)
in topological order (see graph.lisp), the operands of an operation being
the ids of the nodes it reads.

Examples:
(defsynth doc-gain ((amp 1/2)) (out 0 (* amp 3)))
(synthdef-ir 'doc-gain)
=> ((0 :PARAM 0 \"amp\" 0.5d0) (1 :CONST 3.0d0) (2 :* 0 1) (3 :OUT 0 2))"
  (%synthdef-ir (find-synthdef name)))

(defun synthdef-params (name)
  "Returns synthdef NAME's parameters in index order, as a list of (name
default): the library's parameter name (a lowercase string) and the
double-float default.

Examples:
(defsynth doc-tone ((freq 440) (amp 1/4)) (out 0 (* amp (sin-osc freq))))
(synthdef-params 'doc-tone)
=> ((\"freq\" 440.0d0) (\"amp\" 0.25d0))"
  (mapcar (lambda (p) (list (string-downcase (symbol-name (first p))) (second p)))
          (%synthdef-params (find-synthdef name))))

(defun synthdef-param-info (name)
  "Returns synthdef NAME's parameters in index order, each a plist (:name
:index :kind :type :default :range :curve :units :description), with :clamp too
for an :f64 or :int with a range, then :range-form for a range that uses the
sample rate, :members for an :enum, and :max and :element for an :array. NAME
is the library's parameter name (a lowercase string); KIND is :f64, :int, :bool,
:enum or :array; TYPE is the parameter type's symbol (see DEFPARAM-TYPE), or
NIL; DEFAULT is a double-float for :f64, an integer for :int, T or NIL for
:bool, the member for :enum and a vector for :array (doubles, or integers for an
integer element type); RANGE is (lo hi) in double-floats or NIL ((0 1) for
:bool, (0 n-1) for an :enum of n members, which are sent as their indices; NIL
for :array). A range that uses the sample rate is there at its widest over the
supported rates, and RANGE-FORM is that range as written; for its bounds at a
rate see RANGE-AT. For any other range the key is left out, so GETF gives NIL.
CLAMP is T for a parameter that the synth clamps to its range, or NIL for one
declared :CLAMP NIL; for any other parameter the key is left out (a :bool or an
:enum has no choice: it is always clamped). MAX is an array's most elements and
ELEMENT its element type (:f64, or an integer type such as :i32). CURVE, UNITS
and DESCRIPTION are the metadata that stays in Lisp.

Examples:
(defsynth doc-pad ((freq :type freq) (level :type db :default -12) (wave :type (:enum :sine :saw)))
  (out 0 (* level (select (= wave 0) (sin-osc freq) (saw freq)))))
(mapcar (lambda (p) (getf p :kind)) (synthdef-param-info 'doc-pad))
=> (:F64 :F64 :ENUM)
(first (synthdef-param-info 'doc-pad))
=> (:NAME \"freq\" :INDEX 0 :KIND :F64 :TYPE NAMI::FREQ :DEFAULT 440.0d0 :RANGE (20.0d0 20000.0d0) :CURVE :EXP :UNITS \"Hz\" :DESCRIPTION NIL :CLAMP T :RANGE-FORM (20 (MIN 20000 (:NYQUIST 0.98d0))))
(getf (third (synthdef-param-info 'doc-pad)) :members)
=> (:SINE :SAW)
(defsynth doc-chord ((freqs :type (array :max 16) :default #(400 800 1200)))
  (out 0 (* 1/4 (mix (sin-osc (channels freqs))))))
(first (synthdef-param-info 'doc-chord))
=> (:NAME \"freqs\" :INDEX 0 :KIND :ARRAY :TYPE NIL :DEFAULT #(400.0d0 800.0d0 1200.0d0) :RANGE NIL :CURVE NIL :UNITS NIL :DESCRIPTION NIL :MAX 16 :ELEMENT :F64)"
  (loop for (symbol nil info) in (%synthdef-params (find-synthdef name))
        for index from 0
        collect (append (list :name (string-downcase (symbol-name symbol)) :index index
                              :kind (getf info :kind) :type (getf info :type)
                              :default (let ((d (getf info :default))) (if (vectorp d) (copy-seq d) d))
                              :range (getf info :range)
                              :curve (getf info :curve) :units (getf info :units)
                              :description (getf info :description))
                        (and (get-properties info '(:clamp)) (list :clamp (getf info :clamp)))
                        (and (getf info :range-form) (list :range-form (getf info :range-form)))
                        (case (getf info :kind)
                          (:enum (list :members (getf info :members)))
                          (:array (list :max (getf info :max) :element (getf info :element)))))))

(defun synthdef-num-outputs (name)
  "Returns the number of output channels of synthdef NAME: the widths of its
OUT signals, summed.

Examples:
(defsynth doc-tone ((freq 440) (amp 1/4)) (out 0 (* amp (sin-osc freq))))
(synthdef-num-outputs 'doc-tone)
=> 1"
  (%synthdef-num-outputs (find-synthdef name)))

(defun synthdef-library-name (name)
  "The synthdef's display name in the engine: the symbol name, lowercased.
The library itself is named by its content hash. Made once per synthdef
object; the string returned must not be modified."
  (let ((synthdef (find-synthdef name)))
    (or (%synthdef-library-name synthdef)
        (setf (%synthdef-library-name synthdef)
              (string-downcase (symbol-name (%synthdef-name synthdef)))))))
