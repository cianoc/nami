(in-package #:nami)

;;;; Loop IR -> Odin source for one synthdef library (synthdef ABI v6, see
;;;; engine/abi/abi.odin). Every exported proc is "c" and every helper
;;;; "contextless": nothing touches Odin's context or allocates.
;;;;
;;;; It prints the loop IR (loop-ir.lisp). Initialisation has three phases
;;;; (spec, "Initialisation in three phases"):
;;;;
;;;;   LOAD     computes the init values once into Shared, then builds
;;;;            Shared.image, the initial state: the parameter defaults
;;;;            (clamped: a range can follow the sample rate),
;;;;            UPDATE run for every parameter, and the state of z1, fb and
;;;;            ugen state variables (0 unless the loop IR gives an initial
;;;;            value). Last, it runs the stability checks (:load-check) in
;;;;            order: the first whose test is 0 or NaN sets the check fields
;;;;            of Load_Env and returns, and the loader refuses the synthdef.
;;;;            Without checks nothing is written for them.
;;;;   PREPARE  copies the image into the instance (RESET does the same), and
;;;;            clears the delay lines, which follow the State in the
;;;;            instance (state_size adds them; see delays.lisp).
;;;;   START    writes the start arguments into s.p and runs UPDATE for each
;;;;            parameter whose value now differs, in bits, from its default.
;;;;
;;;; Every value written to a scalar parameter, in LOAD, in START and at an
;;;; event, goes through clamp_param when any parameter of the synthdef is clamped
;;;; (:param-range, graph.lisp), as every :bool and :enum is: so inside the synth
;;;; such a parameter is always within its range, as range analysis takes it to be.
;;;; For one that isn't clamped, LOAD alone holds the default in the range when it
;;;; has to be (:param-default). Without either the code is what it was before
;;;; parameters were clamped.
;;;;
;;;; Time values: (sample-time) at frame i is ctx.sample_time + i, and
;;;; (node-elapsed) is that less the node's exact start, kept in the state
;;;; fields start_sample and start_frac (only when SEGMENT reads it). PROCESS
;;;; sets them in the node's first call, the only one whose ctx has the start,
;;;; and start_set with them; the three are 0 in the image, so RESET clears
;;;; them. The counters are subtracted as integers and only then the fraction,
;;;; so nothing is lost however late the node starts. At the node's first
;;;; sample the difference is -start_frac, and the value 0.
;;;;
;;;; UPDATE recomputes the block values, kept in the state, after an event for
;;;; a parameter they depend on; PROCESS splits
;;;; the block at each parameter event (the event's frac is ignored in this
;;;; plan) and runs SEGMENT over each piece [from, to): one fused loop per
;;;; region (loop-ir.lisp), its state loaded before the loop and stored after
;;;; it. A :vector region, when *SIMD* and *VECTORIZE-ACROSS-TIME*, is a
;;;; scalar prologue up to the next multiple of 4 from the block start, a
;;;; #simd[4]f64 loop (four samples of a channel at a time, every operation
;;;; the scalar code's, in its order, lane by lane; libm functions are called
;;;; on each lane), and a scalar epilogue; else one scalar loop like a
;;;; :per-sample one. A region with a local-feedback (delays.lisp) runs in
;;;; chunks of at most d samples (EMIT-CHUNKED-REGION): a :chunked one four
;;;; samples at a time within a chunk, then a scalar tail; any other one
;;;; sample by sample, across its channels when it is a SIMD region (below).
;;;; Its lines follow the State with the delay lines.
;;;;
;;;; A :per-sample region of width N >= 2 is, when *SIMD*, a loop over
;;;; samples in which each of its nodes of width N is computed across its
;;;; channels (spec, "SIMD across channels"): channels in groups (LANE-GROUPS:
;;;; one #simd[2]f64 for N = 2, one #simd[4]f64 for N = 3 or 4, then groups
;;;; of 4, 2 and 1 for N > 4), group g of node ID the local n<id>g<g> (a lone
;;;; channel stays the scalar n<id>c<k>), its state n<id>g<g>_prev, loaded
;;;; from the state's per-channel fields before the loop and stored back
;;;; after it (the state layout does not change). Lanes past the last channel
;;;; (pad lanes: the fourth of three) start at 0, are computed like the
;;;; others and never read: outputs, mix and the region's narrower nodes,
;;;; which stay scalar code, read real lanes only (simd_extract). An operand
;;;; that is not one of the region's vectors on the same channels (an input,
;;;; a parameter, a width-1 value, another node's channels in another order)
;;;; is packed into a vector, its pad lanes 0; one that does not change
;;;; within the loop is packed once before it. Every lane is the scalar
;;;; code's operations, in its order, so the result is bit-equal to the
;;;; :simd nil build's (the contract tests check it).
;;;;
;;;; A region with a delay line, a runtime loop or a local-feedback is such a
;;;; loop only when it is wide because of a vector at least 32 wide inside one
;;;; channel, as a saw's 32 samples to come are, not because it has many
;;;; channels (SIMD-REGION-P); else its channels are scalar code. In one that is, the
;;;; line, the loop (LOOP-LINES) or the local-feedback's line is the code it
;;;; is in any other region, channel by channel: what it reads is read from
;;;; the lanes, and its results are packed where a vector reads them.
;;;;
;;;; Every node's value is the local n<id>, except in UPDATE, which reads
;;;; parameters as s.p[index] and block values as s.n<id>. A node of width N
;;;; is N scalar computations, one per channel, its channel k named n<id>c<k>
;;;; (loop-ir.lisp); an operand of width 1 is used on every channel, and a
;;;; :pack or :chan operand is read as the channel of the node it names. A
;;;; :const node is the package-level constant $c<id>, read through a local
;;;; copy, so no emitted expression is an Odin constant expression: Odin would
;;;; fold it at compile time (and reject a division by a zero it computes).
;;;;
;;;; Integer types (types.lisp): a node of an integer type is a local, field
;;;; or vector of that type (i32, #simd[4]i32 as i32x4, ...); the header then
;;;; holds those helpers EMIT-INTEGER-HELPERS writes that the code calls
;;;; (division, remainders, shifts, conversion from f64, opaque_<type>). In
;;;; vectors, an integer operation or conversion is a vector operation or a
;;;; vector helper (VECTOR-INTEGER-EXPRESSION-CODE) with the scalar code's
;;;; result in every lane; only 64-bit division and remainders, and shifts by
;;;; a computed amount, are the scalar code's on each lane. An all-f64
;;;; synthdef emits the code it did before.
;;;;
;;;; In LOAD the copies, and the parameter defaults written into the image,
;;;; also go through opaque(), a volatile read, so that LLVM cannot fold an
;;;; init value at compile time either: it folds libm calls on constants
;;;; (sin, cos, ...) with the compiler's own libm, whose results can differ
;;;; in the last bit from the libm the synthdef links (seen on Linux, where
;;;; cos of a constant splay angle came out one ulp away from glibc's). Every
;;;; init value is then computed at run time by the linked libm, as the Lisp
;;;; references compute it.

;;; The expression-language operators (graph.lisp), as Odin expressions of
;;; their operand expressions. Parenthesised, so they nest anywhere.

(defun libm-function-of-op (op)
  "The libm function name an expression IR op calls, or NIL."
  (find op '(:floor :sqrt :sin :cos :tan :exp :log) :test #'eq))

(defun expression-code (op args)
  "The Odin expression of the expression-language IR op OP over the operand
expressions ARGS. (The libm functions are declared by EMIT-HEADER as m_<name>.)"
  (flet ((compare (odin-op)
           (format nil "(f64(1) if ~A ~A ~A else f64(0))" (first args) odin-op (second args))))
    (ecase op
      (:sample-rate "sr")
      ;; IEEE 754-2019 minimum/maximum, written out (see EMIT-HEADER).
      ((:min :max) (format nil "ieee_~(~A~)(~A, ~A)" op (first args) (second args)))
      (:abs (format nil "abs(~A)" (first args)))
      ((:floor :sqrt :sin :cos :tan :exp :log) (format nil "m_~(~A~)(~A)" op (first args)))
      (:< (compare "<")) (:<= (compare "<=")) (:> (compare ">")) (:>= (compare ">="))
      (:= (compare "==")) (:/= (compare "!="))
      ;; Where c is not 0 (NaN is not 0); both a and b are already computed.
      (:if (format nil "(~A if ~A != 0 else ~A)" (second args) (first args) (third args))))))

(defun lane-type (lanes)
  "The Odin type of LANES (2 or 4) f64 lanes, declared by EMIT-HEADER."
  (format nil "f64x~D" lanes))

(defun vector-expression-code (op args lanes)
  "The Odin expression of OP over the operand expressions ARGS, vectors of
LANES (2 or 4) f64 lanes, lane by lane the same operations as
EXPRESSION-CODE's. (The helpers are declared by EMIT-HEADER.)"
  (let ((type (lane-type lanes)))
    (flet ((compare (cmp)
             (format nil "intrinsics.simd_select(intrinsics.simd_lanes_~A(~A, ~A), ~A(1), ~A(0))"
                     cmp (first args) (second args) type type)))
      (ecase op
        ((:min :max) (format nil "ieee_~(~A~)~D(~A, ~A)" op lanes (first args) (second args)))
        (:abs (format nil "intrinsics.simd_abs(~A)" (first args)))
        ((:floor :sqrt :sin :cos :tan :exp :log) (format nil "m_~(~A~)~D(~A)" op lanes (first args)))
        (:< (compare "lt")) (:<= (compare "le")) (:> (compare "gt")) (:>= (compare "ge"))
        (:= (compare "eq")) (:/= (compare "ne"))
        (:if (format nil "intrinsics.simd_select(intrinsics.simd_lanes_ne(~A, ~A(0)), ~A, ~A)"
                     (first args) type (second args) (third args)))))))

(defun node-expression (op args &key lanes)
  "The Odin expression of the arithmetic or expression-language IR op OP
over the operand expressions ARGS: f64, or vectors of LANES f64 lanes when
LANES (2 or 4)."
  (case op
    (:neg (format nil "(-~A)" (first args)))
    ((:+ :- :* :/) (format nil "(~A ~A ~A)" (first args) (symbol-name op) (second args)))
    (t (if lanes (vector-expression-code op args lanes) (expression-code op args)))))

;;; Integer types (types.lisp). A node whose value or an operand is an
;;; integer is emitted with the helpers of EMIT-INTEGER-HELPERS, so that no
;;; division by 0 or -1, no shift by the width or more and no conversion of
;;; an out-of-range float reaches the hardware.

(defun integer-expression-code (op operands args element elements)
  "The scalar Odin expression of the IR node (OP . OPERANDS) of type
ELEMENT over the operand expressions ARGS, of types ELEMENTS, when the node
or an operand is an integer (types.lisp)."
  (let ((a (first args))
        (b (second args))
        (ty (element-odin-type element)))
    (ecase op
      ((:+ :- :*) (format nil "(~A ~A ~A)" a (symbol-name op) b))
      ;; 0 - a wraps: -MIN is MIN.
      (:neg (format nil "(0 - ~A)" a))
      (:abs (if (element-signed-p element) (format nil "(~A if ~A >= 0 else 0 - ~A)" a a a) a))
      (:/ (integer-helper-call "div" element nil a b))
      (:mod (integer-helper-call "mod" element nil a b))
      (:rem (integer-helper-call "rem" element nil a b))
      (:min (format nil "(~A if ~A < ~A else ~A)" a a b b))
      (:max (format nil "(~A if ~A > ~A else ~A)" a a b b))
      ((:< :<= :> :>= := :/= :if) (expression-code op args))
      (:logand (format nil "(~A & ~A)" a b))
      (:logior (format nil "(~A | ~A)" a b))
      (:logxor (format nil "(~A ~~ ~A)" a b))
      (:lognot (format nil "(~~~A)" a))
      ;; The count as an i64; an unsigned one first clamped to 64, so that
      ;; it stays positive.
      (:ash (let ((count (second elements)))
              (integer-helper-call "ash" element nil a
                                   (if (element-signed-p count)
                                       (format nil "i64_t(~A)" b)
                                       (format nil "i64_t(min(~A, ~A))" b (odin-integer 64 count))))))
      (:wrap-bits
       (let ((n (second operands))
             (bits (element-bits element)))
         (cond ((>= n bits) a)
               ((element-signed-p element)
                (format nil "((~A << ~D) >> ~D)" a (- bits n) (- bits n)))
               (t (format nil "(~A & ~A)" a (odin-integer (1- (ash 1 n)) element))))))
      (:convert
       (let ((from (first elements)))
         (cond ((eq from :f64) (integer-helper-call "cvt" element nil a))
               ((eq element :f64) (format nil "f64(~A)" a))
               ;; Signed to unsigned: through opaque_<type>, so that LLVM
               ;; sees no sign extension under the unsigned value. This
               ;; works around a bug in LLVM 20's SLP vectoriser (seen on
               ;; Linux with LLVM 20.1.8, Odin dev-2026-12; LLVM 22 on
               ;; macOS is fine): in SIMD code it rewrites four lanes of
               ;; uitofp(sext iN) as uitofp <4 x iN>, dropping the sign
               ;; extension of a signed value converted to a wider unsigned
               ;; type (i8 to u32 or u64, i16 to u64; also through a wider
               ;; signed type), so -1 converted to u64 gave 255. Odin's IR
               ;; is correct. Not reported upstream.
               ;; Still needed? After an Odin (so LLVM) upgrade, delete
               ;; this clause, so the conversion is the plain <type>_t(a)
               ;; below without opaque_<type>'s volatile load, and run the
               ;; tests int-signed-to-unsigned and
               ;; int-signed-to-unsigned-lanes (lisp/tests/types-tests.lisp)
               ;; on Linux. If both pass, the workaround can go; see
               ;; "Upgrading Odin" in the README.
               ((and (element-signed-p from) (not (element-signed-p element)))
                (integer-helper-call "opaque" element nil (format nil "~A_t(~A)" ty a)))
               ;; Through the alias <type>_t: the input locals i8, i16,
               ;; ... of SEGMENT would shadow the type's own name.
               (t (format nil "~A_t(~A)" ty a))))))))

(defun vector-integer-expression-code (op operands args element elements lanes shift)
  "INTEGER-EXPRESSION-CODE on vectors of LANES (2 or 4) lanes, or NIL when the
operation has no vector code: 64-bit /, mod and rem, and ash unless SHIFT, its
count when that is a literal, is given."
  (destructuring-bind (a &optional b c) args
    (let ((type (vector-type element lanes))
          (bits (element-bits element))
          (signed (element-signed-p element)))
      (labels ((choose (test yes no)
                 (format nil "intrinsics.simd_select(~A, ~A, ~A)" test yes no))
               (compare (cmp x y)
                 (format nil "intrinsics.simd_lanes_~A(~A, ~A)" cmp x y))
               (shifted (direction x n)
                 ;; By N, from 0 to the width less 1. Right is arithmetic for a
                 ;; signed type, logical for an unsigned one, as Odin's >>.
                 (format nil "intrinsics.simd_~A(~A, (#simd[~D]u~D)(~D))" direction x lanes bits n))
               (constant (n)
                 (format nil "~A(~D)" type n)))
        (ecase op
          ((:+ :- :* :logand :logior :logxor :lognot)
           (integer-expression-code op operands args element elements))
          (:neg (format nil "(~A - ~A)" (constant 0) a))
          (:abs (if signed
                    (choose (compare "ge" a (constant 0)) a (format nil "~A - ~A" (constant 0) a))
                    a))
          (:min (choose (compare "lt" a b) a b))
          (:max (choose (compare "gt" a b) a b))
          ;; The lanes compared are integers, the 1 or 0 is f64.
          ((:< :<= :> :>= := :/=) (vector-expression-code op args lanes))
          (:if (choose (compare "ne" a (format nil "~A(0)" (vector-type (first elements) lanes))) b c))
          ((:/ :mod :rem)
           (when (<= bits 32)
             (integer-helper-call (ecase op (:/ "div") (:mod "mod") (:rem "rem")) element lanes a b)))
          (:ash
           (cond ((null shift) nil)
                 ((>= shift bits) (constant 0))
                 ((>= shift 0) (shifted "shl" a shift))
                 ((> shift (- bits)) (shifted "shr" a (- shift)))
                 (signed (shifted "shr" a (1- bits)))
                 (t (constant 0))))
          (:wrap-bits
           (let ((n (second operands)))
             (cond ((>= n bits) a)
                   (signed (shifted "shr" (shifted "shl" a (- bits n)) (- bits n)))
                   (t (format nil "(~A & ~A)" a (constant (1- (ash 1 n))))))))
          ;; Signed to unsigned needs no opaque_<type> here: LLVM 20's bug is
          ;; in turning scalar code into vectors.
          (:convert (if (eq (first elements) :f64)
                        (integer-helper-call "cvt" element lanes a)
                        (format nil "(cast(~A)~A)" type a))))))))

(defun typed-expression (lir id args &key lanes)
  "The Odin expression of the computed node ID of LIR over the operand
expressions ARGS (one per NODE-OPERAND-IDS): f64, or vectors of LANES lanes
when LANES. An f64 node of f64 operands is NODE-EXPRESSION's. An integer
node is, on vectors, VECTOR-INTEGER-EXPRESSION-CODE's, or, where that has
none, its scalar expression on each lane (simd_extract); every lane is
exactly the scalar code's."
  (destructuring-bind (op &rest operands) (rest (loop-ir-node lir id))
    (let ((element (loop-ir-element lir id))
          (elements (mapcar (lambda (o) (loop-ir-element lir o)) (node-operand-ids op operands))))
      (cond ((and (eq element :f64) (every (lambda (e) (eq e :f64)) elements))
             (node-expression op args :lanes lanes))
            ((not lanes)
             (integer-expression-code op operands args element elements))
            ((vector-integer-expression-code
              op operands args element elements lanes
              (when (eq op :ash)
                (let ((count (loop-ir-node lir (second operands))))
                  (when (eq (second count) :const) (third count))))))
            (t
             (format nil "~A{~{~A~^, ~}}" (vector-type element lanes)
                     (loop for lane below lanes
                           collect (integer-expression-code
                                    op operands
                                    (mapcar (lambda (a) (format nil "intrinsics.simd_extract(~A, ~D)" a lane))
                                            args)
                                    element elements))))))))

(defun input-local (k)
  "SEGMENT's local for the samples of audio input K: i<k>, but in64 for input
64, because SEGMENT calls the type i64 by its name. It never does so with i8,
i16 and i32, which inputs 8, 16 and 32 hide (see EMIT-INTEGER-HELPERS)."
  (if (= k 64) "in64" (format nil "i~D" k)))

(defun time-node-lines (base op lanes)
  "The lines of the node BASE of OP, :sample-time or :node-elapsed, at sample i
or, with LANES (4), at the samples from i. SEGMENT declares time0, elapsed0 and
start_frac. Sums are of ints, as i is."
  (flet ((at-samples (from element)
           (let ((type (scalar-odin-type element)))
             (if lanes
                 (format nil "~A{~{~A(~A + i~@[ + ~D~])~^, ~}}" (vector-type element lanes)
                         (loop for lane below lanes append (list type from (and (plusp lane) lane))))
                 (format nil "~A(~A + i)" type from)))))
    (ecase op
      (:sample-time
       (list (format nil "~A := ~A" base (at-samples "time0" :i64))))
      (:node-elapsed
       (let ((type (and lanes (lane-type lanes))))
         (list (format nil "~A := ~A - ~:[start_frac~;~:*~A(start_frac)~]" base
                       (at-samples "elapsed0" :f64) type)
               (if lanes
                   (format nil "~A = intrinsics.simd_select(intrinsics.simd_lanes_gt(~A, ~A(0)), ~A, ~A(0))"
                           base base type base type)
                   (format nil "~A = ~A if ~A > 0 else 0" base base base))))))))

(defun scalar-node-lines (lir id k ref)
  "The per-sample lines of channel K of the :sample node ID, one sample at
index i, with operands (FUNCALL REF operand-id channel)."
  (destructuring-bind (op &rest operands) (rest (loop-ir-node lir id))
    (let ((base (channel-base lir id k)))
      (cond ((eq op :input) (list (format nil "~A := ~A[i]" base (input-local (first operands)))))
            ((member op '(:sample-time :node-elapsed)) (time-node-lines base op nil))
            ;; z1: the value kept from the last sample, then keep this one's.
            ((eq op :z1) (list (format nil "~A := ~A_prev" base base)
                               (format nil "~A_prev = ~A" base (funcall ref (first operands) k))))
            ;; fb: the variable is its form's value kept from the last
            ;; sample; the form stores its value there after every reader.
            ((eq op :fb-var) (list (format nil "~A := ~A_prev" base base)))
            ((eq op :fb) (list (format nil "~A := ~A" base (funcall ref (second operands) k))
                               (format nil "~A_prev = ~A" (channel-base lir (first operands) k) base)))
            ((loop-value-op-p op) (list (format nil "~A := ~A" base (loop-value-expression lir id k))))
            ((eq op :delay) (delay-node-lines base (first operands) (funcall ref (second operands) k)
                                              (funcall ref (third operands) k) (fourth operands)))
            ;; local-feedback: the line's sample at the chunk's position,
            ;; then this sample's value stored there (see EMIT-CHUNKED-REGION).
            ((eq op :lfb-var) (list (format nil "~A := ~A" base (feedback-line-place lir id k))))
            ((eq op :lfb) (list (format nil "~A := ~A" base (funcall ref (second operands) k))
                                (format nil "~A = ~A" (feedback-line-place lir (first operands) k) base)))
            (t (list (format nil "~A := ~A" base
                             (typed-expression lir id (mapcar (lambda (o) (funcall ref o k))
                                                              (node-operand-ids op operands))))))))))

(defun feedback-line-place (lir id k)
  "The place of the current sample in the line of channel K of the :lfb-var
node ID, in a chunk: <base>_buf[i + n<id>_q] (EMIT-CHUNKED-REGION)."
  (format nil "~A_buf[i + n~D_q]" (channel-base lir id k) id))

(defun vector-node-lines (lir id k ref)
  "The lines of channel K of the node ID of a :vector region on four
samples, from index i: f64x4 values, operands (FUNCALL REF operand-id
channel)."
  (destructuring-bind (op &rest operands) (rest (loop-ir-node lir id))
    (let ((base (channel-base lir id k)))
      (case op
        (:input
         (list (format nil "~A := intrinsics.unaligned_load((^f64x4)(&~A[i]))" base (input-local (first operands)))))
        ((:sample-time :node-elapsed) (time-node-lines base op 4))
        ;; local-feedback, in a chunk: four samples of the line, which no
        ;; sample of the chunk wrote, then the four values stored there.
        (:lfb-var
         (list (format nil "~A := intrinsics.unaligned_load((^f64x4)(&~A))" base
                       (feedback-line-place lir id k))))
        (:lfb
         (list (format nil "~A := ~A" base (funcall ref (second operands) k))
               (format nil "intrinsics.unaligned_store((^f64x4)(&~A), ~A)"
                       (feedback-line-place lir (first operands) k) base)))
        (t
         (list (format nil "~A := ~A" base
                       (typed-expression lir id (mapcar (lambda (o) (funcall ref o k))
                                                        (node-operand-ids op operands))
                                         :lanes 4))))))))

;;; Delay lines (delays.lisp). Each channel's line is in the state after the
;;; State struct, at sh.<base>_off samples, sh.<base>_len long (LOAD sets
;;; both from the sample rate, as state_size does with $delay_len); its write
;;; position is the state field <base>_pos. SEGMENT reads <base>_buf, _len
;;; and _dmax (the line's longest delay, length - 1 - extra) before its
;;; loops.

(defun delay-node-lines (base kind in time max)
  "The per-sample lines of the delay line BASE (a channel of a :delay node)
of KIND, on the input expression IN and the time expression TIME, MAX
seconds at most, in the order the reference computes them (delays.lisp)."
  (let ((lines (list (format nil "~A_p := int(~A_pos)" base base)
                     (format nil "~A_buf[~A_p] = ~A" base base in)
                     (format nil "~A_t := ~A" base time)
                     ;; NaN and negative times give 0.
                     (format nil "~A_t = ~A_t if ~A_t > 0 else 0" base base base)
                     (format nil "~A_t = ~A_t if ~A_t < ~A else ~A" base base base (odin-f64 max) (odin-f64 max))
                     (format nil "~A_d := ~A_t * sr" base base)
                     (format nil "~A_d = ~A_d if ~A_d < ~A_dmax else ~A_dmax" base base base base base)
                     (format nil "~A_n := int(~A_d)" base base)
                     (format nil "~A_r := ~A_p - ~A_n + (~A_len if ~A_p < ~A_n else 0)" base base base base base base))))
    (flet ((back (name from j)
             ;; The index J samples before index FROM.
             (format nil "~A_~A := ~A_~A - ~D + (~A_len if ~A_~A < ~D else 0)"
                     base name base from j base base from j)))
      (append
       lines
       (ecase kind
         (:n (list (format nil "~A := ~A_buf[~A_r]" base base base)))
         (:l (list (format nil "~A_f := ~A_d - f64(~A_n)" base base base)
                   (back "r1" "r" 1)
                   (format nil "~A_a := ~A_buf[~A_r]" base base base)
                   (format nil "~A := ~A_a + ~A_f * (~A_buf[~A_r1] - ~A_a)" base base base base base base)))
         (:c (list (format nil "~A_f := ~A_d - f64(~A_n)" base base base)
                   (format nil "~A_m := ~A_n - 1 if ~A_n > 0 else 0" base base base)
                   (format nil "~A_r0 := ~A_p - ~A_m + (~A_len if ~A_p < ~A_m else 0)"
                           base base base base base base)
                   (back "r2" "r" 1)
                   (back "r3" "r" 2)
                   (format nil "~A_y0 := ~A_buf[~A_r0]" base base base)
                   (format nil "~A_y1 := ~A_buf[~A_r]" base base base)
                   (format nil "~A_y2 := ~A_buf[~A_r2]" base base base)
                   (format nil "~A_y3 := ~A_buf[~A_r3]" base base base)
                   (format nil "~A_c1 := 0.5 * (~A_y2 - ~A_y0)" base base base)
                   (format nil "~A_c2 := ((~A_y0 - 2.5 * ~A_y1) + 2 * ~A_y2) - 0.5 * ~A_y3"
                           base base base base base)
                   (format nil "~A_c3 := 0.5 * (~A_y3 - ~A_y0) + 1.5 * (~A_y1 - ~A_y2)"
                           base base base base base)
                   (format nil "~A := ((~A_c3 * ~A_f + ~A_c2) * ~A_f + ~A_c1) * ~A_f + ~A_y1"
                           base base base base base base base base))))
       (list (format nil "~A_pos = i64(~A_p + 1 if ~A_p + 1 < ~A_len else 0)" base base base base))))))

;;; Runtime loops (loops.lisp; loop-ir.lisp). The node R that runs a loop
;;; is emitted, where its phase computes it (UPDATE or SEGMENT), as:
;;;
;;;   nR_n := clamp(int(count), 0, max)          the count, clamped at run time
;;;   nR_a<c> := T(0); nR_any<c> := false         per channel of a reduction
;;;   nR_len := 0                                 COLLECT's length
;;;   <carry> := <init>                           DO's carried state variables
;;;   nS_tab := [N]T{...}                         an :array-at's elements
;;;   nR_j := 0
;;;   for ; nR_j + 4 <= nR_n; nR_j += 4 {...}     four iterations in SIMD lanes
;;;   for ; nR_j < nR_n; nR_j += 1 {...}          the scalar tail (or every iteration)
;;;   <result>
;;;
;;; Each iteration computes the body's members in IR order (j is the index).
;;; A member reads its operands from the body (its local) or from outside
;;; (the phase's value, broadcast to the lanes in SIMD code); its state is
;;; element j of an array of the loop's maximum in the state (s.n<id>_prev).
;;; A reduction folds each lane's term into nR_a<c> in iteration order (the
;;; first term taken as it is, then op(acc, term)), so the SIMD build equals
;;; the scalar one bit for bit; nothing folded gives 0. COLLECT stores into
;;; s.nR_arr and its count into s.nR_len. A loop with carried state (DO)
;;; runs scalar, one iteration at a time; the carries are set together, at the
;;; end of each. The count is clamped here, always,
;;; so no iteration reads past the arrays. A SOLVE-NEWTON's loop is written by
;;; NEWTON-LINES instead.

(defun loop-simd-p (lir r)
  "True when the runtime loop that R runs is emitted with SIMD across
iterations: under *SIMD*, when its body carries no state from one
iteration to the next."
  (and *simd*
       (notany (lambda (m) (eq (second (loop-ir-node lir m)) :loop-carry))
               (loop-ir-loop-body lir (loop-run-loop (loop-ir-node lir r))))))

(defun scalar-odin-type (element)
  "The Odin type of one ELEMENT in emitted procs: f64, or the alias <t>_t of
an integer type (the input locals i8, ... shadow the types' names)."
  (if (eq element :f64) "f64" (format nil "~A_t" (element-odin-type element))))

(defun reduce-expression (op element acc term)
  "The Odin expression folding TERM into ACC by OP (:+, :max or :min) for
ELEMENT, as the expression ops compute it."
  (if (eq element :f64)
      (ecase op
        (:+ (format nil "(~A + ~A)" acc term))
        (:max (format nil "ieee_max(~A, ~A)" acc term))
        (:min (format nil "ieee_min(~A, ~A)" acc term)))
      (ecase op
        (:+ (format nil "(~A + ~A)" acc term))
        (:max (format nil "(~A if ~A > ~A else ~A)" acc acc term term))
        (:min (format nil "(~A if ~A < ~A else ~A)" acc acc term term)))))

(defun loop-value-expression (lir id k)
  "The Odin expression of channel K of the node ID that reads a runtime
loop's result: COLLECT's element (0 at or past its length), its length,
or, after the loop, a DO's carried variable or an element of a SOLVE-NEWTON's x."
  (destructuring-bind (op &rest operands) (rest (loop-ir-node lir id))
    (ecase op
      (:loop-elt (format nil "(s.n~D_arr[~D] if ~D < s.n~D_len else 0)"
                         (first operands) (second operands) (second operands) (first operands)))
      (:loop-len (format nil "s.n~D_len" (first operands)))
      (:loop-final (channel-base lir (first operands) k)))))

(defun newton-lines (lir r ref)
  "The lines of the SOLVE-NEWTON that node R runs (newton.lisp), REF as for
LOOP-LINES. Each channel in turn, x's elements being the carries' locals:

  <x> := <x0>
  for nR_j := 0; nR_j < max; nR_j += 1 {
    <what the steps are computed from, on this channel>
    nR_s<e> := <step>                          one per element of x
    nR_x<e> := <x> - nR_s<e>
    if !(abs(nR_x0) <= <the largest f64> && ...) {break}
    <x> = nR_x<e>
    if abs(nR_s0) < <tolerance> && ... {break}
  }"
  (let* ((node (loop-ir-node lir r))
         (l (loop-run-loop node))
         (carries (newton-carries node))
         (steps (newton-steps node))
         (name (format nil "n~D" r))
         (lines '()))
    (labels ((line (indent control &rest args)
               (push (format nil "~A~?" (make-string indent :initial-element #\Tab) control args) lines))
             (value (id k)
               (multiple-value-bind (id k) (resolve-channel lir id k)
                 (if (loop-ir-member-p lir id l) (channel-base lir id k) (funcall ref id k))))
             (every-element (letter control &rest args)
               (format nil "~{~A~^ && ~}"
                       (loop for e below (length steps)
                             collect (format nil "abs(~A_~A~D) ~?" name letter e control args)))))
      (dotimes (lane (loop-ir-width lir (first carries)))
        (dolist (c carries)
          (line 0 "~A := ~A" (channel-base lir c lane) (funcall ref (fourth (loop-ir-node lir c)) lane)))
        (line 0 "for ~A_j := 0; ~A_j < ~D; ~A_j += 1 {" name name (loop-ir-loop-max lir l) name)
        (loop for (id k) in (loop-lane (loop-ir-nodes lir) (loop-ir-members lir) l
                                       (lambda (id) (loop-ir-width lir id)) steps lane)
              for (op . operands) = (rest (loop-ir-node lir id))
              unless (eq op :loop-carry)
                do (line 1 "~A := ~A" (channel-base lir id k)
                         (typed-expression lir id (mapcar (lambda (o) (value o k)) (node-operand-ids op operands)))))
        (loop for step in steps
              for e from 0
              do (line 1 "~A_s~D := ~A" name e (value step lane)))
        (loop for c in carries
              for e from 0
              do (line 1 "~A_x~D := ~A - ~A_s~D" name e (channel-base lir c lane) name e))
        ;; False for a NaN too; so is it after a step that is infinite or NaN.
        (line 1 "if !(~A) {break}" (every-element "x" "<= ~A" (odin-f64 most-positive-double-float)))
        (loop for c in carries
              for e from 0
              do (line 1 "~A = ~A_x~D" (channel-base lir c lane) name e))
        (line 1 "if ~A {break}" (every-element "s" "< ~A" (funcall ref (fourth node) lane)))
        (line 0 "}")))
    (nreverse lines)))

(defun loop-lines (lir r ref assign)
  "The lines of the runtime loop that node R runs (see above). (FUNCALL REF
id k) is channel K of a node outside the loop, as the phase reads it;
(FUNCALL ASSIGN k expression) the line storing channel K of a reduction's
result."
  (when (eq (second (loop-ir-node lir r)) :loop-newton)
    (return-from loop-lines (newton-lines lir r ref)))
  (let* ((node (loop-ir-node lir r))
         (op (second node))
         (l (loop-run-loop node))
         (lnode (loop-ir-node lir l))
         (max (fourth lnode))
         (body (loop-ir-loop-body lir l))
         (simd (loop-simd-p lir r))
         (name (format nil "n~D" r))
         (lines '()))
    (labels ((line (indent control &rest args)
               (push (concatenate 'string (make-string indent :initial-element #\Tab)
                                  (apply #'format nil control args))
                     lines))
             (in-body-p (id) (loop-ir-member-p lir id l))
             (element (id) (loop-ir-element lir id))
             (sref (id k)
               (multiple-value-bind (rid rk) (resolve-channel lir id k)
                 (if (in-body-p rid) (channel-base lir rid rk) (funcall ref rid rk))))
             (vref (id k)
               (multiple-value-bind (rid rk) (resolve-channel lir id k)
                 (if (in-body-p rid)
                     (channel-base lir rid rk)
                     (format nil "~A(~A)" (vector-type (element rid) 4) (funcall ref rid rk)))))
             (lane (expr l) (format nil "intrinsics.simd_extract(~A, ~D)" expr l))
             (index (expr bound) (format nil "clamp(int(~A), 0, ~D)" expr (1- bound)))
             (state-ref (field vector)
               (if vector
                   (format nil "intrinsics.unaligned_load((^~A)(&s.~A[j]))" vector field)
                   (format nil "s.~A[j]" field)))
             (state-store (field vector value)
               (if vector
                   (format nil "intrinsics.unaligned_store((^~A)(&s.~A[j]), ~A)" vector field value)
                   (format nil "s.~A[j] = ~A" field value)))
             (member-lines (m vector)
               ;; Member M, one iteration (VECTOR: four, in lanes of that type).
               (destructuring-bind (mop &rest operands) (rest (loop-ir-node lir m))
                 (let* ((ref (if vector #'vref #'sref))
                        (vtype (and vector (vector-type (element m) 4))))
                   (flet ((each (fn)
                            (dotimes (k (loop-ir-width lir m))
                              (funcall fn k (channel-base lir m k)))))
                     (case mop
                       (:loop (line 1 (if vector
                                          "~A := i64x4{i64_t(j), i64_t(j + 1), i64_t(j + 2), i64_t(j + 3)}"
                                          "~A := i64_t(j)")
                                    (channel-base lir m 0)))
                       ((:pack :chan :loop-carry :loop-next)) ; STORE-LINES
                       (:fb-var (each (lambda (k base)
                                        (declare (ignore k))
                                        (line 1 "~A := ~A" base (state-ref (format nil "~A_prev" base) vtype)))))
                       (:z1 (each (lambda (k base)
                                    (line 1 "~A := ~A" base (state-ref (format nil "~A_prev" base) vtype))
                                    (line 1 "~A" (state-store (format nil "~A_prev" base) vtype
                                                              (funcall ref (first operands) k))))))
                       (:fb (each (lambda (k base)
                                    (line 1 "~A := ~A" base (funcall ref (second operands) k))
                                    (line 1 "~A" (state-store (format nil "~A_prev"
                                                                      (channel-base lir (first operands) k))
                                                              vtype base)))))
                       (:param-at
                        (let* ((pnode (loop-ir-node lir (first operands)))
                               (p (third pnode))
                               (pmax (nth 8 pnode)))
                          (line 1 "~A := ~A" (channel-base lir m 0)
                                (if vector
                                    (format nil "f64x4{~{s.a~D[~A]~^, ~}}"
                                            (loop for l below 4
                                                  append (list p (index (lane (vref (second operands) 0) l) pmax))))
                                    (format nil "s.a~D[~A]" p (index (sref (second operands) 0) pmax))))))
                       (:array-at
                        (let ((n (length (rest operands))))
                          (line 1 "~A := ~A" (channel-base lir m 0)
                                (if vector
                                    (format nil "~A{~{n~D_tab[~A]~^, ~}}" vtype
                                            (loop for l below 4
                                                  append (list m (index (lane (vref (first operands) 0) l) n))))
                                    (format nil "n~D_tab[~A]" m (index (sref (first operands) 0) n))))))
                       (t (each (lambda (k base)
                                  (line 1 "~A := ~A" base
                                        (typed-expression lir m (mapcar (lambda (o) (funcall ref o k))
                                                                        (node-operand-ids mop operands))
                                                          :lanes (and vector 4)))))))))))
             (store-lines ()
               ;; The carries take their next values, after everything else in the
               ;; iteration. One that is another carry's value is read before any is
               ;; stored: the variables change together.
               (let ((stores (loop for m in body
                                   for (nil mop carry value) = (loop-ir-node lir m)
                                   when (eq mop :loop-next)
                                     append (loop for k below (loop-ir-width lir m)
                                                  collect (list (channel-base lir carry k) (sref value k)
                                                                (carry-p value k))))))
                 (loop for store in stores
                       for (name value carried) = store
                       when (and carried (string/= name value))
                         do (let ((next (format nil "~A_next" name)))
                              (line 1 "~A := ~A" next value)
                              (setf (second store) next)))
                 (loop for (name value) in stores
                       do (line 1 "~A = ~A" name value))))
             (carry-p (id k)
               (let ((rid (resolve-channel lir id k)))
                 (and (in-body-p rid) (eq (second (loop-ir-node lir rid)) :loop-carry))))
             (fold-lines (term test vector)
               ;; The fold of one iteration's (or, VECTOR, four iterations')
               ;; term into the result, in iteration order.
               (dotimes (l (if vector 4 1))
                 (flet ((value (id k)
                          (if vector (lane (vref id k) l) (sref id k))))
                   (ecase op
                     (:loop-reduce
                      (let ((rop (third node)))
                        (dotimes (k (loop-ir-width lir r))
                          (let ((acc (format nil "~A_a~D" name k))
                                (any (format nil "~A_any~D" name k))
                                (e (value term k)))
                            (when test (line 1 "if ~A != 0 {" (value test k)))
                            (line (if test 2 1) "~A = (~A if ~A else ~A)"
                                  acc (reduce-expression rop (element r) acc e) any e)
                            (line (if test 2 1) "~A = true" any)
                            (when test (line 1 "}"))))))
                     (:loop-collect
                      (when test (line 1 "if ~A != 0 {" (value test 0)))
                      (line (if test 2 1) "s.~A_arr[~A_len] = ~A" name name (value term 0))
                      (line (if test 2 1) "~A_len += 1" name)
                      (when test (line 1 "}")))
                     (:loop-do))))))
      (destructuring-bind (term test) (ecase op
                                        (:loop-reduce (list (fourth (cdr node)) (fifth (cdr node))))
                                        (:loop-collect (list (fourth node) (fifth node)))
                                        (:loop-do (list nil nil)))
        (line 0 "~A_n := clamp(int(~A), 0, ~D)" name (funcall ref (third lnode) 0) max)
        (when (eq op :loop-reduce)
          (dotimes (k (loop-ir-width lir r))
            (line 0 "~A_a~D := ~A(0)" name k (scalar-odin-type (element r)))
            (line 0 "~A_any~D := false" name k)))
        (when (eq op :loop-collect)
          (line 0 "~A_len := 0" name))
        (dolist (m body)
          (let ((mnode (loop-ir-node lir m)))
            (case (second mnode)
              (:loop-carry
               (dotimes (k (loop-ir-width lir m))
                 (line 0 "~A := ~A" (channel-base lir m k) (funcall ref (fourth mnode) k))))
              (:array-at
               (line 0 "n~D_tab := [~D]~A{~{~A~^, ~}}" m (length (cdddr mnode))
                     (scalar-odin-type (element m))
                     (loop for e in (cdddr mnode) collect (funcall ref e 0)))))))
        (line 0 "~A_j := 0" name)
        (when simd
          (line 0 "#no_bounds_check for ; ~A_j + 4 <= ~A_n; ~A_j += 4 {" name name name)
          (line 1 "j := ~A_j" name)
          (dolist (m body) (member-lines m t))
          (fold-lines term test t)
          (line 0 "}"))
        (line 0 "#no_bounds_check for ; ~A_j < ~A_n; ~A_j += 1 {" name name name)
        (line 1 "j := ~A_j" name)
        (dolist (m body) (member-lines m nil))
        (store-lines)
        (fold-lines term test nil)
        (line 0 "}")
        (ecase op
          (:loop-reduce
           (dotimes (k (loop-ir-width lir r))
             (push (funcall assign k (format nil "~A_a~D" name k)) lines)))
          (:loop-collect
           (line 0 "s.~A_len = i64_t(~A_len)" name name))
          (:loop-do)))
      (nreverse lines))))

(defun scalar-lines (lir id ref)
  "The per-sample lines of the :sample node ID on every channel, REF as for
SCALAR-NODE-LINES: a runtime loop, once for all its channels, or the node's own."
  (if (loop-run-op-p (second (loop-ir-node lir id)))
      (loop-lines lir id ref (lambda (k value) (format nil "~A := ~A" (channel-base lir id k) value)))
      (loop for k below (loop-ir-width lir id) append (scalar-node-lines lir id k ref))))

;;; SIMD across channels (see the file comment).

(defun lane-groups (n)
  "The groups of channels of a width-N value (N >= 2) in a SIMD region, as
(start size lanes): channels START to START + SIZE - 1 in a vector of LANES
lanes, the last LANES - SIZE of them pad lanes; a group of 1 lane is scalar
code. One group of 2 lanes for N = 2, of 4 for N = 3 or 4; above, groups of
4, then 2, then 1 (5 = 4 + 1, 6 = 4 + 2, 7 = 4 + 2 + 1)."
  (check-type n (integer 2))
  (if (<= n 4)
      (list (list 0 n (if (= n 2) 2 4)))
      (loop with start = 0
            while (< start n)
            collect (let* ((left (- n start))
                           (size (cond ((>= left 4) 4) ((>= left 2) 2) (t 1))))
                      (prog1 (list start size size) (incf start size))))))

(defun vectorize-across-time-p ()
  "True when :vector regions are emitted vectorised across time."
  (and *simd* *vectorize-across-time* t))

(defconstant +simd-inner-width+ 32
  "SIMD-REGION-P's least width of a vector inside one channel: that of saw and pulse,
which were timed. Narrower code of the same kind was often slower than scalar code.")

(defun simd-region-p (region)
  "True when REGION is emitted with SIMD across channels. The one place that
decides it: a rule on what is in a region goes here. A region with a delay line, a
runtime loop or a local-feedback is only when it is wide because of a vector inside
one channel (:inner, FIND-REGIONS), at least 32 wide (+SIMD-INNER-WIDTH+), as a saw's
32 samples to come are, not because it has many channels: the line or the loop itself
is emitted as in any other region (SIMD-NODE-P), and carrying values between it and
the vectors costs more than a few channels gain. The output is the same bits either
way."
  (and *simd* (eq (region-kind region) :per-sample) (>= (getf region :width) 2)
       (or (and (getf region :inner) (>= (getf region :width) +simd-inner-width+))
           (not (or (getf region :delay) (getf region :loop) (getf region :chunks))))))

(defun simd-node-p (lir region id)
  "True when node ID of the SIMD region REGION is computed in vectors: it
has the region's width (an :input or a time value is one channel) and is not a
delay line or a local-feedback's, whose channels each read their own place in
memory, nor a runtime loop or a value read from its result, which are locals per
channel (LOOP-LINES)."
  (let ((op (second (loop-ir-node lir id))))
    (and (= (loop-ir-width lir id) (getf region :width))
         (not (member op '(:input :delay :lfb-var :lfb)))
         (not (loop-run-op-p op))
         (not (loop-value-op-p op)))))

(defun emit-lines (stream indent lines)
  (dolist (line lines)
    (dotimes (i indent) (write-char #\Tab stream))
    (write-line line stream)))

(defun substitute-prefix (template prefix)
  "TEMPLATE with each $ replaced by PREFIX: emitted package-level names are
written $name in the templates of EMIT-SYNTHDEF-BODY."
  (with-output-to-string (s)
    (loop for ch across template
          do (if (char= ch #\$) (write-string prefix s) (write-char ch s)))))

(defun merge-vector-libm-functions (lists)
  "The union of the VECTOR-LIBM-FUNCTIONS results LISTS, sorted as they are."
  (sort (remove-duplicates (reduce #'append lists) :test #'equal)
        (lambda (a b)
          (or (string< (first a) (first b))
              (and (string= (first a) (first b)) (< (second a) (second b)))))))

(defun vector-libm-functions (lir)
  "The libm functions the vectorised regions of the loop IR LIR call, on
vectors of how many lanes: ((name lanes) ...), sorted (see
MERGE-VECTOR-LIBM-FUNCTIONS). Four lanes in :vector and :chunked regions
when vectorising across time, the groups' lane counts in SIMD regions, and four
lanes in runtime loops run SIMD across iterations (LOOP-SIMD-P)."
  (merge-vector-libm-functions
   (cons
    (loop for r in (loop-ir-loop-runs lir)
          when (loop-simd-p lir r)
            append (loop for m in (loop-ir-loop-body lir (loop-run-loop (loop-ir-node lir r)))
                         for f = (libm-function-of-op (second (loop-ir-node lir m)))
                         when f collect (list (string-downcase (symbol-name f)) 4)))
   (loop for region in (loop-ir-regions lir)
         collect (flet ((libm (id)
                          (let ((f (libm-function-of-op (second (loop-ir-node lir id)))))
                            (and f (string-downcase (symbol-name f))))))
                   (cond ((and (vectorize-across-time-p) (member (region-kind region) '(:vector :chunked)))
                          (loop for id in (region-nodes region)
                                when (libm id) collect (list (libm id) 4)))
                         ((simd-region-p region)
                          (loop for id in (region-nodes region)
                                when (and (libm id) (simd-node-p lir region id))
                                  append (loop for (nil nil lanes) in (lane-groups (getf region :width))
                                               when (> lanes 1) collect (list (libm id) lanes))))))))))

(defun loop-ir-integer-elements (lir)
  "The integer element types of LIR's nodes (see IR-INTEGER-ELEMENTS)."
  (ir-integer-elements (loop-ir-types lir)))

(defun merge-integer-elements (lists)
  "The union of the integer element type lists LISTS, in the order of
*ELEMENT-TYPES*."
  (loop for (e) in *element-types*
        when (some (lambda (l) (member e l)) lists) collect e))

(defun emit-header (stream &key libm-functions vector-libm-functions integer-elements integer-helpers)
  "The package clause, the import and the libm declarations of LIBM-FUNCTIONS
(names, as LIBM-FUNCTIONS-USED gives them), the vector versions of
VECTOR-LIBM-FUNCTIONS (((name lanes) ...), as VECTOR-LIBM-FUNCTIONS gives
them), and the types of the integer types INTEGER-ELEMENTS and the helpers
INTEGER-HELPERS (EMIT-INTEGER-HELPERS; none for an all-f64 library)."
  (format stream "// Generated by the Nami Lisp compiler ~A. Do not edit.~%" *compiler-version*)
  (format stream "package synth~%~%")
  (format stream "import \"engine:abi\"~%import \"base:intrinsics\"~%~%")
  ;; Only libm, not core:math or core:c/libc: those packages cost about
  ;; 300 ms of build time. Foreign procs with the c convention are
  ;; callable from contextless procs.
  ;; min and max as IEEE 754-2019 minimum and maximum: NaN if either input
  ;; is NaN, -0 below +0, independent of argument order. Not Odin's builtin
  ;; min/max (LLVM minnum, which differs between arm64 and x86-64 on NaN and
  ;; signed zeros). Equal operands are the same value, or the two zeros: the
  ;; bitwise OR of two equal values is the one with the sign bit set (-0), the
  ;; AND the one without (+0). Otherwise a NaN: a + b is a NaN. Selects only,
  ;; so it vectorises.
  (format stream "ieee_min :: #force_inline proc \"contextless\" (a, b: f64) -> f64 {~%")
  (format stream "	return a if a < b else (b if b < a else (transmute(f64)(transmute(u64)a | transmute(u64)b) if a == b else a + b))~%}~%~%")
  (format stream "ieee_max :: #force_inline proc \"contextless\" (a, b: f64) -> f64 {~%")
  (format stream "	return a if a > b else (b if b > a else (transmute(f64)(transmute(u64)a & transmute(u64)b) if a == b else a + b))~%}~%~%")
  ;; opaque(x) is x, read back through a volatile load: the optimiser cannot
  ;; know its value, so nothing computed from it is folded (see the file
  ;; comment).
  (format stream "opaque :: #force_inline proc \"contextless\" (x: f64) -> f64 {~%")
  (format stream "	y := x~%	return intrinsics.volatile_load(&y)~%}~%~%")
  ;; Four samples of a channel, for :vector regions, and two or four
  ;; channels, for SIMD regions (see the file comment); ieee_min and
  ;; ieee_max on them: the same selects, lane by lane.
  (dolist (lanes '(4 2))
    (format stream "~A :: #simd[~D]f64~%~%" (lane-type lanes) lanes)
    (dolist (op '("min" "max"))
      (format stream "ieee_~A~D :: #force_inline proc \"contextless\" (a, b: ~A) -> ~A {~%"
              op lanes (lane-type lanes) (lane-type lanes))
      (format stream "	ties := intrinsics.simd_select(intrinsics.simd_lanes_eq(a, b), transmute(~A)(transmute(#simd[~D]u64)a ~A transmute(#simd[~D]u64)b), a + b)~%"
              (lane-type lanes) lanes (if (string= op "min") "|" "&") lanes)
      (format stream "	return intrinsics.simd_select(intrinsics.simd_lanes_~A(a, b), a, intrinsics.simd_select(intrinsics.simd_lanes_~A(b, a), b, ties))~%}~%~%"
              (if (string= op "min") "lt" "gt") (if (string= op "min") "lt" "gt"))))
  (emit-integer-helpers stream integer-elements integer-helpers)
  (when libm-functions
    (format stream "foreign import libm \"system:m\"~%~%")
    (format stream "@(default_calling_convention = \"c\")~%foreign libm {~%")
    (dolist (f libm-functions)
      (format stream "	@(link_name = \"~A\") m_~A :: proc(x: f64) -> f64 ---~%" f f))
    (format stream "}~%~%")
    ;; A libm function on 2 or 4 lanes: the scalar function on each lane,
    ;; so every lane gets exactly the scalar code's result.
    (loop for (f lanes) in vector-libm-functions
          do (format stream "m_~A~D :: #force_inline proc \"contextless\" (x: ~A) -> ~A {~%	y := x~%"
                     f lanes (lane-type lanes) (lane-type lanes))
             (dotimes (lane lanes)
               (format stream "	y = intrinsics.simd_replace(y, ~D, m_~A(intrinsics.simd_extract(x, ~D)))~%" lane f lane))
             (format stream "	return y~%}~%~%"))))

(defun simd-region-lines (lir region outputs local)
  "The code of the SIMD region REGION (see the file comment), as lists of lines
(values before body after): BEFORE its loop, the vectors packed once and the
state loaded; BODY, the sample at index i; AFTER the loop, the state stored.
OUTPUTS are its output channels, (channel node-id node-channel); (FUNCALL LOCAL
id k) is the scalar name of channel K of node ID outside the region."
  (let* ((width (getf region :width))
         (groups (lane-groups width))
         (nodes (region-nodes region))
         (simd (make-hash-table))       ; id -> T for the region's vector nodes
         (hoisted '())                  ; (name . literal), newest first
         (hoisted-names (make-hash-table :test 'equal)))
    (dolist (id nodes)
      (when (simd-node-p lir region id)
        (setf (gethash id simd) t)))
    (labels ((group-of (k)
               ;; (values group-index lane) of channel K of a vector node.
               (loop for (start size) in groups
                     for g from 0
                     when (< (- k start) size) return (values g (- k start))))
             (lanes (g) (third (nth g groups)))
             (vname (id g) (format nil "n~Dg~D" id g))
             (sref (id k)
               ;; Channel K of node ID as a scalar expression.
               (multiple-value-bind (id k) (resolve-channel lir id k)
                 (if (gethash id simd)
                     (multiple-value-bind (g lane) (group-of k)
                       (if (= (lanes g) 1)
                           (channel-base lir id k)
                           (format nil "intrinsics.simd_extract(~A, ~D)" (vname id g) lane)))
                     (funcall local id k))))
             (vref (id g)
               ;; Group G of the operand ID (width 1 or the region's) as a
               ;; vector: a vector node's own group, else packed, pad lanes 0.
               (destructuring-bind (start size lanes) (nth g groups)
                 (let ((channels (loop for l below size
                                       collect (multiple-value-list (resolve-channel lir id (+ start l))))))
                   (if (loop for (rid rk) in channels
                             for l from 0
                             always (and (eql rid (first (first channels)))
                                         (gethash rid simd)
                                         (= rk (+ start l))))
                       (vname (first (first channels)) g)
                       (let ((literal (format nil "~A{~{~A~^, ~}}" (vector-type (loop-ir-element lir id) lanes)
                                              (append (loop for (rid rk) in channels collect (sref rid rk))
                                                      (make-list (- lanes size) :initial-element "0")))))
                         (if (some (lambda (c) (eq (loop-ir-rate lir (first c)) :sample)) channels)
                             literal
                             ;; Constant within the loop: packed once before it.
                             (or (gethash literal hoisted-names)
                                 (let ((name (format nil "v~D" (hash-table-count hoisted-names))))
                                   (push (cons name literal) hoisted)
                                   (setf (gethash literal hoisted-names) name)))))))))
             (vector-lines (id g)
               ;; Group G of the vector node ID, one sample.
               (destructuring-bind (op &rest operands) (rest (loop-ir-node lir id))
                 (let ((v (vname id g)))
                   (case op
                     (:z1 (list (format nil "~A := ~A_prev" v v)
                                (format nil "~A_prev = ~A" v (vref (first operands) g))))
                     (:fb-var (list (format nil "~A := ~A_prev" v v)))
                     (:fb (assert (gethash (first operands) simd))
                      (list (format nil "~A := ~A" v (vref (second operands) g))
                            (format nil "~A_prev = ~A" (vname (first operands) g) v)))
                     (t (list (format nil "~A := ~A" v
                                      (typed-expression lir id (mapcar (lambda (o) (vref o g))
                                                                       (node-operand-ids op operands))
                                                        :lanes (lanes g))))))))))
      (let* ((body (append
                    (loop for id in nodes
                          append (if (gethash id simd)
                                     (loop for (start size lanes) in groups
                                           for g from 0
                                           append (if (= lanes 1)
                                                      (scalar-node-lines lir id start #'sref)
                                                      (vector-lines id g)))
                                     (scalar-lines lir id #'sref)))
                    (loop for (c id k) in outputs
                          collect (format nil "o~D[i] = ~A" c (sref id k)))))
             ;; The state: (load-line . store-lines) per variable. A delay
             ;; line's is its write positions, a local-feedback's its lines'.
             (state
               (loop for id in nodes
                     when (member (second (loop-ir-node lir id)) '(:z1 :fb-var :delay :lfb-var))
                       append (if (gethash id simd)
                                  (loop for (start size lanes) in groups
                                        for g from 0
                                        collect (if (= lanes 1)
                                                    (let ((f (format nil "~A_prev" (channel-base lir id start))))
                                                      (list (format nil "~A := s.~A" f f)
                                                            (format nil "s.~A = ~A" f f)))
                                                    (let ((v (format nil "~A_prev" (vname id g)))
                                                          (fields (loop for l below size
                                                                        collect (format nil "~A_prev"
                                                                                        (channel-base lir id (+ start l))))))
                                                      (cons (format nil "~A := ~A{~{s.~A~^, ~}~{, ~A~}}"
                                                                    v (vector-type (loop-ir-element lir id) lanes)
                                                                    fields
                                                                    (make-list (- lanes size) :initial-element "0"))
                                                            (loop for f in fields
                                                                  for l from 0
                                                                  collect (format nil "s.~A = intrinsics.simd_extract(~A, ~D)"
                                                                                  f v l))))))
                                  (loop for f in (node-state-fields lir id)
                                        collect (list (format nil "~A := s.~A" f f)
                                                      (format nil "s.~A = ~A" f f)))))))
        (values (append (loop for (name . literal) in (reverse hoisted)
                              collect (format nil "~A := ~A" name literal))
                        (mapcar #'first state))
                body
                (loop for entry in state append (rest entry)))))))

(defun emit-simd-region (stream lir region outputs local)
  "Writes the SIMD region REGION to STREAM, inside a block of SEGMENT, as one loop
over [from, to). OUTPUTS and LOCAL are SIMD-REGION-LINES's."
  (multiple-value-bind (before body after) (simd-region-lines lir region outputs local)
    (emit-lines stream 1 (list "{"))
    (emit-lines stream 2 before)
    (emit-lines stream 2 (list "for i in from ..< to {"))
    (emit-lines stream 3 body)
    (emit-lines stream 2 (list "}"))
    (emit-lines stream 2 after)
    (emit-lines stream 1 (list "}"))))

(defun emit-descriptor-table (stream descriptor-variables)
  "The exported synth_descriptors listing DESCRIPTOR-VARIABLES (names)."
  (format stream "descs := [~D]^abi.Synth_Desc{~{&~A~^, ~}}~%~%" (length descriptor-variables)
          descriptor-variables)
  (format stream "@(export)~%synth_descriptors :: proc \"c\" (count: ^int) -> [^]^abi.Synth_Desc {~%")
  (format stream "	count^ = len(descs)~%	return raw_data(descs[:])~%}~%~%"))

(defun emit-library (stream loop-irs write-bodies)
  "Writes the Odin source of a library holding the synthdefs of LOOP-IRS to
STREAM: the header, the bodies and the descriptor table. (FUNCALL
WRITE-BODIES s) writes the bodies (EMIT-SYNTHDEF-BODY) to the stream s and
returns the names of their descriptor variables, in order. It runs first,
since the header holds the integer helpers that the bodies call."
  (let* ((*integer-helpers* '())
         (descriptors '())
         (bodies (with-output-to-string (s)
                   (setf descriptors (funcall write-bodies s)))))
    (emit-header stream
                 :libm-functions (sort (remove-duplicates
                                        (loop for lir in loop-irs
                                              append (libm-functions-used (loop-ir-ir lir)))
                                        :test #'string=)
                                       #'string<)
                 :vector-libm-functions (merge-vector-libm-functions (mapcar #'vector-libm-functions loop-irs))
                 :integer-elements (merge-integer-elements (mapcar #'loop-ir-integer-elements loop-irs))
                 :integer-helpers *integer-helpers*)
    (write-string bodies stream)
    (emit-descriptor-table stream descriptors)))

(defun emit-synthdef (stream &key name loop-ir num-outputs hash block-size)
  "Writes the Odin source of a library holding synthdef NAME (a string),
whose LOOP-IR is LOWER-TO-LOOP-IR's, to STREAM. HASH is the 64-digit hex
content hash."
  (emit-library stream (list loop-ir)
                (lambda (s)
                  (list (emit-synthdef-body s :name name :loop-ir loop-ir :num-outputs num-outputs
                                              :hash hash :block-size block-size)))))

(defun param-state-ref (node)
  "Where the :param, :param-elt or :param-len NODE reads its value in the
state s: s.p[i], or array parameter i's s.a<i>[k] and s.a<i>_len."
  (ecase (second node)
    (:param (format nil "s.p[~D]" (third node)))
    (:param-elt (format nil "s.a~D[~D]" (third node) (fourth node)))
    (:param-len (format nil "s.a~D_len" (third node)))))

(defun emit-synthdef-body (stream &key name loop-ir num-outputs hash block-size (prefix ""))
  "Writes synthdef NAME's code from its LOOP-IR, package-level names
starting with PREFIX (a valid Odin identifier start, \"\" for a library of
one), and returns the name of its descriptor variable. HASH is the 64-digit
hex content hash. EMIT-LIBRARY writes the rest of a library."
  (let* ((lir loop-ir)
         (ir (loop-ir-ir lir))
         (rates (loop-ir-rates lir))
         (params (remove :param ir :key #'second :test-not #'eq))
         (consts (remove :const ir :key #'second :test-not #'eq))
         (outs (remove :out ir :key #'second :test-not #'eq))
         (inputs (remove :input ir :key #'second :test-not #'eq))
         (num-params (length params))
         ;; The array parameters, as (index max): their elements and length
         ;; are state fields a<index> and a<index>_len.
         (arrays (loop for p in params
                       when (eq (nth 7 p) :array) collect (list (third p) (nth 8 p))))
         (num-inputs (if inputs (1+ (reduce #'max inputs :key #'third)) 0))
         (ident (odin-identifier name))
         (update-steps (loop-ir-update-steps lir))
         ;; Channel K of node ID, as an operand.
         (local (lambda (id k)
                  (multiple-value-bind (id k) (resolve-channel lir id k)
                    (channel-base lir id k))))
         ;; UPDATE reads parameters and block values from the state.
         (update-ref (lambda (id k)
                       (multiple-value-bind (id k) (resolve-channel lir id k)
                         (let ((node (loop-ir-node lir id)))
                           (cond ((param-op-p (second node)) (param-state-ref node))
                                 ((eq (aref rates id) :block) (format nil "s.~A" (channel-base lir id k)))
                                 (t (channel-base lir id k)))))))
         (initial-values (loop-ir-state-initial-values lir))
         ;; The clamped parameters' bounds, ((index lo hi) ...).
         (clamped (loop for (nil op . operands) in ir
                        when (eq op :param-range) collect operands))
         ;; The other parameters whose default is held in its range, likewise.
         (held (loop for (nil op . operands) in ir
                     when (eq op :param-default) collect operands))
         (image-differs (or clamped held)) ; from the defaults, or may
         ;; The random generators' state words, ((field call word) ...).
         (seeded-fields (loop-ir-seeded-fields lir))
         (shared-fields (loop-ir-shared-fields lir))
         (state-fields (loop-ir-state-fields lir))
         ;; Delay lines (delays.lisp), ((base kind max) ...).
         (delay-lines (loop-ir-delay-lines lir))
         ;; local-feedback lines (delays.lisp), ((base id length) ...), a
         ;; :block one as long as the block.
         (feedback-lines (loop for (base id d) in (loop-ir-feedback-lines lir)
                               collect (list base id (if (eq d :block) block-size d))))
         (lines (or delay-lines feedback-lines))
         ;; The node's start, in the state (see the file comment).
         (elapsed (loop-ir-reads-op-p lir :node-elapsed)))
    (labels ((out (control &rest args)
               (apply #'format stream (substitute-prefix control prefix) args))
             (bound (id)
               (if (eq (aref rates id) :constant)
                   (format nil "$c~D" id)
                   (format nil "sh.~A" (first (node-channel-bases lir id)))))
             (default-bound (id)
               ;; For LOAD, which has an init value as a local.
               (if (eq (aref rates id) :constant)
                   (format nil "$c~D" id)
                   (first (node-channel-bases lir id))))
             (new-value (idx value)
               ;; What s.p[IDX], a scalar parameter, becomes when VALUE is sent.
               (if clamped (format nil "$clamp_param(sh, ~A, ~A, s.p[~A])" idx value idx) value))
             (reads-of (steps)
               (sort (remove-duplicates (loop for step in steps append (step-reads lir step))) #'<))
             (emit-constant-locals (ids &key opaque)
               ;; Local copies of the constants among IDS (see the file
               ;; comment), through opaque() when OPAQUE.
               (dolist (i ids)
                 (when (eq (aref rates i) :constant)
                   (let ((element (loop-ir-element lir i)))
                     (cond ((not opaque) (out "	n~D := $c~D~%" i i))
                           ((eq element :f64) (out "	n~D := opaque($c~D)~%" i i))
                           (t (out "	n~D := ~A~%" i
                                   (integer-helper-call "opaque" element nil (format nil "~Ac~D" prefix i)))))))))
             (emit-step (step ref indent)
               ;; A LOAD or UPDATE step: its lines on every channel, with
               ;; operands (FUNCALL REF id channel).
               (destructuring-bind (kind id) step
                 (let* ((node (loop-ir-node lir id))
                        (assign (if (eq (aref rates id) :block) "=" ":=")))
                   (ecase kind
                     (:value
                      (if (loop-run-op-p (second node))
                          ;; A runtime loop, once for all its channels.
                          (emit-lines stream indent
                                      (loop-lines lir id ref
                                                  (lambda (k value)
                                                    (format nil "~A ~A ~A" (funcall ref id k) assign value))))
                          (dotimes (k (loop-ir-width lir id))
                            (emit-lines stream indent
                                        (list (format nil "~A ~A ~A" (funcall ref id k) assign
                                                      (if (loop-value-op-p (second node))
                                                          (loop-value-expression lir id k)
                                                          (typed-expression
                                                           lir id
                                                           (mapcar (lambda (o) (funcall ref o k))
                                                                   (node-operand-ids (second node) (cddr node))))))))))))))))
      (out "// Synthdef ~A, block size ~D, hash ~A.~%" (odin-string-literal name) block-size hash)
      (out "$BLOCK_SIZE :: ~D~%$NUM_PARAMS :: ~D~%$NUM_IN :: ~D~%$NUM_OUT :: ~D~%~%"
           block-size num-params num-inputs num-outputs)
      (when delay-lines
        (out "$DELAY_MAX_SAMPLES :: ~D // the most samples a delay line holds (2^22, 32 MB)~%"
             +max-delay-line-samples+)
        (out "$DELAY_K :: ~D.0 // the oversampling factor of a delay line's length~%~%"
             +delay-oversampling+))

      ;; Constants
      (dolist (c consts)
        (out "$c~D :: ~A // ~S~%" (first c)
             (if (fourth c) (odin-integer (third c) (fourth c)) (odin-f64 (third c)))
             (third c)))
      (when consts (out "~%"))

      ;; Tables
      (out "@(rodata)~%$params := [$NUM_PARAMS]abi.Param_Desc{~%")
      (dolist (p params)
        ;; Kind and max_length are written only when not 0 (PARAM_F64, no
        ;; array), so an f64 parameter's entry reads as it did in ABI v2.
        (destructuring-bind (index pname default
                             &optional (min sb-ext:double-float-negative-infinity)
                               (max sb-ext:double-float-positive-infinity)
                               (kind :f64) max-length element defaults)
            (cddr p)
          (declare (ignore index element defaults))
          (out "	{name = ~A, default_value = ~A, min = ~A, max = ~A~@[, kind = abi.~A~]~@[, max_length = ~D~]},~%"
               (odin-string-literal pname) (odin-f64 default) (odin-f64 min) (odin-f64 max)
               (ecase kind
                 (:f64 nil) (:int "PARAM_INT") (:bool "PARAM_BOOL") (:enum "PARAM_ENUM")
                 (:array "PARAM_ARRAY"))
               max-length)))
      (out "}~%~%@(rodata)~%$out_ports := [~D]abi.Port_Desc{~%" (length outs))
      (dolist (o outs)
        (out "	{channels = ~D, bus_param = -1, bus = ~D, mode = abi.PORT_SUM},~%"
             (reduce #'+ (cdddr o) :key (lambda (id) (loop-ir-width lir id))) (third o)))
      (out "}~%~%")

      ;; State and shared data
      (out "$State :: struct #align(64) {~%	p: [$NUM_PARAMS]f64,~%")
      (loop for (index max) in arrays
            do (out "	a~D: [~D]f64, // array parameter ~D: its elements (0 past its length)~%	a~D_len: i64,~%"
                    index max index index))
      (dolist (f state-fields) (out "	~A: ~A,~%" f (element-odin-type (loop-ir-field-element lir f))))
      (loop for (f type) in (loop-ir-loop-fields lir) do (out "	~A: ~A,~%" f type))
      (when elapsed
        (out "	start_sample: i64, // the node's start, set in its first process call~%")
        (out "	start_frac: f64,~%	start_set: bool,~%"))
      ;; Layout rule: the image is Shared's first field, at offset 0, so the
      ;; harness (ah_state_equals_image) finds it at the start of shared.
      (out "}~%~%$Shared :: struct {~%	image: $State, // the initial state; first, at offset 0~%	sample_rate: f64,~%")
      (dolist (f shared-fields) (out "	~A: ~A,~%" f (element-odin-type (loop-ir-field-element lir f))))
      (when lines
        ;; Each line's offset and length in samples, after the State (a
        ;; local-feedback line's length is a constant).
        (out "	delay_total: int, // the delay lines' samples, after the State~%")
        (loop for (base) in delay-lines do (out "	~A_off: int,~%	~A_len: int,~%" base base))
        (loop for (base) in feedback-lines do (out "	~A_off: int,~%" base)))
      (out "}~%~%")

      ;; Descriptor
      (out "~A_desc := abi.Synth_Desc {~%" ident)
      (out "	struct_size   = size_of(abi.Synth_Desc),~%")
      (out "	abi_version   = abi.SYNTH_ABI_VERSION,~%")
      (out "	name          = ~A,~%" (odin-string-literal name))
      (out "	hash          = {~{0x~A~^, ~}},~%"
           (loop for i below 64 by 2 collect (subseq hash i (+ i 2))))
      (out "	cpu_features  = 0,~%")
      (out "	state_size    = $state_size,~%")
      (out "	state_align   = align_of($State),~%")
      (out "	num_params    = $NUM_PARAMS,~%")
      (out "	params        = ~A,~%" (if params (substitute-prefix "raw_data($params[:])" prefix) "nil"))
      (out "	num_in        = $NUM_IN,~%")
      (out "	num_out       = $NUM_OUT,~%")
      (out "	num_out_ports = len($out_ports),~%")
      (out "	out_ports     = ~A,~%" (if outs (substitute-prefix "raw_data($out_ports[:])" prefix) "nil"))
      (out "	shared_size   = $shared_size,~%")
      (out "	load          = $load,~%")
      (out "	prepare       = $prepare,~%")
      (out "	start         = $start,~%")
      (out "	process       = $process,~%")
      (out "	reset         = $reset,~%")
      (out "	image_size    = size_of($State),~%") ; without the delay lines, which follow the State
      (out "}~%~%")
      ;; Lifecycle
      (cond
        (lines
         ;; The delay lines follow the State: 8 bytes a sample.
         (when delay-lines
           (out "// A delay line's length in samples at sample rate sr: ceil(max_seconds * sr * k) + 1 + extra,~%")
           (out "// at most $DELAY_MAX_SAMPLES (see lisp/src/compiler/delays.lisp).~%")
           (out "$delay_len :: proc \"contextless\" (max_seconds, sr: f64, extra: int) -> int {~%")
           (out "	x := max_seconds * sr * $DELAY_K~%")
           (out "	if !(x < f64($DELAY_MAX_SAMPLES)) {return $DELAY_MAX_SAMPLES}~%")
           (out "	n := int(x) if x > 0 else 0~%")
           (out "	if f64(n) < x {n += 1}~%")
           (out "	return min(n + 1 + extra, $DELAY_MAX_SAMPLES)~%")
           (out "}~%~%"))
         (out "$delay_total :: proc \"contextless\" (sr: f64) -> int {~%")
         (out "	return ~{~A~^ + ~}~%"
              (append
               (loop for (nil kind max) in delay-lines
                     collect (format nil "~Adelay_len(~A, sr, ~D)" prefix (odin-f64 max) (delay-extra kind)))
               ;; A local-feedback line: its delay in samples.
               (loop for (nil nil length) in feedback-lines collect (format nil "~D" length))))
         (out "}~%~%")
         (out "$state_size :: proc \"c\" (sample_rate: f64) -> int {return size_of($State) + 8 * $delay_total(sample_rate)}~%"))
        (t
         (out "$state_size :: proc \"c\" (sample_rate: f64) -> int {return size_of($State)}~%")))
      (out "$shared_size :: proc \"c\" (sample_rate: f64) -> int {return size_of($Shared)}~%~%")

      ;; LOAD: init values, once, into Shared; then the initial state image.
      ;; (The loader zeroes Shared, so every image field not written here is 0.)
      (out "$load :: proc \"c\" (shared: rawptr, env: ^abi.Load_Env) {~%")
      (out "	sh := (^$Shared)(shared)~%")
      (out "	sr := env.sample_rate~%")
      (out "	sh.sample_rate = sr~%")
      (when lines
        (out "	delay_off := 0~%")
        (loop for (base kind max) in delay-lines
              do (out "	sh.~A_off = delay_off~%" base)
                 (out "	sh.~A_len = $delay_len(~A, sr, ~D)~%" base (odin-f64 max) (delay-extra kind))
                 (out "	delay_off += sh.~A_len~%" base))
        (loop for (base nil length) in feedback-lines
              do (out "	sh.~A_off = delay_off~%" base)
                 (out "	delay_off += ~D~%" length))
        (out "	sh.delay_total = delay_off~%"))
      (emit-constant-locals (sort (remove-duplicates
                                   (append (reads-of (loop-ir-load lir))
                                           (mapcar #'second initial-values)
                                           (loop for id in (loop-ir-checks lir)
                                                 append (resolved-reads lir (node-inputs (loop-ir-node lir id))))))
                                  #'<)
                            :opaque t)
      (dolist (step (loop-ir-load lir)) (emit-step step local 1))
      (dolist (f shared-fields) (out "	sh.~A = ~A~%" f f))
      (when params
        (out "	for i in 0 ..< $NUM_PARAMS {sh.image.p[i] = opaque($params[i].default_value)}~%"))
      (when clamped
        ;; At this rate a default may be outside a range that follows it.
        (out "	for i in 0 ..< $NUM_PARAMS {sh.image.p[i] = $clamp_param(sh, i, sh.image.p[i], sh.image.p[i])}~%"))
      (loop for (index lo hi) in held
            do (out (format nil "	sh.image.p[~~D] = ieee_min(ieee_max(sh.image.p[~~:*~~D], ~A), ~A)~~%"
                            (default-bound lo) (default-bound hi))
                    index))
      ;; An array parameter's default: its elements and length.
      (loop for p in params
            when (eq (nth 7 p) :array)
              do (let ((index (third p))
                       (defaults (nth 10 p)))
                   (loop for x in defaults
                         for k from 0
                         do (out "	sh.image.a~D[~D] = opaque(~A)~%" index k (odin-f64 x)))
                   (out "	sh.image.a~D_len = ~D~%" index (length defaults))))
      (loop for (f id k length) in initial-values
            do (if length
                   (out "	for j in 0 ..< ~D {sh.image.~A[j] = ~A}~%" length f (channel-base lir id k))
                   (out "	sh.image.~A = ~A~%" f (channel-base lir id k))))
      (out "	$update(&sh.image, sh, -1)~%")
      (dolist (check (loop-ir-checks lir))
        (destructuring-bind (test control &rest args) (cddr (loop-ir-node lir check))
          (let ((value (funcall local test 0)))
            (out "	if ~A == 0 || ~A != ~A { // 0 or NaN~%" value value value))
          (out "		env.failed = true~%")
          (out "		env.check_control = ~A~%" (odin-string-literal control))
          (out "		env.num_check_args = ~D~%" (length args))
          (loop for arg in args
                for i from 0
                do (out "		env.check_args[~D] = ~A~%" i (funcall local arg 0)))
          (out "		return~%	}~%")))
      (out "}~%~%")

      (if lines
          ;; The image, then the delay lines cleared.
          (dolist (proc '("prepare" "reset"))
            (out "$~A :: proc \"c\" (state: rawptr, shared: rawptr) {~%" proc)
            (out "	sh := (^$Shared)(shared)~%")
            (out "	(^$State)(state)^ = sh.image~%")
            (out "	lines := ([^]f64)(rawptr(uintptr(state) + uintptr(size_of($State))))~%")
            (out "	for j in 0 ..< sh.delay_total {lines[j] = 0}~%")
            (out "}~%~%"))
          (progn
            (out "$prepare :: proc \"c\" (state: rawptr, shared: rawptr) {~%	(^$State)(state)^ = (^$Shared)(shared).image~%}~%~%")
            (out "$reset :: proc \"c\" (state: rawptr, shared: rawptr) {~%	(^$State)(state)^ = (^$Shared)(shared).image~%}~%~%")))
      ;; START: the state is the image (PREPARE or RESET ran first).
      (out "$start :: proc \"c\" (state: rawptr, shared: rawptr, args: ^abi.Start_Args) {~%")
      (cond
        ((and params (null arrays))
         ;; Every parameter is a scalar: one value each (a count other than
         ;; 1 is refused by the engine), at index i of values.
         (out "	s := (^$State)(state)~%")
         (when image-differs (out "	sh := (^$Shared)(shared)~%"))
         (out "	if args != nil {~%")
         (out "		for i in 0 ..< args.count {~%")
         (out (format nil "			if idx := int(args.indices[i]); idx < $NUM_PARAMS {s.p[idx] = ~A}~~%"
                      (new-value "idx" "args.values[i]")))
         (out "		}~%")
         (out "		for i in 0 ..< $NUM_PARAMS {~%")
         (if image-differs
             ;; The image's value: LOAD may have clamped the default.
             (out "			if transmute(u64)s.p[i] != transmute(u64)sh.image.p[i] {$update(s, sh, i)}~%")
             (out "			if transmute(u64)s.p[i] != transmute(u64)$params[i].default_value {$update(s, (^$Shared)(shared), i)}~%"))
         (out "		}~%")
         (out "	}~%"))
        (params
         ;; Parameter i has counts[i] values, back to back in values; a
         ;; host whose Start_Args has no counts (struct_size) sends one each.
         (out "	s := (^$State)(state)~%")
         (out "	sh := (^$Shared)(shared)~%")
         (out "	if args != nil {~%")
         (out "		counts: [^]u16 = nil~%")
         (out "		if int(args.struct_size) >= int(offset_of(abi.Start_Args, counts)) + size_of(rawptr) {counts = args.counts}~%")
         (out "		at := 0~%")
         (out "		for i in 0 ..< args.count {~%")
         (out "			n := int(counts[i]) if counts != nil else 1~%")
         (out "			$set_param(s, ~@[~A, ~]int(args.indices[i]), args.values[at:], n)~%" (and clamped "sh"))
         (out "			at += n~%")
         (out "		}~%")
         (out "		for i in 0 ..< $NUM_PARAMS {~%")
         (out (if image-differs
                  "			if transmute(u64)s.p[i] != transmute(u64)sh.image.p[i] {$update(s, sh, i)}~%"
                  "			if transmute(u64)s.p[i] != transmute(u64)$params[i].default_value {$update(s, sh, i)}~%"))
         (out "		}~%")
         (loop for (index max) in arrays
               do (out "		if s.a~D_len != sh.image.a~D_len || transmute([~D]u64)s.a~D != transmute([~D]u64)sh.image.a~D {$update(s, sh, ~D)}~%"
                       index index max index max index index))
         (out "	}~%")))
      (when seeded-fields
        ;; The random calls' generators: call k's from the node's seed + k.
        ;; A host whose Start_Args has no seed (struct_size) gives 0.
        (out "	r := (^$State)(state)~%")
        (out "	seed: u64 = 0~%")
        (out "	if args != nil && int(args.struct_size) >= int(offset_of(abi.Start_Args, seed)) + size_of(u64) {seed = args.seed}~%")
        (loop for (f call word) in seeded-fields
              do (out "	r.~A = $rng_seed(seed + ~D, ~D)~%" f call word)))
      (out "}~%~%")
      (when seeded-fields
        (out "// Output j + 1 of splitmix64 (Sebastiano Vigna, public domain) started at x.~%")
        (out "$rng_seed :: proc \"contextless\" (x, j: u64) -> u64 {~%")
        (out "	z := x + (j + 1) * 0x9E3779B97F4A7C15~%")
        (out "	z = (z ~~ (z >> 30)) * 0xBF58476D1CE4E5B9~%")
        (out "	z = (z ~~ (z >> 27)) * 0x94D049BB133111EB~%")
        (out "	return z ~~ (z >> 31)~%")
        (out "}~%~%"))
      (when clamped
        (out "// What parameter i becomes when v is sent: v held in its range, or current when v is NaN.~%")
        (out "$clamp_param :: proc \"contextless\" (sh: ^$Shared, i: int, v, current: f64) -> f64 {~%")
        (out "	lo, hi: f64~%")
        (out "	switch i {~%")
        (loop for (index lo hi) in clamped
              do (out (format nil "	case ~~D: lo, hi = ~A, ~A~~%" (bound lo) (bound hi)) index))
        (out "	case: return v~%")
        (out "	}~%")
        (out "	if v != v {return current}~%")
        (out "	return lo if v < lo else (hi if v > hi else v)~%")
        (out "}~%~%"))
      (when arrays
        ;; Sets parameter idx from n values: an array takes up to its max,
        ;; the rest of its elements 0; a scalar takes exactly one.
        (out "$set_param :: #force_inline proc \"contextless\" (s: ^$State, ~@[~A, ~]idx: int, v: [^]f64, n: int) {~%"
             (and clamped (substitute-prefix "sh: ^$Shared" prefix)))
        (out "	switch idx {~%")
        (loop for (index max) in arrays
              do (out "	case ~D:~%" index)
                 (out "		m := min(n, ~D)~%" max)
                 (out "		for k in 0 ..< m {s.a~D[k] = v[k]}~%" index)
                 (out "		for k in m ..< ~D {s.a~D[k] = 0}~%" max index)
                 (out "		s.a~D_len = i64(m)~%" index))
        (out "	case:~%")
        (out (format nil "		if idx < $NUM_PARAMS && n == 1 {s.p[idx] = ~A}~~%" (new-value "idx" "v[0]")))
        (out "	}~%")
        (out "}~%~%"))

      ;; UPDATE: block values, held in the state.
      (out "// Recomputes what depends on parameter `changed` (-1: everything).~%")
      (out "$update :: proc \"contextless\" (s: ^$State, sh: ^$Shared, changed: int) {~%")
      (let ((reads (reads-of update-steps)))
        (emit-constant-locals reads)
        (dolist (i reads)
          (when (eq (aref rates i) :init)
            (dolist (f (node-channel-bases lir i)) (out "	~A := sh.~A~%" f f)))))
      (loop for (deps steps) in (loop-ir-update lir)
            do (out "	if changed < 0~{ || changed == ~D~} {~%" deps)
               (dolist (step steps)
                 (emit-step step update-ref 2))
               (out "	}~%"))
      (out "}~%~%")

      ;; SEGMENT: one fused loop per region over [from, to).
      (out "$segment :: #force_inline proc \"contextless\" (s: ^$State, sh: ^$Shared, ctx: ^abi.Process_Ctx, from, to: int) {~%")
      (out "	sr := sh.sample_rate~%")
      (loop for c below num-outputs
            do (out "	o~D := ctx.outputs[~D]~%" c c))
      (dolist (k (sort (mapcar #'third inputs) #'<))
        (out "	~A := ctx.inputs[~D]~%" (input-local k) k))
      ;; The sample counter and the node's elapsed samples at frame 0.
      (when (loop-ir-reads-op-p lir :sample-time)
        (out "	time0 := int(ctx.sample_time)~%"))
      (when elapsed
        (out "	elapsed0 := int(ctx.sample_time - s.start_sample)~%")
        (out "	start_frac := s.start_frac~%"))
      ;; Values from the slower phases, read by the loops.
      (dolist (i (sort (loop-ir-segment-reads lir) #'<))
        (let ((node (loop-ir-node lir i)))
          (ecase (aref rates i)
            (:constant (out "	n~D := $c~D~%" i i))
            (:init (dolist (f (node-channel-bases lir i)) (out "	~A := sh.~A~%" f f)))
            (:block (if (param-op-p (second node))
                        (out "	n~D := ~A~%" i (param-state-ref node))
                        (dolist (f (node-channel-bases lir i)) (out "	~A := s.~A~%" f f))))
            (:sample))))
      ;; Each delay line: its samples, length and longest delay.
      (loop for (base kind) in delay-lines
            do (out "	~A_buf := ([^]f64)(rawptr(uintptr(s) + uintptr(size_of($State) + 8 * sh.~A_off)))~%"
                    base base)
               (out "	~A_len := sh.~A_len~%" base base)
               (out "	~A_dmax := f64(~A_len - ~D)~%" base base (1+ (delay-extra kind))))
      ;; Each local-feedback line: its samples.
      (loop for (base) in feedback-lines
            do (out "	~A_buf := ([^]f64)(rawptr(uintptr(s) + uintptr(size_of($State) + 8 * sh.~A_off)))~%"
                    base base))
      (let* ((regions (loop-ir-regions lir))
             ;; Each output channel as (channel node-id node-channel), the
             ;; node the one a phase computes (through :pack and :chan).
             (out-channels (let ((channel -1))
                             (loop for o in outs
                                   append (loop for src in (cdddr o)
                                                append (loop for k below (loop-ir-width lir src)
                                                             collect (multiple-value-bind (id k)
                                                                         (resolve-channel lir src k)
                                                                       (list (incf channel) id k)))))))
             (region-of (make-hash-table)))
        (loop for region in regions
              do (dolist (id (region-nodes region)) (setf (gethash id region-of) region)))
        (labels ((region-outputs (region)
                   (remove-if-not (lambda (oc) (eq (gethash (second oc) region-of) region)) out-channels))
                 (vector-region-lines (region)
                   ;; REGION's nodes and outputs, four samples at a time, as
                   ;; (values lines outer). A slower-rate operand is read as
                   ;; b_<base>, broadcast before the loop; OUTER lists them,
                   ;; (base . element), most recently first.
                   (let* ((outer '())
                          (vref (lambda (id k)
                                  (multiple-value-bind (id k) (resolve-channel lir id k)
                                    (let ((base (channel-base lir id k)))
                                      (if (eq (aref rates id) :sample)
                                          base
                                          (progn (pushnew (cons base (loop-ir-element lir id)) outer
                                                          :test #'equal)
                                                 (format nil "b_~A" base))))))))
                     (values (append (loop for id in (region-nodes region)
                                           append (loop for k below (loop-ir-width lir id)
                                                        append (vector-node-lines lir id k vref)))
                                     (loop for (c id k) in (region-outputs region)
                                           collect (format nil "intrinsics.unaligned_store((^f64x4)(&o~D[i]), ~A)"
                                                           c (channel-base lir id k))))
                             outer)))
                 (emit-scalar-loop (region indent header)
                   ;; HEADER, then REGION's nodes and outputs, one sample at a time.
                   (emit-lines stream indent (list header))
                   (dolist (id (region-nodes region))
                     (emit-lines stream (1+ indent) (scalar-lines lir id local)))
                   (loop for (c id k) in (region-outputs region)
                         do (emit-lines stream (1+ indent)
                                        (list (format nil "o~D[i] = ~A" c (channel-base lir id k)))))
                   (emit-lines stream indent (list "}")))
                 (emit-chunked-region (region state)
                   ;; A region with local-feedback lines (delays.lisp), its
                   ;; STATE fields loaded before and stored after. It runs
                   ;; in chunks from i to e, e at most d - p samples on (d
                   ;; and p each line's length and position), so that no
                   ;; sample of a chunk reads a line's sample written in
                   ;; it; line l's sample for i is <base>_buf[i + n<l>_q].
                   ;; Within a chunk, a :chunked region runs four samples
                   ;; at a time (when vectorising across time), then one at
                   ;; a time; any other region one at a time, on vectors
                   ;; across its channels when it is a SIMD region.
                   (let* ((vars (remove-if-not (lambda (id) (eq (second (loop-ir-node lir id)) :lfb-var))
                                               (region-nodes region)))
                          (vector (and (vectorize-across-time-p) (eq (region-kind region) :chunked)))
                          (outer '())
                          (vector-lines
                            (and vector
                                 (multiple-value-bind (lines o) (vector-region-lines region)
                                   (setf outer o)
                                   lines)))
                          (length-of (lambda (id)
                                       (third (find id feedback-lines :key #'second))))
                          (simd (simd-region-p region))
                          (before (append (loop for f in state collect (format nil "~A := s.~A" f f))
                                          (loop for (base . element) in (reverse outer)
                                                collect (format nil "b_~A := ~A(~A)" base
                                                                (vector-type element 4) base))))
                          (body '())
                          (after (loop for f in state collect (format nil "s.~A = ~A" f f))))
                     (when simd
                       (setf (values before body after)
                             (simd-region-lines lir region (region-outputs region) local)))
                     (out "	{~%")
                     (emit-lines stream 2 before)
                     (out "		i := from~%")
                     (out "		for i < to {~%")
                     (out "			e := to~%")
                     (dolist (l vars)
                       (out "			e = min(e, i + (~D - int(n~D_pos)))~%" (funcall length-of l) l))
                     (dolist (l vars)
                       (out "			n~D_q := int(n~D_pos) - i~%" l l))
                     (when vector
                       (out "			for ; i + 4 <= e; i += 4 {~%")
                       (emit-lines stream 4 vector-lines)
                       (out "			}~%"))
                     (cond (simd (emit-lines stream 3 (list "for ; i < e; i += 1 {"))
                                 (emit-lines stream 4 body)
                                 (emit-lines stream 3 (list "}")))
                           (t (emit-scalar-loop region 3 "for ; i < e; i += 1 {")))
                     (dolist (l vars)
                       (out "			n~D_pos = i64(i + n~D_q)~%" l l)
                       (out "			if n~D_pos == ~D {n~D_pos = 0}~%" l (funcall length-of l) l))
                     (out "		}~%")
                     (emit-lines stream 2 after)
                     (out "	}~%"))))
          (dolist (region regions)
            (let ((state (loop for id in (region-nodes region) append (node-state-fields lir id))))
              (cond
                ((getf region :chunks)
                 (emit-chunked-region region state))
                ((simd-region-p region)
                 (emit-simd-region stream lir region (region-outputs region) local))
                ((and (vectorize-across-time-p) (eq (region-kind region) :vector))
                  ;; Prologue, four samples at a time from a multiple of 4, epilogue.
                  (multiple-value-bind (vector-lines outer) (vector-region-lines region)
                    (out "	{~%")
                    (loop for (base . element) in (reverse outer)
                          do (out "		b_~A := ~A(~A)~%" base (vector-type element 4) base))
                    (out "		i := from~%")
                    (out "		head := min(to, (from + 3) &~~ 3)~%")
                    (emit-scalar-loop region 2 "for ; i < head; i += 1 {")
                    (out "		for ; i + 4 <= to; i += 4 {~%")
                    (emit-lines stream 3 vector-lines)
                    (out "		}~%")
                    (emit-scalar-loop region 2 "for ; i < to; i += 1 {")
                    (out "	}~%")))
                (t
                 (dolist (f state) (out "	~A := s.~A~%" f f))
                 (emit-scalar-loop region 1 "for i in from ..< to {")
                 (dolist (f state) (out "	s.~A = ~A~%" f f))))))
          ;; Outputs of values computed outside SEGMENT.
          (let ((rest (remove-if (lambda (oc) (gethash (second oc) region-of)) out-channels)))
            (when rest
              (out "	for i in from ..< to {~%")
              (loop for (c id k) in rest
                    do (out "		o~D[i] = ~A~%" c (funcall local id k)))
              (out "	}~%")))))
      (out "}~%~%")

      ;; PROCESS: segments between parameter events.
      (out "$process :: proc \"c\" (state: rawptr, shared: rawptr, ctx: ^abi.Process_Ctx) {~%")
      (out "	s := (^$State)(state)~%")
      (out "	sh := (^$Shared)(shared)~%")
      (when elapsed
        (out "	if !s.start_set { // the node's first call: ctx has its exact start~%")
        (out "		s.start_sample = ctx.sample_time + i64(ctx.start)~%")
        (out "		s.start_frac = ctx.start_frac~%")
        (out "		s.start_set = true~%")
        (out "	}~%"))
      (out "	end := ctx.start + ctx.frames~%")
      (out "	pos := ctx.start~%")
      (when params
        (out "	ev := ctx.events~%")
        (out "	for _ in 0 ..< ctx.num_events {~%")
        (out "		h := (^abi.Event_Header)(ev)~%")
        ;; An EVENT_PARAM's values follow its Param_Event (count of them).
        (out "		pe := (^abi.Param_Event)(ev)~%")
        (if arrays
            (out "		if h.type == abi.EVENT_PARAM && int(h.port) < $NUM_PARAMS {~%")
            (out "		if h.type == abi.EVENT_PARAM && int(h.port) < $NUM_PARAMS && pe.count == 1 {~%"))
        (out "			off := clamp(int(h.offset), pos, end)~%")
        (out "			$segment(s, sh, ctx, pos, off)~%")
        (out "			pos = off~%")
        (if arrays
            (out "			$set_param(s, ~@[~A, ~]int(h.port), abi.param_event_values(pe), int(pe.count))~%"
                 (and clamped "sh"))
            (out (format nil "			s.p[h.port] = ~A~~%" (new-value "int(h.port)" "abi.param_event_values(pe)[0]"))))
        (out "			$update(s, sh, int(h.port))~%")
        (out "		}~%")
        (out "		ev = ev[h.size:]~%")
        (out "	}~%"))
      (out "	$segment(s, sh, ctx, pos, end)~%")
      (out "}~%~%"))
    (format nil "~A_desc" ident)))
