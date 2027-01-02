(in-package #:nami-engine/measure-tests)

;;;; LOOP in the synth language (lisp/src/compiler/loops.lisp; docs/spec.md,
;;;; "Arrays and loops"; plan 3b D5): the subset, constant counts as
;;;; multichannel expansion (SIMD across channels), runtime counts as a real
;;;; loop clamped to its maximum at run time (SIMD across iterations, a
;;;; scalar tail), COLLECT and ACROSS, DO with state and state arrays, and
;;;; the compile errors. Outputs are checked bit for bit against Lisp
;;;; references, SIMD builds against scalar builds.

(defun loop-nan () (sb-kernel:make-double-float #x7FF80000 0))

(defun loop-compile-message (params body)
  "The message of the SYNTH-COMPILE-ERROR compiling PARAMS and BODY, or NIL."
  (handler-case (progn (nami::define-synthdef 'loop-bad params body) nil)
    (nami:synth-compile-error (c) (nami:synth-compile-error-message c))))

(defun ref-sin-osc ()
  "A fresh sin-osc reference: a function of the frequency at one sample."
  (let ((phase 0d0))
    (lambda (freq)
      (let ((y (sin (* (* 2d0 pi) phase))))
        (setf phase (+ phase (/ freq 48000d0)))
        (setf phase (- phase (ffloor phase)))
        y))))

(defun ref-harmonics (frames f count-at &key (max 32) (divide t))
  "The output of (loop for i below n :max MAX sum (/ (sin-osc (* f (+ i 1))) (+ i
1))) over FRAMES samples, the clamped count at sample n being (FUNCALL
COUNT-AT n): harmonic k's oscillator advances only on the samples where it
runs. The sum starts with the first term; an empty sum is 0. Without DIVIDE,
the terms are the oscillators themselves."
  (let ((oscs (loop repeat max collect (ref-sin-osc)))
        (out (make-array frames :element-type 'double-float)))
    (dotimes (n frames out)
      (let ((acc nil))
        (loop for k below (funcall count-at n)
              for osc in oscs
              do (let* ((m (coerce (1+ k) 'double-float))
                        (y (funcall osc (* f m)))
                        (term (if divide (/ y m) y)))
                   (setf acc (if acc (+ acc term) term))))
        (setf (aref out n) (or acc 0d0))))))

(defun clamp-count (x max)
  "The count X (an f64 parameter value) clamps to: truncated toward zero,
NaN 0, then clamped to [0, MAX]."
  (if (sb-ext:float-nan-p x)
      0
      (max 0 (min max (if (>= (abs x) 1d18) (if (plusp x) max 0) (truncate x))))))

;;; A constant count is multichannel expansion: one node of width 8, SIMD
;;; across channels, bit for bit the hand-written sum.

(define-test loop-constant
  (at::with-scratch-synthdef-cache (cache)
    (nami::define-synthdef 'loop-c '((f 220))
      '((out 0 (loop for i below 8 sum (sin-osc (* f (+ i 1)))))))
    (nami::define-synthdef 'loop-h '((f 220))
      `((out 0 (+ ,@(loop for k from 1 to 8 collect `(sin-osc (* f ,k)))))))
    (true (find-if (lambda (r) (and (eq (getf r :kind) :per-sample) (= (getf r :width) 8)))
                   (nami:synthdef-regions 'loop-c))
          "no SIMD region of width 8: ~S" (nami:synthdef-regions 'loop-c))
    (dolist (simd '(t nil))
      (let ((got (first (am:run-synthdef 'loop-c :frames 3000 :simd simd)))
            (want (first (am:run-synthdef 'loop-h :frames 3000 :simd simd))))
        (false (first-mismatch got want) "~:[scalar~;SIMD~]" simd)
        (false (first-mismatch got (ref-harmonics 3000 220d0 (constantly 8) :divide nil)))))
    ;; maximize, minimize and FROM ... TO, a left fold of max and min.
    (nami::define-synthdef 'loop-c2 '((f 3))
      '((out 0 (list (loop for i from 1 to 4 maximize (* f (- 2 i)))
                     (loop for i from -2 below 2 minimize (* f i i))
                     (loop for i below 0 sum f)
                     (loop for i below 3 sum 2)))))
    (is equal '(3d0 0d0 0d0 6d0)
        (mapcar (lambda (v) (aref v 0)) (am:run-synthdef 'loop-c2 :frames 1)))
    ;; WHEN: the terms whose test is true, folded in order; none gives 0.
    (nami::define-synthdef 'loop-c3 '((f 1))
      '((out 0 (list (loop for i below 6 when (> i 2) sum (* f i))
                     (loop for i below 6 when (> i 9) maximize (* f i))
                     (loop for i below 6 when (< i 3) minimize (- f i))))))
    (is equal '(12d0 0d0 -1d0)
        (mapcar (lambda (v) (aref v 0)) (am:run-synthdef 'loop-c3 :frames 1)))))

;;; A body whose per-iteration value is wider than one channel unrolls one
;;; iteration at a time: the same result as each iteration computed alone.

(define-test loop-constant-wide
  (at::with-scratch-synthdef-cache (cache)
    (nami::define-synthdef 'loop-w '((f 2))
      '((out 0 (loop for i from 1 to 3 sum (* (list f (* 2 f)) i)))))
    (is equal '(12d0 24d0) (mapcar (lambda (v) (aref v 0)) (am:run-synthdef 'loop-w :frames 1)))))

;;; A constant count computes each iteration on its own, also where the body asks for
;;; the width of a loop variable, or of a value computed from one: 1, never the count.

(defparameter *loop-width-cases*
  ;; (loop value), COUNT standing for the count, 3.
  '(((loop for i below count sum (lw-width i)) 3)
    ((loop for i from 1 to count sum (* i (lw-width (* f i)))) 6)
    ((loop for i below count sum (length i)) 3)
    ((loop for i below count maximize (length (* f i))) 1)
    ((loop for i below count minimize (+ i (length i))) 1)
    ((loop for i below count sum (if (= (length i) 1) i 100)) 3)
    ((loop for i below count sum (* f (if (= (length (+ i f)) 1) 1 100))) 6)
    ((loop for i below count sum (lw-branch i)) 3)
    ((loop for i below count when (= (lw-width i) 1) sum (+ i 1)) 6)
    ((loop for i below count when (> i 0) sum (lw-width i)) 2)
    ((loop for x across #(5 6 7) for i below count sum (* x (lw-width x))) 18)
    ((mix (channels (loop for i below count collect (+ i (lw-width i))))) 6)
    ;; Through another ugen, beside state, in a LET and under a nested constant count.
    ((loop for i below count sum (lw-outer i)) 3)
    ((loop for i below count sum (+ (* 0 (onepole (* f i) 500)) (lw-width i))) 3)
    ((loop for i below count sum (let ((w (lw-width i))) (* w (+ i 1)))) 6)
    ((loop for i below count sum (loop for j below 2 sum (+ (lw-width i) (lw-width j)))) 12)
    ;; A ugen that reads no input gives one channel in each iteration.
    ((loop for i below count sum (lw-const i)) 15)
    ;; DO's WHEN test, one channel in each iteration.
    ((loop for i below count sum (lw-do i)) 8)))

(define-test loop-variable-width
  (at::with-scratch-synthdef-cache (cache)
    (unwind-protect
         (progn
           (nami::register-ugen 'lw-width '((xs :expand nil)) '((f64 (length xs))))
           (nami::register-ugen 'lw-const '(x) '(5))
           (nami::register-ugen 'lw-branch '((xs :expand nil)) '((if (> (length xs) 1) (* 100 (mix xs)) (+ xs 0))))
           (nami::register-ugen 'lw-outer '((xs :expand nil)) '((* 1 (lw-width (+ xs 1)))))
           (nami::register-ugen 'lw-do '((xs :expand nil))
                                '((state (s 0)) (loop for j below 4 when (> xs 0) do (setf s (+ s 1))) s))
           (loop for (form) in *loop-width-cases*
                 do (true (null (loop-compile-message '((f 2)) `((out 0 ,(subst 3 'count form))))) "~S" form))
           (nami::define-synthdef 'loop-lw '((f 2))
             `((out 0 (list ,@(loop for (form) in *loop-width-cases* collect (subst 3 'count form))))))
           (dolist (simd '(t nil))
             (loop for v in (am:run-synthdef 'loop-lw :frames 1 :simd simd)
                   for (form value) in *loop-width-cases*
                   do (is = value (aref v 0) "~S ~:[scalar~;SIMD~]" form simd))))
      (dolist (name '("LW-WIDTH" "LW-CONST" "LW-BRANCH" "LW-OUTER" "LW-DO"))
        (remhash name nami::*ugens*)))))

;;; A body that asks for no width is still compiled once, one node of N channels per
;;; operation, also when it holds a constant loop or a ugen whose input doesn't expand.

(define-test loop-constant-expands
  (at::with-scratch-synthdef-cache (cache)
    (unwind-protect
         (progn
           (nami::register-ugen 'lw-gain '((xs :expand nil)) '((* 1/2 xs)))
           (nami::register-ugen 'lw-chord '((xs :expand nil))
                                '((* xs (loop for j below 3 sum (sin-osc (* 100 (+ j 1)))))))
           (flet ((widths (body)
                    (nami::define-synthdef 'loop-le '((f 220)) `((out 0 ,body)))
                    (mapcar (lambda (r) (getf r :width)) (nami:synthdef-regions 'loop-le))))
             (is equal '(8) (widths '(loop for i below 8 sum (sin-osc (* f (+ i 1))))))
             (is equal '(8) (widths '(loop for i below 8 sum (lw-gain (sin-osc (* f (+ i 1)))))))
             (is equal '(4) (widths '(loop for i below 4
                                           sum (loop for j below 3 sum (sin-osc (* f (+ i j 1)))))))
             ;; A ugen with a constant loop of its own, compiled for this width here.
             (is equal '(4) (widths '(loop for i below 4
                                           sum (+ (lw-chord (sin-osc (* f (+ i 1))))
                                                  (loop for j below 3 sum (sin-osc (* f (+ i j 1))))))))))
      (remhash "LW-GAIN" nami::*ugens*)
      (remhash "LW-CHORD" nami::*ugens*))))

;;; What a nest of constant loops costs to compile: each level tries its body
;;; (for all its iterations, and for one alone) and then compiles it as the trial
;;; did, so a level adds two compiles of what is inside it and does not multiply
;;; them.

(defun nest-compiles (depth)
  "How many times the innermost body of DEPTH constant loops is compiled, and the
widths of the synthdef's regions."
  (let ((term `(sin-osc (* f (+ ,(nth (1- depth) '(i j k l m)) 1))))
        (original #'nami::compile-test-and-term)
        (compiles 0))
    (labels ((nest (vars)
               (destructuring-bind (v &rest inner) vars
                 `(loop for ,v below 4 sum ,(if inner `(* (+ ,v 1) ,(nest inner)) term)))))
      (unwind-protect
           (progn
             (setf (fdefinition 'nami::compile-test-and-term)
                   (lambda (graph spec)
                     (when (eq (first (nami::loop-spec-forms spec)) term) (incf compiles))
                     (funcall original graph spec)))
             (nami::define-synthdef 'loop-nest '((f 220))
               `((out 0 ,(nest (subseq '(i j k l m) 0 depth))))))
        (setf (fdefinition 'nami::compile-test-and-term) original)))
    (values compiles (mapcar (lambda (r) (getf r :width)) (nami:synthdef-regions 'loop-nest)))))

(define-test loop-nest-compiles
  (at::with-scratch-synthdef-cache (cache)
    (is equal '(3 5 7 9 11) (loop for depth from 1 to 5 collect (nest-compiles depth)))
    (is equal '(4) (nth-value 1 (nest-compiles 5)) "every level still compiles its body once")))

;;; A runtime count: clamped at run time to [0, max] (NaN 0), state per
;;; iteration sized to the maximum, SIMD across iterations equal to scalar.

(defun define-loop-runtime (width)
  (let ((fs (loop for c from 1 to width collect (intern (format nil "F~D" c) :nami-engine/measure-tests))))
    (nami::define-synthdef 'loop-r
      `(,@(loop for f in fs for c from 1 collect (list f (* c 110))) (nharm 4))
      `((out 0 (loop for i below nharm :max 32
                     sum (/ (sin-osc (* ,(if (= width 1) (first fs) `(list ,@fs)) (+ i 1)))
                            (+ i 1))))))))

(define-test loop-runtime
  (at::with-scratch-synthdef-cache (cache)
    (define-loop-runtime 1)
    (true (search "[32]f64" (at::emitted-source 'loop-r)) "per-iteration state sized to the maximum")
    (dolist (n (list 0d0 1d0 7d0 32d0 40d0 -3d0 (loop-nan) 7.9d0))
      (let ((want (ref-harmonics 2000 110d0 (constantly (clamp-count n 32)))))
        (dolist (simd '(t nil))
          (let ((got (first (am:run-synthdef 'loop-r :frames 2000 :simd simd :args (list :nharm n)))))
            (false (first-mismatch got want) "nharm ~A ~:[scalar~;SIMD~]" n simd)))))
    ;; From 4 to 9 at sample 1000: the new count from that sample on.
    (let ((want (ref-harmonics 2000 110d0 (lambda (i) (if (< i 1000) 4 9)))))
      (dolist (simd '(t nil))
        (let ((got (first (am:run-synthdef 'loop-r :frames 2000 :simd simd :args '(:nharm 4)
                                                     :events '((1000 :nharm 9))))))
          (false (first-mismatch got want) "set-param at 1000 ~:[scalar~;SIMD~]" simd))))
    ;; Widths 1, 2 and 3: SIMD equals scalar, and each channel its reference.
    (dolist (width '(1 2 3))
      (define-loop-runtime width)
      (let ((simd (am:run-synthdef 'loop-r :frames 1500 :args '(:nharm 13)))
            (scalar (am:run-synthdef 'loop-r :frames 1500 :simd nil :args '(:nharm 13))))
        (is = width (length simd))
        (loop for s in simd
              for c in scalar
              for k from 1
              do (false (first-mismatch s c) "width ~D channel ~D: SIMD /= scalar" width k)
                 (false (first-mismatch s (ref-harmonics 1500 (* k 110d0) (constantly 13)))
                        "width ~D channel ~D: reference" width k))))))

;;; SIMD across channels beside a runtime loop (CHECK-SIMD-RULE and CHECK-SIMD-EXACT,
;;; measure-tests.lisp): the loop is emitted as in any other region, reading a
;;; channel's value from its lane, and its result is packed where a vector reads it.

(define-test loop-region-simd
  ;; SOLVE-NEWTON's loop, which is not SIMD across its iterations, so that the scalar
  ;; source is all of the :simd nil build's.
  (check-simd-rule :loop '(solve-newton (lambda (x) (- (+ x (exp x)) v)) 0))
  ;; A sum is, in either region: 4 terms at a time.
  (loop for (vectors value) in '((nil (lpf (list (%input 0) (%input 1)) 900)) (t (saw (list 110 220))))
        do (nami::define-synthdef 'loop-beside '((n 4))
             `((out 0 (let ((v ,value)) (+ v (loop for i below n :max 8 sum (/ v (+ 1 (f64 i)))))))) :internal t)
           (true (search "_j + 4 <= " (segment-text 'loop-beside t)))
           (is eq vectors (and (vector-state-p 'loop-beside) t))))

(define-test loop-simd-exact
  (with-inside-ugens
    (with-narrow-simd
      (eval '(nami:defugen loop-test-cascade (in b (stages :expand nil))
              ;; A DO loop that carries state.
              (state (z #(0 0 0 0 0 0)) (y 0))
              (setf y in)
              (loop for i below stages :max 6
                    do (setf y (+ (* (- 1 b) y) (* b (aref z i)))) (setf (aref z i) y))
              y))
      (eval '(nami:defugen loop-test-clipper (u)
              ;; A diode clipper: my-clipper of docs/guides/writing-ugens.md, without its drive.
              (let* ((vt 0.04568d0)
                     (k (* 2200 2.52d-9))
                     (q (/ (abs u) (* 2 k)))
                     (start (* (select (< u 0) -1 1)
                               (min (abs u) (* vt (log (+ q (sqrt (+ (* q q) 1)))))))))
                (solve-newton (lambda (v) (+ (- v u) (* k (- (exp (/ v vt)) (exp (- (/ v vt)))))))
                              start))))
      (eval '(nami:defugen loop-test-held (u)
              ;; The start is the last solution, held in state.
              (state (last 0))
              (setf last (solve-newton (lambda (v) (- (+ v (exp v)) u)) (max -4 (min 4 last))))
              last))
      (eval '(nami:defugen loop-test-pair (u)
              ;; Two unknowns.
              (dot (solve-newton (lambda (v)
                                   (let ((a (aref v 0)) (b (aref v 1)))
                                     (vec (- (+ (* a a) (* b b)) (+ 1 (abs u))) (- a (* 2 b)))))
                                 (vec 2 0.6d0))
                   (vec 1 10))))
      (labels ((cases (params bodies)
                 (loop for w in '(2 3 4 5 7 8)
                       append (loop for (what body) in bodies
                                    for i from 0
                                    ;; :KS, a factor per channel.
                                    for ks = `(list ,@(loop for k below w collect (/ (+ 3 (* 2 k)) 7)))
                                    collect (list (define-inside-ugen (numbered-name (if params 'loop-simd 'newton-simd) w i)
                                                    w (subst ks :ks body) params)
                                                  w what))))
               (check-counts (cases)
                 ;; Counts of 0, 1, the maximum, one more than the lanes, above the maximum, and
                 ;; changed by events off the multiples of 4.
                 (check-simd-exact cases (inputs)
                                   :runs '((:args (:n 0)) (:args (:n 1)) (:args (:n 6)) (:args (:n 5)) (:args (:n 9))
                                           (:args (:n 2) :events ((101 :n 6) (330 :n 1)) :start-offset 181/4))))
               (inputs () (loop for seed from 1 to 8 collect (noise-input 600 seed))))
        ;; In a cache that isn't WITH-NARROW-SIMD's, so by the normal rule.
        (at::with-scratch-synthdef-cache (cache)
          (check-counts
           (saw-and-pulse-cases 'loop-simd-saw '(+ v (loop for i below n :max 6 sum (/ v (+ 1 (f64 i)))))
                                '((n 6)))))
        (check-counts
         (cases '((n 6))
                '(("a sum of each channel's terms, its result on that channel"
                   (let ((v (onepole x 900)))
                     (onepole (* v (+ 1 (loop for i below n :max 6 sum (/ v (+ 1 (f64 i)))))) 700)))
                  ("a sum fed back to the channel its terms read"
                   (fb (y) (+ x (* 1/8 (loop for i below n :max 6 sum (/ y (+ 1 (f64 i))))))))
                  ("a sum with state per iteration"
                   (+ (onepole x 900) (loop for i below n :max 6 sum (* 1/9 (sin-osc (* 300 :ks (+ 1 (f64 i))))))))
                  ("maximize when"
                   (let ((v (onepole x 900)))
                     (+ v (onepole (loop for i below n :max 6 when (> (* v (+ 1 (f64 i))) 1/50)
                                         maximize (* v (+ 1 (f64 i))))
                                   700))))
                  ("one collect for all channels"
                   (let ((c (loop for i below n :max 6 collect (sin-osc (* 100 (+ 1 (f64 i)))))))
                     (onepole (* :ks x (+ 1 (aref c 0) (aref c 2) (f64 (length c)))) 700)))
                  ("do, carrying state" (onepole (+ x (loop-test-cascade (onepole x 900) (* 1/9 :ks) n)) 700))
                  ("an integer sum"
                   (onepole (+ x (* 1/900 (f64 (loop for i below n :max 6
                                                     sum (logand (i64 (* 1000 (onepole x 900))) (+ i 21))))))
                            700))
                  ("integer state"
                   (let ((v (inside-mod x))) (+ v (loop for i below n :max 6 sum (/ v (+ 1 (f64 i)))))))
                  ("a sum, then a delay line"
                   (let ((v (onepole x 900)))
                     (delay-l (+ v (loop for i below n :max 6 sum (/ v (+ 1 (f64 i))))) 1/301 :max 1/50))))))
        (check-simd-exact
         (cases '()
                '(("a clipper" (onepole (loop-test-clipper (* 10 (onepole x 900))) 700))
                  ("a clipper fed back" (fb (y) (loop-test-clipper (* 9 :ks (- x (* 1/2 y))))))
                  ("a solution held in state" (* :ks (loop-test-held (onepole x 900))))
                  ("two unknowns" (onepole (loop-test-pair (onepole x 900)) 700))))
         (inputs))))))

;;; A ranged count with no :max: the range's upper bound is the maximum,
;;; and a value above it, which :CLAMP NIL lets in, is clamped to it at run time.

(define-test loop-ranged-count
  (at::with-scratch-synthdef-cache (cache)
    (nami::define-synthdef 'loop-rc '((f 110) (n :range (0 8) :default 3 :clamp nil))
      '((out 0 (loop for i below n sum (/ (sin-osc (* f (+ i 1))) (+ i 1))))))
    (let ((source (at::emitted-source 'loop-rc)))
      (true (search "[8]f64" source))
      (false (search "[9]f64" source)))
    (dolist (n '(3d0 8d0 20d0 1d9))
      (let ((want (ref-harmonics 1200 110d0 (constantly (clamp-count n 8)) :max 8)))
        (dolist (simd '(t nil))
          (false (first-mismatch (first (am:run-synthdef 'loop-rc :frames 1200 :simd simd
                                                                  :args (list :n n)))
                                 want)
                 "n ~A ~:[scalar~;SIMD~]" n simd))))
    ;; An :int parameter's range, and a block-rate loop (it runs in UPDATE).
    (nami::define-synthdef 'loop-rb '((a 1/2) (n :type :int :range (0 6) :default 2 :clamp nil))
      '((out 0 (loop for i from 1 to n sum (* a i)))))
    (dolist (case '((2 1.5d0) (6 10.5d0) (9 10.5d0) (-1 0d0)))
      (destructuring-bind (n want) case
        (is = want (aref (first (am:run-synthdef 'loop-rb :frames 1 :args (list :n n))) 0)
            "n ~D" n)))))

;;; A runtime count is one channel (spec, "Arrays and loops"): a
;;; multichannel call whose count would differ between channels is a compile
;;; error naming the input; :expand nil shares one count, and a count that
;;; does not depend on the wide input is fine.

(define-test loop-count-multichannel
  (at::with-scratch-synthdef-cache (cache)
    (unwind-protect
         (progn
           (nami::register-ugen 'bug-count '(n) '((loop for i below n :max 8 sum 1)))
           (nami::register-ugen 'shared-count '(x (n :expand nil))
                                '((* x (loop for i below n :max 8 sum 1))))
           (nami::register-ugen 'outer-count '(m) '((bug-count m)))
           (flet ((message (body)
                    (handler-case (progn (nami::define-synthdef 'loop-mc '() (list (list 'out 0 body))) nil)
                      (nami:synth-compile-error (c) (nami:synth-compile-error-message c)))))
             (let ((m (message '(bug-count (list 1 5)))))
               (true (and m (search "Input N of BUG-COUNT" m) (search "one channel" m)
                          (search ":EXPAND NIL" m))
                     "~S" m))
             ;; Through another ugen: the error names the outer call's input.
             (let ((m (message '(outer-count (list 1 5)))))
               (true (and m (search "Input M of OUTER-COUNT" m)) "~S" m))
             ;; Wide is an error even when the channels happen to agree.
             (let ((m (message '(bug-count (list 3 3 3)))))
               (true (and m (search "3 channels wide" m)) "~S" m))
             ;; One channel, a nested list (one flat call per element), a
             ;; shared count and a count independent of the wide input.
             (false (message '(list (bug-count 3) (bug-count 5))))
             (dolist (simd '(t nil))
               (is equal '(3d0 5d0)
                   (mapcar (lambda (v) (aref v 0))
                           (am:run-synthdef 'loop-mc :frames 1 :simd simd)))))
           (nami::define-synthdef 'loop-mc2 '() '((out 0 (shared-count (list 1 2) 5))))
           (dolist (simd '(t nil))
             (is equal '(5d0 10d0) (mapcar (lambda (v) (aref v 0))
                                           (am:run-synthdef 'loop-mc2 :frames 1 :simd simd)))))
      (dolist (u '("BUG-COUNT" "SHARED-COUNT" "OUTER-COUNT"))
        (remhash u nami::*ugens*)))))

;;; The accepted case (3b2 Task 3, [90]): a runtime count from an expanding
;;; input given one channel, while another input of the same call is wide.
;;; Each channel runs the one count.

(define-test loop-count-one-channel-other-wide
  (at::with-scratch-synthdef-cache (cache)
    (unwind-protect
         (progn
           (nami::register-ugen 'wide-other-count '(x n) '((* x (loop for i below n :max 8 sum 1))))
           (nami::define-synthdef 'loop-wide-other '((n 5)) '((out 0 (wide-other-count (list 1 2 3) n))))
           (dolist (simd '(t nil))
             (is equal '(5d0 10d0 15d0)
                 (mapcar (lambda (v) (aref v 0)) (am:run-synthdef 'loop-wide-other :frames 1 :simd simd))
                 "default count, ~:[scalar~;SIMD~]" simd)
             (is equal '(3d0 6d0 9d0)
                 (mapcar (lambda (v) (aref v 0))
                         (am:run-synthdef 'loop-wide-other :frames 1 :args '(:n 3) :simd simd))
                 "count 3, ~:[scalar~;SIMD~]" simd)))
      (remhash "WIDE-OTHER-COUNT" nami::*ugens*))))

;;; CPU scales with the current count. The ratio is reported, not asserted
;;; (a measured assertion is proposed to the user first).

(define-test loop-cost-scales
  (at::with-scratch-synthdef-cache (cache)
    (unwind-protect
         (progn
           (nami::register-ugen 'loop-harm '((f :range (0 1000) :default 110)
                                             (nharm :range (0 64) :default 4))
                                '((loop for i below nharm :max 32
                                        sum (/ (sin-osc (* f (+ i 1))) (+ i 1)))))
           (let* ((at32 (am:cost-ns-per-sample '(loop-harm :f 110 :nharm 32) :frames 65536 :repeat 3))
                  (at4 (am:cost-ns-per-sample '(loop-harm :f 110 :nharm 4) :frames 65536 :repeat 3))
                  (ratio (/ at32 at4)))
             (format t "~&loop-cost-scales: nharm 32 ~,2F ns/sample, nharm 4 ~,2F ns/sample, ratio ~,2F~%"
                     at32 at4 ratio)
             (true (plusp ratio))
             (if (at::ci-p)
                 (format t "~&loop-cost-scales: ratio ~,2F (not asserted on CI)~%" ratio)
                 (true (> ratio 4) "nharm 32 / nharm 4 cost ratio ~,2F, not above 4" ratio))))
      (remhash "LOOP-HARM" nami::*ugens*))))

;;; COLLECT gives an array of the maximum's elements and the count as its
;;; length; ACROSS reads an array's current elements only.

(define-test loop-collect-across
  (at::with-scratch-synthdef-cache (cache)
    (nami::define-synthdef 'loop-ca '((xs :type (array :max 8) :default #(1 2 3)))
      '((out 0 (list (loop for x across xs sum x)
                     (loop for x across xs for i from 0 sum (* x i))
                     (loop for x across xs maximize x)))))
    (dolist (simd '(t nil))
      (is equal '(6d0 8d0 3d0)
          (mapcar (lambda (v) (aref v 0)) (am:run-synthdef 'loop-ca :frames 1 :simd simd)))
      (is equal '(15d0 40d0 5d0)
          (mapcar (lambda (v) (aref v 0))
                  (am:run-synthdef 'loop-ca :frames 1 :simd simd :args '(:xs #(1 2 3 4 5)))))
      (is equal '(0d0 0d0 0d0)
          (mapcar (lambda (v) (aref v 0)) (am:run-synthdef 'loop-ca :frames 1 :simd simd :args '(:xs #()))))
      ;; Set mid-run: the new elements from that sample on.
      (let ((out (first (am:run-synthdef 'loop-ca :frames 200 :simd simd :events '((100 :xs #(10 20)))))))
        (is = 6d0 (aref out 99))
        (is = 30d0 (aref out 100))))
    ;; COLLECT: runtime and constant counts, with and without WHEN.
    (nami::define-synthdef 'loop-co '((n 3))
      '((out 0 (let ((a (loop for i below n :max 8 collect (* (f64 i) 10)))
                     (b (loop for i below 4 collect (* (f64 i) 2)))
                     (c (loop for i below n :max 8 when (> (mod i 2) 0) collect (f64 i))))
                 (list (length a) (aref a 2) (aref a 7) (chan (channels a) 7)
                       (length b) (aref b 3)
                       (length c) (aref c 0) (aref c 1) (mix (channels c)))))))
    (dolist (simd '(t nil))
      (is equal '(3d0 20d0 20d0 0d0 4d0 6d0 1d0 1d0 1d0 1d0)
          (mapcar (lambda (v) (aref v 0)) (am:run-synthdef 'loop-co :frames 1 :simd simd)))
      (is equal '(8d0 20d0 70d0 70d0 4d0 6d0 4d0 1d0 3d0 16d0)
          (mapcar (lambda (v) (aref v 0)) (am:run-synthdef 'loop-co :frames 1 :simd simd :args '(:n 8))))
      ;; A shorter count after a longer one: the elements past it read 0.
      (let ((outs (am:run-synthdef 'loop-co :frames 20 :simd simd :args '(:n 8) :events '((10 :n 2)))))
        (is equal '(2d0 10d0 10d0 0d0 4d0 6d0 1d0 1d0 1d0 1d0)
            (mapcar (lambda (v) (aref v 10)) outs))))))

;;; DO: statements that set state, sequential across iterations; state
;;; arrays in a DEFUGEN.

(define-test loop-do-state
  (at::with-scratch-synthdef-cache (cache)
    (unwind-protect
         (progn
           ;; A runtime DO: acc grows by n * x each sample.
           (nami::register-ugen 'loop-acc '(x n)
                                '((state (acc 0))
                                  (loop for i below n :max 8 do (setf acc (+ acc x)))
                                  acc))
           ;; A state array, set by a constant DO and read with AREF.
           (nami::register-ugen 'loop-bank '(x)
                                '((state (buf #(0 0 0 0)))
                                  (loop for i below 4 do (setf (aref buf i) (+ (aref buf i) (* x i))))
                                  (mix (channels buf))))
           ;; A state array indexed at run time: a 4-sample delay.
           (nami::register-ugen 'loop-ring '(x)
                                '((state (buf #(0 0 0 0)) (pos 0 :type i64))
                                  (let ((y (aref buf pos)))
                                    (setf (aref buf pos) x)
                                    (setf pos (mod (+ pos 1) 4))
                                    y)))
           ;; A runtime DO setting state-array elements: element i grows
           ;; by x for each i below the (clamped) count.
           (nami::register-ugen 'loop-rbank '(x n)
                                '((state (buf #(0 0 0 0)))
                                  (loop for i below n :max 4 do (setf (aref buf i) (+ (aref buf i) x)))
                                  (mix (channels buf))))
           (nami::define-synthdef 'loop-rb2 '((x 1/2) (n 3))
             '((out 0 (loop-rbank x n))))
           (flet ((ref (frames count-at)
                    ;; BUF after each sample, mixed left to right.
                    (let ((buf (make-array 4 :initial-element 0d0))
                          (out (make-array frames)))
                      (dotimes (s frames out)
                        (dotimes (i (funcall count-at s))
                          (setf (aref buf i) (+ (aref buf i) 0.5d0)))
                        (setf (aref out s) (+ (+ (+ (aref buf 0) (aref buf 1)) (aref buf 2)) (aref buf 3)))))))
             (dolist (simd '(t nil))
               (is equalp (ref 8 (constantly 3)) (first (am:run-synthdef 'loop-rb2 :frames 8 :simd simd)))
               (is equalp (ref 8 (lambda (s) (if (< s 4) 4 1)))
                   (first (am:run-synthdef 'loop-rb2 :frames 8 :simd simd :args '(:n 20)
                                                     :events '((4 :n 1)))))
               (is equalp (ref 8 (constantly 0))
                   (first (am:run-synthdef 'loop-rb2 :frames 8 :simd simd :args (list :n (loop-nan)))))))
           (nami::define-synthdef 'loop-ds '((x 1/2) (n 3))
             '((out 0 (list (loop-acc x n) (loop-bank x) (loop-ring (+ x 0))))))
           (dolist (simd '(t nil))
             (let ((outs (am:run-synthdef 'loop-ds :frames 6 :simd simd)))
               ;; acc: 1.5 per sample, after the update.
               (is equalp #(1.5d0 3d0 4.5d0 6d0 7.5d0 9d0) (first outs))
               ;; bank: each sample adds x * (0 + 1 + 2 + 3) = 3.
               (is equalp #(3d0 6d0 9d0 12d0 15d0 18d0) (second outs))
               (is equalp #(0d0 0d0 0d0 0d0 0.5d0 0.5d0) (third outs)))
             ;; n changes the runtime DO's count from its sample on.
             (let ((acc (first (am:run-synthdef 'loop-ds :frames 4 :simd simd :args '(:n 20)
                                                          :events '((2 :n -1))))))
               (is equalp #(4d0 8d0 8d0 8d0) acc))))
      (dolist (u '("LOOP-ACC" "LOOP-BANK" "LOOP-RING" "LOOP-RBANK"))
        (remhash u nami::*ugens*)))))

;;; A value that nothing reads, computed at block rate from a runtime COLLECT, is left
;;; out with the elements it reads; what is read beside it is not.

(define-test loop-collect-unused
  (at::with-scratch-synthdef-cache (cache)
    (loop for (body want) in
          '(((let ((c (loop for i below n :max 3 collect (+ i 1)))) (let ((z (* 2 (aref c 1)))) n)) 3)
            ((let ((c (loop for i below n :max 3 collect (+ i 1)))) (let ((z (* 2 (aref c 1)))) (aref c 2))) 3)
            ((let ((c (loop for i below n :max 3 collect (+ i 1)))) (let ((z (* 2 (length c)))) (aref c 0))) 1)
            ((let* ((c (loop for i below n :max 3 collect (+ i 1))) (y (* 2 (aref c 1))) (z (sqrt y))) (length c))
             3)
            ;; Read by another loop's body, itself unused.
            ((let* ((c (loop for i below n :max 3 collect (+ i 1))) (z (loop for i below n :max 3 sum (* i (aref c 1)))))
               (aref c 2))
             3))
          do (nami::define-synthdef 'loop-cu '((n 3)) `((out 0 ,body)))
             (dolist (simd '(t nil))
               (is = want (aref (first (am:run-synthdef 'loop-cu :frames 1 :simd simd)) 0) "~S" body)))))

;;; Loop-invariant terms and WHEN tests of runtime loops: a constant, a
;;; parameter changed by an event, an audio-rate value.

(define-test loop-invariant-term
  (at::with-scratch-synthdef-cache (cache)
    (nami::define-synthdef 'loop-inv '((f 1) (g 440) (n 3))
      '((out 0 (let ((c (loop for i below n :max 8 collect f)))
                 (list (loop for i below n :max 8 sum f)
                       (loop for i below n :max 8 sum 1)
                       (loop for i below n :max 8 when (> f 1.5) sum (f64 i))
                       (length c) (aref c 0)
                       (aref (loop for i below n :max 8 when (> f 1.5) collect (f64 i)) 1)
                       (loop for i below n :max 8 sum (sin-osc g))
                       (loop for i below n :max 8 when (> (sin-osc g) 0) sum 1))))))
    (let* ((frames 200)
           (osc (ref-sin-osc))
           (sines (let ((v (make-array frames)))
                    (dotimes (s frames v) (setf (aref v s) (funcall osc 440d0)))))
           (osc2 (ref-sin-osc))
           (sines2 (let ((v (make-array frames)))
                     (dotimes (s frames v) (setf (aref v s) (funcall osc2 440d0)))))
           (want-sum (map 'vector (lambda (y) (+ (+ y y) y)) sines))
           (want-when (map 'vector (lambda (y) (if (> y 0) 3d0 0d0)) sines2)))
      (dolist (simd '(t nil))
        (let ((outs (am:run-synthdef 'loop-inv :frames frames :simd simd :events '((100 :f 2)))))
          ;; f is 1 before sample 100, 2 from it on.
          (is equal '(3d0 3d0 0d0 3d0 1d0 0d0) (mapcar (lambda (v) (aref v 99)) (subseq outs 0 6)))
          (is equal '(6d0 3d0 3d0 3d0 2d0 1d0) (mapcar (lambda (v) (aref v 150)) (subseq outs 0 6)))
          (is equalp want-sum (nth 6 outs))
          (is equalp want-when (nth 7 outs)))))
    ;; COLLECT of a constant and of an audio-rate value, a sample-rate
    ;; term, and a term that is also the WHEN test.
    (nami::define-synthdef 'loop-inv2 '((f 1) (n 3))
      '((out 0 (let ((k (loop for i below n :max 8 collect 5))
                     (s (loop for i below n :max 8 collect (sin-osc 440))))
                 (list (length k) (aref k 0) (aref k 2) (aref k 3)
                       (length s) (aref s 0) (aref s 2) (aref s 3)
                       (loop for i below n :max 8 sum (sample-rate))
                       (loop for i below n :max 8 when f sum f)
                       (loop for i below n :max 8 when 1 sum 1))))))
    (let* ((frames 200)
           (osc (ref-sin-osc))
           (sines (let ((v (make-array frames)))
                    (dotimes (s frames v) (setf (aref v s) (funcall osc 440d0))))))
      (dolist (simd '(t nil))
        (let ((outs (am:run-synthdef 'loop-inv2 :frames frames :simd simd
                                                :events '((100 :f 0) (150 :f 2)))))
          (flet ((at (k s) (aref (nth k outs) s)))
            ;; AREF clamps its index to the length: element 3 reads element 2.
            (is equal '(3d0 5d0 5d0 5d0 3d0) (loop for k below 5 collect (at k 99)))
            (is equalp sines (nth 5 outs))
            (is equalp sines (nth 6 outs))
            (is equalp sines (nth 7 outs))
            (is = (+ (+ 48000d0 48000d0) 48000d0) (at 8 99))
            ;; f is 1, then 0 (no term: 0), then 2.
            (is equal '(3d0 0d0 6d0) (list (at 9 99) (at 9 120) (at 9 199)))
            (is = 3d0 (at 10 99))))))))

;;; A runtime reduction whose WHEN test and term have different widths, in a
;;; ugen called with several channels: each channel uses its own test. The
;;; widened call must equal one call per channel, bit for bit, and the values
;;; written here.

(defparameter *when-width-cases*
  ;; (name inputs body v-5 v1 v-3/2): the last sample's value for A = -5, 1
  ;; and -3/2, with N = 3. A third input is the array #(-2 0 2 4 -1 3 1 5).
  '(;; The test wider than the term (the first is the roadmap's example).
    (sum-t (a (n :expand nil)) ((loop for i below (i64 n) :max 8 when (> a 0) sum 1)) 0 3 0)
    (max-t (a (n :expand nil)) ((loop for i below (i64 n) :max 8 when (> (+ a i) 0) maximize (- 10 i))) 0 10 8)
    (min-t (a (n :expand nil)) ((loop for i below (i64 n) :max 8 when (> (+ a i) 0) minimize (+ i 1))) 0 1 3)
    ;; The term wider than the test.
    (sum-v (a (n :expand nil)) ((loop for i below (i64 n) :max 8 when (> i 0) sum (* a (+ i 1)))) -25 5 -15/2)
    (max-v (a (n :expand nil)) ((loop for i below (i64 n) :max 8 when (> i 0) maximize (* a (+ i 1)))) -10 3 -3)
    (min-v (a (n :expand nil)) ((loop for i below (i64 n) :max 8 when (> i 0) minimize (* a (+ i 1)))) -15 2 -9/2)
    ;; Both as wide.
    (sum-b (a (n :expand nil)) ((loop for i below (i64 n) :max 8 when (> (+ a i) 0) sum (* a (+ i 1)))) 0 6 -9/2)
    (max-b (a (n :expand nil)) ((loop for i below (i64 n) :max 8 when (> (+ a i) 0) maximize (* a (+ i 1)))) 0 3 -9/2)
    (min-b (a (n :expand nil)) ((loop for i below (i64 n) :max 8 when (> (+ a i) 0) minimize (* a (+ i 1)))) 0 1 -9/2)
    ;; A test on an array's elements: a literal array's, and an array input's.
    (sum-x (a (n :expand nil))
     ((let ((v #(-2 0 2 4 -1 3 1 5))) (loop for x across v for i below (i64 n) :max 8 when (> x a) sum 1))) 3 1 2)
    (min-x (a (n :expand nil))
     ((let ((v #(-2 0 2 4 -1 3 1 5))) (loop for x across v for i below (i64 n) :max 8 when (> x a) minimize x)))
     -2 2 0)
    (max-x (a (n :expand nil) (xs :type (array :max 8)))
     ((loop for x across xs for i below (i64 n) :max 8 when (< x a) maximize x)) 0 0 -2)
    ;; Into a delay line, in a local-feedback, and a test that reads the feedback.
    (sum-d (a (n :expand nil))
     ((delay-n (loop for i below (i64 n) :max 8 when (> a 0) sum 1) (/ 3 (sample-rate)) :max 1/100)) 0 3 0)
    (sum-l (a (n :expand nil))
     ((local-feedback (y :delay 2) (+ (* y 1/2) (loop for i below (i64 n) :max 8 when (> a 0) sum 1))))
     0 765/128 0)
    (sum-f (a (n :expand nil))
     ((local-feedback (y :delay 2) (+ (* y 1/2) (loop for i below (i64 n) :max 8 when (> (+ a y) 0) sum 1))))
     0 765/128 0)
    ;; State: a ugen in the test, and the sum added up.
    (sum-u (a (n :expand nil)) ((loop for i below (i64 n) :max 8 when (> (onepole a 1000) 0) sum 1)) 0 3 0)
    (sum-s (a (n :expand nil))
     ((state (s 0)) (setf s (+ s (loop for i below (i64 n) :max 8 when (> a 0) sum 1))) s) 0 48 0)))

(define-test loop-when-widths
  (at::with-scratch-synthdef-cache (cache)
    (let ((frames 16)
          (widths '((p q) (p q r) (p q r q) (p q r q r)))
          (names (loop for (name) in *when-width-cases*
                       collect (intern (format nil "WW-~A" name) :nami-engine/measure-tests)))
          (arrays (loop for (nil inputs) in *when-width-cases*
                        collect (when (cddr inputs) '(#(-2 0 2 4 -1 3 1 5))))))
      (unwind-protect
           (progn
             (loop for name in names
                   for (nil inputs body) in *when-width-cases*
                   do (nami::register-ugen name inputs body))
             (nami::define-synthdef 'loop-ww-alone '((p -5) (q 1) (r -3/2) (n 3))
               `((out 0 (list ,@(loop for u in names
                                      for more in arrays
                                      append (loop for c in '(p q r) collect `(,u ,c n ,@more)))))))
             ;; Two to five channels: every split into SIMD lanes.
             (nami::define-synthdef 'loop-ww-wide '((p -5) (q 1) (r -3/2) (n 3))
               `((out 0 (list ,@(loop for u in names
                                      for more in arrays
                                      append (loop for channels in widths
                                                   append (loop for k below (length channels)
                                                                collect `(chan (,u (list ,@channels) n ,@more)
                                                                               ,k))))))))
             ;; Three iterations (the scalar tail), and seven (a vector of four, and the tail).
             (dolist (n '(3d0 7d0))
               (flet ((outputs (name simd)
                        (am:run-synthdef name :frames frames :simd simd :args (list :n n))))
                 (let ((want (outputs 'loop-ww-alone nil)))
                   (when (= n 3)
                     (is equalp
                         (loop for (nil nil nil . values) in *when-width-cases*
                               append (mapcar (lambda (v) (float v 1d0)) values))
                         (mapcar (lambda (v) (aref v (1- frames))) want)))
                   (dolist (simd '(t nil))
                     (let ((got (outputs 'loop-ww-wide simd)))
                       (loop for u in names
                             for alone = want then (nthcdr 3 alone)
                             do (dolist (channels widths)
                                  (dolist (c channels)
                                    (false (first-mismatch (pop got) (nth (position c '(p q r)) alone))
                                           "~A, A = ~A of ~D, n = ~A ~:[scalar~;SIMD~]"
                                           u c (length channels) n simd))))
                       (is = 0 (length got))))))))
        (dolist (name names)
          (remhash (symbol-name name) nami::*ugens*))))))

;;; WHEN with DO: where the test is 0 the state variables keep their values, for
;;; runtime and constant counts, with one channel and several.

(defparameter *do-when-cases*
  ;; (name inputs body v-5 v1 v-3/2): the value after 4 samples for A = -5, 1 and
  ;; -3/2, with N = 3.
  '((run (a (n :expand nil))
     ((state (s 0)) (loop for i below (i64 n) :max 8 when (> a 0) do (setf s (+ s 1))) s) 0 12 0)
    (iter (a (n :expand nil))
     ((state (s 0)) (loop for i below (i64 n) :max 8 when (> (+ a i) 0) do (setf s (+ s i 1))) s) 0 24 12)
    ;; Constant counts: 0 + 1 + 2 where A + I > 0.
    (const (a (n :expand nil))
     ((state (s 0)) (loop for i below 3 when (> (+ a i) 0) do (setf s (+ s i 1))) (+ s (* 0 n))) 0 24 12)
    ;; The test sees what the iterations before it set: S stops at 2 or more.
    (reads (a (n :expand nil))
     ((state (s 0)) (loop for i below (i64 n) :max 8 when (< s 2) do (setf s (+ s a))) s) -60 2 -18)
    (creads (a (n :expand nil))
     ((state (s 0)) (loop for i below 3 when (< s 2) do (setf s (+ s a))) (+ s (* 0 n))) -60 2 -18)
    ;; Its own setting of S does not change the test: both are set, or neither.
    (both (a (n :expand nil))
     ((state (s 0) (r 0))
      (loop for i below (i64 n) :max 8 when (< s 1) do (setf s (+ s a)) (setf r (+ r 1)))
      (+ (* 100 r) s))
     1140 101 1182)
    ;; An element of a state array, by a literal and a computed index.
    (array (a (n :expand nil))
     ((state (s #(0 0 0)))
      (loop for i below (i64 n) :max 8 when (> (+ a i) 0) do (setf (aref s i) (+ (aref s i) 1)))
      (+ (aref s 0) (* 10 (aref s 1)) (* 100 (aref s 2))))
     0 444 400)
    ;; An integer state variable, and a test that is an integer.
    (int (a (n :expand nil))
     ((state (s 0 :type i32)) (loop for i below (i64 n) :max 8 when (mod i 2) do (setf s (+ s 1))) (+ s (* 0 a)))
     4 4 4)
    ;; A test on an array's elements.
    (across (a (n :expand nil))
     ((state (s 0))
      (let ((v #(-2 0 2))) (loop for x across v for i below (i64 n) :max 3 when (> x a) do (setf s (+ s x))))
      s)
     0 8 8)))

(define-test loop-do-when
  (at::with-scratch-synthdef-cache (cache)
    (let ((names (loop for (name) in *do-when-cases*
                       collect (intern (format nil "DW-~A" name) :nami-engine/measure-tests)))
          (channels '(p q r p q)))      ; four lanes, and one channel alone
      (unwind-protect
           (progn
             (loop for name in names
                   for (nil inputs body) in *do-when-cases*
                   do (nami::register-ugen name inputs body))
             (nami::define-synthdef 'loop-dw '((p -5) (q 1) (r -3/2) (n 3))
               `((out 0 (list ,@(loop for u in names
                                      append (loop for c in '(p q r) collect `(,u ,c n))
                                      append (loop for k below (length channels)
                                                   collect `(chan (,u (list ,@channels) n) ,k)))))))
             (dolist (simd '(t nil))
               (let ((outs (am:run-synthdef 'loop-dw :frames 4 :simd simd)))
                 (loop for name in names
                       for (nil nil nil . values) in *do-when-cases*
                       do (loop for c in (append '(p q r) channels)
                                do (is = (nth (position c '(p q r)) values) (aref (pop outs) 3)
                                       "~A, A = ~A ~:[scalar~;SIMD~]" name c simd)))))
             ;; A test with several channels: a state variable has one.
             (nami::register-ugen 'dw-wide '((xs :expand nil))
                                  '((state (s 0)) (loop for i below 3 when (> xs i) do (setf s (+ s 1))) s))
             (nami::register-ugen 'dw-wide-n '((xs :expand nil) (n :expand nil))
                                  '((state (s 0))
                                    (loop for i below n :max 3 when (> xs i) do (setf s (+ s 1)))
                                    s))
             (is eq nil (loop-compile-message '((x 1) (n 2)) '((out 0 (+ (dw-wide x) (dw-wide-n x n))))))
             (loop for call in '((dw-wide (list x 2 3)) (dw-wide-n (list x 2 3) n))
                   for loop in '("(LOOP FOR I BELOW 3 WHEN (> XS I) DO (SETF S (+ S 1)))"
                                 "(LOOP FOR I BELOW N :MAX 3 WHEN (> XS I) DO (SETF S (+ S 1)))")
                   do (let ((m (loop-compile-message '((x 1) (n 2)) `((out 0 ,call)))))
                        (true (and m (search "3 channels" m) (search loop m) (search ":EXPAND NIL" m)
                                   (search "CHAN" m))
                              "~S" m))))
        (dolist (name (list* 'dw-wide 'dw-wide-n names))
          (remhash (symbol-name name) nami::*ugens*))))))

;;; A runtime DO computes every state variable's new value before storing any, so
;;; an iteration reads what the one before it set, as a constant count does.

(defparameter *do-exchange-cases*
  ;; (state forms value step): STEP, a function of the list of the variables' values
  ;; (and the iteration), gives the next ones.
  (list
   (list "swap" '((s 1) (r 2)) '((let ((o s)) (setf s r) (setf r o))) '(+ (* 10 s) r)
         (lambda (v i) (declare (ignore i)) (reverse v)))
   (list "rotate" '((s 1) (r 2) (q 3)) '((let ((o s)) (setf s r r q q o))) '(+ (* 100 s) (* 10 r) q)
         (lambda (v i) (declare (ignore i)) (append (rest v) (list (first v)))))
   ;; R takes the value S had: a delay of one iteration.
   (list "shift" '((s 1) (r 2)) '((let ((o s)) (setf s (+ s i 1)) (setf r o))) '(+ (* 100 s) r)
         (lambda (v i) (list (+ (first v) i 1) (first v))))
   (list "array" '((s #(1 2 3)))
         '((let ((o (aref s 2))) (setf (aref s 2) (aref s 1) (aref s 1) (aref s 0) (aref s 0) o)))
         '(+ (* 100 (aref s 0)) (* 10 (aref s 1)) (aref s 2))
         (lambda (v i) (declare (ignore i)) (append (last v) (butlast v))))
   (list "integer" '((s 1 :type i32) (r 2 :type i32)) '((let ((o s)) (setf s r) (setf r o))) '(+ (* 10 s) r)
         (lambda (v i) (declare (ignore i)) (reverse v)))
   (list "when" '((s 1) (r 2)) '(:when (/= i 1) (let ((o s)) (setf s r) (setf r o))) '(+ (* 10 s) r)
         (lambda (v i) (if (= i 1) v (reverse v))))))

(define-test loop-do-exchange
  (at::with-scratch-synthdef-cache (cache)
    (let ((names '()))
      (unwind-protect
           (loop for (label state forms value step) in *do-exchange-cases*
                 for (when . body) = (if (eq (first forms) :when)
                                         (list* (list 'when (second forms)) (cddr forms))
                                         (cons '() forms))
                 for runtime = (intern (format nil "DX-~:@(~A~)" label) :nami-engine/measure-tests)
                 for constant = (intern (format nil "DXC-~:@(~A~)" label) :nami-engine/measure-tests)
                 do (push runtime names)
                    (push constant names)
                    (nami::register-ugen runtime '((n :expand nil))
                                         `((state ,@state)
                                           (loop for i below (i64 n) :max 5 ,@when do ,@body)
                                           ,value))
                    (nami::register-ugen constant '()
                                         `((state ,@state) (loop for i below 3 ,@when do ,@body) ,value))
                    (nami::define-synthdef 'loop-dx '((n 3)) `((out 0 (list (,runtime n) (,constant)))))
                    (flet ((want (n)
                             ;; The values after each of 4 samples of N iterations.
                             (let ((v (loop for s in state
                                            append (if (vectorp (second s)) (coerce (second s) 'list)
                                                       (list (second s))))))
                               (loop repeat 4
                                     do (dotimes (i n) (setf v (funcall step v i)))
                                     collect (if (string= label "shift")
                                                 (+ (* 100 (first v)) (second v))
                                                 (reduce (lambda (a b) (+ (* 10 a) b)) v))))))
                      (dolist (n '(0 1 2 3 5))
                        (dolist (simd '(t nil))
                          (destructuring-bind (got three)
                              (am:run-synthdef 'loop-dx :frames 4 :simd simd :args (list :n n))
                            (is equal (want n) (map 'list #'round got) "~A, n = ~D" label n)
                            (is equal (want 3) (map 'list #'round three) "~A, constant" label))))))
        (dolist (name names)
          (remhash (symbol-name name) nami::*ugens*))))))

;;; A call of several channels of a ugen whose runtime loop collects, or goes
;;; across, values that differ by channel: each channel is as a call of its own
;;; (ONCE-PER-CHANNEL-P, defugen.lisp), bit for bit, state and delays included.

(defparameter *per-channel-cases*
  ;; (name inputs body . more): called as (name a b n . more), A expanding to the
  ;; channels and B, two channels wide, to theirs.
  '(;; COLLECT: the test, the term, both, a constant count, the length alone.
    (test ((let ((c (loop for i below (i64 n) :max 6 when (> (+ a i) 0) collect (+ i 1))))
             (+ (aref c 1) (* 100 (length c))))))
    (term ((let ((c (loop for i below (i64 n) :max 6 collect (* a (+ i 1))))) (aref c 2))))
    (both ((let ((c (loop for i below (i64 n) :max 6 when (> (+ a i) b) collect (* a (+ i b)))))
             (mix (channels c)))))
    (const ((aref (loop for i below 5 when (> (+ a i) 0) collect (+ i 1)) 0)))
    (len ((f64 (length (loop for i below 5 when (> (+ a i) 0) collect i)))))
    ;; State in the body, beside the loop, and in a delay, a feedback and a DO after it.
    (state ((state (s 0))
            (let ((c (loop for i below (i64 n) :max 6 when (> (sin-osc (* 50 (+ i 1))) (* a 1/10))
                           collect (onepole (* a (+ i 1)) 500))))
              (setf s (+ (* 1/2 s) (aref c 1)))
              s)))
    (delay ((let ((c (loop for i below (i64 n) :max 6 collect (* a (+ i 1)))))
              (+ (delay-n (aref c 1) (/ 70 (sample-rate)) :max 1/100)
                 (delay-l (aref c 2) (/ (+ 20 a) (sample-rate)) :max 1/100)))))
    (local ((local-feedback (y :delay 3)
              (let ((c (loop for i below (i64 n) :max 6 when (> (+ a i) y) collect (+ i (* 1/2 y)))))
                (+ (* 1/4 a) (aref c 0))))))
    (do ((state (s 0))
         (let ((c (loop for i below (i64 n) :max 6 when (> (+ a i) 0) collect (+ a i)))
               (v (vec a (* 2 a) (- a) b)))
           (loop for x across v for i below (i64 n) :max 4
                 when (< x (aref c 0)) do (setf s (+ (* 1/2 s) x i)))
           s)))
    ;; ACROSS elements of the call's: in the term, the test, with a delay and state, a
    ;; state array.
    (across ((let ((v (vec a (* 2 a) (- a) b))) (loop for x across v for i below (i64 n) :max 4 sum (* x i)))))
    (across-t ((let ((v (vec a (* 2 a) (- a) b)))
                 (loop for x across v for i below (i64 n) :max 4 when (> x 0) maximize i))))
    (across-d ((let ((v (vec (delay-n a (/ 3 (sample-rate)) :max 1/100) (onepole a 500) b)))
                 (loop for x across v for i below (i64 n) :max 3 sum (onepole x 900)))))
    (across-s ((state (s #(0 0 0)))
               (setf (aref s 0) a)
               (setf (aref s 1) (+ (* 1/2 (aref s 1)) b))
               (loop for x across s for i below (i64 n) :max 3 when (> x 0) sum x)))
    ;; What the call shares: an input declared :EXPAND NIL, an array and a literal input.
    (shared ((let ((c (loop for x across xs when (> x (* a (chan ys 1))) collect (+ x (chan ys 0)))))
               (+ (aref c 0) (if (eq mode :len) (length c) 0))))
            #(-3 0 2 5) (list a1 2) :mode :len)
    ;; Nested: a ugen that collects, called by one that does not, twice removed.
    (nested ((+ b (pc-mid (* 2 a) n))))))

(defun define-per-channel-ugens (names)
  (eval '(nami:defugen pc-leaf (a (n :expand nil))
          (let ((c (loop for i below (i64 n) :max 6 when (> (+ a i) 0) collect (onepole (+ a i) 700))))
            (+ (aref c 0) (length c)))))
  (eval '(nami:defugen pc-mid (a (n :expand nil)) (* 1/2 (pc-leaf (+ a 1) n))))
  (loop for name in names
        for (nil body . more) in *per-channel-cases*
        do (nami::register-ugen name (append '(a b (n :expand nil))
                                             (when more
                                               '((xs :type (array :max 4)) (ys :expand nil)
                                                 (mode :one-of (:len :plain)))))
                                body)))

(defun remove-per-channel-ugens (names)
  (dolist (name (list* 'pc-leaf 'pc-mid names))
    (remhash (symbol-name name) nami::*ugens*)))

(define-test loop-once-per-channel
  (at::with-scratch-synthdef-cache (cache)
    (let* ((frames 200)
           (names (loop for (name) in *per-channel-cases*
                        collect (intern (format nil "PC-~A" name) :nami-engine/measure-tests)))
           (params '((p -5) (q 1) (r -3/2) (n 4)))
           ;; Audio rate, but for one channel that is a parameter alone.
           (channels '((+ p (* 6 (sin-osc 700))) (+ q (sin-osc 300)) r (+ r (* 2 (sin-osc 900)))
                       (* q (sin-osc 1100)))))
      (flet ((call (name more a b)
               `(,name ,a ,b n ,@(subst 'p 'a1 more))))
        (unwind-protect
             (progn
               (define-per-channel-ugens names)
               ;; Three ugens per synthdef.
               (loop with groups = (loop for i below (length names) by 3 collect i)
                     for from in groups
                     for alone = (intern (format nil "PC-ALONE-~D" from) :nami-engine/measure-tests)
                     for wide = (intern (format nil "PC-WIDE-~D" from) :nami-engine/measure-tests)
                     for cases = (loop for name in (nthcdr from names)
                                       for (nil nil . more) in (nthcdr from *per-channel-cases*)
                                       repeat 3 collect (cons name more))
                     do (nami::define-synthdef alone params
                          `((out 0 (list ,@(loop for (name . more) in cases
                                                 append (loop for a in channels
                                                              for k from 0
                                                              collect (call name more a (if (evenp k) 'q 'r))))))))
                        (nami::define-synthdef wide params
                          `((out 0 (list ,@(loop for (name . more) in cases
                                                 append (loop for w from 2 to 5
                                                              append (loop for k below w
                                                                           collect `(chan ,(call name more
                                                                                                 `(list ,@(subseq channels 0 w))
                                                                                                 '(list q r))
                                                                                          ,k))))))))
                        (dolist (n '(4 6))
                          (let ((want (am:run-synthdef alone :frames frames :simd nil :args (list :n n))))
                            (dolist (simd '(t nil))
                              (let ((got (am:run-synthdef wide :frames frames :simd simd :args (list :n n))))
                                (loop for (name) in cases
                                      for its = want then (nthcdr 5 its)
                                      ;; Not all the same: the channels are told apart.
                                      do (isnt equalp (first its) (second its) "~A" name)
                                         (loop for w from 2 to 5
                                               do (dotimes (k w)
                                                    (false (first-mismatch (pop got) (nth k its))
                                                           "~A, channel ~D of ~D, n = ~D ~:[scalar~;SIMD~]"
                                                           name k w n simd))))
                                (is = 0 (length got))))))))
          (remove-per-channel-ugens names))))))

;;; Random ugens beside such a loop: each channel draws numbers of its own, as in
;;; any ugen called with several channels, and a seed repeats them.

(define-test loop-once-per-channel-random
  (at::with-scratch-synthdef-cache (cache)
    (let ((ugens '(pcr-plain pcr-term pcr-test pcr-across pcr-outer)))
      (unwind-protect
           (progn
             (nami::register-ugen 'pcr-plain '(a) '((+ a (white-noise))))
             (nami::register-ugen 'pcr-term '(a)
                                  '((let* ((w (white-noise))
                                           (c (loop for i below 4 when (> i 0) collect (+ (* a i) w))))
                                      (aref c 0))))
             (nami::register-ugen 'pcr-test '(a)
                                  '((let* ((w (white-noise))
                                           (c (loop for i below 4 when (> w (/ i 4)) collect a)))
                                      (+ w (length c)))))
             (nami::register-ugen 'pcr-across '(a (n :expand nil))
                                  '((let ((v (vec a (white-noise) (rand-bipolar))))
                                      (loop for x across v for i below (i64 n) :max 3 sum x))))
             (nami::register-ugen 'pcr-outer '(a) '((* 1/2 (pcr-term (+ a (white-noise))))))
             (loop for name in ugens
                   for more = (when (eq name 'pcr-across) '(n))
                   do (nami::define-synthdef 'pcr-wide '((p 1) (n 3))
                        `((out 0 (,name (list p p p p p) ,@more))))
                      (nami::define-synthdef 'pcr-alone '((p 1) (n 3))
                        `((out 0 (list ,@(loop repeat 5 collect `(,name p ,@more))))))
                      (flet ((run (synthdef seed simd)
                               (am:run-synthdef synthdef :frames 300 :seed seed :simd simd)))
                        (let ((wide (run 'pcr-wide 7 t)))
                          ;; The same input on every channel, and no two outputs alike.
                          (loop for (y . others) on wide
                                do (true (notany (lambda (z) (equalp y z)) others) "~A: two channels alike" name))
                          (is equalp wide (run 'pcr-alone 7 nil) "~A: one call per channel" name)
                          (is equalp wide (run 'pcr-wide 7 t) "~A: the seed repeats it" name)
                          (is equalp wide (run 'pcr-wide 7 nil) "~A: scalar" name)
                          (loop for y in wide
                                for z in (run 'pcr-wide 8 t)
                                do (isnt equalp y z "~A: another seed" name))))))
        (dolist (name ugens)
          (remhash (symbol-name name) nami::*ugens*))))))

;;; Redefining a ugen, live, into one that must be inlined once per channel, and
;;; back: a synthdef that calls it with several channels through another ugen follows.

(define-test loop-once-per-channel-redefinition
  (at::with-propagation-scratch (:ugens (pcd-inner pcd-outer) :synthdefs (pcd))
    (at::with-scratch-synthdef-cache (cache)
      (flet ((outs ()
               (mapcar (lambda (v) (aref v 0)) (am:run-synthdef 'pcd :frames 1))))
        (eval '(nami:defugen pcd-inner (a) (* 2 a)))
        (eval '(nami:defugen pcd-outer (a) (+ 1 (pcd-inner a))))
        (nami::define-synthdef 'pcd '((p 1) (q 2) (r 3)) '((out 0 (pcd-outer (list p q r)))))
        (is equal '(3d0 5d0 7d0) (outs))
        (let ((hash (nami:synthdef-hash 'pcd 64)))
          (eval '(nami:defugen pcd-inner (a)
                  (aref (loop for i below 4 when (>= i a) collect (* 10 i)) 0)))
          (isnt string= hash (nami:synthdef-hash 'pcd 64))
          (is equal '(11d0 21d0 31d0) (outs))
          (eval '(nami:defugen pcd-inner (a) (* 2 a)))
          (is string= hash (nami:synthdef-hash 'pcd 64))
          (is equal '(3d0 5d0 7d0) (outs)))))))

;;; Every other ugen is widened as before: one node per operation, however many
;;; channels, also when its loop collects what all channels share.

(define-test loop-once-per-channel-only
  (at::with-scratch-synthdef-cache (cache)
    (flet ((loops (name &rest args)
             (nami::define-synthdef 'pco '((p 1) (q 2) (r 3) (n 3)) `((out 0 (,name ,@args))))
             (count :loop (nami:synthdef-ir 'pco) :key #'second)))
      (unwind-protect
           (progn
             ;; A reduction, and a DO.
             (nami::register-ugen 'pco-sum '(a (n :expand nil))
                                  '((loop for i below (i64 n) :max 4 when (> a i) sum (* a i))))
             (is = 1 (loops 'pco-sum '(list p q r) 'n))
             (nami::register-ugen 'pco-do '(a (n :expand nil))
                                  '((state (s 0)) (loop for i below (i64 n) :max 4 when (> a i) do (setf s a)) s))
             (is = 1 (loops 'pco-do '(list p q r) 'n))
             ;; COLLECT and ACROSS of B, one channel in the call or several.
             (nami::register-ugen 'pco-collect '(a b)
                                  '((* a (aref (loop for i below 4 when (> i b) collect (* i b)) 0))))
             (is = 1 (loops 'pco-collect '(list p q r) 'q))
             (is = 3 (loops 'pco-collect 'p '(list p q r)))
             (nami::register-ugen 'pco-across '(a b (n :expand nil))
                                  '((* a (loop for x across (vec b 1 2) for i below (i64 n) :max 3 sum x))))
             (is = 1 (loops 'pco-across '(list p q r) 'q 'n))
             (is = 3 (loops 'pco-across 'p '(list p q r) 'n)))
        (dolist (name '("PCO-SUM" "PCO-DO" "PCO-COLLECT" "PCO-ACROSS"))
          (remhash name nami::*ugens*))))))

;;; Random loop bodies: a constant count, a runtime count and the same LOOP in Lisp give
;;; the same numbers.

(defun random-loop-term (vars depth)
  "A random expression of the synth language over the variables VARS, which Lisp computes
to the same number once LISP-LOOP-TERM has read it."
  (flet ((pick (items) (elt items (random (length items))))
         (term () (random-loop-term vars (1- depth))))
    (if (or (<= depth 0) (zerop (random 4)))
        (if (< (random 10) 7) (pick vars) (pick '(1 2 -3 0.5d0 -0.25d0)))
        (ecase (pick '(:sum :sum :fold :select :if :width :nested))
          (:sum (list (pick '(+ - *)) (term) (term)))
          (:fold (list (pick '(min max)) (term) (term)))
          (:select `(select (,(pick '(< <= >)) ,(term) ,(term)) ,(term) ,(term)))
          ;; What asks for a width, 1 in every iteration.
          (:if `(if (= (length ,(pick vars)) 1) ,(term) ,(term)))
          (:width `(+ ,(term) ,(if (zerop (random 2)) `(rl-width ,(term)) `(length ,(pick vars)))))
          (:nested `(loop for j below 2 sum ,(random-loop-term (adjoin 'j vars) (1- depth))))))))

(defun lisp-loop-term (form)
  "FORM, from RANDOM-LOOP-TERM or a LOOP of them, for Lisp."
  (cond ((atom form) form)
        ((member (first form) '(rl-width length)) 1)
        ((eq (first form) 'select) (cons 'if (mapcar #'lisp-loop-term (rest form))))
        (t (mapcar #'lisp-loop-term form))))

(defun random-loop-case ()
  "(state loop value stateful): a random LOOP, COUNT its count, and the value of the ugen
that runs it; LOOP is NIL when VALUE holds it. STATEFUL: its terms have a memory, which
LISP-LOOP-TERM does not compute."
  (flet ((chance (n) (zerop (random n)))
         (test (vars) `(when (> ,(random-loop-term vars 1) ,(random-loop-term vars 1)))))
    (let* ((across (chance 3))
           (head `(loop for i below count ,@(when across '(for x across #(3 -1 0.5d0 2 7)))))
           (vars (list* 'i 'a (when across '(x)))))
      (if (chance 2)
          ;; DO: three variables and an array, some set to each other's values.
          (let ((all (append '(s r q (aref v 0) (aref v 2)) vars)))
            (flet ((setting ()
                     `(setf ,@(loop repeat (1+ (random 2))
                                    append (list (elt all (random 5))
                                                 (if (chance 2)
                                                     (elt all (random 5))
                                                     `(max -100 (min 100 ,(random-loop-term all 2)))))))))
              (list '((state (s 1) (r 2) (q -3) (v #(4 5 6))))
                    `(,@head ,@(when (chance 3) (test all))
                             do (let ((o ,(elt all (random 5))))
                                  ,@(loop repeat (1+ (random 3)) collect (setting))
                                  (setf ,(elt all (random 5)) o)))
                    '(+ s (* 3 r) (* 7 q) (* 11 (aref v 0)) (* 13 (aref v 1)) (* 17 (aref v 2)))
                    nil)))
          (let* ((stateful (chance 4))
                 (kind (elt '(sum sum maximize minimize collect) (random 5)))
                 (term (random-loop-term vars 3))
                 (form `(,@head ,@(when (chance 3) (test vars))
                                ,kind ,(if stateful `(onepole ,term 500) term))))
            (list '() nil (if (eq kind 'collect) `(rl-total ,form) `(+ 0 ,form)) stateful))))))

(defun random-loop-reference (case inputs count)
  "The output of the ugen of CASE in Lisp, for one channel INPUTS."
  (destructuring-bind (state loop value stateful) case
    (declare (ignore stateful))
    (let ((step (let ((*error-output* (make-broadcast-stream)))
                  (handler-bind ((warning #'muffle-warning))
                    (compile nil
                             `(lambda (count)
                                (declare (ignorable count) (sb-ext:muffle-conditions sb-ext:compiler-note))
                                (let ,(loop for (name init) in (rest (first state))
                                            collect (list name (if (vectorp init) `(copy-seq ,init) init)))
                                  (flet ((rl-total (terms) (+ (reduce #'+ terms) (* 100 (list-length terms)))))
                                    (declare (ignorable #'rl-total))
                                    (lambda (a)
                                      (declare (ignorable a))
                                      ,(lisp-loop-term loop)
                                      ;; MAXIMIZE of nothing is NIL in Lisp.
                                      ,(let ((value (lisp-loop-term value)))
                                         (if state value `(+ 0 (or ,(if (eq (first value) '+) (third value) value)
                                                                   0)))))))))))))
      (let ((step (funcall step count)))
        (map 'vector (lambda (a) (coerce (funcall step a) 'double-float)) inputs)))))

(defun check-random-loops (seed cases)
  "Checks CASES random loops of SEED, with a count of 5 and a runtime count of 5, 2 and
0, on two channels."
  (let* ((*random-state* (sb-ext:seed-random-state seed))
         (cases (loop repeat cases collect (random-loop-case)))
         (inputs (list (am:white-noise 6 :seed (+ seed 1)) (am:white-noise 6 :seed (+ seed 2))))
         (names (loop for k below (length cases)
                      collect (cons (intern (format nil "RL-C~D" k) :nami-engine/measure-tests)
                                    (intern (format nil "RL-R~D" k) :nami-engine/measure-tests)))))
    (at::with-scratch-synthdef-cache (cache)
      (unwind-protect
           (flet ((body (case count)
                    (destructuring-bind (state loop value stateful) case
                      (declare (ignore stateful))
                      (labels ((counted (form)
                                 (cond ((atom form) form)
                                       ((and (eq (first form) 'loop) (member 'count form))
                                        ;; :MAX follows the FOR clauses.
                                        (let ((at (position-if (lambda (x)
                                                                 (member x '(when do sum maximize minimize collect)))
                                                               form)))
                                          `(,@(subst-if (first count) (lambda (x) (eq x 'count)) (subseq form 0 at))
                                            ,@(rest count) ,@(nthcdr at form))))
                                       (t (mapcar #'counted form)))))
                        `(,@state ,@(when loop (list (counted loop))) ,(counted value)))))
                  (run (name simd &rest args)
                    (am:run-synthdef name :frames 6 :simd simd :inputs inputs :args args)))
             (nami::register-ugen 'rl-width '((xs :expand nil)) '((f64 (length xs))))
             (nami::register-ugen 'rl-total '((xs :type (array :max 5)))
                                  '((+ (mix (channels xs)) (* 100 (length xs)))))
             (loop for case in cases
                   for (constant . runtime) in names
                   do (nami::register-ugen constant '(a (n :expand nil)) (body case '(5)))
                      (nami::register-ugen runtime '(a (n :expand nil)) (body case '((i64 n) :max 5))))
             (flet ((synth (name ugens)
                      (nami::define-synthdef name '((n 5))
                        `((out 0 (list ,@(loop for u in ugens
                                               append (loop for k below 2
                                                            collect `(chan (,u (list ,@(input-forms 2 0)) n) ,k))))))
                        :internal t)))
               (synth 'rl-constant (mapcar #'car names))
               (synth 'rl-runtime (mapcar #'cdr names)))
             (flet ((check (outs want what simd)
                      (loop for case in cases
                            for k from 0
                            do (loop for input in inputs
                                     for want in (nth k want)
                                     for got = (pop outs)
                                     do (when want
                                          (false (mismatch got want :test #'=)
                                                 "seed ~D, case ~D, ~A ~:[scalar~;SIMD~]: ~S"
                                                 seed k what simd case))))))
               (let ((constant (run 'rl-constant nil)))
                 (loop for got in (list (run 'rl-constant t) (run 'rl-runtime nil :n 5) (run 'rl-runtime t :n 5))
                       for what in '("constant, SIMD" "runtime, scalar" "runtime, SIMD")
                       do (loop for g in got
                                for c in constant
                                for k from 0
                                do (false (first-mismatch g c) "seed ~D, case ~D, ~A: ~S" seed (floor k 2) what
                                          (nth (floor k 2) cases)))))
               (dolist (n '(5 2 0))
                 (let ((want (loop for case in cases
                                   collect (if (fourth case)
                                               '(nil nil)
                                               (loop for input in inputs
                                                     collect (random-loop-reference case input n))))))
                   (when (= n 5) (check (run 'rl-constant nil) want "constant, Lisp" nil))
                   (dolist (simd '(nil t))
                     (check (run 'rl-runtime simd :n n) want (format nil "n = ~D, Lisp" n) simd))))))
        (dolist (name (list* "RL-WIDTH" "RL-TOTAL"
                             (loop for (c . r) in names append (list (symbol-name c) (symbol-name r)))))
          (remhash name nami::*ugens*))))))

(define-test loop-random-bodies
  (check-random-loops 1 30)
  (check-random-loops 2 30))

;;; A FROM count beyond the i64 range saturates instead of wrapping to a
;;; negative count: it runs the maximum.

(define-test loop-from-count-saturates
  (at::with-scratch-synthdef-cache (cache)
    (nami::define-synthdef 'loop-fc '((m 0) (n 3))
      '((out 0 (list (loop for i from 0 to n :max 8 sum 1)
                     (loop for i from -1 below n :max 8 sum 1)
                     (loop for i from m below n :max 8 sum 1)
                     (loop for i from m to n :max 8 sum 1)))))
    (let ((inf sb-ext:double-float-positive-infinity)
          (-inf sb-ext:double-float-negative-infinity))
      (dolist (simd '(t nil))
        (flet ((run (m n) (mapcar (lambda (v) (aref v 0))
                                  (am:run-synthdef 'loop-fc :frames 1 :simd simd :args (list :m m :n n)))))
          (is equal '(4d0 4d0 3d0 4d0) (run 0d0 3d0))
          (is equal '(8d0 8d0 8d0 8d0) (run 0d0 inf))
          (is equal '(8d0 8d0 8d0 8d0) (run 0d0 1d19))
          (is equal '(8d0 8d0 8d0 8d0) (run -inf inf))
          (is equal '(8d0 8d0 8d0 8d0) (run -1d19 1d19))
          (is equal '(0d0 0d0 0d0 0d0) (run 0d0 -inf))
          (is equal '(0d0 0d0 0d0 0d0) (run 0d0 -1d19))
          (is equal '(0d0 0d0 0d0 0d0) (run inf -inf))
          (is equal '(1d0 1d0 0d0 1d0) (run 0d0 0d0)))))))

;;; Compile errors: a runtime count with no maximum, and anything outside the
;;; subset.

(define-test loop-errors
  (let ((m (loop-compile-message '((n 4)) '((out 0 (loop for i below n sum i))))))
    (true (and m (search "parameter n has no range" m) (search ":MAX" m)) "~S" m))
  (let ((m (loop-compile-message '((n :range (0 100000))) '((out 0 (loop for i below n sum 1))))))
    (true (and m (search ":MAX" m) (search "4096" m)) "~S" m))
  (dolist (body '((loop for i below 4 while (< i 2) sum i)
                  (loop for i below 4 sum i into s)
                  (loop named foo for i below 4 sum i)
                  (loop for i below 4 do (return i))
                  (loop for i in (list 1 2) sum i)
                  (loop repeat 4 sum 1)
                  (loop for i below 4 :max x sum i)
                  (loop for i below 4 :max 0 sum i)))
    (let ((m (loop-compile-message '((x 1)) `((out 0 ,body)))))
      (true (and m (search "SUM" m) (search "COLLECT" m) (search "ACROSS" m)) "~S: ~S" body m)))
  ;; A literal :MAX is at most 4096.
  (true (null (loop-compile-message '((n 4)) '((out 0 (loop for i below n :max 4096 sum 1)))))
        "a :MAX of 4096 compiles")
  (let ((m (loop-compile-message '((n 4)) '((out 0 (loop for i below n :max 4097 sum 1))))))
    (true (and m (search ":MAX 4097" m) (search "(LOOP FOR I BELOW N :MAX 4097 SUM 1)" m) (search "4096" m))
          "~S" m))
  ;; A runtime loop in a runtime loop's body.
  (let ((m (loop-compile-message '((n 4))
                                 '((out 0 (loop for i below n :max 4
                                                sum (loop for j below i :max 4 sum (f64 j))))))))
    (true (and m (search "inside" m)) "~S" m)))
