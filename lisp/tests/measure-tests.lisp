(defpackage #:nami-engine/measure-tests
  (:use #:cl #:parachute)
  (:local-nicknames (#:am #:nami-engine/measure) (#:at #:nami-engine/tests) (#:bt2 #:bordeaux-threads-2)))

(in-package #:nami-engine/measure-tests)

;;; The harness library (harness/harness.odin) through its Lisp bindings
;;; (lisp/measure/harness.lisp). The test-tone definition, the scratch build
;;; cache and the reference renderer come from nami-engine/tests.

(defmacro with-test-tone-library ((lib block-size) &body body)
  `(at::with-scratch-synthdef-cache (cache)
     (at::define-test-tone)
     (let ((,lib (am:open-synthdef-library (nami:build-synthdef 'at::test-tone :block-size ,block-size)
                                           :block-size ,block-size)))
       (unwind-protect (progn ,@body)
         (am:close-synthdef-library ,lib)))))

(define-test harness-matches-engine
  ;; The plan 1 score: start at sample 100, cutoff to 2000 at sample 1000,
  ;; free at 4000 (the run stops there).
  (with-test-tone-library (lib 64)
    (multiple-value-bind (ref-left ref-right) (at::reference-test-tone 4800)
      (let ((outs (am:run-synthdef lib :frames 4000
                                       :start-offset 100
                                       :args (list :freq at::*score-freq* :cutoff at::*score-cutoff*
                                                   :q at::*score-q* :amp at::*score-amp*)
                                       :events (list (list 1000 :cutoff at::*score-cutoff-2*)))))
        (is = 2 (length outs))
        (destructuring-bind (left right) outs
          (is = 4000 (length left))
          (true (typep left '(simple-array double-float (*))))
          (true (every #'zerop (subseq left 0 100)))
          ;; Bit for bit, as the engine matches the reference (e2e-tests.lisp).
          (flet ((mismatches (got want)
                   (loop for i from 100 below 4000
                         count (/= (nami::double-bits (aref got i)) (nami::double-bits (aref want i))))))
            (is = 0 (mismatches left ref-left) "left: ~D samples differ" (mismatches left ref-left))
            (is = 0 (mismatches right ref-right) "right: ~D samples differ" (mismatches right ref-right))))))))

(define-test harness-block-size-mismatch
  (with-test-tone-library (lib 64)
    (is = 64 (am:library-block-size lib))
    (let ((err (handler-case (progn (am:run-synthdef lib :frames 256 :block-size 128) nil)
                 (am:harness-error (e) e))))
      (true err "no harness-error")
      (when err
        (let ((msg (princ-to-string err)))
          (true (search "64" msg) "~S does not name 64" msg)
          (true (search "128" msg) "~S does not name 128" msg))))))

(define-test harness-load-block-size
  ;; ah_open passes the block size to every descriptor's load
  ;; (Load_Env.block_size); the harness reads it back from that Load_Env.
  (with-test-tone-library (lib 64)
    (is = 64 (am:library-load-block-size lib)))
  (with-test-tone-library (lib 128)
    (is = 128 (am:library-load-block-size lib)))
  (at::with-scratch-synthdef-cache (cache)
    (at::define-test-tone)
    (fail (am:open-synthdef-library (nami:build-synthdef 'at::test-tone :block-size 64) :block-size 48)
        am:harness-error)))

(define-test harness-event-checks
  (with-test-tone-library (lib 64)
    ;; An event at or after :frames is refused, not dropped.
    (fail (am:run-synthdef lib :frames 64 :events '((64 :cutoff 500d0))) am:harness-error)
    (fail (am:run-synthdef lib :frames 64 :events '((100 :cutoff 500d0))) am:harness-error)
    (true (am:run-synthdef lib :frames 64 :events '((63 :cutoff 500d0))))
    ;; frac must be in [0, 1); one that rounds to 1.0 as a single float is
    ;; clamped below 1 (ah_run would refuse 1.0).
    (fail (am:run-synthdef lib :frames 64 :events '((10 :cutoff 500d0 1))) am:harness-error)
    (fail (am:run-synthdef lib :frames 64 :events '((10 :cutoff 500d0 -0.5d0))) am:harness-error)
    (is = 1f0 (coerce 0.99999999d0 'single-float))
    (true (am:run-synthdef lib :frames 64 :events '((10 :cutoff 500d0 0.99999999d0))))))

(define-test run-synthdef-single-float-args
  ;; A single float parameter value means the double of its decimal, as PLAY
  ;; converts it: :q 0.707 gives 0.707d0, not 0.7070000171661377d0.
  (at::with-scratch-synthdef-cache (cache)
    (let ((lib (am:open-synthdef-library (nth-value 1 (nami:ugen-test-synthdef 'lpf :block-size 64))
                                         :block-size 64))
          (x (test-input-signal 2048)))
      (unwind-protect
           (flet ((run (&rest args)
                    (first (am:run-synthdef lib :frames 2048 :inputs (list x) :args args)))
                  (run-event (q)
                    (first (am:run-synthdef lib :frames 2048 :inputs (list x)
                                                :events (list (list 100 :q q))))))
             (let ((single (run :q 0.707f0))
                   (decimal (run :q 0.707d0))
                   (widened (run :q (coerce 0.707f0 'double-float))))
               (true (equalp single decimal) ":q 0.707 differs from :q 0.707d0")
               (false (equalp single widened) ":q 0.707 ran as ~A" (coerce 0.707f0 'double-float)))
             (true (equalp (run-event 0.707f0) (run-event 0.707d0))
                   "an event setting :q 0.707 differs from 0.707d0"))
        (am:close-synthdef-library lib)))))

(define-test harness-unknown-param
  (with-test-tone-library (lib 64)
    (fail (am:run-synthdef lib :frames 64 :args '(:nope 1d0)) am:harness-error)
    (fail (am:run-synthdef lib :frames 64 :events '((10 :nope 1d0))) am:harness-error)))

;;; Floating-point traps. SBCL enables the :invalid, :divide-by-zero and
;;; :overflow traps, and they apply to foreign code too; the harness masks
;;; them itself around synthdef code and restores Lisp's on every return.

(declaim (notinline fp-zero))
(defun fp-zero ()
  "0d0, from a call SBCL cannot fold, so (/ 1d0 (fp-zero)) divides at run time."
  0d0)

(declaim (notinline fp-square))
(defun fp-square (x)
  "X squared, by a call SBCL cannot fold or leave out."
  (declare (double-float x))
  (* x x))

(defun lisp-traps-division-by-zero-p ()
  "True when (/ 1d0 0d0) computed in Lisp now signals DIVISION-BY-ZERO."
  (handler-case (progn (/ 1d0 (fp-zero)) nil)
    (division-by-zero () t)))

(define-test traps-masked-in-harness
  ;; No with-float-traps-masked anywhere in these calls: Lisp's default traps
  ;; are on. An init-rate (load) 1 / 0 opens as +inf; a block-rate sqrt of -1
  ;; runs and outputs NaN.
  (true (lisp-traps-division-by-zero-p) "Lisp's divide-by-zero trap is not enabled to begin with")
  (at::with-scratch-synthdef-cache (cache)
    (nami:defsynth trap-init () (out 0 (/ 1 (- (sample-rate) (sample-rate)))))
    (nami:defsynth trap-body ((x -1)) (out 0 (sqrt x)))
    (flet ((run (name)
             (let ((lib (am:open-synthdef-library (nami:build-synthdef name :block-size 64)
                                                  :block-size 64)))
               (unwind-protect (first (am:run-synthdef lib :frames 64))
                 (am:close-synthdef-library lib)))))
      (let ((out (run 'trap-init)))
        (true (every (lambda (v) (= v sb-ext:double-float-positive-infinity)) out)
              "1 / 0 at init is not +inf on every sample"))
      (let ((out (run 'trap-body)))
        (true (every #'sb-ext:float-nan-p out) "sqrt of -1 is not NaN on every sample"))))
  (true (lisp-traps-division-by-zero-p) "Lisp's divide-by-zero trap is off after the harness calls"))

(define-test overflow-and-nan-in-harness
  ;; The same for the :overflow trap: 1e200 * 1e200 is +inf at init, block and
  ;; sample rate. An infinity less itself is NaN, and a NaN sent to a
  ;; parameter or an input comes out as NaN.
  (flet ((lisp-traps-overflow-p ()
           (handler-case (progn (fp-square 1d200) nil)
             (floating-point-overflow () t)))
         (all-p (predicate out) (every predicate out))
         (inf-p (v) (= v sb-ext:double-float-positive-infinity)))
    (true (lisp-traps-overflow-p) "Lisp's overflow trap is not enabled to begin with")
    (at::with-scratch-synthdef-cache (cache)
      (nami::define-synthdef 'trap-overflow '((x 1d200) (y 0))
        '((out 0 (let ((big (* 1d200 (/ (sample-rate) (sample-rate))))) (* big big)))
          (out 1 (* x x))
          (out 2 (* (%input 0) (%input 0)))
          (out 3 (- (* x x) (* x x)))
          (out 4 y)
          (out 5 (%input 1)))
        :internal t)
      (let* ((nan (sb-kernel:make-double-float #x7FF80000 0))
             (outs (am:run-synthdef 'trap-overflow :frames 64 :args (list :y nan)
                                                   :inputs (list (am::make-signal 64 1d200)
                                                                 (am::make-signal 64 nan)))))
        (loop for out in outs
              for (predicate what) in (list (list #'inf-p "+inf at init") (list #'inf-p "+inf at block rate")
                                            (list #'inf-p "+inf at sample rate")
                                            (list #'sb-ext:float-nan-p "inf - inf, NaN")
                                            (list #'sb-ext:float-nan-p "a NaN parameter")
                                            (list #'sb-ext:float-nan-p "a NaN input"))
              do (true (all-p predicate out) "not ~A on every sample: ~S" what (aref out 0)))))
    (true (lisp-traps-overflow-p) "Lisp's overflow trap is off after the harness calls")))

(define-test traps-restored-after-error
  ;; Review Focus 4: ah_start and ah_run fail (the instance started twice; run
  ;; before it is started), HARNESS-ERROR is signalled, and Lisp's traps are
  ;; still on after: the error paths restore the environment too.
  (with-test-tone-library (lib 64)
    (am:with-synthdef-instance (inst lib)
      (fail (am:render-synthdef-instance inst :frames 64) am:harness-error)
      (true (lisp-traps-division-by-zero-p) "traps off after a failing ah_run")
      (am:start-synthdef-instance inst)
      (fail (am:start-synthdef-instance inst) am:harness-error)
      (true (lisp-traps-division-by-zero-p) "traps off after a failing ah_start"))))

(define-test fft-from-lisp
  (let* ((n 1024)
         (x (make-array n :element-type 'double-float)))
    (dotimes (i n)
      (setf (aref x i) (sin (/ (* 2 pi 10 i) n))))
    (multiple-value-bind (re im) (am:fft-real x)
      (is = (1+ (/ n 2)) (length re))
      (is = (1+ (/ n 2)) (length im))
      (let ((mag (sqrt (+ (expt (aref re 10) 2) (expt (aref im 10) 2)))))
        (true (< (abs (- mag 512d0)) 1d-9) "magnitude at bin 10 is ~A" mag)))))

;;; FFT-REAL and IFFT-REAL with output arrays, and the inverse. What is exact
;;; is asserted exactly; the bounds on the rest are at least five times the
;;; worst measured.

(defun double-array (n &optional (fill 0d0))
  (make-array n :element-type 'double-float :initial-element fill))

(defun max-difference (a b)
  (loop for x across a for y across b maximize (abs (- x y))))

(define-test ifft-exact-spectra
  ;; Spectra whose inverse has no rounding: every bin 1 is an impulse, bin 0
  ;; alone is a constant, and bin n/2 alone alternates.
  (dolist (n '(2 4 8 64 2048))
    (let ((bins (1+ (/ n 2))))
      (let ((x (am:ifft-real (double-array bins 1d0) (double-array bins))))
        (true (typep x '(simple-array double-float (*))))
        (is = n (length x))
        (is = 1d0 (aref x 0))
        (true (every #'zerop (subseq x 1)) "n = ~D: the impulse is not zero after sample 0" n))
      (let ((re (double-array bins)))
        (setf (aref re 0) (float n 1d0))
        (true (every (lambda (v) (= v 1d0)) (am:ifft-real re (double-array bins)))
              "n = ~D: bin 0 is not a constant" n))
      (let ((re (double-array bins)))
        (setf (aref re (/ n 2)) (float n 1d0))
        (true (loop for v across (am:ifft-real re (double-array bins))
                    for want = 1d0 then (- want)
                    always (= v want))
              "n = ~D: bin n/2 does not alternate" n)))))

(define-test ifft-accepts-real-vectors
  (is equalp (am:ifft-real (double-array 3 1d0) (double-array 3))
      (am:ifft-real #(1 1 1) '(0 0 0))))

(define-test ifft-errors
  ;; The round trip, the difference from the private INVERSE-FFT-REAL, and a
  ;; cosine and a sine from their bins.
  (dolist (n '(2 4 8 64 1024 2048 4096 65536))
    (let ((x (am:white-noise n)))
      (multiple-value-bind (re im) (am:fft-real x)
        (let* ((y (am:ifft-real re im))
               (round-trip (max-difference x y))
               (against (max-difference y (am::inverse-fft-real re im n))))
          (is = n (length y))
          (true (< round-trip 1d-14) "n = ~D: round trip ~,2E" n round-trip)
          (true (< against 1d-14) "n = ~D: against inverse-fft-real ~,2E" n against)))))
  (let* ((n 1024) (re (double-array 513)) (im (double-array 513)))
    ;; 1/2 cos(bin 10) - 1/4 sin(bin 37)
    (setf (aref re 10) 256d0 (aref im 37) 128d0)
    (let ((want (double-array n)))
      (dotimes (i n)
        (setf (aref want i) (- (* 1/2 (cos (/ (* 2 pi 10 i) n))) (* 1/4 (sin (/ (* 2 pi 37 i) n))))))
      (let ((err (max-difference want (am:ifft-real re im))))
        (true (< err 5d-14) "known spectrum ~,2E" err)))))

(define-test ifft-ignores-end-imaginary-parts
  ;; A real signal's spectrum is real at bins 0 and n/2: whatever IM holds
  ;; there changes no bit of the result, which stays INVERSE-FFT-REAL's.
  (dolist (n '(2 2048))
    (multiple-value-bind (re im) (am:fft-real (am:white-noise n))
      (setf (aref im 0) 0d0 (aref im (/ n 2)) 0d0)
      (let ((want (am:ifft-real re im)))
        (loop for (first last) in '((3d0 0d0) (0d0 -5d0) (3d0 -5d0))
              do (setf (aref im 0) first (aref im (/ n 2)) last)
                 (let* ((y (am:ifft-real re im))
                        (err (max-difference y (am::inverse-fft-real re im n))))
                   (is equalp want y)
                   (true (< err 1d-14) "n = ~D, ends ~A and ~A: against inverse-fft-real ~,2E"
                         n first last err)))))))

(define-test fft-output-arrays
  ;; The arrays given are the ones returned, hold what a call without them
  ;; returns, bit for bit, and are overwritten by the next call.
  (dolist (n '(2 64 2048))
    (let* ((bins (1+ (/ n 2)))
           (re (double-array bins 9d0)) (im (double-array bins 9d0)) (x (double-array n 9d0)))
      (dolist (seed '(1 2))
        (let ((signal (am:white-noise n :seed seed)))
          (multiple-value-bind (want-re want-im) (am:fft-real signal)
            (multiple-value-bind (got-re got-im) (am:fft-real signal re im)
              (is eq re got-re)
              (is eq im got-im))
            (is equalp want-re re)
            (is equalp want-im im)
            (is eq x (am:ifft-real re im x))
            (is equalp (am:ifft-real want-re want-im) x)
            ;; The inverse leaves its spectrum alone.
            (is equalp want-re re)
            (is equalp want-im im)))))))

(define-test fft-refusals
  (let ((x (double-array 8)) (re (double-array 5)) (im (double-array 5)))
    ;; Sizes: the inverse's length is twice one less than the bins.
    (dolist (bins '(0 1 4 6 7))
      (fail (am:ifft-real (double-array bins) (double-array bins)) am:harness-error))
    (fail (am:fft-real (double-array 0)) am:harness-error)
    (fail (am:fft-real (double-array 1)) am:harness-error)
    (fail (am:fft-real (double-array 12)) am:harness-error)
    (fail (am:ifft-real re (double-array 3)) am:harness-error)
    (fail (am:ifft-real (double-array 3) im) am:harness-error)
    (fail (am:ifft-real #(1 :x 0) #(0 0 0)) am:harness-error)
    (fail (am:ifft-real #(1 0 0) #(0 :x 0)) am:harness-error)
    ;; Output arrays: the exact length and type, so nothing is written elsewhere.
    (dolist (bad (list (double-array 4) (double-array 6)
                       (make-array 5 :initial-element 0d0)
                       (make-array 5 :element-type 'single-float)
                       (make-array 5 :element-type 'double-float :adjustable t)
                       (make-array 5 :element-type 'double-float :fill-pointer 5)
                       (list 0d0 0d0 0d0 0d0 0d0)))
      (fail (am:fft-real x bad im) am:harness-error)
      (fail (am:fft-real x re bad) am:harness-error))
    (dolist (bad (list (double-array 7) (double-array 16)
                       (make-array 8 :initial-element 0d0)
                       (make-array 8 :element-type 'single-float)
                       (make-array 8 :element-type 'double-float :adjustable t)))
      (fail (am:ifft-real re im bad) am:harness-error))
    ;; One output without the other, or one array for both.
    (fail (am:fft-real x re) am:harness-error)
    (fail (am:fft-real x nil im) am:harness-error)
    (fail (am:fft-real x re re) am:harness-error)))

(define-test window-from-lisp
  (let ((w (am:window :hann 16)))
    (is = 16 (length w))
    (is = 0d0 (aref w 0))
    (is = 1d0 (aref w 8)))
  (is = 1d0 (aref (am:window :rect 8) 3))
  (fail (am:window :nope 8)))

(define-test window-kinds-and-parameters
  ;; Each keyword reaches its own window (the formulas are checked in
  ;; engine/dsp/dsp_test.odin): the value at x = 1/8 by the documented formula.
  (flet ((at-eighth (kind) (aref (am:window kind 64) 8))
         (c (k) (cos (* 2 pi k 1/8))))
    (loop for (kind want)
            in `((:rect 1d0) (:hann ,(- 0.5d0 (* 0.5d0 (c 1))))
                 (:blackman-harris ,(+ 0.35875d0 (* -0.48829d0 (c 1)) (* 0.14128d0 (c 2)) (* -0.01168d0 (c 3))))
                 (:bartlett 0.25d0)
                 (:hamming ,(- 0.54d0 (* 0.46d0 (c 1))))
                 (:blackman ,(+ 0.42d0 (* -0.5d0 (c 1)) (* 0.08d0 (c 2))))
                 (:blackman-nuttall ,(+ 0.3635819d0 (* -0.4891775d0 (c 1)) (* 0.1365995d0 (c 2))
                                        (* -0.0106411d0 (c 3))))
                 (:sine ,(sin (* pi 1/8)))
                 ;; 12 (1/8 - 1/2) = -4.5
                 ((:gaussian 3) ,(exp (/ (* -4.5d0 4.5d0) 18)))
                 ((:kaiser 0) 1d0)
                 ((:sinc 2) ,(/ (sin (* pi 3/2)) (* pi 3/2)))
                 ((:tukey 1/2) 0.5d0))
          for got = (at-eighth kind)
          do (true (< (abs (- got want)) 1d-14) "~S: ~A, formula ~A" kind got want)))
  ;; The defaults, and any real as a parameter.
  (loop for (name default) in `((:gaussian 2) (:kaiser ,(* 3 pi)) (:sinc 1) (:tukey 1/4))
        do (is equalp (am:window (list name default) 64) (am:window name 64) "default of ~S" name))
  (is equalp (am:window '(:tukey 0.25d0) 64) (am:window '(:tukey 1/4) 64))
  ;; Refused: malformed kinds, parameters where none is taken or out of range.
  (dolist (kind '(:nope (:nope 1) (:hann 1) (:kaiser) (:kaiser 6 7) (:kaiser . 6) (:kaiser :six) (:kaiser nil)
                  (:gaussian 0) (:gaussian -1) (:kaiser -1) (:kaiser 701) (:sinc 0) (:tukey -1/4) (:tukey 5/4)
                  nil "hann" 1))
    (fail (am:window kind 8) am:harness-error "~S accepted" kind)))

;;; Both libraries are loaded into this process. On Linux, a symbol both export
;;; is bound to whichever loaded first, so the harness ran the client's copy of
;;; Odin's runtime (tools/shared-library-exports.map).
#+linux
(define-test shared-libraries-export-only-their-c-functions
  (loop for (library prefix) in '(("client" "ac_") ("harness" "ah_"))
        for path = (merge-pathnames (format nil "build/libnami_~A.so" library) (nami:repository-root))
        for symbols = (mapcar (lambda (line) (subseq line (1+ (position #\Space line :from-end t))))
                              (uiop:run-program (list "nm" "-D" "--defined-only" (uiop:native-namestring path))
                                                :output :lines))
        do (true symbols "~A exports nothing" library)
           (is equal '() (remove-if (lambda (s) (uiop:string-prefix-p prefix s)) symbols)
               "~A exports more than ~A*" library prefix)))

;;; Test wrappers of ugens (lisp/src/compiler/wrap.lisp), run in the harness.

(defun input-spec (ugen name)
  (rest (at::ugen-input ugen name)))

(define-test wrapper-shape
  (at::with-scratch-synthdef-cache (cache)
    (multiple-value-bind (name path) (nami:ugen-test-synthdef 'lpf :block-size 64)
      (is equal '("freq" "q") (mapcar #'first (nami:synthdef-params name)))
      (is = 1 (nami:synthdef-num-outputs name))
      (let ((lib (am:open-synthdef-library path :block-size 64)))
        (unwind-protect
             (let ((info (aref (am:library-defs lib) 0)))
               (is = 1 (am:synthdef-info-num-in info))
               (is = 1 (am:synthdef-info-num-out info))
               (is equal '("freq" "q") (mapcar #'first (am:synthdef-info-params info)))
               (loop for (pname default min max) in (am:synthdef-info-params info)
                     for spec = (input-spec 'lpf pname)
                     do (is equal (getf spec :range) (list min max) "~A range" pname)
                        (is = (getf spec :default) default "~A default" pname)))
          (am:close-synthdef-library lib))))
    ;; A ranged :signal input (saw's freq) is a parameter, not an audio input.
    (multiple-value-bind (name path) (nami:ugen-test-synthdef 'saw :block-size 64)
      (is equal '("freq") (mapcar #'first (nami:synthdef-params name)))
      (let ((lib (am:open-synthdef-library path :block-size 64)))
        (unwind-protect
             (let ((info (aref (am:library-defs lib) 0)))
               (is = 0 (am:synthdef-info-num-in info))
               (is = 1 (am:synthdef-info-num-out info)))
          (am:close-synthdef-library lib))))))

(defun test-input-signal (frames)
  "A fixed input: two detuned sines and a step, deterministic."
  (let ((x (make-array frames :element-type 'double-float)))
    (dotimes (i frames x)
      (setf (aref x i) (+ (* 0.5d0 (sin (* 2 pi 220 (/ i 48000d0))))
                          (* 0.3d0 (sin (* 2 pi 3170 (/ i 48000d0))))
                          (if (< i 1000) 0d0 0.25d0))))))

(define-test reference-matches-emitted
  (at::with-scratch-synthdef-cache (cache)
    (let* ((frames 4096)
           (x (test-input-signal frames))
           (meta (nami:ugen-metadata 'lpf))
           (freq (getf (input-spec 'lpf "freq") :default))
           (q (getf (input-spec 'lpf "q") :default))
           (lib (am:open-synthdef-library (nth-value 1 (nami:ugen-test-synthdef 'lpf :block-size 64))
                                          :block-size 64)))
      (unwind-protect
           (let ((got (first (am:run-synthdef lib :frames frames :inputs (list x))))
                 (ref (funcall (getf meta :reference) 48000d0)))
             (is = frames (length got))
             (let ((mismatches
                     (loop for i below frames
                           for want = (funcall ref (list (aref x i) freq q))
                           unless (= (nami::double-bits want) (nami::double-bits (aref got i)))
                             collect (list i (aref got i) want))))
               (true (null mismatches) "~D samples differ, first ~S" (length mismatches)
                     (first mismatches))
               (true (> (reduce #'max got :key #'abs) 0.1d0))))
        (am:close-synthdef-library lib)))))

;;; Each ugen's emitted code against its reference, bit for bit: the test
;;; wrapper at default parameters, with an event at sample 3000 setting every
;;; parameter (each ranged input) to another in-range value; unranged inputs
;;; read TEST-INPUT-SIGNAL.

(defparameter *event-values* '(("FREQ" . 2500d0) ("Q" . 3d0) ("WIDTH" . 0.25d0))
  "The value each parameter (by name) takes at the event.")

(defun check-ugen-matches-reference (ugen &key (frames 8192) (event-at 3000) (ftz t))
  (at::with-scratch-synthdef-cache (cache)
    (let* ((meta (nami:ugen-metadata ugen))
           (inputs (getf meta :inputs))
           (x (test-input-signal frames))
           (events
             (loop for (name . spec) in inputs
                   when (getf spec :range)
                     collect (let ((v (cdr (assoc (symbol-name name) *event-values*
                                                  :test #'string=)))
                                   (range (getf spec :range)))
                               (true v "no event value for ~A" name)
                               (true (< (first range) v (second range)) "~A out of range" name)
                               (true (/= v (getf spec :default)) "~A unchanged" name)
                               (list event-at (intern (symbol-name name) :keyword) v))))
           (lib (am:open-synthdef-library (nth-value 1 (nami:ugen-test-synthdef ugen :block-size 64))
                                          :block-size 64)))
      (unwind-protect
           (let* ((num-in (am:synthdef-info-num-in (aref (am:library-defs lib) 0)))
                  (got (first (am:run-synthdef lib :frames frames
                                                   :inputs (loop repeat num-in collect x)
                                                   :events events
                                                   :ftz ftz)))
                  (ref (funcall (getf meta :reference) 48000d0)))
             (is = frames (length got))
             (flet ((input-values (i)
                      ;; Every input's value at sample I, in declaration order.
                      (loop for (name . spec) in inputs
                            for event = (find (intern (symbol-name name) :keyword) events
                                              :key #'second)
                            collect (cond ((and event (>= i event-at)) (third event))
                                          ((getf spec :range)
                                           (nami::ugen-input-default (cons name spec)))
                                          (t (aref x i))))))
               (let ((mismatches
                       (loop for i below frames
                             for want = (funcall ref (input-values i))
                             unless (= (nami::double-bits want) (nami::double-bits (aref got i)))
                               collect (list i (aref got i) want))))
                 (true (null mismatches) "~A: ~D samples differ, first ~S" ugen
                       (length mismatches) (first mismatches))))
             (true (> (reduce #'max got :key #'abs) 0.05d0) "~A output is silent" ugen))
        (am:close-synthdef-library lib)))))

(define-test sin-osc-matches-reference (check-ugen-matches-reference 'sin-osc))
(define-test saw-matches-reference (check-ugen-matches-reference 'saw))
(define-test pulse-matches-reference (check-ugen-matches-reference 'pulse))
(define-test lf-saw-matches-reference (check-ugen-matches-reference 'lf-saw))
(define-test lf-pulse-matches-reference (check-ugen-matches-reference 'lf-pulse))
(define-test lpf-matches-reference (check-ugen-matches-reference 'lpf))
(define-test hpf-matches-reference (check-ugen-matches-reference 'hpf))
(define-test bpf-matches-reference (check-ugen-matches-reference 'bpf))
(define-test onepole-matches-reference (check-ugen-matches-reference 'onepole))

;;; Flush-to-zero (engine/fpenv): the harness flushes subnormals for the length
;;; of ah_start and ah_run, as the engine's threads do, and leaves the caller's
;;; mode as it found it.

(defun fp-modes ()
  "SBCL's floating-point modes without the sticky exception flags, which any
float operation may set."
  (let ((m (copy-list (sb-int:get-floating-point-modes))))
    (remf m :accrued-exceptions)
    (remf m :current-exceptions)
    m))

(defun subnormal-count (v)
  (count-if (lambda (x) (and (/= x 0d0) (< (abs x) least-positive-normalized-double-float))) v))

(define-test harness-flushes-denormals
  ;; Onepole at 20 Hz decays at 0.9974 per sample, so its output is subnormal
  ;; only after ~270,000 samples (not within 1 s: the output is about 1e-56
  ;; then). The tail is 8 s long, so the output crosses the subnormal range
  ;; (2.2e-308 down to 5e-324) around samples 270,000 to 285,000.
  (at::with-scratch-synthdef-cache (cache)
    (let* ((lib (am:open-synthdef-library (nth-value 1 (nami:ugen-test-synthdef 'onepole :block-size 64))
                                          :block-size 64))
           (frames (* 8 48000))
           (x (am:denormal-tail frames))
           (modes-before (fp-modes))
           (flush-before (am:ftz-enabled-p)))
      (unwind-protect
           (flet ((run (ftz)
                    (first (am:run-synthdef lib :frames frames :inputs (list x)
                                                :args '(:freq 20d0) :ftz ftz))))
             (is = 0 (subnormal-count (run t)) "FTZ on: subnormal output samples")
             (true (plusp (subnormal-count (run nil))) "FTZ off: no subnormal output at all")
             ;; SBCL's own mode is the same before and after.
             (false flush-before)
             (false (am:ftz-enabled-p))
             (is equal modes-before (fp-modes)))
        (am:close-synthdef-library lib)))))

(define-test ftz-keeps-reference-tests-exact
  ;; The reference signals reach no subnormal, so flushing changes nothing:
  ;; each ugen's output with FTZ on and with FTZ forced off is bit-equal to its
  ;; Lisp reference, hence to each other. The engine-side MATCHES-REFERENCE and
  ;; MATCHES-GOLDEN run with the engine's FTZ threads.
  (dolist (ugen '(sin-osc saw pulse lf-saw lf-pulse lpf hpf bpf onepole))
    (check-ugen-matches-reference ugen :ftz t)
    (check-ugen-matches-reference ugen :ftz nil)))

(define-test subtraction-and-division-match
  ;; Audio-rate (lf-saw) and control-rate operands, n-ary -, and / by a parameter.
  (at::with-scratch-synthdef-cache (cache)
    (nami:defsynth at::arith-run ((freq 300d0) (d 3d0) (c 0.25d0))
      (out 0 (list (- (lf-saw freq) c 0.125d0) (/ (lf-saw freq) d) (- d c) (/ c d))))
    (let ((lib (am:open-synthdef-library (nami:build-synthdef 'at::arith-run :block-size 64)
                                         :block-size 64)))
      (unwind-protect
           (let* ((frames 1000)
                  (outs (am:run-synthdef lib :frames frames :events '((500 :d 7d0))))
                  (saw (funcall (getf (nami:ugen-metadata 'lf-saw) :reference) 48000d0)))
             (is = 4 (length outs))
             (let ((mismatches '()))
               (dotimes (i frames)
                 (let* ((s (funcall saw (list 300d0)))
                        (d (if (< i 500) 3d0 7d0))
                        (want (list (- (- s 0.25d0) 0.125d0) (/ s d) (- d 0.25d0) (/ 0.25d0 d))))
                   (loop for w in want
                         for o in outs
                         for ch from 0
                         unless (= (nami::double-bits w) (nami::double-bits (aref o i)))
                           do (push (list ch i (aref o i) w) mismatches))))
               (true (null mismatches) "~D samples differ, first ~S"
                     (length mismatches) (first (last mismatches)))))
        (am:close-synthdef-library lib)))))

;;; Test signals and export (lisp/measure/signals.lisp, export.lisp).

(define-test white-noise-known-values
  ;; Expected values come from the reference C implementation, not from our
  ;; Lisp code. Regenerate with:
  ;;   cc -O1 -o "$TMPDIR/xoshiro-ref" tools/xoshiro-ref.c && "$TMPDIR/xoshiro-ref"
  (let ((x (am:white-noise 3 :seed 1))
        (want '(0.40584366631770097d0 0.040873239877713852d0 0.148211400039445d0)))
    (true (typep x '(simple-array double-float (*))))
    (loop for w in want for i from 0
          do (is = w (aref x i))))
  (let* ((n (expt 2 20))
         (x (am:white-noise n))
         (mean (/ (loop for v across x sum v) n)))
    (true (<= (abs mean) 0.005d0) "mean ~A" mean)
    (true (every (lambda (v) (and (>= v -1d0) (< v 1d0))) x))
    (true (equalp x (am:white-noise n)))
    (false (equalp x (am:white-noise n :seed 2)))))

(defun complex-product-ifft (a b)
  "Linear convolution of real vectors A and B through `am:fft-real`, with the
inverse transform done by forward transforms (y = Re(A' + jB')/N for a
Hermitian spectrum split as real and imaginary parts)."
  (let* ((len (+ (length a) (length b) -1))
         (size (loop with s = 2 while (< s len) do (setf s (* 2 s)) finally (return s)))
         (pa (make-array size :element-type 'double-float :initial-element 0d0))
         (pb (make-array size :element-type 'double-float :initial-element 0d0)))
    (replace pa a)
    (replace pb b)
    (multiple-value-bind (ar ai) (am:fft-real pa)
      (multiple-value-bind (br bi) (am:fft-real pb)
        (let ((yr (make-array size :element-type 'double-float))
              (yi (make-array size :element-type 'double-float)))
          ;; Full Hermitian spectrum of the product.
          (dotimes (k (1+ (floor size 2)))
            (setf (aref yr k) (- (* (aref ar k) (aref br k)) (* (aref ai k) (aref bi k)))
                  (aref yi k) (+ (* (aref ar k) (aref bi k)) (* (aref ai k) (aref br k)))))
          (loop for k from (1+ (floor size 2)) below size
                do (setf (aref yr k) (aref yr (- size k))
                         (aref yi k) (- (aref yi (- size k)))))
          ;; y[t] = (1/N) sum_m (yr cos(th) - yi sin(th)), th = 2 pi m t / N, for the
          ;; Hermitian Y; that is (Re DFT(yr)[t] + Im DFT(yi)[t]) / N, the spectra
          ;; of real inputs being extended past N/2 by conjugate symmetry.
          (multiple-value-bind (cr ci) (am:fft-real yr)
            (declare (ignore ci))
            (multiple-value-bind (dr di) (am:fft-real yi)
              (declare (ignore dr))
              (let ((out (make-array len :element-type 'double-float)))
                (dotimes (tt len out)
                  (let ((upper (> tt (floor size 2))))
                    (setf (aref out tt)
                          (/ (if upper
                                 (- (aref cr (- size tt)) (aref di (- size tt)))
                                 (+ (aref cr tt) (aref di tt)))
                             size))))))))))))

(define-test exp-sweep-deconvolves
  (let* ((n 8192) (sr 48000d0)
         (sweep (am:exp-sweep n 100d0 20000d0 sr :fade 400))
         (inverse (am:exp-sweep-inverse n 100d0 20000d0 sr))
         (y (complex-product-ifft sweep inverse))
         (peak-at (position (reduce #'max y :key #'abs) y :key #'abs)))
    (is = (1- n) peak-at)
    (let ((sidelobe (loop for i from 0 below (length y)
                          unless (<= (abs (- i peak-at)) 32)
                            maximize (abs (aref y i)))))
      (true (> (* 20 (log (/ (abs (aref y peak-at)) sidelobe) 10)) 40)
            "peak-to-sidelobe ~A dB" (* 20 (log (/ (abs (aref y peak-at)) sidelobe) 10))))))

(define-test exp-sweep-deconvolves-unfaded
  ;; Without a fade (the default) the abrupt ends ripple more, but the peak
  ;; is still at lag n - 1 and stands more than 35 dB above any sidelobe
  ;; more than 32 samples away.
  (let* ((n 8192) (sr 48000d0)
         (sweep (am:exp-sweep n 100d0 20000d0 sr))
         (inverse (am:exp-sweep-inverse n 100d0 20000d0 sr))
         (y (complex-product-ifft sweep inverse))
         (peak-at (position (reduce #'max y :key #'abs) y :key #'abs)))
    (is = (1- n) peak-at)
    (let* ((sidelobe (loop for i from 0 below (length y)
                           unless (<= (abs (- i peak-at)) 32)
                             maximize (abs (aref y i))))
           (ratio (* 20 (log (/ (abs (aref y peak-at)) sidelobe) 10))))
      (true (> ratio 35) "peak-to-sidelobe ~A dB" ratio))))

(define-test bin-sine-on-bin
  (let* ((n 1024) (bin 37)
         (x (am:bin-sine n bin)))
    (multiple-value-bind (re im) (am:fft-real x)
      (let ((total 0d0) (outside 0d0))
        (dotimes (k (length re))
          (let ((p (+ (expt (aref re k) 2) (expt (aref im k) 2))))
            (incf total p)
            (unless (= k bin) (incf outside p))))
        (true (< (* 10 (log (/ (max outside 1d-300) total) 10)) -200)
              "outside energy ~A dB" (* 10 (log (/ (max outside 1d-300) total) 10)))))
    ;; fft-size larger than n: the sine is still exactly on that bin of a bigger FFT.
    (let ((y (am:bin-sine 256 5 :fft-size 1024 :amp 0.5d0 :phase 0.25d0)))
      (is = 256 (length y))
      (is = (* 0.5d0 (sin 0.25d0)) (aref y 0)))))

(define-test basic-signals
  (is equalp #(0d0 0d0 2d0 0d0) (am:impulse 4 :at 2 :amp 2d0))
  (is equalp #(0d0 0d0 1d0 1d0) (am:step-signal 4 :at 2))
  (is equalp #(3d0 3d0) (am:dc 2 3d0))
  (is equalp #(0d0 0d0 0d0) (am:silence 3))
  (is equalp (am:linear-sweep 100 100d0 1000d0 48000d0) (am:linear-sweep 100 100d0 1000d0 48000d0))
  (is = 0d0 (aref (am:linear-sweep 10 100d0 1000d0 48000d0) 0))
  (true (typep (am:pink-noise 100) '(simple-array double-float (*))))
  (is = 100 (length (am:burst 100 :at 10 :length 20)))
  (is = 100 (length (am:click 100 :at 10)))
  (is = 64 (length (am:multitone 64 '(3 5 7)))))

(define-test denormal-tail-reaches-subnormal
  (let* ((x (am:denormal-tail 4096)))
    (is = 1d0 (aref x 0))
    (true (some (lambda (v) (and (/= v 0d0) (< (abs v) least-positive-normalized-double-float))) x))))

(define-test special-values-and-param-events
  (let ((sv (am:special-values)))
    (is equal '(:nan :+inf :-inf :huge :tiny) (mapcar #'car sv))
    (true (every (lambda (e) (= 64 (length (cdr e)))) sv)))
  (is equal '((10 :cutoff 5d0)) (am:param-step :cutoff 5d0 10))
  (let ((ev (am:param-ramp :cutoff 0d0 1d0 100 200 :steps 4)))
    (is = 4 (length ev))
    (is = 100 (first (first ev)))
    (is = 1d0 (third (car (last ev))))
    (true (every (lambda (e) (eq :cutoff (second e))) ev))))

(defun read-file-bytes (path)
  (with-open-file (s path :element-type '(unsigned-byte 8))
    (let ((v (make-array (file-length s) :element-type '(unsigned-byte 8))))
      (read-sequence v s)
      v)))

(define-test npy-roundtrip
  (let ((path (merge-pathnames (format nil "nami-npy-test-~D.npy" (get-universal-time))
                               (uiop:temporary-directory)))
        (x (make-array 4 :element-type 'double-float :initial-contents '(1d0 -2d0 0.5d0 3.25d0))))
    (unwind-protect
         (progn
           (am:write-npy path x)
           (let* ((b (read-file-bytes path))
                  (hlen (+ (aref b 8) (* 256 (aref b 9))))
                  (header (map 'string #'code-char (subseq b 10 (+ 10 hlen)))))
             (is equalp #(#x93 78 85 77 80 89 1 0) (subseq b 0 8))
             (is = 0 (mod (+ 10 hlen) 64))
             (true (search "'descr': '<f8'" header))
             (true (search "'shape': (4,)" header))
             (is char= #\Newline (char header (1- hlen)))
             (is = (+ 10 hlen 32) (length b))
             (dotimes (i 4)
               (let ((u 0))
                 (dotimes (j 8) (setf u (logior u (ash (aref b (+ 10 hlen (* 8 i) j)) (* 8 j)))))
                 (is = (aref x i)
                     (sb-kernel:make-double-float (let ((hi (ldb (byte 32 32) u)))
                                                    (if (logbitp 31 hi) (- hi (expt 2 32)) hi))
                                                  (ldb (byte 32 0) u)))))))
      (ignore-errors (delete-file path)))
    ;; Two channels: shape (2, 4).
    (unwind-protect
         (progn (am:write-npy path (list x x))
                (let* ((b (read-file-bytes path))
                       (header (map 'string #'code-char (subseq b 10 (+ 10 (aref b 8) (* 256 (aref b 9)))))))
                  (true (search "'shape': (2, 4)" header))))
      (ignore-errors (delete-file path)))))

(define-test wav-layout
  (let ((path (merge-pathnames (format nil "nami-wav-test-~D.wav" (get-universal-time))
                               (uiop:temporary-directory)))
        (l (make-array 3 :element-type 'double-float :initial-contents '(0.5d0 0.25d0 -1d0)))
        (r (make-array 3 :element-type 'double-float :initial-contents '(1d0 2d0 3d0))))
    (flet ((u32 (b o) (loop for i below 4 sum (ash (aref b (+ o i)) (* 8 i))))
           (u16 (b o) (+ (aref b o) (* 256 (aref b (1+ o))))))
      (unwind-protect
           (dolist (fmt '(:f64 :f32))
             (am:write-wav path (list l r) 48000 :format fmt)
             (let* ((b (read-file-bytes path))
                    (bps (if (eq fmt :f64) 8 4))
                    (data (* 3 2 bps)))
               (is equalp #(82 73 70 70) (subseq b 0 4))
               (is = (+ 48 data) (u32 b 4))
               (is = 3 (u16 b 20))
               (is = 2 (u16 b 22))
               (is = 48000 (u32 b 24))
               (is = (* 48000 2 bps) (u32 b 28))
               (is = (* 2 bps) (u16 b 32))
               (is = (* 8 bps) (u16 b 34))
               (is = 3 (u32 b 44))
               (is = data (u32 b 52))
               (is = (+ 56 data) (length b))
               ;; interleaved: second frame, left sample is 0.25 in the first sample slot.
               (when (eq fmt :f32)
                 (is = (sb-kernel:make-single-float (let ((u (u32 b (+ 56 8)))) (if (logbitp 31 u) (- u (expt 2 32)) u)))
                     0.25f0))))
        (ignore-errors (delete-file path))))))

;;; Measurements (lisp/measure/measurements.lisp). Expected values are
;;; derived by hand from the filters' and signals' definitions.

(defun db (ratio) (* 20 (log ratio 10d0)))

(defmacro with-measurement-cache (&body body)
  `(at::with-scratch-synthdef-cache (cache)
     ,@body))

(define-test lpf-minus-3db-at-cutoff
  ;; The spec's example. At its cutoff the SVF lowpass has gain Q.
  (with-measurement-cache
    (let ((r (am:measure-response '(lpf :freq 1000 :q 0.707d0) :sample-rate 48000)))
      (am:assert-db (am:magnitude-at r 1000) -3.01 :tolerance 0.1)
      (am:assert-db (am:magnitude-at r 10000) -40 :at-most t)
      (true (<= (abs (- (am:magnitude-at r 1000) (db 0.707d0))) 0.01d0)
            "magnitude at 1 kHz ~A dB" (am:magnitude-at r 1000))
      ;; Second-order lowpass: phase -pi/2 at the cutoff, 0 at DC.
      (true (<= (abs (- (am:phase-at r 1000) (- (/ pi 2)))) 0.01d0)
            "phase at 1 kHz ~A" (am:phase-at r 1000))
      (true (<= (abs (am:phase-at r 0)) 1d-9) "phase at DC ~A" (am:phase-at r 0))
      (am:assert-db (am:magnitude-at r 0) 0 :tolerance 0.001))))

(define-test onepole-cutoff
  ;; b = exp(-2 pi f/sr); |H|^2 = (1-b)^2 / (1 - 2b cos w + b^2) = 1/2 at
  ;; cos w = (1 + b^2 - 2(1-b)^2) / 2b: 1001.431 Hz for f = 1000 at 48 kHz
  ;; (between bins of the 65536-point response).
  (with-measurement-cache
    (let* ((sr 48000d0)
           (b (exp (/ (* -2 pi 1000) sr)))
           (want (/ (* sr (acos (/ (- (+ 1 (* b b)) (* 2 (expt (- 1 b) 2))) (* 2 b)))) (* 2 pi)))
           (f (am:characteristic-frequency '(onepole :freq 1000) :cutoff :sample-rate 48000)))
      (true (<= (abs (- want 1001.431d0)) 0.001d0) "exact cutoff ~A Hz" want)
      (true (<= (abs (- f 1000)) 2) "cutoff ~A Hz" f)
      (true (<= (abs (- f want)) 0.01d0) "cutoff ~A Hz, want ~A" f want))))

(define-test onepole-group-delay-at-dc
  ;; H = (1-b) / (1 - b z^-1): group delay b/(1-b) samples at DC.
  (with-measurement-cache
    (let* ((b (exp (/ (* -2 pi 1000) 48000d0)))
           (want (/ b (- 1 b)))
           (r (am:measure-response '(onepole :freq 1000) :sample-rate 48000))
           (got (am:group-delay-at r 0)))
      (true (<= (abs (- got want)) 0.01d0) "group delay ~A, want ~A" got want))))

(defun svf-highpass-cutoff (freq q sr)
  "The -3.01 dB frequency of the SVF highpass at FREQ, Q (bilinear, prewarped
at FREQ): the analog prototype s^2 / (s^2 + s/Q + 1) is at half power where
W^2 = u solves u^2 + (2 - 1/Q^2) u - 1 = 0, and W = tan(pi f/sr) / tan(pi
FREQ/sr)."
  (let* ((b (- 2 (/ 1 (* q q))))
         (u (/ (+ (- b) (sqrt (+ (* b b) 4))) 2))
         (w (sqrt u)))
    (/ (* sr (atan (* w (tan (/ (* pi freq) sr))))) pi)))

(define-test other-characteristic-frequencies
  ;; The hpf's -3.01 dB point is 1000.15 Hz (Q 0.707 is just under 1/sqrt 2);
  ;; the SVF bandpass peaks at FREQ exactly (bilinear, prewarped at FREQ).
  ;; Both are between bins (0.73 Hz) of the 65536-point response.
  (with-measurement-cache
    (let ((hpf (am:characteristic-frequency '(hpf :freq 1000 :q 0.707d0) :cutoff))
          (hpf-want (svf-highpass-cutoff 1000d0 0.707d0 48000d0))
          (bpf (am:characteristic-frequency '(bpf :freq 2000 :q 4) :center))
          (sin (am:characteristic-frequency '(sin-osc :freq 1000) :fundamental))
          (saw (am:characteristic-frequency '(saw :freq 440) :fundamental :sample-rate 44100)))
      (true (<= (abs (- hpf-want 1000)) 1) "exact hpf cutoff ~A" hpf-want)
      (true (<= (abs (- hpf hpf-want)) 0.01d0) "hpf cutoff ~A, want ~A" hpf hpf-want)
      (true (<= (abs (- bpf 2000)) 0.01d0) "bpf center ~A, want 2000" bpf)
      (true (<= (abs (- sin 1000)) 0.05d0) "sin-osc fundamental ~A" sin)
      (true (<= (abs (- saw 440)) 0.05d0) "saw fundamental ~A" saw))))

(define-test thd-of-pure-sine
  ;; Bin 1024 of 65536 at 48 kHz: f0 = 750 Hz, exactly on a bin.
  (let* ((n 65536) (sr 48000) (f0 (/ (* 1024 sr) n))
         (x (am:bin-sine n 1024)))
    (let ((thd (am:thd x sr f0)))
      (true (< thd -150) "pure sine THD ~A dB" thd))
    ;; x + 0.01 x^2 = x + 0.005 - 0.005 cos 2wt: second harmonic at 0.005.
    (let* ((y (map '(simple-array double-float (*)) (lambda (v) (+ v (* 0.01d0 v v))) x))
           (thd (am:thd y sr f0)))
      (true (<= (abs (- thd -46.0d0)) 0.5d0) "THD ~A dB, want -46.02" thd)
      (true (<= (abs (- thd (db 0.005d0))) 0.01d0) "THD ~A dB, want ~A" thd (db 0.005d0)))))

(define-test thd+n-of-noisy-sine
  ;; Uniform noise of amplitude a has power a^2/3; the unit sine has power
  ;; 1/2: THD+N = 10 log10(2a^2/3) = -61.76 dB for a = 0.001.
  (let* ((n 65536) (sr 48000) (f0 (/ (* 1024 sr) n))
         (x (am:bin-sine n 1024))
         (noise (am:white-noise n))
         (y (map '(simple-array double-float (*)) (lambda (s e) (+ s (* 0.001d0 e))) x noise))
         (want (* 10 (log (/ (* 2 1d-6) 3) 10d0))))
    (true (< (am:thd+n x sr f0) -150) "pure sine THD+N ~A" (am:thd+n x sr f0))
    (let ((got (am:thd+n y sr f0)))
      (true (<= (abs (- got want)) 0.5d0) "THD+N ~A dB, want ~A" got want))))

(defun sine-1000 (n &key (amp 1d0))
  "AMP sin(2 pi 1000 i / 48000), between bins of any power-of-two FFT."
  (let ((x (make-array n :element-type 'double-float)))
    (dotimes (i n x)
      (setf (aref x i) (* amp (sin (* 2 pi (/ (mod (* 1000 i) 48000) 48000d0))))))))

(defun energy (x) (loop for v across x sum (* v v)))

(define-test thd+n-non-bin-centred
  ;; 1000 Hz at 48 kHz is between bins. THD+N is the energy of the noise
  ;; added over that of the sine.
  (let* ((n 65536)
         (x (sine-1000 n))
         (noise (map '(simple-array double-float (*)) (lambda (e) (* 1d-3 e)) (am:white-noise n :seed 7)))
         (y (map '(simple-array double-float (*)) #'+ x noise))
         (want (* 10 (log (/ (energy noise) (energy x)) 10d0))))
    (let ((pure (am:thd+n x 48000 1000)))
      (true (< pure -150) "pure non-bin sine THD+N ~A dB" pure))
    (let ((got (am:thd+n y 48000 1000)))
      (true (<= (abs (- got want)) 1) "THD+N ~A dB, want ~A" got want))))

(define-test thd-non-bin-centred
  ;; x + 0.01 x^2 at 1000 Hz: second harmonic 0.005, -46.02 dB; and a sine
  ;; plus its second harmonic at 1e-5: -100 dB.
  (let* ((n 65536)
         (x (sine-1000 n))
         (y (map '(simple-array double-float (*)) (lambda (v) (+ v (* 0.01d0 v v))) x))
         (z (let ((v (copy-seq x)))
              (dotimes (i n v)
                (incf (aref v i) (* 1d-5 (sin (* 2 pi (/ (mod (* 2000 i) 48000) 48000d0)))))))))
    (let ((got (am:thd y 48000 1000)))
      (true (<= (abs (- got (db 0.005d0))) 0.01d0) "THD ~A dB, want ~A" got (db 0.005d0)))
    (let ((got (am:thd z 48000 1000)))
      (true (<= (abs (- got -100)) 0.1d0) "THD ~A dB, want -100" got))))

(define-test fitted-f0-far-from-requested-errors
  ;; The sine is at 1000 Hz; 1003 Hz is about 4 bins (of 0.73 Hz) away.
  (let ((x (sine-1000 65536)))
    (dolist (fn (list #'am:alias-energy #'am:thd+n))
      (let ((msg (error-message (lambda () (funcall fn x 48000 1003)))))
        (true msg "no measurement-error")
        (when msg
          (true (search "1003" msg) "~S does not name 1003" msg)
          (true (search "1000.0" msg) "~S does not name the fitted 1000" msg))))))

(define-test onepole-group-delay-non-bin-centred
  ;; H = (1-b) / (1 - b e^-jw): group delay (b cos w - b^2) / (1 - 2b cos w + b^2).
  (with-measurement-cache
    (let ((r (am:measure-response '(onepole :freq 1000) :sample-rate 48000))
          (b (exp (/ (* -2 pi 1000) 48000d0))))
      (dolist (hz '(1000 3333.3d0))
        (let* ((w (/ (* 2 pi hz) 48000d0))
               (want (/ (- (* b (cos w)) (* b b)) (+ 1 (* -2 b (cos w)) (* b b))))
               (got (am:group-delay-at r hz)))
          (true (<= (abs (- got want)) 0.001d0) "group delay at ~A Hz ~A, want ~A" hz got want))))))

(define-test cutoff-of-bandpass-errors
  (with-measurement-cache
    (fail (am:characteristic-frequency '(bpf :freq 2000 :q 4) :cutoff) am:measurement-error)))

(define-test snr-dc-onset-stable
  (let* ((ref (am:bin-sine 4096 10))
         (sig (map '(simple-array double-float (*)) (lambda (v) (* 1.001d0 v)) ref)))
    ;; Error 0.001 ref: SNR 60 dB.
    (true (<= (abs (- (am:snr sig ref) 60)) 1d-6) "SNR ~A" (am:snr sig ref)))
  (is = 3d0 (am:dc-offset (am:dc 100 3d0)))
  (is = 0.5d0 (am:dc-offset (am:step-signal 100 :at 50)))
  (is = 17 (am:onset-sample (am:impulse 64 :at 17)))
  (is = 3 (am:onset-sample (am:impulse 64 :at 3 :amp 1d-6)))
  (is eql nil (am:onset-sample (am:impulse 64 :at 3 :amp 1d-12)))
  (is eql nil (am:onset-sample (am:silence 10)))
  (true (am:stable-p (am:white-noise 1000)))
  (false (am:stable-p (am:dc 10 2d6)))
  (true (am:stable-p (am:dc 10 2d6) :bound 1d7))
  (dolist (e (am:special-values))
    (if (member (car e) '(:tiny))
        (true (am:stable-p (cdr e)) "~A" (car e))
        (false (am:stable-p (cdr e)) "~A" (car e)))))

(define-test latency-of-delayed-impulse
  (is = 17 (am:measured-latency (am:impulse 1000 :at 17) (am:impulse 1000)))
  (is = 0 (am:measured-latency (am:impulse 1000) (am:impulse 1000)))
  ;; Noise delayed by 300 samples.
  (let* ((x (am:white-noise 4000))
         (y (make-array 4000 :element-type 'double-float :initial-element 0d0)))
    (replace y x :start1 300)
    (is = 300 (am:measured-latency y x))))

(define-test alias-energy-of-sin-osc
  (with-measurement-cache
    (flet ((osc (ugen freq)
             (am:ugen-output (list ugen :freq freq) 65536 :sample-rate 48000)))
      (let ((sin (am:alias-energy (osc 'sin-osc 1000) 48000 1000))
            (saw (am:alias-energy (osc 'lf-saw 5000) 48000 5000)))
        (true (< sin -120) "sin-osc alias energy ~A dB" sin)
        (true (> saw -40) "lf-saw alias energy ~A dB" saw)))))

(defun error-message (thunk)
  (handler-case (progn (funcall thunk) nil)
    (am:measurement-error (e) (princ-to-string e))))

(define-test short-signal-errors
  ;; 4 periods of 100 Hz at 48 kHz: 1920 samples.
  (let ((msg (error-message (lambda () (am:thd (am:bin-sine 100 1) 48000 100)))))
    (true msg "no measurement-error")
    (when msg (true (search "1920" msg) "~S does not name 1920" msg)))
  (let ((msg (error-message (lambda () (am:alias-energy (am:bin-sine 100 1) 48000 100)))))
    (true msg "no measurement-error")
    (when msg (true (search "1920" msg) "~S does not name 1920" msg)))
  (fail (am:measured-latency (am:silence 0) (am:impulse 10)) am:measurement-error)
  (fail (am:snr (am:silence 10) (am:silence 11)) am:measurement-error))

(define-test padding-reported
  (with-measurement-cache
    (let ((r (am:measure-response '(lpf :freq 1000 :q 0.707d0) :n 1000)))
      (is = 1000 (length (am:response-impulse-response r)))
      (is = 1024 (getf (am:response-info r) :fft-size))
      (is eq t (getf (am:response-info r) :padded)))
    (let ((r (am:measure-response '(lpf :freq 1000 :q 0.707d0) :n 1024)))
      (is = 1024 (getf (am:response-info r) :fft-size))
      (is eq nil (getf (am:response-info r) :padded))))
  ;; THD over 6 periods (between 4 and 8): zero-padded, and says so.
  (let ((x (am:bin-sine 2880 6 :fft-size 2880)))
    (multiple-value-bind (thd info) (am:thd x 48000 100)
      (true (realp thd))
      (is eq t (getf info :padded))
      (is = 4096 (getf info :fft-size))))
  (multiple-value-bind (thd info) (am:thd (am:bin-sine 65536 1024) 48000 750)
    (declare (ignore thd))
    (is eq nil (getf info :padded))
    (is = 65536 (getf info :fft-size))))

(define-test cost-is-measured
  :description "The one absolute timing bound among the tests, kept as an explicit
exception to \"tests assert ratios only\" (spec, Measurements, Cost): a
loose sanity bound (cost below 10,000 ns per sample) that catches gross
breakage such as a debug build or the wrong library."
  (with-measurement-cache
    (let ((ns (am:cost-ns-per-sample '(lpf :freq 1000) :frames 65536 :repeat 2)))
      (true (and (realp ns) (< 0 ns 10000)) "~A ns per sample" ns))))

(define-test assert-db-checks
  (true (am:assert-db -3.0 -3.01))
  (true (am:assert-db -50 -40 :at-most t))
  (true (am:assert-db -30 -40 :at-least t))
  ;; Outside a Parachute test a failed check signals.
  (let ((parachute:*context* nil))
    (fail (am:assert-db -3.5 -3.01) am:measurement-error)
    (fail (am:assert-db -30 -40 :at-most t) am:measurement-error)
    (fail (am:assert-db -50 -40 :at-least t) am:measurement-error)))

(define-test alias-energy-detects-inserted-tone
  ;; A unit sine at 1000 Hz plus a tone at 1733.3 Hz (no harmonic nearby) of
  ;; amplitude 1e-5: the tone's energy is 1e-10 of the sine's, -100 dB.
  (let* ((n 65536) (sr 48000d0)
         (x (make-array n :element-type 'double-float)))
    (dotimes (i n)
      (setf (aref x i) (+ (sin (* 2 pi (/ (mod (* 1000 i) 48000) 48000d0)))
                          (* 1d-5 (sin (/ (* 2 pi 1733.3d0 i) sr))))))
    (let ((got (am:alias-energy x 48000 1000)))
      (true (<= (abs (- got -100)) 1) "alias energy ~A dB, want -100 +- 1" got))))

(define-test harmonic-gram-closed-form
  ;; The closed-form Gram matrix of the harmonic fit against the direct sum
  ;; of products, at 1234.5 Hz (between bins) over 1000 samples, with the
  ;; frequency-derivative column for arbitrary previous coefficients. Entries
  ;; agree to 1e-9 relative to sqrt(G_ii G_jj), the scale of entry ij.
  (let* ((n 1000) (sr 48000d0) (f0 1234.5d0)
         (omega (/ (* 2 pi f0) sr))
         (harmonics (am::fittable-harmonics f0 sr n))
         (previous (am:white-noise (+ 1 (* 2 harmonics)) :seed 3)))
    (is = 19 harmonics)
    (dolist (prev (list nil previous))
      (let* ((m (+ 1 (* 2 harmonics) (if prev 1 0)))
             (closed (am::harmonic-gram n omega harmonics prev))
             (direct (am::harmonic-gram-direct n omega harmonics prev))
             (worst 0d0))
        (dotimes (i m)
          (dotimes (j m)
            (let ((scale (sqrt (* (aref direct (+ (* i m) i)) (aref direct (+ (* j m) j))))))
              (setf worst (max worst (/ (abs (- (aref closed (+ (* i m) j))
                                                (aref direct (+ (* i m) j))))
                                        scale))))))
        (true (<= worst 1d-9) "~:[without~;with~] the derivative column: worst relative error ~A"
              prev worst)))))

(defun periodic-saw (n p &key (shift 0))
  "y_t = 2 ((t + SHIFT) mod P) / P - 1, exactly periodic."
  (let ((x (make-array n :element-type 'double-float)))
    (dotimes (i n x)
      (setf (aref x i) (- (/ (* 2d0 (mod (+ i shift) p)) p) 1)))))

(define-test alias-energy-at-round-frequencies
  ;; When sr / (2 f0) is an integer a harmonic sits at Nyquist; it is left out
  ;; of the fit (with any within one bin of Nyquist) whichever side of f0 the
  ;; estimate falls, so its energy counts as alias energy.
  ;;
  ;; A saw repeating every P samples (P even), y_t = 2t/P - 1, has all its
  ;; energy on harmonics of sr/P; what is left is the Nyquist component
  ;; c (-1)^t, c = (1/P) sum y_t (-1)^t = -1/P, against a mean square of
  ;; (P^2 + 2) / (3 P^2): 10 log10(3 / (P^2 + 2)) dB, -39.31 dB for P = 160
  ;; (300 Hz at 48 kHz) and -35.23 dB for P = 100 (441 Hz at 44.1 kHz).
  ;;
  ;; The lf-saw ugen's output is periodic from its first period on, but its
  ;; first period may differ: at 300 Hz its phase reaches 0.99999999999999745,
  ;; not 1, after 160 steps and wraps a sample later, so x_0 = -1 where the
  ;; steady state has +1 (at 441 Hz, 44.1 kHz it wraps exactly). That
  ;; difference, energy E1 = sum_{t<P} (x_t - x_{t+P})^2 (4 at 300 Hz, 0 at
  ;; 441 Hz), is not periodic either. So the residual is n / P^2 (the Nyquist
  ;; component, the same for the shifted sequence) + E1 (less its tiny
  ;; projection on the harmonics), over the signal's energy.
  (loop for (sr p) in '((48000 160) (44100 100))
        do (let* ((n 65536)
                  (f0 (/ sr p))
                  (want (* 10 (log (/ 3d0 (+ (* p p) 2)) 10)))
                  (got (am:alias-energy (periodic-saw n p :shift 1) sr f0)))
             (true (<= (abs (- got want)) 0.01d0) "periodic saw at ~A Hz, ~A Hz: ~A dB, want ~A"
                   f0 sr got want)))
  (with-measurement-cache
    (loop for (sr p) in '((48000 160) (44100 100))
          do (let* ((n 65536)
                    (f0 (/ sr p))
                    (x (am:ugen-output (list 'lf-saw :freq f0) n :sample-rate sr))
                    (first-period (loop for i below p sum (expt (- (aref x i) (aref x (+ i p))) 2)))
                    (want (* 10 (log (/ (+ (/ n (* p p)) first-period) (energy x)) 10)))
                    (got (am:alias-energy x sr f0)))
               (true (<= (abs (- got want)) 0.1d0) "lf-saw ugen at ~A Hz, ~A Hz: ~A dB, want ~A (E1 ~A)"
                     f0 sr got want first-period))))
  ;; A pure sine at 300 Hz still measures clean.
  (let* ((n 65536)
         (x (make-array n :element-type 'double-float)))
    (dotimes (i n)
      (setf (aref x i) (sin (* 2 pi (/ (mod (* 300 i) 48000) 48000d0)))))
    (let ((got (am:alias-energy x 48000 300)))
      (true (< got -120) "pure 300 Hz sine alias energy ~A dB" got))))

;;; SWEEP-ALIAS-ENERGY. The only measured numbers asserted are M1's (plan 3b2).

(defun finite-p (x)
  (and (floatp x) (not (sb-ext:float-infinity-p x)) (not (sb-ext:float-nan-p x))))

(defun sweep-parts (from to samples sr)
  "The frequencies and phases of a sweep of SAMPLES samples, as the measurement makes them."
  (let ((f (am::sweep-frequencies (float from 1d0) (expt (/ (float to 1d0) from) (/ 1d0 samples)) samples)))
    (values f (am::sweep-phases f (float sr 1d0)))))

(defun harmonic-sweep (frequencies phases sr harmonics &key (gated t))
  "Harmonics 1 to HARMONICS of amplitude 1/k, each stopping at Nyquist unless
GATED is NIL (it then folds back)."
  (let ((x (make-array (length phases) :element-type 'double-float :initial-element 0d0)))
    (dotimes (i (length x) x)
      (loop for k from 1 to harmonics
            when (or (not gated) (< (* k (aref frequencies i)) (/ sr 2)))
              do (incf (aref x i) (/ (sin (* 2 pi k (aref phases i))) k))))))

(defun add-tone (x hz db sr)
  "X plus a sine of HZ whose energy is DB relative to X's."
  (let* ((tone (map-into (make-array (length x) :element-type 'double-float)
                         (let ((i -1)) (lambda () (sin (/ (* 2 pi hz (incf i)) sr))))))
         (gain (sqrt (/ (* (energy x) (expt 10d0 (/ db 10))) (energy tone)))))
    (map '(simple-array double-float (*)) (lambda (a b) (+ a (* gain b))) x tone)))

(define-test sweep-alias-known-answer
  ;; 100 Hz to 10 kHz in 2 s, 20 harmonics, and a tone at 7777.7 Hz (on no
  ;; harmonic for long) 60 dB below them. The limits are M1 of plan 3b2, on the
  ;; whole signal; what is left after the default settle is printed.
  (multiple-value-bind (f p) (sweep-parts 100 10000 96000 48000)
    (let* ((x (harmonic-sweep f p 48000 20))
           (with-tone (add-tone x 7777.7d0 -60 48000))
           (clean (am::sweep-alias-energy-of-signal x f p 48000d0))
           (toned (am::sweep-alias-energy-of-signal with-tone f p 48000d0)))
      (format t "~&sweep-alias-known-answer (M1): ~,4F dB with a tone at -60 dB, ~,4F dB without; ~
from sample 8192 on, ~,4F and ~,4F dB~%"
              toned clean
              (am::sweep-alias-energy-of-signal (subseq with-tone 8192) (subseq f 8192) (subseq p 8192) 48000d0)
              (am::sweep-alias-energy-of-signal (subseq x 8192) (subseq f 8192) (subseq p 8192) 48000d0))
      (true (<= (abs (- toned -60)) 0.5d0) "~A dB with a tone at -60 dB" toned)
      (true (<= clean -120) "~A dB without a tone" clean))))

(define-test sweep-alias-settle
  (with-measurement-cache
    (multiple-value-bind (f p) (sweep-parts 2000 10000 24000 48000)
      (flet ((reading (spec &rest keys)
               (apply #'am:sweep-alias-energy spec :from 2000 :seconds 1/2 keys))
             (from-sample (start &rest keys)
               ;; LF-SAW is exact: SWEEP-ALIAS-PHASE-MATCHES-OSCILLATORS.
               (apply #'am::sweep-alias-energy-of-signal
                      (map '(simple-array double-float (*)) (lambda (v) (- (* 2 v) 1)) (subseq p start))
                      (subseq f start) (subseq p start) 48000d0 keys)))
        ;; Counted from the first sample at 0, else from the sample SETTLE
        ;; gives, in the residual, the total and every frame; one FRAME by default.
        (is = (from-sample 0) (reading '(lf-saw) :settle 0))
        (is = (from-sample 8192) (reading '(lf-saw)))
        (is = (from-sample 4096 :frame 4096 :hop 1024) (reading '(lf-saw) :frame 4096 :hop 1024))
        (is = (from-sample 4800) (reading '(lf-saw) :settle 1/10))
        ;; To the nearest sample.
        (is = (from-sample 4800) (reading '(lf-saw) :settle 0.10001d0)))
      (unwind-protect
           (progn
             (eval '(nami:defugen settle-late (in)
                     :latency 16 (delay-n (onepole in 1000) (/ 16 (sample-rate)) :max 0.001d0)))
             (flet ((reading (spec &rest keys)
                      (apply #'am:sweep-alias-energy spec :input :in :from 1000 :seconds 1/2 keys)))
               ;; A one-pole starting from silence has a transient and no aliasing.
               (true (< (reading '(onepole)) (reading '(onepole) :settle 0)))
               ;; An infinity is an error even where nothing counts.
               (eval '(nami:defugen settle-infinite (in)
                       (state (n 0)) (let ((y (/ in n))) (setf n (+ n 1)) (+ (/ 1 n) (/ 1 (- n 1)) (* 0 y)))))
               (fail (reading '(settle-infinite)) am:measurement-error)
               ;; The declared latency is allowed for as well.
               (dolist (settle '(0 1/10))
                 (is = (reading '(onepole) :settle settle) (reading '(settle-late) :settle settle)))))
        (remhash "SETTLE-LATE" nami::*ugens*)
        (remhash "SETTLE-INFINITE" nami::*ugens*)))))

(define-test sweep-alias-harmonics-stop-at-nyquist
  ;; The same harmonics, folding back at Nyquist instead of stopping there:
  ;; the fit must not take the folded part for the harmonic.
  (multiple-value-bind (f p) (sweep-parts 1000 10000 24000 48000)
    (flet ((reading (gated)
             (am::sweep-alias-energy-of-signal (harmonic-sweep f p 48000 5 :gated gated) f p 48000d0)))
      (true (< (reading t) (reading nil))))
    ;; Harmonic 3 stops at the first sample where it is not below Nyquist.
    (let ((stops (am::harmonic-stops f 10000 8192 48000d0)))
      (is = 8192 (aref stops 1))
      (loop for k from 1 below (length stops)
            do (is = (loop for i below 8192 count (< (* k (aref f (+ 10000 i))) 24000)) (aref stops k)))
      (true (<= 24000 (* (length stops) (aref f 10000)))))))

(define-test sweep-alias-counts-every-sample-once
  ;; 20000 samples, frames of 4096 every 1500: starts 0, 1500 .. 15000, and
  ;; 15904 for the last samples. By hand from the frames' residuals, over the
  ;; energy of X less its mean.
  (multiple-value-bind (f p) (sweep-parts 1000 10000 20000 48000)
    (let* ((x (add-tone (harmonic-sweep f p 48000 5) 7777.7d0 -20 48000))
           (legendre (am::legendre-table 1 4096))
           (starts (append (loop for s from 0 to 15000 by 1500 collect s) '(15904)))
           (residuals (mapcar (lambda (s) (am::sweep-frame-residual x f p 48000d0 s legendre 'test)) starts))
           (mean (/ (reduce #'+ x) 20000))
           (sum 0d0))
      (dotimes (i 20000)
        (let ((values (loop for s in starts for r in residuals
                            when (< -1 (- i s) 4096) collect (expt (aref r (- i s)) 2))))
          (true (or values (error "sample ~D is in no frame" i)))
          (incf sum (/ (reduce #'+ values) (length values)))))
      (is = (am::power-db (/ sum (loop for v across x sum (expt (- v mean) 2))))
          (am::sweep-alias-energy-of-signal x f p 48000d0 :order 1 :frame 4096 :hop 1500)))))

(define-test sweep-alias-phase-matches-oscillators
  ;; The sweep in the synthdef, and the phases it drives an oscillator
  ;; through, are the measurement's bit for bit, first and last sample included.
  (with-measurement-cache
    (let ((ratio (expt 10d0 (/ 1d0 48000))))
      (multiple-value-bind (f p) (sweep-parts 1000 10000 48000 48000)
        (flet ((bits= (a b) (and (= (length a) (length b))
                                 (every (lambda (x y) (= (nami::double-bits x) (nami::double-bits y))) a b))))
          (multiple-value-bind (saw ramp) (am::swept-output '(lf-saw) :freq 1000d0 ratio 48000 48000d0 'test)
            (true (bits= f ramp))
            (true (bits= saw (map 'vector (lambda (v) (- (* 2 v) 1)) p))))
          (true (bits= (am::swept-output '(sin-osc :simd nil) :freq 1000d0 ratio 48000 48000d0 'test)
                       (map 'vector (lambda (v) (sin (* 2 pi v))) p))))))))

(define-test sweep-alias-drives
  (with-measurement-cache
    (unwind-protect
         (progn
           (eval '(nami:defugen sweep-clip (other in (drive :range (0 10) :default 1))
                   (let ((x (* drive in))) (+ other (/ x (+ 1 (abs x)))))))
           (eval '(nami:defugen sweep-clip-late (other in (drive :range (0 10) :default 1))
                   :latency 16
                   (delay-n (sweep-clip other in drive) (/ 16 (sample-rate)) :max 0.001d0)))
           (flet ((reading (spec &rest keys)
                    (apply #'am:sweep-alias-energy spec :from 2000 :seconds 1/2 keys)))
             ;; A naive oscillator aliases, a sine does not.
             (true (> (reading '(lf-saw)) (reading '(sin-osc))))
             (is = (reading '(lf-saw)) (reading '(lf-saw) :param :freq))
             (is = (reading '(lf-saw)) (reading '(lf-saw :simd nil)))
             ;; A waveshaper on its second audio input; driven harder it aliases more.
             (true (> (reading '(sweep-clip :drive 8) :input :in) (reading '(sweep-clip) :input :in)))
             ;; :LEVEL is the sine's amplitude: 1 by default, 4 like a drive of 4.
             (is = (reading '(sweep-clip) :input :in) (reading '(sweep-clip) :input :in :level 1))
             (is = (reading '(sweep-clip :drive 4) :input :in) (reading '(sweep-clip) :input :in :level 4))
             ;; A declared latency changes nothing.
             (is = (reading '(sweep-clip) :input :in) (reading '(sweep-clip-late) :input :in))))
      (remhash "SWEEP-CLIP" nami::*ugens*)
      (remhash "SWEEP-CLIP-LATE" nami::*ugens*))))

(defparameter *not-finite*
  (list sb-ext:double-float-positive-infinity sb-ext:single-float-positive-infinity
        (sb-kernel:make-double-float #x7ff80000 0) (sb-kernel:make-single-float #x7fc00000))
  "Infinities and NaNs. In a variable: SBCL can't compile a loop over the literal NaNs.")

(define-test sweep-alias-errors
  (with-measurement-cache
    (flet ((check (part spec &rest keys)
             (let ((msg (error-message (lambda () (apply #'am:sweep-alias-energy spec keys)))))
               (true (and msg (search "sweep-alias-energy: " msg) (search part msg))
                     "~S ~S: ~S does not say ~S" spec keys msg part))))
      (check "both :param :FREQ and :input :IN" '(onepole) :param :freq :input :in)
      (check "SAW has no parameter :CUTOFF; its inputs are freq." '(saw) :param :cutoff)
      (check "ONEPOLE has no input :X; its inputs are in freq." '(onepole) :input :x)
      (check ":IN of ONEPOLE is an audio input, not a parameter" '(onepole) :param :in)
      (check ":FREQ of ONEPOLE is a parameter, not an audio input" '(onepole) :input :freq)
      (check "gives :FREQ a value, but the sweep drives it" '(saw :freq 100))
      (check "no :input is given" '(saw) :level 1)
      (check ":level 0 is not a positive number" '(onepole) :input :in :level 0)
      (check "no ugen named NO-SUCH-UGEN" '(no-such-ugen))
      (dolist (from '(0 -1 :a)) (check (format nil ":from ~S is not a positive frequency" from) '(saw) :from from))
      (dolist (to '(100 50 nil)) (check (format nil ":to ~S is not a frequency above :from" to) '(saw) :to to))
      (check "is not below Nyquist, 24000.0 Hz" '(saw) :to 24000)
      ;; The range at the sweep's rate: SAW's goes up to Nyquist.
      (unwind-protect
           (progn
             (eval '(nami:defugen sweep-half ((freq :range (0 (:nyquist 1/2)))) (saw freq)))
             (eval '(nami:defugen sweep-fixed ((freq :range (0 24000))) (saw freq)))
             (check "leaves the range of :FREQ of SWEEP-HALF, 0.0 to 24000.0" '(sweep-half)
                    :to 30000 :sample-rate 96000)
             (check "leaves the range of :FREQ of SWEEP-FIXED, 0.0 to 24000.0" '(sweep-fixed)
                    :to 30000 :sample-rate 96000))
        (remhash "SWEEP-HALF" nami::*ugens*)
        (remhash "SWEEP-FIXED" nami::*ugens*))
      (true (finite-p (am:sweep-alias-energy '(saw) :from 2000 :to 30000 :sample-rate 96000
                                                    :seconds 8192/96000 :settle 0)))
      (check ":seconds 0 is not a positive number" '(saw) :seconds 0)
      (check ":order -1 is not an integer" '(saw) :order -1)
      (check ":hop 8193 is not an integer from 1 to :frame, 8192" '(saw) :hop 8193)
      (check ":hop 0 is not" '(saw) :hop 0)
      (dolist (settle '(-1 :a #c(1 1)))
        (check (format nil ":settle ~S is not a number of seconds" settle) '(saw) :settle settle))
      ;; An infinity or a NaN, single or double.
      (dolist (bad *not-finite*)
        (check ":SECONDS" '(saw) :seconds bad)
        (check "is not a finite number of seconds" '(saw) :seconds bad)
        (check ":SETTLE" '(saw) :settle bad)
        (check "is not a finite number of seconds" '(saw) :settle bad))
      (check "is not a finite number of seconds" '(saw) :settle sb-ext:double-float-negative-infinity)
      ;; An array input can't be swept, whichever way it is named.
      (unwind-protect
           (progn
             (eval '(nami:defugen sweep-array (in (gains :type (array :max 4)))
                     (* in (aref gains 0))))
             (dolist (how '(:param :input))
               (check ":GAINS of SWEEP-ARRAY is an array input: it cannot be swept" '(sweep-array) how :gains)))
        (remhash "SWEEP-ARRAY" nami::*ugens*))
      ;; Shorter than one frame; one frame exactly is enough.
      (check "8191 samples: at least 8192" '(saw) :from 2000 :seconds 8191/48000 :settle 0)
      (true (finite-p (am:sweep-alias-energy '(saw) :from 2000 :seconds 8192/48000 :settle 0)))
      ;; After the settle, one frame by default.
      (check "leaves 8191 samples: at least 8192" '(saw) :from 2000 :seconds 16383/48000)
      (true (finite-p (am:sweep-alias-energy '(saw) :from 2000 :seconds 16384/48000)))
      (check "leaves 0 samples: at least 8192" '(saw) :settle 3)
      ;; 240 harmonics below Nyquist, 1435 unknowns.
      (check "too many for a frame of 2048 samples" '(saw) :frame 2048)
      (check "the output is silent" '(onepole) :param :freq))
    (multiple-value-bind (f p) (sweep-parts 1000 10000 8192 48000)
      (let ((x (harmonic-sweep f p 48000 1)))
        (setf (aref x 8191) (sb-kernel:make-double-float #x7ff80000 0))
        (fail (am::sweep-alias-energy-of-signal x f p 48000d0) am:measurement-error)))))

;;; The band-limited oscillators, SAW and PULSE (ugen-library-blep.lisp), and the
;;; naive LF-SAW and LF-PULSE. M1 to M5 and M8 of plan 3b3 are printed,
;;; and asserted against the limits approved there.

(define-test lf-names
  ;; LF-SAW and LF-PULSE are the SAW and PULSE of before plan 3b3's Task 10: the
  ;; SHA-256 of these runs' bits were taken from commit 629a66d.
  (with-measurement-cache
    (dolist (width '(1 3))
      (dolist (nami:*simd* '(t nil))
        (nami:build-synthdefs (loop for ugen in '(lf-saw lf-pulse)
                                    collect (nami::define-ugen-test-synthdef ugen :width width))
                              :block-size 64)))
    (loop for (ugen want) in '((lf-saw "ff46f0354ff92226675057f1983b36cbcd00fd98220fdc6dbd249275340ecfcf")
                               (lf-pulse "390b80d13552a466b6e681a5373f06b53cbd55cebf6a521ac82947c5f8e5a07e"))
          do (is string= want (oscillator-digest ugen) "~A" ugen))))

(defun oscillator-digest (ugen)
  "The SHA-256 of the output bits of UGEN's test wrappers, one and three lanes
wide, with and without SIMD, at three sample rates; the parameters move at sample 1000."
  (nami::sha-256-hex
   (with-output-to-string (bits)
     (dolist (width '(1 3))
       (dolist (simd '(t nil))
         (dolist (sr '(44100 48000 96000))
           (let ((lib (am::open-ugen-wrapper ugen 64 sr :width width :simd simd)))
             (unwind-protect
                  (flet ((values-at (freqs widths)
                           (loop with freqs = (copy-list freqs) and widths = (copy-list widths)
                                 for (name) in (am:synthdef-info-params (am::library-default-info lib))
                                 collect (list (intern (string-upcase name) :keyword)
                                               (if (search "width" name) (pop widths) (pop freqs))))))
                    (dolist (out (am:run-synthdef
                                  lib :frames 4096
                                      :args (apply #'append (values-at '(440 157.3d0 9876.5d0) '(0.5d0 0.23d0 0.03d0)))
                                      :events (loop for value in (values-at '(5000.5d0 0 55.3d0) '(0.9d0 1 0))
                                                    collect (cons 1000 value))))
                      (loop for y across out do (format bits "~16,'0X" (nami::double-bits y)))))
               (am:close-synthdef-library lib)))))))))

(defun load-blep-script ()
  (load (merge-pathnames "tools/blep-coefficients.lisp" (nami:repository-root))))

(define-test blep-coefficients-current
  ;; tools/blep-coefficients.lisp computes the numbers that are checked in, on macOS.
  ;; It uses log, exp, sin and cos, whose last bits differ from one platform's libm to
  ;; another's, and the fit enlarges that: on Linux arm64 to 2.6e-12.
  (load-blep-script)
  (let ((rows (uiop:symbol-call '#:nami-blep '#:coefficients)))
    (is equal (mapcar #'length nami::*blep-coefficients*) (mapcar #'length rows))
    (let ((worst (loop for row in rows
                       for checked-in in nami::*blep-coefficients*
                       maximize (loop for x in row
                                      for y in checked-in
                                      maximize (abs (- x y))))))
      (format t "~&blep-coefficients-current: at most ~,2E from the script's~%" worst)
      (true (<= worst 1d-10)))))

(defun blep-kernel ()
  "The oscillators' kernel as the script computes it, 512 points a sample."
  (load-blep-script)
  (uiop:symbol-call '#:nami-blep '#:kernel))

(defparameter *blep-specs* '((saw) (pulse :width 1/2) (pulse :width 0.23d0))
  "What M1 and M2 measure.")

(defun kernel-spectrum ()
  "The spectrum of the oscillators' kernel, from the kernel itself and not from the
polynomials: a function of a frequency, from 0 to 1/2 of the sample rate, to a complex
number, 1 at 0."
  (let* ((kernel (blep-kernel))
         (step 8)                       ; of the kernel's 512 points a sample
         (size 4096)
         (table (make-array (+ size 2) :element-type '(complex double-float))))
    (declare (type (simple-array double-float (*)) kernel))
    (dotimes (i (length table))
      (let ((turn (/ (* -2 pi step i) (* 512 2 size))))
        (setf (aref table i) (loop for j below (length kernel) by step
                                   for k of-type fixnum from 0
                                   sum (* (aref kernel j) (cis (* turn k))) of-type (complex double-float)))))
    (let ((dc (aref table 0)))
      (lambda (f)
        (multiple-value-bind (i part) (floor (* f 2 size))
          (/ (+ (* (- 1 part) (aref table i)) (* part (aref table (1+ i)))) dc))))))

(defparameter *blep-sweep* '(:from 400 :to 10000 :order 5 :frame 2048 :hop 1024)
  "The settings of M1 and M3, those of docs/spec.md's SAW-ALIASING.")

(define-test sweep-floor
  ;; M3: a clean saw, built from its harmonics below Nyquist with the kernel's
  ;; spectrum, at the settings of SAW-PULSE-ALIAS-SWEEP. That starts 2048 samples in.
  (multiple-value-bind (f p) (sweep-parts 400 10000 96000 48000)
    (let ((spectrum (kernel-spectrum))
          (x (make-array 96000 :element-type 'double-float :initial-element 0d0)))
      (dotimes (i 96000)
        (setf (aref x i)
              (loop with relative = (/ (aref f i) 48000)
                    for k from 1
                    while (< (* k relative) 1/2)
                    sum (/ (imagpart (* (funcall spectrum (* k relative)) (cis (* -2 pi k (aref p i)))))
                           k))))
      (let ((reading (am::sweep-alias-energy-of-signal (subseq x 2048) (subseq f 2048) (subseq p 2048) 48000d0
                                                       :order 5 :frame 2048 :hop 1024)))
        (format t "~&sweep-floor (M3): ~,2F dB~%" reading)
        (true (<= reading -100) "~,2F dB" reading)))))

(define-test saw-pulse-alias-sweep
  ;; M1: the aliasing of a sweep from 400 Hz to 10 kHz.
  (with-measurement-cache
    (nami:build-synthdefs (loop for name in '(saw pulse)
                                for ugen = (nami::find-ugen name)
                                collect (am::define-sweep-synthdef ugen (am::named-input ugen :freq)))
                          :block-size 64)
    (dolist (spec *blep-specs*)
      (let ((reading (apply #'am:sweep-alias-energy spec *blep-sweep*)))
        (format t "~&saw-pulse-alias-sweep (M1): ~A ~,2F dB~%" spec reading)
        (true (<= reading -90) "~A: ~,2F dB" spec reading)))))

(defun prebuild-oscillators ()
  "Builds the one-lane test wrappers of the four oscillators, in one library."
  (nami:build-synthdefs (mapcar #'nami::define-ugen-test-synthdef '(saw pulse lf-saw lf-pulse)) :block-size 64))

(define-test saw-pulse-alias-fixed
  ;; M2: the aliasing of held notes, none on a bin.
  (with-measurement-cache
    (prebuild-oscillators)
    (let ((freqs '(55.3d0 110.37d0 437.91d0 997.3d0 2093.7d0 4186.3d0 9876.5d0))
          (specs (append *blep-specs* '((pulse :width 0.03d0)))))
      ;; The fits take nearly all the time: a thread for each spec.
      (loop for spec in specs
            for thread in (loop for spec in specs
                                collect (let ((outputs (loop for freq in freqs
                                                             collect (am:ugen-output `(,@spec :freq ,freq) 34816))))
                                          (bt2:make-thread
                                           (lambda ()
                                             (loop for x in outputs
                                                   for freq in freqs
                                                   collect (am:alias-energy (subseq x 2048) 48000 freq))))))
            for readings = (bt2:join-thread thread)
            do (format t "~&saw-pulse-alias-fixed (M2): ~A~{ ~,2F~} dB~%" spec readings)
               (loop for reading in readings
                     for freq in freqs
                     do (true (<= reading -90) "~A at ~A Hz: ~,2F dB" spec freq reading))))))

(defun harmonic-amplitude (x frequency)
  "The amplitude of the component of X at FREQUENCY (cycles a sample), under a
Blackman-Harris window."
  (let ((sum 0) (weights 0) (n (length x)))
    (dotimes (i n (/ (* 2 (abs sum)) weights))
      (let* ((a (/ (* 2 pi (+ i 1/2)) n))
             (w (+ 0.35875d0 (* -0.48829d0 (cos a)) (* 0.14128d0 (cos (* 2 a))) (* -0.01168d0 (cos (* 3 a))))))
        (incf weights w)
        (incf sum (* w (aref x i) (cis (* -2 pi frequency i))))))))

(define-test saw-spectrum
  ;; M4: the harmonics of SAW up to 15 kHz are an ideal saw's, 2 / (pi k).
  (with-measurement-cache
    (prebuild-oscillators)
    (let* ((freq 437.91d0)
           (x (subseq (am:ugen-output `(saw :freq ,freq) 52096) 4096))
           (errors (loop for k from 1 while (<= (* k freq) 15000)
                         collect (db (/ (harmonic-amplitude x (/ (* k freq) 48000)) (/ 2 (* pi k))))))
           (worst (reduce #'max errors :key #'abs)))
      (format t "~&saw-spectrum (M4): ~D harmonics, at most ~,5F dB off~%" (length errors) worst)
      (true (<= (abs worst) 0.1d0) "~,5F dB off" worst))))

(defun samples-since-edges (x)
  "For each sample of X, a naive oscillator's output, how many samples ago the last
jump of more than 1/2 was, or NIL before the first."
  (let ((since nil))
    (loop for i below (length x)
          do (cond ((and (plusp i) (< 1/2 (abs (- (aref x i) (aref x (1- i)))))) (setf since 0))
                   (since (incf since)))
          collect since)))

(define-test saw-shape
  ;; M5: between edges SAW is LF-SAW, late by the kernel's mean delay, 2.9728 samples:
  ;; the centre of the script's kernel, and the mean of the library's polynomials.
  (with-measurement-cache
    (prebuild-oscillators)
    (let* ((freq 100.3d0)
           (saw (am:ugen-output `(saw :freq ,freq) 48000))
           (naive (am:ugen-output `(lf-saw :freq ,freq) 48000))
           (kernel (blep-kernel))
           (from-kernel (flet ((area (value)   ; by trapezoids, as the library's step
                                 (loop with last = (1- (length kernel))
                                       for h across kernel
                                       for i from 0
                                       sum (* (if (< 0 i last) 1 1/2) (funcall value i) h))))
                          (/ (area #'identity) 512 (area (constantly 1)))))
           (from-library (loop for row in nami::*blep-coefficients*
                               for power from 1
                               sum (/ (reduce #'+ row) power))))
      (flet ((worst (delay)
               (loop with lag = (/ (* 2 delay freq) 48000)
                     for since in (samples-since-edges naive)
                     for i from 0
                     when (and since (>= since 32))
                       maximize (abs (- (aref saw i) (- (aref naive i) lag))))))
        (format t "~&saw-shape (M5): ~,3E off with the kernel's delay, ~,8F samples; ~
                   ~,3E with the polynomials', ~,8F~%"
                (worst from-kernel) from-kernel (worst from-library) from-library)
        (true (<= (worst from-kernel) 1d-12) "~,3E off" (worst from-kernel))))))

(define-test pulse-flat
  ;; Between edges PULSE is exactly 1 or -1, LF-PULSE's.
  (with-measurement-cache
    (prebuild-oscillators)
    (dolist (width '(1/2 0.23d0))
      (let ((pulse (am:ugen-output `(pulse :freq 100.3d0 :width ,width) 48000))
            (naive (am:ugen-output `(lf-pulse :freq 100.3d0 :width ,width) 48000))
            (compared 0) (different 0))
        (loop for since in (samples-since-edges naive)
              for i from 0
              when (or (null since) (>= since 32))
                do (incf compared)
                   (unless (= (aref pulse i) (aref naive i)) (incf different)))
        (true (< 30000 compared) "only ~D samples compared" compared)
        (is = 0 different "~D of ~D samples differ at width ~A" different compared width)))))

(define-test pulse-edges
  (with-measurement-cache
    (prebuild-oscillators)
    (let ((lib (am::open-ugen-wrapper 'pulse 64 48000)))
      (unwind-protect
           (flet ((run (frames args &optional events)
                    (first (am:run-synthdef lib :frames frames :args args :events events)))
                  (inside-p (x)
                    (every (lambda (y) (and (finite-p y) (<= -2.4d0 y 2.4d0))) x)))
             ;; At width 0 and 1, and beyond, it is constant from the first sample.
             (loop for (width level) in '((0 -1) (1 1) (-1/2 -1) (3/2 1))
                   do (dolist (freq '(100.3d0 9876.5d0))
                        (true (every (lambda (y) (= y level)) (run 4800 (list :freq freq :width width)))
                              "width ~A at ~A Hz is not constant" width freq)))
             ;; It starts at its level: the first sample is no edge.
             (is equalp #(1d0 1d0 1d0 1d0) (run 4 '(:freq 100.3d0 :width 1/2)))
             ;; At 0 Hz it stays there; at Nyquist it is finite and in its range.
             (true (every (lambda (y) (= y 1)) (run 4800 '(:freq 0 :width 1/2))))
             (dolist (width '(1/2 0.03d0 0.97d0))
               (true (inside-p (run 4800 (list :freq 24000 :width width))) "width ~A at Nyquist" width))
             ;; A width moved in mid-cycle, down past the phase and back up over it:
             ;; 32 samples after each jump the output is at its new level. The phase is
             ;; 0.0896 at sample 1000 and 0.1732 at sample 1040.
             (let ((x (run 3000 '(:freq 100.3d0 :width 1/2) '((1000 :width 0.05d0) (1040 :width 1/2)))))
               (true (inside-p x))
               (is = 1 (aref x 999))
               (is = -1 (aref x 1039))
               (is = 1 (aref x 1100)))
             ;; The same standing still, on the phase itself: width 0 at phase 0.
             (let ((x (run 3000 '(:freq 0 :width 1/2) '((1000 :width 0) (1040 :width 1/2)))))
               (is = 1 (aref x 999))
               (is = -1 (aref x 1039))
               (is = 1 (aref x 1100)))
             ;; Moved every few samples, it stays finite and in its range.
             (true (inside-p (run 9600 '(:freq 3000)
                                  (loop for u across (am:white-noise 1900 :seed 7)
                                        for at from 5 by 5
                                        collect (list at :width (/ (+ 1 u) 2)))))))
        (am:close-synthdef-library lib)))))

;;; PULSE with a moving WIDTH. An exact pulse to compare it with, built from the
;;; definition: phase and width move in straight lines between samples, and the level
;;; is phase < width at every instant. Nothing in it comes from the library.

(defun exact-pulse-edges (steps widths)
  "The level at sample 0 (1 or -1) and the edges, a list of (time . height), of the
pulse whose phase starts at 0 and rises by (aref STEPS i), 0 to 1/2, from sample i to
the next, and whose width is (aref WIDTHS i), 0 to 1, at sample i. Each edge is found
by bisection."
  (let ((edges '()) (phase 0) (high (< 0 (aref widths 0))))
    (dotimes (i (1- (length steps)) (values (if (< 0 (aref widths 0)) 1 -1) (nreverse edges)))
      (let* ((step (aref steps i))
             (wrap (and (>= (+ phase step) 1) (/ (- 1 phase) step))))
        (labels ((high-p (at turns)
                   (< (- (+ phase (* at step)) turns)
                      (+ (aref widths i) (* at (- (aref widths (1+ i)) (aref widths i))))))
                 (edge (at now)
                   (push (cons (+ i at) (if now 2 -2)) edges)
                   (setf high now))
                 (search-piece (from to turns)
                   ;; Phase and width are straight lines there: at most one crossing.
                   (unless (eq (high-p from turns) high) (edge from (not high)))
                   (unless (eq (high-p to turns) high)
                     (loop with now = (not high) and low = from and up = to
                           repeat 60
                           do (let ((middle (/ (+ low up) 2)))
                                (if (eq (high-p middle turns) now) (setf up middle) (setf low middle)))
                           finally (edge up now)))))
          (cond (wrap (search-piece 0d0 wrap 0) (search-piece wrap 1d0 1))
                (t (search-piece 0d0 1d0 0))))
        (incf phase step)
        (when wrap (decf phase 1))))))

(defun render-edges (level edges frames kernel points)
  "FRAMES samples of the signal that starts at LEVEL and has EDGES, each a step
band-limited by KERNEL, which has POINTS points a sample and is a straight line between
them: its integral is exact."
  (let* ((last (1- (length kernel)))
         (sums (make-array (1+ last) :initial-element 0d0))
         (y (make-array frames :element-type 'double-float :initial-element (float level 1d0))))
    (declare (type (simple-array double-float (*)) y))
    (dotimes (i last)
      (setf (aref sums (1+ i)) (+ (aref sums i) (/ (+ (aref kernel i) (aref kernel (1+ i))) 2))))
    (flet ((response (time)
             (multiple-value-bind (i part) (floor (* time points))
               (if (>= i last)
                   1
                   (/ (+ (aref sums i) (* part (aref kernel i))
                         (* 1/2 part part (- (aref kernel (1+ i)) (aref kernel i))))
                      (aref sums last))))))
      ;; JUMPS holds each edge once its step is complete.
      (loop with jumps = (make-array (+ frames 40) :initial-element 0)
            for (time . height) in edges
            for start = (ceiling time)
            do (loop for n from start below (min frames (+ start 33))
                     do (incf (aref y n) (* height (response (- n time)))))
               (incf (aref jumps (+ start 33)) height)
            finally (loop for n below frames
                          sum (aref jumps n) into level-now
                          do (incf (aref y n) level-now)))
      y)))

(defun difference-db (got want)
  "The energy of GOT - WANT, relative to that of WANT without its mean."
  (let ((mean (/ (reduce #'+ want) (length want))))
    (am::power-db (/ (loop for g across got for w across want sum (expt (- g w) 2))
                     (loop for w across want sum (expt (- w mean) 2))))))

(define-test pulse-moving-width
  ;; M8: what PULSE with a moving WIDTH differs by from EXACT-PULSE-EDGES's signal. That
  ;; signal's own error, the floor, is estimated: straight lines between the kernel's
  ;; points are off by the square of their distance, so with every second point only the
  ;; error is 4 times as large, and the signal changes by 3 times the floor.
  (at::with-scratch-synthdef-cache (cache)
    (nami::define-synthdef 'pwm-test '() '((out 0 (pulse (%input 0) (%input 1)))) :internal t)
    (let* ((frames 48000)
           (kernel (blep-kernel))
           (half (coerce (loop for i below (length kernel) by 2 collect (aref kernel i)) 'vector))
           (lib (multiple-value-bind (path hash) (nami:build-synthdef 'pwm-test :block-size 64)
                  (am:open-synthdef-library path :block-size 64 :hash hash))))
      (flet ((signal-of (fn)
               (let ((x (make-array frames :element-type 'double-float)))
                 (dotimes (i frames x) (setf (aref x i) (float (funcall fn i) 1d0)))))
             (check (what limit freqs widths)
               ;; LIMIT: in dB, or NIL to print the reading only.
               (let ((got (first (am:run-synthdef lib :frames frames :inputs (list freqs widths)))))
                 (multiple-value-bind (level edges)
                     (exact-pulse-edges (map 'vector (lambda (f) (min 1/2 (max 0 (/ f 48000)))) freqs)
                                        (map 'vector (lambda (w) (min 1 (max 0 w))) widths))
                   (let* ((want (render-edges level edges frames kernel 512))
                          (reading (difference-db got want))
                          (floor (- (difference-db (render-edges level edges frames half 256) want)
                                    (* 20 (log 3d0 10)))))
                     (format t "~&pulse-moving-width (M8): ~A: ~,2F dB; the floor about ~,2F dB, ~D edges~%"
                             what reading floor (length edges))
                     (if limit
                         (true (<= reading limit) "~A: ~,2F dB" what reading)
                         (true (finite-p reading)))
                     reading)))))
        (unwind-protect
             (let ((worst (loop for freq in '(55.3d0 220.7d0 437.91d0 997.3d0)
                                maximize (loop for rate in '(1 5 331.7d0)
                                               maximize (check (format nil "~A Hz, width at ~A Hz" freq rate)
                                                               -110
                                                               (signal-of (constantly freq))
                                                               (signal-of (lambda (i)
                                                                            (+ 0.5d0 (* 0.4d0 (sin (/ (* 2 pi rate i) 48000)))))))))))
               (check "437.91 Hz, width 0.5" nil (signal-of (constantly 437.91d0)) (signal-of (constantly 0.5d0)))
               (loop for freq in '(0 24000)
                     do (check (format nil "~D Hz, width at 331.7 Hz, held at 0 and 1" freq)
                               nil
                               (signal-of (constantly freq))
                               (signal-of (lambda (i) (+ 0.5d0 (* 0.6d0 (sin (/ (* 2 pi 331.7d0 i) 48000))))))))
               (check "random frequency and width" nil
                      (scaled 24000 (map 'vector #'abs (noise-input frames 41)))
                      (map '(simple-array double-float (*)) (lambda (u) (+ 0.5d0 (* 0.6d0 u))) (noise-input frames 42)))
               (format t "~&pulse-moving-width (M8): worst with a sine as width ~,2F dB~%" worst))
          (am:close-synthdef-library lib))))))

(define-test pulse-moving-width-edges
  ;; Edges at known distances, in binary fractions: the output is the level and the
  ;; polynomials r_k at them, bit for bit.
  (with-measurement-cache
    (prebuild-oscillators)
    (let ((lib (am::open-ugen-wrapper 'pulse 64 48000)))
      (unwind-protect
           (flet ((check (what x at frames level falls rises)
                    (let ((want (make-array frames)))
                      (dotimes (k frames)
                        (setf (aref want k)
                              (+ level
                                 (loop with sum = 0d0
                                       for row in nami::*blep-coefficients*
                                       for j from 0
                                       do (flet ((total (distances) (loop for d in distances sum (expt-by-products d j))))
                                            (incf sum (* 2 (- (total falls) (total rises)) (elt row k))))
                                       finally (return sum)))))
                      (is equalp want (subseq x at (+ at frames)) what)))
                  (run (args events) (first (am:run-synthdef lib :frames 128 :args args :events events))))
             ;; The phase stands still at 1/4 from sample 4 on. WIDTH falls from 1/2 to 1/8
             ;; at sample 40, past the phase 1/3 of a sample before it, and rises again at
             ;; sample 80, 2/3 before it.
             (let ((x (run '(:freq 3000 :width 1/2) '((4 :freq 0) (40 :width 0.125d0) (80 :width 0.5d0)))))
               (is = 1 (aref x 39))
               (check "down" x 40 32 -1 (list (/ 1d0 3)) '())
               (is = -1 (aref x 79))
               (check "up" x 80 32 1 '() (list (/ 2d0 3))))
             ;; Both move, to 1/4 and 1/8, from 3/16 and 1/2.
             (check "down, the phase moving" (run '(:freq 3000 :width 1/2) '((4 :width 0.125d0)))
                    4 12 -1 (list (/ 2d0 7)) '())
             ;; Three edges between samples 14 and 15: the phase goes from 7/8 past 1 to
             ;; 5/16, and WIDTH from 1 to 1/16.
             (check "down, up at the wrap, down"
                    (run '(:freq 3000 :width 1) '((14 :freq 21000) (15 :freq 0) (15 :width 0.0625d0)))
                    15 32 -1 (list (/ 10d0 11) (/ 2d0 11)) (list (/ 5d0 7))))
        (am:close-synthdef-library lib)))))

(defun expt-by-products (x n)
  "X^N as the library multiplies it (EXPT may go through libm's pow)."
  (loop with y = 1d0 repeat n do (setf y (* y x)) finally (return y)))

(define-test oscillators-match-references-moving
  ;; FREQ and WIDTH move at every sample, also beyond what the ugens hold them to: the
  ;; references' bits, inside the output range.
  (at::with-scratch-synthdef-cache (cache)
    (let ((frames 16384))
      (flet ((signal-of (fn)
               (let ((x (make-array frames :element-type 'double-float)))
                 (dotimes (i frames x) (setf (aref x i) (float (funcall fn i) 1d0)))))
             (sine (rate i) (sin (/ (* 2 pi rate i) 48000))))
        (let ((random-freq (scaled 30000 (noise-input frames 31)))
              (fm (signal-of (lambda (i) (+ 440 (* 900 (sine 317.3d0 i))))))
              (random-width (map '(simple-array double-float (*)) (lambda (u) (+ 0.5d0 (* 0.6d0 u)))
                                 (noise-input frames 32)))
              (pwm (signal-of (lambda (i) (+ 0.5d0 (* 0.6d0 (sine 1234.5d0 i))))))
              (still (signal-of (constantly 0)))
              (nyquist (signal-of (constantly 24000))))
          (dolist (nami:*simd* '(t nil))
            (loop for (f g v w) in (list (list random-freq fm random-width pwm)
                                         (list random-freq fm pwm random-width)
                                         (list still nyquist random-width pwm)
                                         (list still nyquist pwm random-width))
                  do (let ((outs (run-unary-synthdef 'moving-test '()
                                                     '((out 0 (saw (%input 0)))
                                                       (out 1 (pulse (list (%input 0) (%input 1))
                                                                     (list (%input 2) (%input 3)))))
                                                     :inputs (list f g v w) :frames frames)))
                       (check-outputs outs
                                      (list (reference-run 'saw frames (lambda (i) (list (aref f i))))
                                            (reference-run 'pulse frames (lambda (i) (list (aref f i) (aref v i))))
                                            (reference-run 'pulse frames (lambda (i) (list (aref g i) (aref w i)))))
                                      (format nil "SIMD ~A" nami:*simd*))
                       (dolist (x outs)
                         (true (every (lambda (y) (and (finite-p y) (<= -2.4d0 y 2.4d0))) x)))))))))))

(define-test oscillators-wrap-on-a-sample
  ;; At 3000 Hz the phase reaches 1 exactly, every 16 samples: that is a wrap too.
  (with-measurement-cache
    (prebuild-oscillators)
    (check-bit-equal (am:ugen-output '(saw :freq 3000) 512)
                     (reference-run 'saw 512 (constantly '(3000d0)))
                     "saw")
    (check-bit-equal (am:ugen-output '(pulse :freq 3000 :width 1/4) 512)
                     (reference-run 'pulse 512 (constantly '(3000d0 0.25d0)))
                     "pulse")))

(define-test oscillators-hold-their-frequency
  ;; SAW and PULSE hold FREQ between 0 and Nyquist, so that their :output-range
  ;; is true of any finite input: beyond it they are bit for bit what they are there.
  (with-measurement-cache
    (prebuild-oscillators)
    (dolist (ugen '(saw pulse))
      (loop for (beyond held) in '((-100 0) (-1d9 0) (24001 24000) (1d9 24000))
            do (is equalp (am:ugen-output (list ugen :freq held) 4800) (am:ugen-output (list ugen :freq beyond) 4800)
                   "~A at ~A Hz" ugen beyond)))))

;;; An offset is in neither energy: the readings below are compared with the
;;; same signal's without one, to 1e-6 dB (rounding only).

(defun offset-by (x offset)
  (map '(simple-array double-float (*)) (lambda (v) (+ v offset)) x))

(define-test alias-energy-ignores-an-offset
  ;; Naive saws, steady and swept. At 1e4 the offset holds 3e8 times the saw's
  ;; energy: the saw's must not come from the difference of two such numbers.
  (flet ((check (who saw reading)
           (let ((plain (funcall reading saw)))
             (dolist (offset '(1d0 10d0 -10d0 1d4))
               (let ((got (funcall reading (offset-by saw offset))))
                 (true (<= (abs (- got plain)) 1d-6) "~A, offset ~A: ~A dB, without it ~A"
                       who offset got plain))))))
    (check "alias-energy" (map '(simple-array double-float (*)) (lambda (p) (- (* 2 p) 1))
                               (loop for i below 16384 collect (mod (/ (* 1234.5d0 i) 48000) 1)))
           (lambda (x) (am:alias-energy x 48000 1234.5d0)))
    (multiple-value-bind (f p) (sweep-parts 1000 10000 24000 48000)
      (check "sweep-alias-energy" (map '(simple-array double-float (*)) (lambda (p) (- (* 2 p) 1)) p)
             (lambda (x) (am::sweep-alias-energy-of-signal x f p 48000d0)))))
  ;; Through a ugen.
  (with-measurement-cache
    (unwind-protect
         (progn
           (eval '(nami:defugen offset-saw ((freq :range (0 24000) :default 440) (offset :range (0 10) :default 0))
                   (+ (lf-saw freq) offset)))
           (flet ((reading (offset)
                    (am:sweep-alias-energy (list 'offset-saw :offset offset) :from 2000 :seconds 1/2)))
             (dolist (offset '(1 10))
               (true (<= (abs (- (reading offset) (reading 0))) 1d-6) "offset ~A: ~A dB, without it ~A"
                     offset (reading offset) (reading 0)))))
      (remhash "OFFSET-SAW" nami::*ugens*))))

(define-test alias-energy-of-only-an-offset-errors
  (multiple-value-bind (f p) (sweep-parts 1000 10000 24000 48000)
    (flet ((messages (x)
             (list (error-message (lambda () (am:alias-energy x 48000 1000)))
                   (error-message (lambda () (am::sweep-alias-energy-of-signal x f p 48000d0)))))
           (constant (c) (make-array 24000 :element-type 'double-float :initial-element c))
           (sine (amp) (map '(simple-array double-float (*)) (lambda (p) (* amp (sin (* 2 pi p)))) p)))
      ;; Constants, 0.1 and 1/3 not exactly representable; then ones whose last
      ;; bit flickers, as a computed constant's may.
      (dolist (x (list (constant 1d0) (constant 0.1d0) (constant (/ 3d0)) (constant -1d5) (constant 1d-9)
                       (map '(simple-array double-float (*))
                            (lambda (v) (if (plusp v) (* 0.1d0 (+ 1 double-float-epsilon)) 0.1d0))
                            (am:white-noise 24000))))
        (loop for m in (messages x) for who in '("alias-energy: " "sweep-alias-energy: ")
              do (true (and m (search who m) (search "nothing but an offset" m)) "~A at ~A: ~S" who (aref x 0) m)))
      ;; Silence keeps its own error.
      (dolist (m (messages (constant 0d0)))
        (true (and m (search "silent" m)) "~S" m))
      ;; A quiet signal on a large offset is still a signal.
      (is eq nil (second (messages (offset-by (sine 1d-9) 1000d0))))
      (is eq nil (error-message (lambda () (am:alias-energy (offset-by (sine-1000 24000 :amp 1d-3) 1000d0)
                                                            48000 1000))))))
  ;; Through a ugen whose output does not move.
  (with-measurement-cache
    (unwind-protect
         (progn
           (eval '(nami:defugen offset-only (in) (+ 0.1d0 (* 0 in))))
           (let ((m (error-message (lambda () (am:sweep-alias-energy '(offset-only) :input :in :from 2000 :seconds 1/2)))))
             (true (and m (search "nothing but an offset" m)) "~S" m)))
      (remhash "OFFSET-ONLY" nami::*ugens*))))

;;; INTERMODULATION. What it reads on known tones is M6 of plan 3b3.

(defun tones (n sr &rest amplitudes-and-frequencies)
  "N samples at SR of the sines given by amplitude and frequency in Hz, in turn,
each starting at a phase of its own."
  (let ((x (make-array n :element-type 'double-float :initial-element 0d0)))
    (loop for (amp hz) on amplitudes-and-frequencies by #'cddr
          for phase from 0.3d0 by 1.1d0
          do (dotimes (i n)
               (incf (aref x i) (* amp (sin (+ phase (/ (* 2 pi hz i) sr)))))))
    x))

(define-test imd-known-answer
  ;; Tones of amplitude 1/2 at 1013.7 and 1187.3 Hz, off the bins of one second
  ;; at 48 kHz: alone; with products of 0.005 at f2 - f1 and 0.002 at 2 f1 - f2;
  ;; and as x + x^2/100, whose products come by hand: 2 (1/2 sin a) (1/2 sin b) / 100
  ;; is cos(a - b) / 400 - cos(a + b) / 400, two of amplitude 0.0025.
  (let* ((f1 1013.7d0) (f2 1187.3d0)
         (alone (tones 48000 48000 1/2 f1 1/2 f2))
         (with-products (tones 48000 48000 1/2 f1 1/2 f2 0.005d0 (- f2 f1) 0.002d0 (- (* 2 f1) f2)))
         (squared (map '(simple-array double-float (*)) (lambda (v) (+ v (* 0.01d0 v v))) alone))
         (readings (loop for x in (list with-products squared alone)
                         collect (am:intermodulation x 48000 f1 f2))))
    (format t "~&imd-known-answer (M6): ~,4F dB with two products, want ~,4F; ~,4F dB for x + x^2/100, want ~,4F; ~
~,2F dB for the tones alone~%"
            (first readings) (* 10 (log (/ (+ (expt 0.005d0 2) (expt 0.002d0 2)) (* 2 (expt 0.5d0 2))) 10))
            (second readings) (* 10 (log (/ (* 2 (expt 0.0025d0 2)) (* 2 (expt 0.5d0 2))) 10))
            (third readings))
    (true (every #'finite-p readings))
    ;; The limits of M6.
    (loop for got in readings
          for want in (list (* 10 (log (/ (+ (expt 0.005d0 2) (expt 0.002d0 2)) (* 2 (expt 0.5d0 2))) 10))
                            (* 10 (log (/ (* 2 (expt 0.0025d0 2)) (* 2 (expt 0.5d0 2))) 10)))
          do (true (<= (abs (- got want)) 0.1d0) "~,4F dB, want ~,4F" got want))
    (true (<= (third readings) -140) "~,2F dB for the tones alone" (third readings))
    (true (< (third readings) (second readings) (first readings)))))

(define-test imd-products-that-count
  (flet ((products (f1 f2 &rest keys)
           ;; ((m n) Hz to 0.01), N below 0 for a difference, by frequency.
           (sort (loop for (m n hz) in (getf (nth-value 1 (apply #'am:intermodulation (tones 48000 48000 1/2 f1 1/4 f2)
                                                                 48000 f1 f2 keys))
                                             :products)
                       collect (list (list m n) (/ (round hz 1/100) 100)))
                 #'< :key #'second)))
    (is equalp '(((1 -1) 1736/10) ((1 1) 2201)) (products 1013.7d0 1187.3d0 :order 2))
    ;; Order 3 is the default.
    (let ((third '(((1 -1) 1736/10) ((2 -1) 8401/10) ((1 -2) 13609/10) ((1 1) 2201) ((2 1) 32147/10) ((1 2) 33883/10))))
      (is equalp third (products 1013.7d0 1187.3d0))
      (is equalp third (products 1013.7d0 1187.3d0 :order 3)))
    (is = 12 (length (products 1013.7d0 1187.3d0 :order 4)))
    ;; 1000 and 1500 Hz: 2 f1 - f2 is f2 - f1 again, 2 f2 - f1 is 2 f1 and
    ;; 2 f2 + f1 is 4 f1.
    (is equalp '(((1 -1) 500) ((1 1) 2500) ((2 1) 3500)) (products 1000 1500))
    ;; What reaches Nyquist is left out, and so is what falls on 0 Hz, here 3 f1 - 2 f2
    ;; of 1000 and 1500 Hz.
    (is equalp '(((1 -1) 3000) ((2 -1) 7000) ((1 -2) 16000) ((1 1) 23000)) (products 10000 13000))
    (is equalp '(((1 -1) 500) ((1 1) 2500) ((2 1) 3500) ((1 3) 5500) ((2 3) 6500)) (products 1000 1500 :order 5))
    ;; A single float is the double of its decimal, as everywhere.
    (is equalp (products 1013.7d0 1187.3d0) (products 1013.7 1187.3))))

(define-test imd-errors
  (let ((x (tones 48000 48000 1/2 1013.7d0 1/2 1187.3d0)))
    (flet ((check (part &rest args)
             (let ((msg (error-message (lambda () (apply #'am:intermodulation args)))))
               (true (and msg (search "intermodulation: " msg) (search part msg))
                     "~S: ~S does not say ~S" (rest args) msg part))))
      (dolist (bad '(0 -1 24000 :a))
        (check (format nil "f1 = ~S Hz is not between 0 and 24000.0 Hz (Nyquist)" bad) x 48000 bad 1187.3d0)
        (check (format nil "f2 = ~S Hz is not between 0 and 24000.0 Hz (Nyquist)" bad) x 48000 1013.7d0 bad))
      (dolist (bad '(1 0 2.5 nil))
        (check (format nil ":order ~S is not an integer of at least 2" bad) x 48000 1013.7d0 1187.3d0 :order bad))
      (check "sample rate 0" x 0 1013.7d0 1187.3d0)
      (check "is not a vector of reals" '(:a) 48000 1013.7d0 1187.3d0)
      (check "f1 and f2 are both 1000.0 Hz" x 48000 1000 1000)
      ;; Every product on f1, f2 or a harmonic, or on 0 Hz.
      (check "no product" x 48000 1000 2000)
      ;; Two frequencies less than sr / samples, 1 Hz here, apart, named with the length they need.
      (check "f1 (1000.0 Hz) and f2 (1000.5 Hz) are 0.5 Hz apart: 48000 samples are too few to separate them, at least 96000"
             x 48000 1000 1000.5d0)
      (check "f1 (1000.0 Hz) and f2 - f1 (1000.25 Hz)" x 48000 1000 2000.25d0 :order 2)
      (check "2 f1 (2000.0 Hz) and 2 f2 - f1 (2000.25 Hz)" x 48000 1000 1500.125d0)
      (check "48000 samples are less than one period of f1, 0.5 Hz: at least 96000 are needed" x 48000 0.5 1000)
      (check "f1 + f2 (23999.5 Hz) and Nyquist (24000.0 Hz)" x 48000 10000 13999.5d0 :order 2)
      ;; A tone that is not there.
      (check "at f1, 1013.7 Hz" (tones 48000 48000 1/2 1187.3d0) 48000 1013.7d0 1187.3d0)
      (check "at f2, 1200.3 Hz" x 48000 1013.7d0 1200.3d0)
      (check "at f1, 1013.7 Hz" (am:silence 48000) 48000 1013.7d0 1187.3d0)
      (let ((bad (copy-seq x)))
        (setf (aref bad 100) (sb-kernel:make-double-float #x7ff80000 0))
        (check "not finite" bad 48000 1013.7d0 1187.3d0)))))

;;; ZIPPER-NOISE. What it reads on a gain is M7 of plan 3b3.

(defun zipper-reference (stepped ramped input at cutoff sr)
  "The reading of ZIPPER-NOISE from its two outputs and its input, by its
docstring alone, with a transform of its own: the energy of the 8192-point
spectrum summed bin by bin, by definition."
  (let ((d (make-array 4800 :element-type 'double-float)) (sum 0d0))
    (dotimes (k 4800)
      (let ((v (if (< k 3840) 1d0 (- 1 (/ (+ (- k 3840) 0.5d0) 960)))))
        (setf (aref d k) (* (- (aref stepped (+ at k)) (aref ramped (+ at k)))
                            (- (* 10 (expt v 3)) (* 15 (expt v 4)) (* -6 (expt v 5)))))))
    (loop for bin from 1 to 4096
          when (> (/ (* bin sr) 8192) cutoff)
            do (let ((turn (cis (/ (* -2 pi bin) 8192))) (z #c(1d0 0d0)) (bin-sum #c(0d0 0d0)))
                 (declare (type (complex double-float) turn z bin-sum))
                 (dotimes (k 4800)
                   (incf bin-sum (* (aref d k) z))
                   (setf z (* z turn)))
                 (incf sum (* (if (= bin 4096) 1 2) (expt (abs bin-sum) 2)))))
    (* 10 (log (/ (/ sum 8192) (loop for k below 4800 sum (expt (aref input (+ at k)) 2))) 10))))

(defmacro with-zipper-ugens (&body body)
  "Runs BODY with the ugens of the zipper tests, their wrappers built together."
  `(with-measurement-cache
     (unwind-protect
          (progn
            (eval '(nami:defugen zip-gain (in (gain :range (0 2) :default 1)) (* in gain)))
            ;; A gain that moves by at most 1/4800 a sample.
            (eval '(nami:defugen zip-slope (in (gain :range (0 1) :default 0))
                    (state (z 0))
                    (let ((g (+ z (max (/ -1 4800) (min (/ 1 4800) (- gain z))))))
                      (setf z g)
                      (* in g))))
            ;; The mean of the last N values of X.
            (eval '(nami:defugen zip-average (x (n :one-of (4800 2400)))
                    (state (sum 0))
                    (let ((s (+ sum (- x (delay-n x (/ n (sample-rate)) :max 0.11d0)))))
                      (setf sum s)
                      (/ s n))))
            ;; Gains that take 4800 samples to follow a jump: along a line, whose
            ;; ends are corners, and along a smooth curve.
            (eval '(nami:defugen zip-line (in (gain :range (0 1) :default 0))
                    (* in (zip-average gain :n 4800))))
            (eval '(nami:defugen zip-curve (in (gain :range (0 1) :default 0))
                    (* in (zip-average (zip-average gain :n 2400) :n 2400))))
            (eval '(nami:defugen zip-late (in (gain :range (0 2) :default 1))
                    :latency 16
                    (delay-n (zip-gain in gain) (/ 16 (sample-rate)) :max 0.001d0)))
            (nami:build-synthdefs (mapcar #'nami::define-ugen-test-synthdef
                                          '(zip-gain zip-slope zip-line zip-curve zip-late))
                                  :block-size 64)
            ,@body)
       (dolist (name '("ZIP-GAIN" "ZIP-SLOPE" "ZIP-AVERAGE" "ZIP-LINE" "ZIP-CURVE" "ZIP-LATE"))
         (remhash name nami::*ugens*)))))

(defun zipper-input (frames at sr &optional (phase 0))
  "1 kHz at amplitude 1, PHASE radians past its peak at sample AT."
  (let ((x (make-array frames :element-type 'double-float)))
    (dotimes (i frames x)
      (setf (aref x i) (cos (+ phase (/ (* 2 pi 1000 (- i at)) sr)))))))

(define-test zipper-known-answer
  ;; Both outputs computed in Lisp, and the reading from them.
  (with-zipper-ugens
    (flet ((want (from at sr cutoff stepped ramped &optional (phase 0))
             ;; The gains of the two runs at sample AT + K are functions of K.
             (let ((in (zipper-input (+ at 4800) at sr phase)))
               (flet ((output (gain)
                        (let ((y (copy-seq in)))
                          (dotimes (i (length y) y)
                            (setf (aref y i) (* (aref in i) (if (< i at) from (funcall gain (- i at)))))))))
                 (zipper-reference (output stepped) (output ramped) in at cutoff sr)))))
      ;; A bare gain; the last with the sine at a zero crossing at sample AT.
      (loop for (from to at sr cutoff phase) in `((0 1 4800 48000 4000 0) (1 0 1001 44100 2500.7d0 0)
                                                  (0.25d0 0.75d0 777 96000 4000 0) (0 1 4800 48000 4000 ,(/ pi 2)))
            for want = (want from at sr cutoff
                             (constantly to) (lambda (k) (+ from (* (- to from) (/ (1+ k) 4800d0))))
                             phase)
            for got = (am:zipper-noise '(zip-gain) :param :gain :from from :to to :at at :frames (+ at 4800)
                                                   :cutoff cutoff :sample-rate sr :phase phase)
            do (format t "~&zipper-known-answer (M7): gain ~A to ~A at sample ~D, ~D Hz, above ~A Hz, phase ~,2F: ~,4F dB, want ~,4F~%"
                       from to at sr cutoff phase got want)
               (true (<= (abs (- got want)) 0.1d0) "~,4F dB, want ~,4F" got want))
      (destructuring-bind (line curve slope gain)
          (loop for name in '(zip-line zip-curve zip-slope zip-gain)
                collect (am:zipper-noise (list name) :param :gain :from 0 :to 1 :frames 9600))
        ;; A gain that averages 4800 values: the jump becomes the ramp, and the
        ;; ramp its running sum. They still differ by 1/2 at the segment's end.
        (let ((want (want 0 4800 48000 4000 (lambda (k) (/ (1+ k) 4800d0))
                          (lambda (k) (/ (* (+ k 1d0) (+ k 2)) (* 2 4800 4800))))))
          (format t "~&zipper-known-answer (M7): a gain averaged over 4800 samples: ~,4F dB, want ~,4F~%" line want)
          (true (<= (abs (- line want)) 0.1d0) "~,4F dB, want ~,4F" line want))
        (format t "~&zipper-known-answer (M7): averaged twice over 2400: ~,2F dB; of limited slope: ~,2F dB~%" curve slope)
        (true (<= curve -140) "~,2F dB for a gain on a smooth curve" curve)
        ;; Its two runs are the same if the ramp starts at sample AT.
        (true (<= slope -140) "~,2F dB for a gain of limited slope" slope)
        (true (< slope curve line gain))))))

(define-test zipper-runs
  (with-zipper-ugens
    (flet ((bits= (a b) (and (= (length a) (length b))
                             (every (lambda (x y) (= (nami::double-bits x) (nami::double-bits y))) a b))))
      ;; The sine is at its peak at sample AT, whatever the rate.
      (loop for (at sr) in '((4800 48000) (4800 44100) (0 96000) (1234 22050))
            do (is = 1 (aref (am::zipper-sine 5000 at (float sr 1d0)) at)))
      ;; PHASE is what the sine is past it: 2 pi reads as 0 does.
      (is = (cos 1d0) (aref (am::zipper-sine 5000 1234 48000d0 1d0) 1234))
      (let ((peak (am:zipper-noise '(zip-gain) :param :gain :from 0 :to 1 :frames 9600)))
        (is = peak (am:zipper-noise '(zip-gain) :param :gain :from 0 :to 1 :frames 9600 :phase 0))
        (true (<= (abs (- peak (am:zipper-noise '(zip-gain) :param :gain :from 0 :to 1 :frames 9600 :phase (* 2 pi))))
                  1d-6)))
      ;; PARAM is FROM before sample AT. From there it is TO in one run; in the
      ;; other it moves by a 4800th at AT itself and is TO at AT + 4799.
      (multiple-value-bind (stepped ramped sine)
          (am::zipper-outputs '(zip-gain) :gain 1/4 3/4 100 5000 48000d0 'test)
        (flet ((gains (fn)
                 (let ((y (copy-seq sine)))
                   (dotimes (i 5000 y)
                     (setf (aref y i) (* (aref sine i) (float (if (< i 100) 1/4 (funcall fn (- i 100))) 1d0)))))))
          (is = 5000 (length stepped))
          (true (bits= stepped (gains (constantly 3/4))))
          (true (bits= ramped (gains (lambda (k) (if (< k 4800) (+ 1/4 (/ (1+ k) 9600)) 3/4)))))
          ;; The step is what a single event, as SET-PARAM sends, gives.
          (true (bits= stepped (first (am:run-synthdef (nth-value 0 (nami:ugen-test-synthdef 'zip-gain))
                                                       :frames 5000 :inputs (list sine) :args '(:gain 1/4)
                                                       :events '((100 :gain 3/4))))))))
      ;; Only the difference counts: none before AT, nor after 4800 samples.
      (is = (am:zipper-noise '(zip-gain) :param :gain :from 0 :to 1 :frames 9600)
          (am:zipper-noise '(zip-gain) :param :gain :from 0 :to 1))
      ;; The same reading by name in any package, and scalar.
      (is = (am:zipper-noise '(zip-gain) :param :gain :from 0 :to 1 :frames 9600)
          (am:zipper-noise '(zip-gain) :param 'gain :from 0 :to 1 :frames 9600))
      ;; A declared latency changes nothing.
      (is = (am:zipper-noise '(zip-gain) :param :gain :from 0 :to 1 :frames 9600)
          (am:zipper-noise '(zip-late) :param :gain :from 0 :to 1 :frames 9600)))))

(define-test zipper-errors
  (with-measurement-cache
    (unwind-protect
         (progn
           (eval '(nami:defugen zip-all (in (gain :range (0 (:nyquist 1/24000)) :default 0) (mode :one-of (:a :b))
                                         (gains :type (array :max 2)) (pair :range (0 1) :expand nil :width 2)
                                         (offset :default 1))
                   (+ offset (* in gain (chan pair 0) (aref gains 0) (if (eq mode :a) 1 2)))))
           (eval '(nami:defugen zip-two (a b (gain :range (0 1) :default 0)) (* gain (+ a b))))
           (eval '(nami:defugen zip-optional (in (mul :default 2) (gain :range (0 1) :default 0)) (* in mul gain)))
           (eval '(nami:defugen zip-doubled (in (gain :range (0 1) :default 0)) (* in 2 gain)))
           (eval '(nami:defugen zip-infinite (in (gain :range (0 1) :default 0)) (/ in gain)))
           (flet ((check (part spec &rest keys)
                    (let ((msg (error-message
                                (lambda () (apply #'am:zipper-noise spec
                                                  (append keys '(:param :gain :from 0 :to 1)))))))
                      (true (and msg (search "zipper-noise: " msg) (search part msg))
                            "~S ~S: ~S does not say ~S" spec keys msg part))))
             (check "no ugen named NO-SUCH-UGEN" '(no-such-ugen))
             ;; PARAM.
             (check "has no parameter NIL" '(zip-all) :param nil)
             (check "ZIP-ALL has no parameter :NOPE; its inputs are in gain mode gains pair offset" '(zip-all) :param :nope)
             (check ":IN of ZIP-ALL is an audio input, not a parameter" '(zip-all) :param :in)
             (check ":OFFSET of ZIP-ALL is an audio input, not a parameter" '(zip-all) :param :offset)
             (check ":MODE of ZIP-ALL is a literal input: it cannot change while the ugen runs" '(zip-all) :param :mode)
             (check ":GAINS of ZIP-ALL is an array input" '(zip-all) :param :gains)
             (check ":PAIR of ZIP-ALL is 2 channels wide" '(zip-all) :param :pair)
             (check "gives :GAIN a value" '(zip-all :gain 1))
             ;; FROM and TO; GAIN's range is 0 to half the rate over 24000.
             (check ":from NIL is not a number" '(zip-all) :from nil)
             (check ":to :A is not a number" '(zip-all) :to :a)
             (check ":to 1.5 is outside the range of :GAIN of ZIP-ALL, 0.0 to 1.0" '(zip-all) :to 1.5)
             (check ":from -1 is outside the range of :GAIN of ZIP-ALL, 0.0 to 1.0" '(zip-all) :from -1)
             (check "0.0 to 0.5" '(zip-all) :sample-rate 24000)
             (check ":from and :to are both 1" '(zip-all) :from 1)
             (dolist (bad *not-finite*)
               (check ":from " '(zip-all) :from bad)
               (check ":to " '(zip-all) :to bad)
               (check ":cutoff " '(zip-all) :cutoff bad)
               (check ":phase " '(zip-all) :phase bad))
             (dolist (phase '(nil :a #c(1 1)))
               (check (format nil ":phase ~S is not a finite number of radians" phase) '(zip-all) :phase phase))
             ;; The segment.
             (dolist (at '(-1 1/2 nil)) (check (format nil ":at ~S is not a sample" at) '(zip-all) :at at))
             (check ":frames 9599 is too short: at least 9600 are needed" '(zip-all) :frames 9599)
             (check ":frames :A" '(zip-all) :frames :a)
             (dolist (cutoff '(0 -1 24000 nil))
               (check (format nil ":cutoff ~S is not between 0 and 24000.0 Hz (Nyquist)" cutoff) '(zip-all) :cutoff cutoff))
             (check "sample rate 2000" '(zip-all) :sample-rate 2000 :cutoff 500 :to 1/100)
             ;; The ugen.
             (check "LF-SAW has no audio input" '(lf-saw) :param :freq :from 100 :to 200)
             (check "ZIP-TWO has 2 audio inputs, a b" '(zip-two))
             (check "not finite" '(zip-infinite))
             ;; An audio input with a default is held at it.
             (is = (am:zipper-noise '(zip-doubled) :param :gain :from 0 :to 1 :frames 9600)
                 (am:zipper-noise '(zip-optional) :param :gain :from 0 :to 1 :frames 9600))))
      (dolist (name '("ZIP-ALL" "ZIP-TWO" "ZIP-OPTIONAL" "ZIP-DOUBLED" "ZIP-INFINITE"))
        (remhash name nami::*ugens*)))))

;;; Several synthdefs in one library (%BUILD-BATCH, BUILD-SYNTHDEFS's batch
;;; builder).

(defun define-batch-synthdefs ()
  "Three synthdefs: the test tone, a sine with parameters, and a filter on an
audio input. Returns their names."
  (at::define-test-tone)
  (nami:defsynth batch-sine ((freq 440d0) (amp 0.2d0))
    (out 0 (* amp (sin-osc freq))))
  (nami::define-synthdef 'batch-filter '((cutoff 1000d0) (q 0.707d0))
                       '((out 0 (lpf (%input 0) cutoff q)))
                       :internal t)
  (list 'at::test-tone 'batch-sine 'batch-filter))

(defparameter *batch-events*
  '((at::test-tone (0 :cutoff 800d0) (17 :freq 330d0) (63 :q 2d0))
    (batch-sine (0 :freq 550d0) (17 :amp 0.1d0) (63 :freq 660d0))
    (batch-filter (0 :cutoff 2500d0) (17 :q 3d0) (63 :cutoff 400d0)))
  "Parameter events for each synthdef of the batch test, at offsets 0, 17 and 63.")

(define-test batch-matches-single-builds
  (at::with-scratch-synthdef-cache (cache)
    (let* ((names (define-batch-synthdefs))
           (frames 96000)                 ; 2 s
           (x (test-input-signal frames))
           (batch (am:open-synthdef-library (nami::%build-batch names :block-size 64)
                                            :block-size 64)))
      (unwind-protect
           (progn
             (is = 3 (length (am:library-defs batch)))
             (loop for name in names
                   for def from 0
                   for events = (rest (assoc name *batch-events*))
                   for hash = (nami::synthdef-hash name 64)
                   for info = (aref (am:library-defs batch) def)
                   do (is string= hash (am:synthdef-info-name info))
                      ;; In a cache of its own: in this one the hash is the batch's.
                      (let ((single (am:open-synthdef-library
                                     (let ((nami:*synthdef-cache-directory*
                                             (merge-pathnames "singles/" cache)))
                                       (nami:build-synthdef name :block-size 64))
                                     :block-size 64)))
                        (unwind-protect
                             (flet ((render (lib def)
                                      (am:run-synthdef lib :def def :frames frames :events events
                                                           :inputs (loop repeat (am:synthdef-info-num-in info)
                                                                         collect x))))
                               (let ((want (render single 0))
                                     (got (render batch def)))
                                 (is = (length want) (length got))
                                 (loop for w in want
                                       for g in got
                                       for mismatches = (loop for i below frames
                                                              count (/= (nami::double-bits (aref w i))
                                                                        (nami::double-bits (aref g i))))
                                       do (is = 0 mismatches "~A: ~D samples differ" name mismatches)
                                          (true (> (reduce #'max g :key #'abs) 0.01d0)
                                                "~A output is silent" name))))
                          (am:close-synthdef-library single)))))
        (am:close-synthdef-library batch)))))

;;; Batched builds (BUILD-SYNTHDEFS): the uncached hashes of one call go
;;; into one library; if it fails, each is built on its own.

(defun define-batch-five ()
  "Five synthdefs of distinct hashes: DEFINE-BATCH-SYNTHDEFS's three and two
more. Returns their names."
  (append (define-batch-synthdefs)
          (progn
            (nami:defsynth batch-pulse ((freq 300d0) (amp 0.2d0))
              (out 0 (* amp (lf-pulse freq 0.3d0))))
            (nami:defsynth batch-hpf ((freq 110d0) (cutoff 600d0) (q 1d0))
              (out 0 (list (* 0.3d0 (hpf (lf-saw freq) cutoff q)) (* 0.2d0 (sin-osc cutoff)))))
            (list 'batch-pulse 'batch-hpf))))

(defparameter *batch-five-events*
  (append *batch-events*
          '((batch-pulse (0 :freq 450d0) (17 :amp 0.1d0) (63 :freq 330d0))
            (batch-hpf (0 :cutoff 900d0) (17 :q 2d0) (63 :freq 220d0))))
  "Parameter events for each synthdef of DEFINE-BATCH-FIVE, at offsets 0, 17 and 63.")

(defun render-batch-def (lib hash name frames)
  "The outputs of the descriptor HASH of LIB over FRAMES frames, with NAME's
events of *BATCH-FIVE-EVENTS* and TEST-INPUT-SIGNAL on every input; NIL if
LIB holds no descriptor HASH."
  (let ((def (position hash (am:library-defs lib) :key #'am:synthdef-info-name
                                                  :test #'string=)))
    (and def
         (let ((x (test-input-signal frames)))
           (am:run-synthdef lib :def def :frames frames
                                :events (rest (assoc name *batch-five-events*))
                                :inputs (loop repeat (am:synthdef-info-num-in
                                                      (aref (am:library-defs lib) def))
                                              collect x))))))

(defmacro with-harness-library ((var path) &body body)
  `(let ((,var (am:open-synthdef-library ,path :block-size 64)))
     (unwind-protect (progn ,@body)
       (am:close-synthdef-library ,var))))

(defun check-renders-like-singles (names results cache frames)
  "Checks that each (library hash) of RESULTS, BUILD-SYNTHDEFS's for NAMES,
holds NAMES's hash and renders FRAMES frames bit for bit like a single build
of it in a cache of its own (under CACHE), and not silently."
  (let ((singles (let ((nami:*synthdef-cache-directory* (merge-pathnames "singles/" cache)))
                   (mapcar (lambda (name) (nami:build-synthdef name :block-size 64)) names))))
    (loop for name in names
          for (library hash) in results
          for single in singles
          do (is string= (nami::synthdef-hash name 64) hash)
             (with-harness-library (batch library)
               (with-harness-library (one single)
                 (let ((want (render-batch-def one hash name frames))
                       (got (render-batch-def batch hash name frames)))
                   (true got "~A: the batch library holds no descriptor ~A" name hash)
                   (true want "~A: the single library holds no descriptor ~A" name hash)
                   (when (and got want)
                     (is = (length want) (length got))
                     (loop for w in want
                           for g in got
                           for mismatches = (loop for i below frames
                                                  count (/= (nami::double-bits (aref w i))
                                                            (nami::double-bits (aref g i))))
                           do (is = 0 mismatches "~A: ~D samples differ" name mismatches)
                              (true (> (reduce #'max g :key #'abs) 0.01d0)
                                    "~A output is silent" name)))))))))

(define-test batch-build-five
  (at::with-scratch-synthdef-cache (cache)
    (let* ((names (define-batch-five))
           (frames 96000)               ; 2 s
           (before (getf (nami:build-statistics) :builds))
           (results (nami:build-synthdefs names :block-size 64 :jobs 4)))
      (is = 1 (- (getf (nami:build-statistics) :builds) before) "odin build ran ~D times"
          (- (getf (nami:build-statistics) :builds) before))
      (is = 5 (length results))
      (is = 1 (length (remove-duplicates (mapcar #'first results) :test #'equal))
          "the five do not share one library")
      (check-renders-like-singles names results cache frames))))

(define-test batch-build-split
  ;; :SPLIT T at 2 jobs: four uncached synthdefs in two batches of two.
  (at::with-scratch-synthdef-cache (cache)
    (let* ((names (subseq (define-batch-five) 1))
           (before (getf (nami:build-statistics) :builds))
           (results (nami:build-synthdefs names :block-size 64 :jobs 2 :split t))
           (libraries (remove-duplicates (mapcar #'first results) :test #'equal)))
      (is = 2 (- (getf (nami:build-statistics) :builds) before) "odin build ran ~D times"
          (- (getf (nami:build-statistics) :builds) before))
      (is = 4 (length results))
      (is = 2 (length libraries) "~D libraries" (length libraries))
      (dolist (library libraries)
        (is = 2 (count library results :key #'first :test #'equal)))
      ;; Contiguous runs, in the order of NAMES.
      (is equal (first (first results)) (first (second results)))
      (is equal (first (third results)) (first (fourth results)))
      (check-renders-like-singles names results cache 48000))))

(define-test batch-build-default-is-one-batch
  (at::with-scratch-synthdef-cache (cache)
    (let* ((names (subseq (define-batch-five) 1))
           (results (nami:build-synthdefs names :block-size 64 :jobs 2)))
      (is = 4 (length results))
      (is = 1 (length (remove-duplicates (mapcar #'first results) :test #'equal))))))

(define-test batch-cache-hit
  (at::with-scratch-synthdef-cache (cache)
    (let* ((names (define-batch-five))
           (results (nami:build-synthdefs names :block-size 64 :jobs 4))
           (library (first (first results)))
           (before (getf (nami:build-statistics) :builds)))
      (loop for name in names
            for (nil hash) in results
            do (multiple-value-bind (path got-hash) (nami:build-synthdef name :block-size 64)
                 (is equal library path "~A: not the batch library" name)
                 (is string= hash got-hash)))
      (is equal results (nami:build-synthdefs names :block-size 64 :jobs 4))
      (is = 0 (- (getf (nami:build-statistics) :builds) before) "odin build ran ~D times"
          (- (getf (nami:build-statistics) :builds) before)))))

(define-test batched-synthdefs-run-by-name
  ;; A synthdef built in a batch shares its library with the others: by name,
  ;; as a ugen spec, in a contract test's wrapper and in a cost measurement it
  ;; is still the one that runs. Nothing is built again.
  (at::with-scratch-synthdef-cache (cache)
    ;; BATCH-FIVE is 5 exactly, with an oscillator's cost for MEASURE-COST to time.
    (loop for (name value) in '((batch-three 3d0) (batch-five (+ 5d0 (* 0d0 (sin-osc 1000))))
                                (batch-seven 7d0))
          do (nami::define-synthdef name '() `((out 0 ,value)) :internal t))
    (let ((saw (nami:ugen-test-synthdef 'lf-saw :block-size 64))
          (other-cache (merge-pathnames "batched/" cache)))
      (let* ((nami:*synthdef-cache-directory* other-cache)
             (results (nami:build-synthdefs (list 'batch-three 'batch-five saw 'batch-seven) :block-size 64))
             (library (first (first results)))
             (before (nami::odin-build-count)))
        (is = 1 (length (remove-duplicates (mapcar #'first results) :test #'equal)))
        (loop for (name value) in '((batch-three 3d0) (batch-five 5d0) (batch-seven 7d0))
              do (is equalp (list (vector value value)) (am:run-synthdef name :frames 2) "~A" name))
        (check-bit-equal (am:ugen-output '(lf-saw :freq 1000) 64)
                         (reference-run 'lf-saw 64 (constantly '(1000d0)))
                         "a ugen spec")
        (am::with-wrapper (lib 'lf-saw :block-size 64)
          (check-bit-equal (first (am:run-synthdef lib :frames 64 :args '(:freq 1000)))
                           (reference-run 'lf-saw 64 (constantly '(1000d0)))
                           "a contract test's wrapper"))
        (true (plusp (getf (am:measure-cost 'batch-five :block-size 64) :ns-per-sample)))
        (true (every (lambda (x) (= x 5d0))
                     (first (getf (am::cost-data 'batch-five :frames 480000 :block-size 64
                                                             :sample-rate 48000)
                                  :block-outputs)))
              "a cost measurement ran another synthdef")
        (is = 0 (- (nami::odin-build-count) before) "built again")
        ;; A library opened by path: the hash chooses; without it a library of
        ;; several refuses to guess.
        (let ((lib (am:open-synthdef-library library :block-size 64 :hash (second (second results)))))
          (unwind-protect
               (progn
                 (is equalp '(#(5d0)) (am:run-synthdef lib :frames 1))
                 (is equalp '(#(7d0)) (am:run-synthdef lib :frames 1 :def 3)))
            (am:close-synthdef-library lib)))
        (with-harness-library (lib library)
          (is equalp '(#(3d0)) (am:run-synthdef lib :frames 1 :def 0))
          (fail (am:run-synthdef lib :frames 1) am:harness-error))
        (fail (am:open-synthdef-library library :block-size 64 :hash "no such hash") am:harness-error)))))

(defun broken-source-hook (name)
  "Test only (NAMI::*SYNTHDEF-SOURCE-HOOK*): BATCH-BROKEN's Odin does not
compile (an undeclared identifier)."
  (and (eq name 'batch-broken)
       (format nil "batch_broken_probe := batch_no_such_identifier~%")))

(define-test batch-fallback-one-broken
  (at::with-scratch-synthdef-cache (cache)
    (unwind-protect
         (let* ((nami::*synthdef-source-hook* #'broken-source-hook)
                (good (subseq (define-batch-five) 1)) ; four: test-tone left out
                (names (progn
                         (nami::define-synthdef 'batch-broken '((freq 200d0))
                                              '((out 0 (* 0.125d0 (lf-saw freq))))
                                              :internal t)
                         (append (subseq good 0 2) '(batch-broken) (subseq good 2))))
                (before (getf (nami:build-statistics) :builds))
                (c (progn
                     (nami:reset-build-statistics)
                     (handler-case (progn (nami:build-synthdefs names :block-size 64 :jobs 4) nil)
                       (nami:synth-build-errors (e) e)))))
           ;; The batch, then each of the five on its own, at most 4 at once.
           (is = 6 (- (getf (nami:build-statistics) :builds) before) "odin build ran ~D times"
               (- (getf (nami:build-statistics) :builds) before))
           (true (<= (getf (nami:build-statistics) :max-concurrent) 4)
                 "max concurrent ~D" (getf (nami:build-statistics) :max-concurrent))
           (true c "no synth-build-errors")
           (when c
             (let ((failures (nami:synth-build-errors-failures c)))
               (is equal '(batch-broken) (mapcar #'nami:synth-build-error-name failures))
               (true (search "batch_no_such_identifier"
                             (nami:synth-build-error-output (first failures))))))
           ;; The four are cached, each in its own library, and render.
           (let ((before (getf (nami:build-statistics) :builds)))
             (dolist (name good)
               (multiple-value-bind (path hash) (nami:build-synthdef name :block-size 64)
                 (true (search hash (namestring path)) "~A: ~A is not its own library" name path)
                 (with-harness-library (lib path)
                   (let ((outs (render-batch-def lib hash name 4800)))
                     (true outs "~A: no descriptor ~A" name hash)
                     (true (some (lambda (o) (> (reduce #'max o :key #'abs) 0.01d0)) outs)
                           "~A output is silent" name)))))
             (is = 0 (- (getf (nami:build-statistics) :builds) before))))
      (remhash 'batch-broken nami::*synthdefs*))))

;;; Unary minus and reciprocal: sign flip and 1 / x, bit for bit.

(defun run-unary-synthdef (name params body &key inputs args events (frames 64) (start-offset 0))
  "Defines the internal synthdef NAME, builds it and runs it in the harness."
  (nami::define-synthdef name params body :internal t)
  (let ((lib (multiple-value-bind (path hash) (nami:build-synthdef name :block-size 64)
               (am:open-synthdef-library path :block-size 64 :hash hash))))
    (unwind-protect (am:run-synthdef lib :frames frames :inputs inputs :args args :events events
                                         :start-offset start-offset)
      (am:close-synthdef-library lib))))

(define-test unary-minus-and-reciprocal
  (at::with-scratch-synthdef-cache (cache)
    ;; On an audio signal: (- x) and (/ x) are (- x) and (/ 1d0 x) in Lisp.
    ;; (A zero sample is left out: the harness, like the engine, sums outputs
    ;; into a zeroed bus, and 0 + -0 is +0. Signed zeros are checked below.)
    (let* ((frames 4096)
           (x (test-input-signal frames))
           (outs (run-unary-synthdef 'unary-audio '()
                                     '((out 0 (list (- (%input 0)) (/ (%input 0)))))
                                     :inputs (list x) :frames frames))
           (checked 0))
      (is = 2 (length outs))
      (dotimes (i frames)
        (let ((v (aref x i)))
          (unless (zerop v)
            (incf checked)
            (is = (nami::double-bits (- v)) (nami::double-bits (aref (first outs) i))
                "-x differs at sample ~D" i)
            (is = (nami::double-bits (/ 1d0 v)) (nami::double-bits (aref (second outs) i))
                "1/x differs at sample ~D" i))))
      (true (> checked (* 0.9 frames)) "only ~D samples checked" checked))
    ;; On a control-rate parameter: the same.
    (let ((outs (run-unary-synthdef 'unary-control '((a 0.3d0))
                                    '((out 0 (list (- a) (/ a)))) :args '(:a 0.3d0))))
      (is = (nami::double-bits (- 0.3d0)) (nami::double-bits (aref (first outs) 10)))
      (is = (nami::double-bits (/ 1d0 0.3d0)) (nami::double-bits (aref (second outs) 10))))
    ;; On constants: a sign flip, not 0 - x.
    (let ((outs (run-unary-synthdef 'unary-consts '()
                                    '((out 0 (list (- 1.5d0) (/ 4d0) (- -2d0)))))))
      (is = -1.5d0 (aref (first outs) 0))
      (is = 0.25d0 (aref (second outs) 0))
      (is = 2d0 (aref (third outs) 0)))
    ;; Signed zeros, seen through division: (- 0d0) is -0d0 (so x / it is -inf
    ;; for x = 1) and (- -0d0) is +0d0 (+inf); and a zero sample negates to -0d0.
    (let* ((ninf (nami::double-bits sb-ext:double-float-negative-infinity))
           (pinf (nami::double-bits sb-ext:double-float-positive-infinity))
           (ones (make-array 64 :element-type 'double-float :initial-element 1d0))
           (zeros (make-array 64 :element-type 'double-float :initial-element 0d0))
           (outs (run-unary-synthdef 'unary-zeros '()
                                     '((out 0 (list (/ (%input 0) (- 0d0)) (/ (%input 1) (- -0d0))
                                                    (/ 1d0 (- (%input 0))))))
                                     :inputs (list ones ones))))
      (is = ninf (nami::double-bits (aref (first outs) 0)))
      (is = pinf (nami::double-bits (aref (second outs) 0)))
      (is = (nami::double-bits (/ 1d0 -1d0)) (nami::double-bits (aref (third outs) 0)))
      (let ((outs (run-unary-synthdef 'unary-zero-sample '()
                                      '((out 0 (/ 1d0 (- (%input 0)))))
                                      :inputs (list zeros))))
        (is = ninf (nami::double-bits (aref (first outs) 0)))))))

;;; The expression language through the harness: every operator's Odin is
;;; bit-equal to the same expression evaluated in Lisp (SBCL's FFLOOR, SIN,
;;; ... on doubles call the libm the emitted code links).

(defun sweep-signal (frames)
  "A sine sweep through -3 to 3 (amplitude 3), about 50 Hz rising to 1 kHz."
  (let ((x (make-array frames :element-type 'double-float)))
    (dotimes (i frames x)
      (let ((time (/ i 48000d0)))
        (setf (aref x i) (* 3d0 (sin (* 2 pi (+ (* 50d0 time) (* 0.5d0 (/ 950d0 0.085d0) time time))))))))))

(defun ramp-signal (frames)
  "From 0 to 10 in FRAMES samples, starting at exactly 0."
  (let ((x (make-array frames :element-type 'double-float)))
    (dotimes (i frames x)
      (setf (aref x i) (/ (* 10d0 i) (1- frames))))))

(defun bool-double (x) (if x 1d0 0d0))

;;; IEEE 754-2019 minimum and maximum: NaN if either input is NaN, -0 below
;;; +0, independent of argument order. (Not SBCL's MIN and MAX.)

(defun ieee-extremum (a b minimum)
  (cond ((or (sb-ext:float-nan-p a) (sb-ext:float-nan-p b)) (+ a b))
        ((and (zerop a) (zerop b))
         ;; -0 is below +0: min is -0 if either is, max is +0 if either is.
         (let ((a- (minusp (float-sign a))) (b- (minusp (float-sign b))))
           (if (if minimum (or a- b-) (and a- b-)) -0d0 0d0)))
        (minimum (if (< a b) a b))
        (t (if (> a b) a b))))

(defun ieee-min (a b) (ieee-extremum a b t))
(defun ieee-max (a b) (ieee-extremum a b nil))

(defparameter *operator-reference-table*
  ;; (name arity lisp-function signals), signals :sweep or :ramp
  `((min 2 ,#'ieee-min)
    (max 2 ,#'ieee-max)
    (abs 1 ,#'abs)
    (floor 1 ,#'ffloor)
    (sqrt 1 ,#'sqrt :ramp)
    (sin 1 ,#'sin)
    (cos 1 ,#'cos)
    (tan 1 ,#'tan)
    (exp 1 ,#'exp)
    (log 1 ,(lambda (x) (sb-int:with-float-traps-masked (:divide-by-zero :invalid) (log x))) :ramp)
    (< 2 ,(lambda (a b) (bool-double (< a b))))
    (<= 2 ,(lambda (a b) (bool-double (<= a b))))
    (> 2 ,(lambda (a b) (bool-double (> a b))))
    (>= 2 ,(lambda (a b) (bool-double (>= a b))))
    (= 2 ,(lambda (a b) (bool-double (= a b))))
    (/= 2 ,(lambda (a b) (bool-double (/= a b))))))

(defun operator-synth (name arity)
  "The name and body of the synthdef that applies the operator NAME to its
ARITY inputs."
  (values (intern (format nil "EXPR-~A" name) :nami-engine/tests)
          `((out 0 (,name ,@(loop for i below arity collect `(%input ,i)))))))

(defun check-expression-operator (name arity fn signals)
  (let* ((frames 4096)
         (sweep (sweep-signal frames))
         (noise (coerce (am:white-noise frames :seed 11) '(simple-array double-float (*))))
         (inputs (cond ((eq signals :ramp) (list (ramp-signal frames)))
                       ((= arity 1) (list sweep))
                       (t (list sweep noise))))
         (outs (multiple-value-bind (synth body) (operator-synth name arity)
                 (run-unary-synthdef synth '() body :inputs inputs :frames frames)))
         (mismatches '()))
    (dotimes (i frames)
      (let ((want (+ 0d0 (sb-int:with-float-traps-masked (:divide-by-zero :invalid :overflow :inexact)
                           (apply fn (mapcar (lambda (x) (aref x i)) inputs)))))
            (got (aref (first outs) i)))
        (unless (= (nami::double-bits want) (nami::double-bits got))
          (push (list i want got) mismatches))))
    (true (null mismatches) "~A: ~D samples differ, first ~S" name (length mismatches)
          (car (last mismatches)))
    ;; Binary operators also on a signal against itself (equal operands).
    (when (and (= arity 2) (not (eq signals :ramp)))
      (let* ((outs (multiple-value-bind (synth body) (operator-synth name arity)
                     (run-unary-synthdef synth '() body :inputs (list sweep sweep) :frames frames))))
        (dotimes (i frames)
          (is = (nami::double-bits (+ 0d0 (funcall fn (aref sweep i) (aref sweep i))))
              (nami::double-bits (aref (first outs) i))
              "~A of equal operands differs at sample ~D" name i))))))

(define-test expression-operators-match-lisp
  (at::with-scratch-synthdef-cache (cache)
    (nami:build-synthdefs
     (loop for (name arity) in *operator-reference-table*
           collect (multiple-value-bind (synth body) (operator-synth name arity)
                     (nami::define-synthdef synth '() body :internal t)
                     synth))
     :block-size 64)
    (loop for (name arity fn signals) in *operator-reference-table*
          do (check-expression-operator name arity fn signals))))

(define-test expression-operators-on-control-and-const
  ;; The same operators on a parameter (computed in UPDATE) and on
  ;; constants (computed by the emitted code in LOAD, not folded in Lisp).
  (at::with-scratch-synthdef-cache (cache)
    (let ((outs (run-unary-synthdef 'expr-control '((a 0.3d0) (b -1.25d0))
                                    '((out 0 (list (sin a) (min a b) (< b a) (floor b)
                                                   (log a) (select (> a b) a b) (sample-rate))))
                                    :args '(:a 0.3d0 :b -1.25d0))))
      (flet ((is-bits (want out)
               (is = (nami::double-bits want) (nami::double-bits (aref out 10)))))
        (is-bits (sin 0.3d0) (first outs))
        (is-bits (min 0.3d0 -1.25d0) (second outs))
        (is-bits 1d0 (third outs))
        (is-bits -2d0 (fourth outs))
        (is-bits (log 0.3d0) (fifth outs))
        (is-bits 0.3d0 (sixth outs))
        (is-bits 48000d0 (seventh outs))))
    (let ((outs (run-unary-synthdef 'expr-consts '()
                                    '((out 0 (list (exp 1d0) (sqrt 2d0) (max -1d0 pi) (>= 2d0 2d0)
                                                   (select 0d0 1d0 7d0) (select -0d0 1d0 7d0)
                                                   (+ pi 1d0)))))))
      (flet ((is-bits (want out)
               (is = (nami::double-bits want) (nami::double-bits (aref out 3)))))
        (is-bits (exp 1d0) (first outs))
        (is-bits (sqrt 2d0) (second outs))
        (is-bits pi (third outs))
        (is-bits 1d0 (fourth outs))
        (is-bits 7d0 (fifth outs))
        (is-bits 7d0 (sixth outs))
        (is-bits (+ pi 1d0) (seventh outs))))))

(define-test let-through-the-harness
  (at::with-scratch-synthdef-cache (cache)
    ;; A let variable shadows the parameter x; let* sees earlier bindings; let
    ;; does not (it sees the parameter).
    (let ((outs (run-unary-synthdef 'let-shadow '((x 2d0))
                                    '((out 0 (list (let ((x 5d0)) (* x 3d0))
                                                   (* x 3d0)
                                                   (let* ((x 5d0) (y (+ x 1d0))) y)
                                                   (let ((x 5d0) (y (+ x 1d0))) y))))
                                    :args '(:x 2d0))))
      (is = 15d0 (aref (first outs) 0))
      (is = 6d0 (aref (second outs) 0))
      (is = 6d0 (aref (third outs) 0))
      (is = 3d0 (aref (fourth outs) 0)))))

(defun signal-of (values frames)
  "VALUES (reals) as doubles, repeated to FRAMES samples."
  (let ((x (make-array frames :element-type 'double-float)))
    (dotimes (i frames x)
      (setf (aref x i) (coerce (nth (mod i (length values)) values) 'double-float)))))

(defun define-sel-counter ()
  "SEL-COUNTER, START + the samples it has run."
  (eval '(nami:defugen sel-counter ((start))
          (state (n 0d0))
          (let ((y (+ start n))) (setf n (+ n 1d0)) y))))

(defun check-selection (name inputs want &key args events)
  "Runs the synthdef NAME on INPUTS (with RUN-SYNTHDEF's ARGS and EVENTS) with
SIMD and without; both outputs must be WANT (a list of values per channel)
bit for bit."
  (dolist (simd '(t nil))
    (let ((outs (am:run-synthdef name :frames (length (first want)) :inputs inputs
                                      :args args :events events :simd simd)))
      (is = (length want) (length outs))
      (loop for out in outs
            for channel in want
            for c from 0
            do (is equal (mapcar #'nami::double-bits channel) (map 'list #'nami::double-bits out)
                   "~A, channel ~D, ~:[scalar~;SIMD~]: ~S, want ~S" name c simd out channel)))))

(define-test select-per-sample
  ;; (select c a b) is a where c is not 0, NaN included, else b, where c is 0
  ;; or -0. Counters in both places count every sample, selected or not.
  (at::with-scratch-ugens (sel-counter)
    (at::with-scratch-synthdef-cache (cache)
      (define-sel-counter)
      (let* ((nan (sb-kernel:make-double-float -524288 0))
             (frames 14)
             (tests (list 1 -1 1/2 nan 0 -0d0 0))
             (picks '(t t t t nil nil nil))
             ;; The same tests on three channels, each starting further on.
             (turned (loop for c below 3
                           collect (append (nthcdr (* 2 c) tests) (subseq tests 0 (* 2 c)))))
             (turned-picks (loop for c below 3
                                 collect (append (nthcdr (* 2 c) picks) (subseq picks 0 (* 2 c))))))
        (nami::define-synthdef 'select-1 '()
          '((out 0 (list (select (%input 0) 5d0 -7d0)
                         (select (%input 0) (sel-counter 100d0) (sel-counter 200d0)))))
          :internal t)
        (nami::define-synthdef 'select-3 '()
          '((out 0 (select (list (%input 0) (%input 1) (%input 2))
                           (sel-counter (list 100d0 200d0 300d0))
                           (sel-counter (list 400d0 500d0 600d0)))))
          :internal t)
        (prebuild-simd-and-scalar '(select-1 select-3))
        (check-selection 'select-1 (list (signal-of tests frames))
                         (list (loop for i below frames collect (if (nth (mod i 7) picks) 5d0 -7d0))
                               (loop for i below frames
                                     collect (+ i (if (nth (mod i 7) picks) 100d0 200d0)))))
        (check-selection 'select-3 (loop for c in turned collect (signal-of c frames))
                         (loop for c below 3
                               collect (loop for i below frames
                                             collect (+ i (* 100d0 (+ c (if (nth (mod i 7) (nth c turned-picks))
                                                                            1 4)))))))))))

(define-test select-nth-index
  ;; The index is truncated toward 0 and clamped to the values given; NaN is
  ;; 0. Every value is computed: the counters count every sample.
  (at::with-scratch-ugens (sel-counter)
    (at::with-scratch-synthdef-cache (cache)
      (define-sel-counter)
      (let* ((nan (sb-kernel:make-double-float -524288 0))
             (inf sb-ext:double-float-positive-infinity)
             (indices (list -3 0 0.9d0 1 2 7 nan -0.9d0 1.9d0 inf (- inf) 1d300))
             (picks '(0 0 0 1 2 2 0 0 1 2 0 2))
             ;; And of 2 - the index: 5 2 1.1 1 0 -5 NaN 2.9 0.1 -inf inf -1e300.
             (minus-picks '(2 2 1 1 0 0 0 2 0 0 2 0))
             (frames (length indices))
             (inputs (list (signal-of indices frames))))
        (flet ((define (name form)
                 (nami::define-synthdef name '() `((out 0 ,form)) :internal t)
                 name)
               (picked (&rest values)
                 (loop for p in picks collect (nth p values))))
          (prebuild-simd-and-scalar
           (list (define 'nth-f64 '(select-nth (%input 0) 10d0 20d0 30d0))
                 (define 'nth-int '(select-nth (i32 (%input 0)) 10d0 20d0 30d0))
                 ;; A u64 is clamped as a u64: 2^64 - 1 does not become -1.
                 (define 'nth-u64 '(select-nth (u64 (%input 0)) 10d0 20d0 30d0))
                 ;; Integer values: the literals take their type.
                 (define 'nth-values '(select-nth (%input 0) 1 2 (i32 (* 3.5d0 (%input 1)))))
                 (define 'nth-counters '(select-nth (%input 0) (sel-counter 100d0) (sel-counter 200d0)
                                         (sel-counter 300d0)))
                 ;; An index per channel, and state on every channel.
                 (define 'nth-wide '(select-nth (list (%input 0) 1d0 (- 2d0 (%input 0)))
                                     (sel-counter (list 100d0 200d0 300d0))
                                     (list 1d0 2d0 3d0)
                                     (sel-counter 400d0)))
                 ;; The widest value has 6 channels; channel c of the others is
                 ;; their channel c mod 2 and c mod 3, wherever they are in the
                 ;; chain.
                 (define 'nth-wrapped '(select-nth (%input 0) (list 1d0 2d0 3d0 4d0 5d0 6d0)
                                        (list 10d0 20d0) (list 30d0 40d0 50d0)))
                 ;; A wide integer index, and integer values of 3 and 2
                 ;; channels: with a literal, all i32 (channels 0 to 2); with an
                 ;; f64, all f64 (3 to 5).
                 (define 'nth-mixed '(let ((i (u64 (list (%input 0) 1d0 (- 2d0 (%input 0)))))
                                           (a (i32 (list 10.7d0 20.7d0 30.7d0)))
                                           (c (i32 (list -40.7d0 -50.7d0))))
                                      (list (chan (select-nth i a 5 c) 0) (chan (select-nth i a 5 c) 1)
                                            (chan (select-nth i a 5 c) 2) (chan (select-nth i a 5.5d0 c) 0)
                                            (chan (select-nth i a 5.5d0 c) 1) (chan (select-nth i a 5.5d0 c) 2))))
                 ;; A literal index, inside the values given and past them.
                 (define 'nth-literal '(list (select-nth 1 10d0 20d0 30d0) (select-nth 9 10d0 20d0 30d0)
                                        (select-nth -1 10d0 20d0 30d0)))
                 ;; A parameter as the index.
                 (progn (nami::define-synthdef 'nth-param '((p 1d0))
                          '((out 0 (select-nth p 10d0 20d0 30d0))))
                        'nth-param)
                 ;; A nested value expands the call.
                 (define 'nth-nested '(chan (select-nth (%input 0) (list (list 1d0 2d0) 3d0) 20d0 30d0) 0))))
          (dolist (name '(nth-f64 nth-int nth-u64))
            (check-selection name inputs (list (picked 10d0 20d0 30d0))))
          (check-selection 'nth-values (list (first inputs) (signal-of '(3) frames))
                           (list (picked 1d0 2d0 10d0)))
          (check-selection 'nth-counters inputs
                           (list (loop for i from 0 for v in (picked 100d0 200d0 300d0) collect (+ i v))))
          (check-selection 'nth-wide inputs
                           (list (loop for i from 0 for p in picks
                                       collect (ecase p (0 (+ 100d0 i)) (1 1d0) (2 (+ 400d0 i))))
                                 (loop repeat frames collect 2d0)
                                 (loop for i from 0 for p in minus-picks
                                       collect (ecase p (0 (+ 300d0 i)) (1 3d0) (2 (+ 400d0 i))))))
          (check-selection 'nth-wrapped inputs
                           (loop for c below 6
                                 collect (picked (+ c 1d0) (* 10d0 (1+ (mod c 2))) (* 10d0 (+ 3 (mod c 3))))))
          (check-selection 'nth-mixed inputs
                           (loop for middle in '(5d0 5.5d0)
                                 append (loop for ps in (list picks (make-list frames :initial-element 1)
                                                              minus-picks)
                                              for a in '(10d0 20d0 30d0)
                                              for c in '(-40d0 -50d0 -40d0)
                                              collect (loop for p in ps collect (nth p (list a middle c))))))
          (check-selection 'nth-literal '() '((20d0 20d0) (30d0 30d0) (10d0 10d0)))
          (check-selection 'nth-param '() '((20d0 20d0 10d0 10d0 30d0 30d0))
                           :events (list '(2 :p 0.9d0) '(4 :p 7d0)))
          (check-selection 'nth-param '() '((30d0 30d0 10d0)) :args '(:p 2.5d0)
                           :events (list (list 2 :p nan)))
          (check-selection 'nth-nested inputs (list (picked 1d0 20d0 30d0) (picked 2d0 20d0 30d0))))))))

(define-test comparisons-with-nan
  (at::with-scratch-synthdef-cache (cache)
    ;; Ordered comparisons on NaN are false; /= is true.
    (let* ((nan (sb-kernel:make-double-float -524288 0))
           (n (make-array 64 :element-type 'double-float :initial-element nan))
           (one (make-array 64 :element-type 'double-float :initial-element 1d0))
           (outs (run-unary-synthdef 'nan-compare '()
                                     '((out 0 (list (< (%input 0) (%input 1)) (<= (%input 0) (%input 1))
                                                    (> (%input 0) (%input 1)) (>= (%input 0) (%input 1))
                                                    (= (%input 0) (%input 1)) (/= (%input 0) (%input 1)))))
                                     :inputs (list n one))))
      (is equal '(0d0 0d0 0d0 0d0 0d0 1d0) (mapcar (lambda (o) (aref o 0)) outs)))))

(defun check-unselected-saw (name gate-at &optional (saw 'lf-saw))
  "Renders (select gate (SAW 100) 0) with gate 0 until sample GATE-AT, then 1.
Checks it against a saw run from sample 0 (LF-SAW's reference) and returns the
output."
  (let* ((frames 9600)
         (out (first (run-unary-synthdef name '((gate 0d0))
                                         `((out 0 (select gate (,saw 100d0) 0d0)))
                                         :frames frames
                                         :events (list (list gate-at :gate 1d0)))))
         (ref (funcall (getf (nami:ugen-metadata 'lf-saw) :reference) 48000d0))
         (mismatches '()))
    (true (nami:ugen-metadata saw))
    (dotimes (i frames)
      (let* ((saw (funcall ref (list 100d0)))
             (want (if (< i gate-at) 0d0 saw)))
        (unless (= (nami::double-bits want) (nami::double-bits (aref out i)))
          (push i mismatches))))
    (true (null mismatches) "~D samples differ, first ~D" (length mismatches)
          (car (last mismatches)))
    out))

(define-test select-unselected-advances
  ;; Both values are computed every sample (as SuperCollider's Select): with the gate
  ;; at 0 the saw's phase still advances, so from the gate sample on the
  ;; output is a saw that has run since sample 0, not one starting at phase 0.
  (at::with-scratch-synthdef-cache (cache)
    (check-unselected-saw 'select-saw-4800 4800)
    ;; At sample 4850 the saw has run 4850 * 100 / 48000 periods: its phase is
    ;; about 0.104, so its output is about -0.79, not the -1 of a fresh saw.
    (let ((out (check-unselected-saw 'select-saw-4850 4850)))
      (true (> (aref out 4850) -0.9d0) "the saw restarted at phase 0: ~S" (aref out 4850)))))

(define-test min-max-are-ieee-minimum-maximum
  ;; Every ordered pair of {NaN, +inf, -inf, +0, -0, 1, -1}, fed through
  ;; harness inputs (nothing is folded). Channel 0 is the result, channel 1 is
  ;; 1 / result, which tells -0 from +0 (the output bus sums into +0). The
  ;; emitted code returns a + b for NaN inputs, so the NaN payload is not
  ;; canonical: NaN-ness is asserted, every other value bit for bit.
  (at::with-scratch-synthdef-cache (cache)
    (let* ((nan (sb-kernel:make-double-float -524288 0))
           (values (list nan sb-ext:double-float-positive-infinity
                         sb-ext:double-float-negative-infinity 0d0 -0d0 1d0 -1d0))
           (pairs (loop for a in values append (loop for b in values collect (cons a b))))
           (n (length pairs))
           (xa (make-array 64 :element-type 'double-float :initial-element 0d0))
           (xb (make-array 64 :element-type 'double-float :initial-element 0d0)))
      (loop for (a . b) in pairs for i from 0 do (setf (aref xa i) a (aref xb i) b))
      (dolist (name '(min max))
        (let ((outs (run-unary-synthdef (intern (format nil "IEEE-~A" name) :nami-engine/tests) '()
                                        `((out 0 (list (,name (%input 0) (%input 1))
                                                       (/ 1d0 (,name (%input 0) (%input 1))))))
                                        :inputs (list xa xb)))
              (fn (if (eq name 'min) #'ieee-min #'ieee-max)))
          (loop for (a . b) in pairs for i below n
                for want = (sb-int:with-float-traps-masked (:invalid :divide-by-zero :overflow :inexact)
                             (funcall fn a b))
                do (flet ((same (w g what)
                            (if (sb-ext:float-nan-p w)
                                (true (sb-ext:float-nan-p g) "~A ~S ~S: ~A should be NaN, is ~S" name a b what g)
                                (is = (nami::double-bits (+ 0d0 w)) (nami::double-bits g)
                                    "~A ~S ~S: ~A" name a b what))))
                     (same want (aref (first outs) i) "result")
                     (same (sb-int:with-float-traps-masked (:invalid :divide-by-zero :overflow :inexact)
                             (/ 1d0 want))
                           (aref (second outs) i) "reciprocal"))))))
    ;; The signs of zero, spelled out.
    (is = (nami::double-bits -0d0) (nami::double-bits (ieee-min 0d0 -0d0)))
    (is = (nami::double-bits -0d0) (nami::double-bits (ieee-min -0d0 0d0)))
    (is = (nami::double-bits 0d0) (nami::double-bits (ieee-max 0d0 -0d0)))
    (is = (nami::double-bits 0d0) (nami::double-bits (ieee-max -0d0 0d0)))))

;;; Three-phase init (Task 8): LOAD builds the initial state image in Shared,
;;; PREPARE and RESET copy it, START runs UPDATE only for the parameters its
;;; arguments change.

(defun bit-mismatches (got want &key (from 0))
  "(index got want) for every sample of GOT and WANT from FROM that differ in bits."
  (loop for i from from below (length want)
        unless (= (nami::double-bits (aref got i)) (nami::double-bits (aref want i)))
          collect (list i (aref got i) (aref want i))))

(defun check-bit-equal (got want what)
  (is = (length want) (length got) "~A: lengths" what)
  (let ((m (bit-mismatches got want)))
    (true (null m) "~A: ~D samples differ, first ~S" what (length m) (first m))))

(define-test start-without-args-is-image
  (with-test-tone-library (lib 64)
    (am:with-synthdef-instance (inst lib)
      (am:start-synthdef-instance inst)
      (true (am:state-equals-image-p inst) "start with no arguments changed the state"))
    ;; Arguments equal to the defaults leave the image as it is.
    (am:with-synthdef-instance (inst lib)
      (am:start-synthdef-instance inst :args '(:freq 220d0 :cutoff 1000d0 :q 0.707d0 :amp 0.25d0))
      (true (am:state-equals-image-p inst) "start with the defaults changed the state"))
    (am:with-synthdef-instance (inst lib)
      (am:start-synthdef-instance inst :args '(:cutoff 2000d0))
      (false (am:state-equals-image-p inst) "a changed cutoff left the image as it was"))))

;;; STATE-EQUALS-IMAGE-P compares Synth_Desc.image_size bytes, the state
;;; without its delay lines, with the image; every sample of a line (they
;;; follow the state) must be 0.

(define-test state-equals-image-delay-lines
  (at::with-scratch-synthdef-cache (cache)
    (unwind-protect
         (progn
           (nami::define-synthdef 'sei-delay '((tm :range (0 1/1000)))
                                  '((out 0 (nami::delay-n (%input 0) tm))) :internal t)
           (nami::define-synthdef 'sei-lfb '()
                                  '((out 0 (local-feedback (y :delay 5) (+ (%input 0) (* 0.5d0 y)))))
                                  :internal t)
           (nami::define-synthdef 'sei-plain '((g 1d0)) '((out 0 (z1 (* g (%input 0))))) :internal t)
           (let ((noise (am:white-noise 1000 :seed 3)))
             (dolist (name '(sei-delay sei-lfb sei-plain))
               (let ((lib (am:open-synthdef-library (nami:build-synthdef name :block-size 64)
                                                    :block-size 64)))
                 (unwind-protect
                      (am:with-synthdef-instance (inst lib)
                        (true (am:state-equals-image-p inst) "~S: prepare is not the image" name)
                        (am:start-synthdef-instance inst)
                        (true (am:state-equals-image-p inst) "~S: start changed the state" name)
                        (am:render-synthdef-instance inst :frames 1000 :inputs (list noise))
                        (false (am:state-equals-image-p inst) "~S: rendering left the state at the image" name)
                        (am:reset-synthdef-instance inst)
                        (true (am:state-equals-image-p inst) "~S: reset did not restore the image" name))
                   (am:close-synthdef-library lib)))))
           ;; Only the line differs: after as many samples as the line holds its
           ;; position is back at 0 (so silence leaves the state at the image),
           ;; and an impulse is still in it.
           (let ((lib (am:open-synthdef-library (nami:build-synthdef 'sei-delay :block-size 64)
                                                :block-size 64))
                 (len (nami::delay-line-length :n 1d-3 48000)))
             (unwind-protect
                  (loop for (input same) in (list (list (make-array len :element-type 'double-float
                                                                        :initial-element 0d0)
                                                        t)
                                                  (list (am:impulse len) nil)
                                                  ;; The line's last sample.
                                                  (list (am:impulse len :at (1- len)) nil))
                        do (am:with-synthdef-instance (inst lib)
                             (am:start-synthdef-instance inst)
                             (am:render-synthdef-instance inst :frames len :inputs (list input))
                             (is eq same (am:state-equals-image-p inst))
                             (am:reset-synthdef-instance inst)
                             (true (am:state-equals-image-p inst) "reset did not clear the line")))
               (am:close-synthdef-library lib))))
      (dolist (name '(sei-delay sei-lfb sei-plain)) (remhash name nami::*synthdefs*)))))

(define-test sample-time-limit
  ;; :SAMPLE-TIME stops at 2^62: near 2^63 the counter could wrap in a render.
  (at::with-scratch-synthdef-cache (cache)
    (unwind-protect
         (let ((top (expt 2 62)))
           (nami::define-synthdef 'time-limit '() '((out 0 (f64 (- (sample-time) 4611686018427387904)))) :internal t)
           (is equalp (list (vector 0d0 1d0 2d0)) (am:run-synthdef 'time-limit :frames 3 :sample-time top))
           (let ((lib (am:open-synthdef-library (nami:build-synthdef 'time-limit :block-size 64)
                                                :block-size 64)))
             (unwind-protect
                  (dolist (bad (list (1+ top) (1- (expt 2 63)) -1))
                    (fail (am:run-synthdef lib :frames 3 :sample-time bad) 'type-error)
                    (am:with-synthdef-instance (inst lib)
                      (fail (am:start-synthdef-instance inst :sample-time bad) 'type-error)))
               (am:close-synthdef-library lib)))
           (let ((message (handler-case (am:run-synthdef 'time-limit :frames 3 :sample-time (1+ top))
                            (type-error (c) (princ-to-string c)))))
             (true (and (search "SAMPLE-TIME" message) (search "2^62" message)) "~A" message)))
      (remhash 'time-limit nami::*synthdefs*))))

(define-test start-args-equal-defaults
  (with-test-tone-library (lib 64)
    (let* ((info (aref (am:library-defs lib) 0))
           (defaults (loop for (name default) in (am:synthdef-info-params info)
                           append (list (intern (string-upcase name) :keyword) default)))
           (events '((1000 :cutoff 3000d0) (2000 :freq 330d0)))
           (none (am:run-synthdef lib :frames 4096 :events events))
           (given (am:run-synthdef lib :frames 4096 :args defaults :events events)))
      (is = 4 (/ (length defaults) 2))
      (loop for a in none for b in given for c from 0
            do (check-bit-equal b a (format nil "channel ~D" c))))))

(define-test reset-restores-image
  (with-test-tone-library (lib 64)
    (am:with-synthdef-instance (inst lib)
      (am:start-synthdef-instance inst :args '(:freq 330d0))
      (am:render-synthdef-instance inst :frames 1000 :events '((300 :cutoff 3000d0) (700 :q 2d0)))
      (false (am:state-equals-image-p inst) "rendering left the state at the image")
      (am:reset-synthdef-instance inst)
      (true (am:state-equals-image-p inst) "reset did not restore the image"))))

(define-test reused-instance-matches-fresh
  ;; Reset, start and render a used instance: bit-equal to a fresh one
  ;; (prepare, start, render) with the same arguments and events.
  (with-test-tone-library (lib 64)
    (let ((args '(:freq 275d0 :q 1.5d0))
          (events '((500 :cutoff 2500d0) (1700 :amp 0.5d0))))
      (am:with-synthdef-instance (inst lib)
        (am:start-synthdef-instance inst :args '(:freq 440d0 :cutoff 500d0) :start-offset 37)
        (am:render-synthdef-instance inst :frames 3000 :events '((100 :q 3d0) (900 :freq 90d0)))
        (am:reset-synthdef-instance inst)
        (am:start-synthdef-instance inst :args args :start-offset 10)
        (let ((reused (am:render-synthdef-instance inst :frames 4096 :events events))
              (fresh (am:run-synthdef lib :frames 4096 :args args :events events :start-offset 10)))
          (true (> (reduce #'max (first fresh) :key #'abs) 0.01d0) "the fresh render is silent")
          (loop for a in fresh for b in reused for c from 0
                do (check-bit-equal b a (format nil "channel ~D" c))))))))

(defun two-group-reference (frames &key args events (start-offset 0))
  "TWO-GROUP-PROBE by the ugens' Lisp references: 0 before START-OFFSET,
then a and b from ARGS (else their defaults), set by EVENTS (position a
sample from the start of the run, after START-OFFSET)."
  (let ((want (make-array frames :element-type 'double-float :initial-element 0d0))
        (saw (funcall (getf (nami:ugen-metadata 'lf-saw) :reference) 48000d0))
        (lpf (funcall (getf (nami:ugen-metadata 'lpf) :reference) 48000d0))
        (a (getf args :a 100d0))
        (b (getf args :b 200d0)))
    (loop for i from start-offset below frames
          do (loop for (pos param value) in events
                   when (= pos i) do (ecase param (:a (setf a value)) (:b (setf b value))))
             (setf (aref want i)
                   (funcall lpf (list (funcall saw (list (* a 2d0))) (+ (* a 3d0) b) 0.5d0))))
    want))

(defmacro with-two-group-probe ((lib) &body body)
  `(at::with-scratch-synthdef-cache (cache)
     (at::define-two-group-probe)
     (let ((,lib (am:open-synthdef-library (nami:build-synthdef 'at::two-group-probe :block-size 64)
                                           :block-size 64)))
       (unwind-protect (progn ,@body)
         (am:close-synthdef-library ,lib)))))

(define-test update-groups-through-events
  ;; (lpf (lf-saw (* a 2)) (+ (* a 3) b) 0.5): the {a} group feeds the {a, b}
  ;; group. Events on each parameter, against the ugens' Lisp references.
  (with-two-group-probe (lib)
    (let* ((frames 6000)
           (events '((1000 :a 150d0) (2500 :b 700d0) (4000 :a 80d0) (4000 :b 300d0) (4001 :a 60d0)))
           (got (first (am:run-synthdef lib :frames frames :events events))))
      (true (> (reduce #'max got :key #'abs) 0.05d0) "the output is silent")
      (check-bit-equal got (two-group-reference frames :events events) "two-group-probe"))))

(define-test start-arguments-against-reference
  ;; START runs UPDATE only for arguments that differ from their defaults:
  ;; b alone (the {a, b} group), a alone (both groups, {a} first) and both.
  ;; Fresh and reused instances, with a start offset, against the references.
  (with-two-group-probe (lib)
    (let ((frames 4000)
          (offset 37)
          (events '((2000 :b 300d0))))
      (dolist (args '((:b 700d0) (:a 150d0) (:a 150d0 :b 700d0)))
        (let ((want (two-group-reference frames :args args :events events :start-offset offset))
              (fresh (first (am:run-synthdef lib :frames frames :args args :events events
                                                 :start-offset offset)))
              (reused (am:with-synthdef-instance (inst lib)
                        (am:start-synthdef-instance inst :args '(:a 90d0 :b 1000d0) :start-offset 5)
                        (am:render-synthdef-instance inst :frames 1500 :events '((700 :a 120d0)))
                        (am:reset-synthdef-instance inst)
                        (am:start-synthdef-instance inst :args args :start-offset offset)
                        (first (am:render-synthdef-instance inst :frames frames :events events)))))
          (true (> (reduce #'max fresh :key #'abs) 0.05d0) "~S: the output is silent" args)
          (check-bit-equal fresh want (format nil "fresh ~S" args))
          (check-bit-equal reused want (format nil "reused ~S" args)))))))

(define-test start-argument-signed-zero
  ;; Arguments are compared with the default in bits: -0 against a +0
  ;; default (and the reverse) runs UPDATE, so 1 / z is -inf (+inf).
  (at::with-scratch-synthdef-cache (cache)
    (loop for (name default arg want) in
          `((recip-plus-zero 0d0 -0d0 ,sb-ext:double-float-negative-infinity)
            (recip-minus-zero -0d0 0d0 ,sb-ext:double-float-positive-infinity))
          do (let ((given (first (run-unary-synthdef name `((z ,default)) '((out 0 (/ 1d0 z)))
                                                     :args (list :z arg))))
                   (none (first (run-unary-synthdef name `((z ,default)) '((out 0 (/ 1d0 z)))))))
               (true (every (lambda (x) (eql x want)) given) "~A: ~S" name (aref given 0))
               (true (every (lambda (x) (eql x (- want))) none) "~A without arguments: ~S"
                     name (aref none 0))))))

;;; Multichannel expansion (Task 9): every expanded output is bit-equal to
;;; the same arithmetic in Lisp. (The engine and the harness sum outputs
;;; into a zeroed bus, so an expected -0 is compared as +0.)

(defun noise-input (frames seed)
  (coerce (am:white-noise frames :seed seed) '(simple-array double-float (*))))

(defun as-bus (vector)
  "VECTOR as a bus holds it: 0 + x."
  (map '(simple-array double-float (*)) (lambda (x) (+ 0d0 x)) vector))

(defun check-outputs (got wants what)
  (is = (length wants) (length got) "~A: number of outputs" what)
  (loop for g in got for w in wants for c from 0
        do (check-bit-equal g (as-bus w) (format nil "~A, channel ~D" what c))))

(defun reference-run (ugen frames input-fn)
  "UGEN's Lisp reference over FRAMES samples, the inputs at sample i being
(FUNCALL INPUT-FN i)."
  (let ((ref (funcall (getf (nami:ugen-metadata ugen) :reference) 48000d0))
        (y (make-array frames :element-type 'double-float)))
    (dotimes (i frames y)
      (setf (aref y i) (funcall ref (funcall input-fn i))))))

(defun scaled (k vector)
  (map '(simple-array double-float (*)) (lambda (x) (* k x)) vector))

(define-test expand-list
  (at::with-scratch-synthdef-cache (cache)
    (let* ((frames 4096)
           (outs (run-unary-synthdef 'expand-list '() '((out 0 (* (list 1 2) (sin-osc 440))))
                                     :frames frames))
           (sine (reference-run 'sin-osc frames (constantly '(440d0)))))
      (true (> (reduce #'max sine :key #'abs) 0.9d0))
      (check-outputs outs (list (scaled 1d0 sine) (scaled 2d0 sine)) "expand-list"))))

(define-test expand-wraps
  (at::with-scratch-synthdef-cache (cache)
    (let* ((frames 2048)
           (inputs (loop for seed from 1 to 5 collect (noise-input frames seed)))
           (outs (run-unary-synthdef 'expand-wraps '()
                                     '((out 0 (+ (list (%input 0) (%input 1) (%input 2))
                                                 (list (%input 3) (%input 4)))))
                                     :inputs inputs :frames frames)))
      (destructuring-bind (a b c x y) inputs
        (flet ((plus (u v) (map '(simple-array double-float (*)) #'+ u v)))
          (check-outputs outs (list (plus a x) (plus b y) (plus c x)) "expand-wraps"))))))

(define-test expand-nested
  (at::with-scratch-synthdef-cache (cache)
    (let ((outs (run-unary-synthdef 'expand-nested '()
                                    '((out 0 (chan (* (list 1 (list 2 3)) 10) 0))
                                      (out 1 (chan (* (list 1 (list 2 3)) 10) 1))))))
      (check-outputs outs
                     (loop for k in '(1d0 2d0 3d0)
                           collect (make-array 64 :element-type 'double-float
                                                  :initial-element (* k 10d0)))
                     "expand-nested"))
    ;; A flat argument wider than 1 expands element by element beside a
    ;; nested one: (+ (list 1 2 3) (list 10 (list 20 30))) is (11 (22 32) 13).
    (let ((outs (run-unary-synthdef 'expand-flat-and-nested '()
                                    '((out 0 (chan (+ (list 1 2 3) (list 10 (list 20 30))) 0))
                                      (out 1 (chan (+ (list 1 2 3) (list 10 (list 20 30))) 1))
                                      (out 3 (chan (+ (list 1 2 3) (list 10 (list 20 30))) 2))))))
      (check-outputs outs
                     (loop for (a b) in '((1d0 10d0) (2d0 20d0) (2d0 30d0) (3d0 10d0))
                           collect (make-array 64 :element-type 'double-float
                                                  :initial-element (+ a b)))
                     "expand-flat-and-nested"))))

(define-test expand-ugen
  (at::with-scratch-synthdef-cache (cache)
    (let* ((frames 4096)
           (noise (noise-input frames 7))
           (cutoffs '(500d0 1000d0 2000d0))
           (outs (run-unary-synthdef 'expand-lpf '()
                                     '((out 0 (lpf (%input 0) (list 500 1000 2000) 0.7d0)))
                                     :inputs (list noise) :frames frames)))
      ;; Each channel is a single lpf at its cutoff: by the reference, and
      ;; by a synthdef with that one lpf.
      (check-outputs outs
                     (loop for f in cutoffs
                           collect (reference-run 'lpf frames
                                                  (lambda (i) (list (aref noise i) f 0.7d0))))
                     "expand-ugen against the reference")
      (loop for f in cutoffs
            for got in outs
            do (let ((single (first (run-unary-synthdef 'single-lpf '()
                                                        `((out 0 (lpf (%input 0) ,f 0.7d0)))
                                                        :inputs (list noise) :frames frames))))
                 (check-bit-equal got single (format nil "expand-ugen against one lpf at ~F" f))))
      (true (> (reduce #'max (first outs) :key #'abs) 0.05d0)))
    ;; Block-rate coefficients per channel, recomputed after events.
    (let* ((frames 4096)
           (noise (noise-input frames 8))
           (events '((1500 :a 700d0) (3000 :q 2d0)))
           (outs (run-unary-synthdef 'expand-lpf-params '((a 300d0) (b 3000d0) (q 0.9d0))
                                     '((out 0 (lpf (%input 0) (list a 1000d0 b) q)))
                                     :inputs (list noise) :frames frames :events events)))
      (check-outputs outs
                     (loop for k below 3
                           collect (reference-run
                                    'lpf frames
                                    (lambda (i)
                                      (list (aref noise i)
                                            (case k (0 (if (>= i 1500) 700d0 300d0)) (1 1000d0) (2 3000d0))
                                            (if (>= i 3000) 2d0 0.9d0)))))
                     "expand-ugen with parameters"))
    ;; A flat cutoff beside a nested q: (lpf in (list 500 1000) (list 0.5 (list
    ;; 0.7 0.9))) is (lpf(500, 0.5) (lpf(1000, 0.7) lpf(1000, 0.9))).
    (let* ((frames 2048)
           (noise (noise-input frames 9))
           (outs (run-unary-synthdef 'expand-lpf-nested '()
                                     '((out 0 (chan (lpf (%input 0) (list 500 1000)
                                                         (list 0.5d0 (list 0.7d0 0.9d0)))
                                                    0))
                                       (out 1 (chan (lpf (%input 0) (list 500 1000)
                                                         (list 0.5d0 (list 0.7d0 0.9d0)))
                                                    1)))
                                     :inputs (list noise) :frames frames)))
      (check-outputs outs
                     (loop for (f q) in '((500d0 0.5d0) (1000d0 0.7d0) (1000d0 0.9d0))
                           collect (let ((f f) (q q))
                                     (reference-run 'lpf frames
                                                    (lambda (i) (list (aref noise i) f q)))))
                     "expand-ugen, flat beside nested"))
    ;; Oscillators: independent phases.
    (let* ((frames 2048)
           (outs (run-unary-synthdef 'expand-saw '() '((out 0 (lf-saw (list 100d0 157d0))))
                                     :frames frames)))
      (check-outputs outs (list (reference-run 'lf-saw frames (constantly '(100d0)))
                                (reference-run 'lf-saw frames (constantly '(157d0))))
                     "expand-saw"))))

(define-test mix-and-splay
  (at::with-scratch-synthdef-cache (cache)
    (let* ((frames 2048)
           (inputs (loop for seed from 11 to 16 collect (noise-input frames seed)))
           (in-forms (loop for k below 6 collect `(%input ,k))))
      ;; MIX: left to right.
      (check-outputs (run-unary-synthdef 'mix-3 '() `((out 0 (mix (list ,@(subseq in-forms 0 3)))))
                                         :inputs (subseq inputs 0 3) :frames frames)
                     (list (at::reference-mix (subseq inputs 0 3)))
                     "mix of 3")
      (check-outputs (run-unary-synthdef 'mix-osc '() '((out 0 (mix (lf-saw (list 100d0 157d0 210d0)))))
                                         :frames frames)
                     (list (at::reference-mix
                            (loop for f in '(100d0 157d0 210d0)
                                  collect (reference-run 'lf-saw frames (constantly (list f))))))
                     "mix of a width-3 saw")
      ;; SPLAY of 1, 2, 5 and 6 channels, at the defaults. (With 6, position 3
      ;; is 3 * (2 / 5) - 1, SuperCollider's order, which differs from
      ;; (3 * 2) / 5 - 1 in the last bit: the test pins the order.)
      (dolist (n '(1 2 5 6))
        (let ((signal (if (= n 1) (first in-forms) `(list ,@(subseq in-forms 0 n)))))
          (check-outputs (run-unary-synthdef 'splay-n '() `((out 0 (splay ,signal)))
                                             :inputs (subseq inputs 0 n) :frames frames)
                         (multiple-value-list (at::reference-splay (subseq inputs 0 n)))
                         (format nil "splay of ~D" n))))
;; Positions beyond the edge are clipped to [-1, 1] before panning:
      ;; center 0.5 puts the last channels at up to 1.5.
      (check-outputs (run-unary-synthdef 'splay-clipped '()
                                         `((out 0 (splay (list ,@in-forms) :center 0.5d0)))
                                         :inputs inputs :frames frames)
                     (multiple-value-list (at::reference-splay inputs :center 0.5d0))
                     "splay with positions beyond 1")
      (check-outputs (run-unary-synthdef 'splay-clipped-1 '()
                                         `((out 0 (splay ,(first in-forms) :center 1.5d0)))
                                         :inputs (subseq inputs 0 1) :frames frames)
                     (multiple-value-list (at::reference-splay (subseq inputs 0 1) :center 1.5d0))
                     "splay of 1 with center beyond 1")
      ;; Every option, constant.
      (check-outputs (run-unary-synthdef 'splay-options '()
                                         `((out 0 (splay (list ,@in-forms) :spread 0.5d0 :level 0.8d0
                                                                           :center 0.1d0 :level-comp nil)))
                                         :inputs inputs :frames frames)
                     (multiple-value-list (at::reference-splay inputs :spread 0.5d0 :level 0.8d0
                                                                      :center 0.1d0 :level-comp nil))
                     "splay with options")
      ;; Options from parameters (block-rate gains), started with non-defaults.
      (dolist (n '(1 3))
        (check-outputs (run-unary-synthdef 'splay-params '((s 1d0) (l 1d0) (c 0d0))
                                           `((out 0 (splay (list ,@(subseq in-forms 0 n))
                                                           :spread s :level l :center c)))
                                           :inputs (subseq inputs 0 n) :frames frames
                                           :args '(:s 0.7d0 :l 0.6d0 :c -0.2d0))
                       (multiple-value-list (at::reference-splay (subseq inputs 0 n) :spread 0.7d0
                                                                 :level 0.6d0 :center -0.2d0))
                       (format nil "splay of ~D with parameters" n))))))

(define-test expand-nil-input
  ;; SUM-ALL, (defugen sum-all ((xs :expand nil)) (mix xs)), gets the three
  ;; channels at once: one output channel, their sum left to right.
  (unwind-protect
       (at::with-scratch-synthdef-cache (cache)
         (at::register-sum-all)
         (let* ((frames 1024)
                (inputs (loop for seed from 21 to 23 collect (noise-input frames seed)))
                (outs (run-unary-synthdef 'sum-all-run '()
                                          '((out 0 (sum-all (list (%input 0) (%input 1) (%input 2)))))
                                          :inputs inputs :frames frames)))
           (is = 1 (nami:synthdef-num-outputs 'sum-all-run))
           (check-outputs outs (list (at::reference-mix inputs)) "sum-all")))
    (remhash "SUM-ALL" nami::*ugens*)))

;;; A non-expanding input wider than one channel: the template is compiled
;;; for the width of the call.

(defun define-pick3-and-taps ()
  "PICK3, channel 2 of its non-expanding input, and TAPS3, an FIR whose
three gains are one non-expanding input: g0 x + g1 x[n-1] + g2 x[n-2]."
  (eval '(nami:defugen pick3 ((xs :expand nil)) (chan xs 2)))
  (eval '(nami:defugen taps3 ((x) (gains :expand nil))
          (+ (+ (* (chan gains 0) x) (* (chan gains 1) (z1 x)))
             (* (chan gains 2) (z1 (z1 x)))))))

(defun reference-taps3 (x gains)
  (destructuring-bind (g0 g1 g2) gains
    (let ((y (make-array (length x) :element-type 'double-float)))
      (dotimes (i (length x) y)
        (let ((x1 (if (>= i 1) (aref x (- i 1)) 0d0))
              (x2 (if (>= i 2) (aref x (- i 2)) 0d0)))
          (setf (aref y i) (+ (+ (* g0 (aref x i)) (* g1 x1)) (* g2 x2))))))))

(define-test expand-nil-input-wide
  (at::with-scratch-ugens (pick3 taps3)
    (at::with-scratch-synthdef-cache (cache)
      (define-pick3-and-taps)
      (let* ((frames 200)
             (inputs (loop for seed from 31 to 33 collect (noise-input frames seed))))
        ;; PICK3 of three channels is the third.
        (let ((outs (run-unary-synthdef 'pick3-run '()
                                        '((out 0 (pick3 (list (%input 0) (%input 1) (%input 2)))))
                                        :inputs inputs :frames frames)))
          (is = 1 (nami:synthdef-num-outputs 'pick3-run))
          (check-outputs outs (list (third inputs)) "pick3"))
        ;; TAPS3 with gains (0.5 0.25 0.125), and expanded over two inputs
        ;; with the same gains.
        (let* ((gains '(0.5d0 0.25d0 0.125d0))
               (outs (run-unary-synthdef 'taps3-run '()
                                         `((out 0 (taps3 (list (%input 0) (%input 1))
                                                         (list ,@gains))))
                                         :inputs (subseq inputs 0 2) :frames frames)))
          (is = 2 (nami:synthdef-num-outputs 'taps3-run))
          (check-outputs outs (list (reference-taps3 (first inputs) gains)
                                    (reference-taps3 (second inputs) gains))
                         "taps3"))))))

;;; Per-sample regions (z1, fb) and stateless regions vectorised across time,
;;; against the Lisp references (tests/reference.lisp), bit for bit.

(defun counting-ramp (frames)
  "1, 2, 3, ...: no sample is 0, so a delayed 0 is visible."
  (let ((x (make-array frames :element-type 'double-float)))
    (dotimes (i frames x) (setf (aref x i) (float (1+ i) 1d0)))))

(define-test z1-delays
  (at::with-scratch-synthdef-cache (cache)
    (let* ((frames 200)                 ; three blocks of 64 and a part
           (x (counting-ramp frames))
           (minus-x (map '(simple-array double-float (*)) #'- x)))
      ;; Across block boundaries, per channel: (z1 (list x (- x))).
      (dolist (start '(0 13))
        (let ((outs (run-unary-synthdef 'z1-delays '()
                                        '((out 0 (z1 (list (%input 0) (- (%input 0))))))
                                        :inputs (list x) :frames frames :start-offset start)))
          (check-outputs outs (list (at::reference-z1 x :start start)
                                    (at::reference-z1 minus-x :start start))
                         (format nil "z1, start ~D" start))
          ;; The first output frame is 0, the next is the input one frame late.
          (is = 0d0 (aref (first outs) start))
          (is = (aref x start) (aref (first outs) (1+ start)))
          (is = (aref x 63) (aref (first outs) 64) "across the block boundary"))))))

(define-test fb-onepole
  (at::with-scratch-synthdef-cache (cache)
    (let* ((frames 512)
           (x0 (noise-input frames 21))
           (x1 (noise-input frames 22))
           (events '((100 :g 0.5d0) (130 :g 2d0) (131 :g -1d0) (300 :g 0.25d0)))
           (gain (lambda (i)
                   (let ((g 1d0))
                     (loop for (pos nil value) in events when (<= pos i) do (setf g value))
                     g))))
      (dolist (start '(0 13))
        (let ((outs (run-unary-synthdef 'fb-onepole '((g 1d0))
                                        '((out 0 (fb (y) (+ (* 0.1d0 (* g (list (%input 0) (%input 1))))
                                                            (* 0.9d0 y)))))
                                        :inputs (list x0 x1) :frames frames
                                        :events events :start-offset start)))
          (true (> (reduce #'max (first outs) :key #'abs) 0.01d0) "the output is silent")
          (check-outputs outs (list (at::reference-fb-onepole x0 gain :start start)
                                    (at::reference-fb-onepole x1 gain :start start))
                         (format nil "fb, start ~D" start))))
      ;; Cross-coupled: each channel feeds back the other's last value.
      (let ((outs (run-unary-synthdef 'fb-cross '()
                                      '((out 0 (fb (y) (list (+ (%input 0) (* 0.5d0 (chan y 1)))
                                                             (+ (%input 1) (* 0.5d0 (chan y 0)))))))
                                      :inputs (list x0 x1) :frames frames))
            (want0 (make-array frames :element-type 'double-float))
            (want1 (make-array frames :element-type 'double-float))
            (y0 0d0) (y1 0d0))
        (dotimes (i frames)
          (let ((v0 (+ (aref x0 i) (* 0.5d0 y1)))
                (v1 (+ (aref x1 i) (* 0.5d0 y0))))
            (setf y0 v0 y1 v1 (aref want0 i) v0 (aref want1 i) v1)))
        (check-outputs outs (list want0 want1) "cross-coupled fb")))))

(define-test vector-region-exact
  ;; A :vector synthdef, built vectorised and not, started at every offset
  ;; 0 to 7, with parameter events 1, 2, 3 and 5 samples after the start
  ;; (each splits the segment off the vector alignment): both builds and
  ;; the Lisp evaluation agree bit for bit. Output 1 reads a parameter, so a
  ;; block value changes inside the vector loop's block.
  (at::with-scratch-synthdef-cache (cache)
    (let* ((frames 200)
           ;; Output 2 is a*b + c: a contracted multiply-add (FMA) in
           ;; either build would differ from Lisp.
           (body '((out 0 (list (* (+ (%input 0) 0.5d0) (sin (%input 1)))
                                (* (%input 0) g)
                                (+ (* (%input 0) g) (%input 1))))))
           (x0 (noise-input frames 31))
           (x1 (sweep-signal frames)))
      (nami::define-synthdef 'vector-exact '((g 1d0)) body :internal t)
      (is equal '(:vector) (at::region-kinds 'vector-exact))
      (flet ((library (vectorize)
               (let ((nami:*vectorize-across-time* vectorize))
                 (am:open-synthdef-library (nami:build-synthdef 'vector-exact :block-size 64)
                                           :block-size 64))))
        (let ((vectorised (library t))
              (scalar (library nil)))
          (unwind-protect
               (dotimes (start 8)
                 (let* ((events (loop for offset in '(1 2 3 5)
                                      for value in '(0.5d0 -2d0 3d0 0.125d0)
                                      collect (list (+ start offset) :g value)))
                        (gain (lambda (i)
                                (let ((g 1d0))
                                  (loop for (pos nil value) in events when (<= pos i) do (setf g value))
                                  g)))
                        (want0 (make-array frames :element-type 'double-float :initial-element 0d0))
                        (want1 (make-array frames :element-type 'double-float :initial-element 0d0))
                        (want2 (make-array frames :element-type 'double-float :initial-element 0d0)))
                   (loop for i from start below frames
                         do (setf (aref want0 i) (* (+ (aref x0 i) 0.5d0) (sin (aref x1 i)))
                                  (aref want1 i) (* (aref x0 i) (funcall gain i))
                                  (aref want2 i) (+ (* (aref x0 i) (funcall gain i)) (aref x1 i))))
                   (let ((v (am:run-synthdef vectorised :frames frames :inputs (list x0 x1)
                                                        :events events :start-offset start))
                         (s (am:run-synthdef scalar :frames frames :inputs (list x0 x1)
                                                    :events events :start-offset start)))
                     (loop for a in v for b in s for c from 0
                           do (check-bit-equal a b (format nil "vectorised vs scalar, start ~D, channel ~D"
                                                           start c)))
                     (check-outputs v (list want0 want1 want2) (format nil "vectorised vs Lisp, start ~D" start)))))
            (am:close-synthdef-library vectorised)
            (am:close-synthdef-library scalar)))))))

(define-test feedback-state-reset-and-reuse
  ;; z1 and fb state is part of the initial state image: reset restores it,
  ;; and a reset, restarted instance renders bit-equal to a fresh one.
  (at::with-scratch-synthdef-cache (cache)
    (nami::define-synthdef 'feedback-reuse '((g 1d0))
                         '((out 0 (list (z1 (%input 0))
                                        (fb (y) (+ (* 0.1d0 (* g (%input 0))) (* 0.9d0 y))))))
                         :internal t)
    (let ((lib (am:open-synthdef-library (nami:build-synthdef 'feedback-reuse :block-size 64)
                                         :block-size 64))
          (x (noise-input 1000 41))
          (events '((70 :g 0.5d0) (300 :g 2d0))))
      (unwind-protect
           (am:with-synthdef-instance (inst lib)
             (am:start-synthdef-instance inst :args '(:g 3d0) :start-offset 5)
             (am:render-synthdef-instance inst :frames 1000 :inputs (list x)
                                               :events '((100 :g -1d0)))
             (false (am:state-equals-image-p inst) "rendering left the state at the image")
             (am:reset-synthdef-instance inst)
             (true (am:state-equals-image-p inst) "reset did not restore the image")
             (am:start-synthdef-instance inst :start-offset 13)
             (let ((reused (am:render-synthdef-instance inst :frames 1000 :inputs (list x)
                                                             :events events))
                   (fresh (am:run-synthdef lib :frames 1000 :inputs (list x) :events events
                                               :start-offset 13)))
               (true (> (reduce #'max (second fresh) :key #'abs) 0.01d0) "the fresh render is silent")
               (is = 0d0 (aref (first reused) 13) "z1 did not restart at 0")
               (loop for a in fresh for b in reused for c from 0
                     do (check-bit-equal b a (format nil "channel ~D" c)))))
        (am:close-synthdef-library lib)))))

;;; DEFUGEN (Task 11): user ugens through the harness, against their Lisp
;;; recursions, bit for bit.

(defun reference-dc-block (x)
  "DC-BLOCK (compiler-tests.lisp) over X: y = (x - x[n-1]) + 0.995 y[n-1]."
  (let ((y (make-array (length x) :element-type 'double-float))
        (prev 0d0) (last 0d0))
    (dotimes (i (length x) y)
      (let ((v (+ (- (aref x i) prev) (* 0.995d0 last))))
        (setf prev (aref x i) last v (aref y i) v)))))

(defun reference-leaky (x g)
  "LEAKY over X: y = x + g y[n-1]."
  (let ((y (make-array (length x) :element-type 'double-float))
        (last 0d0))
    (dotimes (i (length x) y)
      (let ((v (+ (aref x i) (* g last))))
        (setf last v (aref y i) v)))))

(define-test defugen-basic
  (at::with-scratch-ugens (dc-block)
    (at::with-scratch-synthdef-cache (cache)
      (at::define-dc-block)
      (let* ((frames 300)
             (x (noise-input frames 51)))
        ;; Across block boundaries, from two start offsets.
        (dolist (start '(0 13))
          (let ((outs (run-unary-synthdef 'dc-basic '() '((out 0 (dc-block (%input 0))))
                                          :inputs (list x) :frames frames :start-offset start))
                (want (reference-dc-block (subseq x start))))
            (true (> (reduce #'max (first outs) :key #'abs) 0.01d0) "the output is silent")
            (check-outputs (list (subseq (first outs) start)) (list want)
                           (format nil "dc-block, start ~D" start))))))))

(define-test defugen-two-calls-own-state
  ;; Two calls on different inputs: each output is a single call's.
  (at::with-scratch-ugens (dc-block)
    (at::with-scratch-synthdef-cache (cache)
      (at::define-dc-block)
      (let* ((frames 300)
             (x0 (noise-input frames 52))
             (x1 (counting-ramp frames))
             (outs (run-unary-synthdef 'dc-two-run '()
                                       '((out 0 (list (dc-block (%input 0)) (dc-block (%input 1)))))
                                       :inputs (list x0 x1) :frames frames)))
        (check-outputs outs (list (reference-dc-block x0) (reference-dc-block x1)) "two dc-blocks")
        ;; Each equals the synth of a single call.
        (check-outputs (list (second outs))
                       (run-unary-synthdef 'dc-one-run '() '((out 0 (dc-block (%input 0))))
                                           :inputs (list x1) :frames frames)
                       "the second call alone")))))

(define-test defugen-nested
  ;; DC-LEAKY calls LEAKY on DC-BLOCK: the composed recursions.
  (at::with-scratch-ugens (dc-block leaky dc-leaky)
    (at::with-scratch-synthdef-cache (cache)
      (at::define-dc-block)
      (at::define-leaky)
      (let* ((frames 300)
             (x (noise-input frames 53))
             (outs (run-unary-synthdef 'dc-leaky-run '()
                                       '((out 0 (list (dc-leaky (%input 0)) (leaky (%input 0)))))
                                       :inputs (list x) :frames frames)))
        (check-outputs outs (list (reference-leaky (reference-dc-block x) 0.25d0)
                                  (reference-leaky x 0.5d0))
                       "dc-leaky, and leaky at its default g")))))

(define-test defugen-expands
  ;; A two-channel argument: two channels, each with its own state, from one
  ;; inlined copy two channels wide.
  (at::with-scratch-ugens (dc-block)
    (at::with-scratch-synthdef-cache (cache)
      (at::define-dc-block)
      (let* ((frames 300)
             (x0 (noise-input frames 54))
             (x1 (noise-input frames 55))
             (outs (run-unary-synthdef 'dc-wide-run '()
                                       '((out 0 (dc-block (list (%input 0) (%input 1)))))
                                       :inputs (list x0 x1) :frames frames)))
        (is = 1 (length (at::ir-ops (nami:synthdef-ir 'dc-wide-run) :fb)))
        (check-outputs outs (list (reference-dc-block x0) (reference-dc-block x1))
                       "dc-block of two channels")))))

(define-test state-init-in-image
  ;; STATE-PROBE's state variables start at 0.25 (a constant), 1/48000 and
  ;; sin(0.5) (init-rate): values of the initial state image, so the state
  ;; is the image right after start and after reset.
  (at::with-scratch-ugens (state-probe)
    (at::with-scratch-synthdef-cache (cache)
      (at::define-state-probe)
      (nami::define-synthdef 'state-probe-run '((step 1d0)) '((out 0 (state-probe step))) :internal t)
      (let ((lib (am:open-synthdef-library (nami:build-synthdef 'state-probe-run :block-size 64)
                                           :block-size 64)))
        (unwind-protect
             (progn
               (am:with-synthdef-instance (inst lib)
                 (am:start-synthdef-instance inst)
                 (true (am:state-equals-image-p inst) "start changed the state"))
               (am:with-synthdef-instance (inst lib)
                 (am:start-synthdef-instance inst :args '(:step 1d0))
                 (true (am:state-equals-image-p inst) "start with the default changed the state"))
               ;; Each output is its variable before the update: the init,
               ;; then + step (1 until sample 100, then 2).
               (let* ((frames 200)
                      (outs (am:run-synthdef lib :frames frames :events '((100 :step 2d0))))
                      (wants (loop for init in (list 0.25d0 (/ 1d0 48000d0) (sin 0.5d0))
                                   collect (let ((v init)
                                                 (want (make-array frames :element-type 'double-float)))
                                             (dotimes (i frames want)
                                               (setf (aref want i) v)
                                               (setf v (+ v (if (< i 100) 1d0 2d0))))))))
                 (is = 0.25d0 (aref (first outs) 0))
                 (check-outputs outs wants "state-probe"))
               ;; Reset restores the inits.
               (am:with-synthdef-instance (inst lib)
                 (am:start-synthdef-instance inst :args '(:step 3d0))
                 (am:render-synthdef-instance inst :frames 100)
                 (false (am:state-equals-image-p inst) "rendering left the state at the image")
                 (am:reset-synthdef-instance inst)
                 (true (am:state-equals-image-p inst) "reset did not restore the image")
                 (am:start-synthdef-instance inst)
                 (let ((out (am:render-synthdef-instance inst :frames 4)))
                   (is equal '(0.25d0 1.25d0 2.25d0 3.25d0) (coerce (first out) 'list)))))
          (am:close-synthdef-library lib))))))

(define-test select-unselected-advances-defugen
  ;; The same with a user DEFUGEN oscillator: from the gate
  ;; sample on, a saw that has run since sample 0.
  (at::with-scratch-ugens (my-saw)
    (at::with-scratch-synthdef-cache (cache)
      (eval '(nami:defugen my-saw ((freq :default 440d0))
              (state (phase 0d0))
              (let ((y (- (* 2d0 phase) 1d0)))
                (setf phase (+ phase (/ freq (sample-rate))))
                (setf phase (- phase (floor phase)))
                y)))
      (check-unselected-saw 'select-my-saw-4800 4800 'my-saw)
      (let ((out (check-unselected-saw 'select-my-saw-4850 4850 'my-saw)))
        (true (> (aref out 4850) -0.9d0) "the saw restarted at phase 0: ~S" (aref out 4850))))))

;;; SIMD across channels (Task 12): a :per-sample region of width N >= 2 is
;;; computed in #simd[W]f64 lanes (W = 2 for N = 2, 4 for N = 3 or 4, and
;;; groups of 4, 2 and 1 above). Every output is bit-equal to the :simd nil
;;; build (every channel scalar code) and to the Lisp references.

(defun simd-library (name simd &key (block-size 64))
  (am:open-synthdef-library (nami:build-synthdef name :block-size block-size :simd simd)
                            :block-size block-size))

(defun run-simd-and-scalar (name &rest run-args)
  "Runs synthdef NAME built with :simd t and :simd nil (RUN-ARGS are
RUN-SYNTHDEF's); returns (values simd-outputs scalar-outputs)."
  (let ((simd (simd-library name t))
        (scalar (simd-library name nil)))
    (unwind-protect
         (values (apply #'am:run-synthdef simd run-args)
                 (apply #'am:run-synthdef scalar run-args))
      (am:close-synthdef-library simd)
      (am:close-synthdef-library scalar))))

(defun check-simd-matches-scalar (name what &rest run-args)
  "Checks that NAME's :simd t and :simd nil builds give bit-equal outputs,
channel by channel; returns the SIMD outputs."
  (multiple-value-bind (v s) (apply #'run-simd-and-scalar name run-args)
    (is = (length s) (length v) "~A: number of outputs" what)
    (loop for a in v for b in s for c from 0
          do (check-bit-equal a b (format nil "~A: SIMD vs scalar, channel ~D" what c)))
    v))

(defun segment-text (name simd)
  (let ((nami:*simd* simd))
    (at::proc-text (at::emitted-source name) "segment")))

;;; SIMD across channels beside a delay line, a runtime loop or a local-feedback.
;;; The line or the loop itself is emitted as in any other region, channel by
;;; channel, and the rest of its region is vectors, with the bits of the :simd nil
;;; build: but only when the region is wide because of a vector inside one channel,
;;; at least 32 wide, as a saw's 32 samples to come are, not because it has many
;;; channels (SIMD-REGION-P). The tests are in delay-tests.lisp and loops-tests.lisp;
;;; those that compare bits force the rule on narrower vectors (WITH-NARROW-SIMD),
;;; which put every size of lane group beside each of the three.

(defvar *narrow-simd-caches* 0 "How many WITH-NARROW-SIMD has made in this process.")

(defun narrow-simd-cache (n)
  "The cache directory of this process's Nth WITH-NARROW-SIMD."
  (merge-pathnames (format nil "build/test-narrow-simd-~D-~D/" (cffi:foreign-funcall "getpid" :int) n)
                   (nami:repository-root)))

(defun call-with-narrow-simd (function)
  (let* ((cache (narrow-simd-cache (incf *narrow-simd-caches*)))
         (nami:*synthdef-cache-directory* cache))
    (assert (null (nami::live-servers)) () "WITH-NARROW-SIMD while a server is running.")
    (assert (not (sb-int:encapsulated-p 'nami::simd-region-p 'narrow-simd)) () "WITH-NARROW-SIMD inside another.")
    ;; Left by an earlier process that had this one's pid and was killed.
    (uiop:delete-directory-tree cache :validate t :if-does-not-exist :ignore)
    (unwind-protect
         (progn
           (sb-int:encapsulate 'nami::simd-region-p 'narrow-simd
                               (lambda (rule region)
                                 (funcall rule (if (and (getf region :inner)
                                                        (eq nami:*synthdef-cache-directory* cache))
                                                   (list* :width (max 4096 (getf region :width)) region)
                                                   region))))
           (multiple-value-prog1 (funcall function)
             (assert (null (nami::live-servers)) () "WITH-NARROW-SIMD left a server running.")))
      (sb-int:unencapsulate 'nami::simd-region-p 'narrow-simd)
      (uiop:delete-directory-tree cache :validate t :if-does-not-exist :ignore))))

(defmacro with-narrow-simd (&body body)
  "BODY, in which a vector inside one channel makes its region SIMD beside a delay
line, a runtime loop or a local-feedback whatever its width, as one at least 32 wide
does. The compiler has no option for this: its rule, SIMD-REGION-P, is wrapped
meanwhile. The hash doesn't cover it, so BODY has a synthdef cache of its own, deleted
afterwards, in a directory that no other use has, as a library once opened can stay
known by its path; and only code for that cache is forced, in any thread. A server
knows libraries by hash alone, so none may be running, before or after."
  `(call-with-narrow-simd (lambda () ,@body)))

(defun define-inside-ugen (name width body &optional params)
  "Defines the ugen NAME, whose value is BODY, a form of X, a list of WIDTH inputs
of one channel each, and of PARAMS, ((symbol default) ...); and the internal
synthdef NAME, one call of it on audio inputs 0 to WIDTH - 1. So the state that
BODY keeps, WIDTH wide, is inside one channel. Returns NAME."
  (let ((inputs (loop for k below width collect (intern (format nil "X~D" k) '#:nami-engine/measure-tests)))
        (names (mapcar #'first params)))
    (eval `(nami:defugen ,name (,@inputs ,@names) (let ((x (list ,@inputs))) ,body)))
    (nami::define-synthdef name params
      `((out 0 (,name ,@(loop for k below width collect `(%input ,k)) ,@names))) :internal t)
    name))

(defmacro with-inside-ugens (&body body)
  "BODY, with the ugen INSIDE-MOD, after which it and the ugens that BODY defines are
gone."
  `(let ((known (loop for name being the hash-keys of nami::*ugens* collect name)))
     (unwind-protect
          (progn
            ;; An i32 state with mod and /, both of negative numbers too.
            (eval '(nami:defugen inside-mod (x)
                    (state (h 0 :type i32))
                    (setf h (mod (+ (* 3 h) (i32 (* x 32767))) -1009))
                    (/ (f64 (/ h 7)) 145)))
            ,@body)
       (dolist (name (loop for name being the hash-keys of nami::*ugens* collect name))
         (unless (member name known :test #'string=) (remhash name nami::*ugens*))))))

(defun state-in-vectors-p (segment)
  (or (search "_prev := f64x" segment) (search "_prev := i32x" segment)))

(defun vector-state-p (name)
  "True when NAME's :simd t code, as emitted here and now, keeps state in vectors
across channels."
  (state-in-vectors-p (segment-text name t)))

(defun built-vector-state-p (name block-size &optional (simd t))
  "True when the code of the library that runs NAME for BLOCK-SIZE, built with :simd
SIMD, maybe in another thread and in a batch, keeps state in vectors across channels:
what a test that compares the library's output has to ask, not VECTOR-STATE-P."
  (multiple-value-bind (library hash) (nami:build-synthdef name :block-size block-size :simd simd)
    (let* ((source (uiop:read-file-string (make-pathname :name "synth" :type "odin" :defaults library)))
           ;; Its descriptor names its procs, whose prefix is that of its place in the batch.
           (process "	process       = ")
           (start (+ (length process)
                     (search process source :start2 (search (format nil "	name          = ~S," hash) source))))
           (prefix (subseq source start (search "process," source :start2 start))))
      (state-in-vectors-p (at::proc-text source (format nil "~Asegment" prefix))))))

(defun scalar-source-p (name)
  "True when NAME's :simd t source is its :simd nil source."
  (flet ((source (simd) (let ((nami:*simd* simd)) (at::emitted-source name))))
    (string= (source t) (source nil))))

(defun region-shapes (name)
  (mapcar (lambda (r) (list (getf r :kind) (getf r :width))) (nami:synthdef-regions name)))

(defun check-simd-rule (key beside)
  "Checks which regions with BESIDE in them, a form of V, a value, are SIMD. KEY is
the key of FIND-REGIONS for what BESIDE is."
  (flet ((define (value)
           (nami::define-synthdef 'simd-rule '() `((out 0 (let ((v ,value)) ,beside))) :internal t))
         (pitches (n) `(list ,@(loop for c below n collect (+ 110 (* 17 c)))))
         (inputs (n) `(list ,@(loop for c below n collect `(%input ,c)))))
    ;; A vector inside each channel, at any number of channels.
    (loop for (ugen . args) in '((saw) (pulse 1/3))
          do (dolist (n '(1 2 4 8))
               (define `(,ugen ,(pitches n) ,@args))
               (true (every (lambda (r) (and (getf r key) (getf r :inner))) (nami:synthdef-regions 'simd-rule))
                     "~A at ~D: ~S" ugen n (nami:synthdef-regions 'simd-rule))
               (true (search "f64x4{s." (segment-text 'simd-rule t)) "~A at ~D: no vectors" ugen n)))
    (with-inside-ugens
      (dolist (n '(2 3 4 5 8 31 32 40))
        (let ((name (define-inside-ugen (numbered-name 'simd-rule n) n `(let ((v (onepole x 900))) ,beside))))
          (is equal `((:per-sample ,n)) (region-shapes name))
          (true (getf (first (nami:synthdef-regions name)) :inner) "~D inside a channel" n)
          (cond ((>= n 32) (true (vector-state-p name) "~D inside a channel: no vectors" n))
                (t (true (scalar-source-p name) "~D inside a channel: not the scalar code" n)
                   (with-narrow-simd
                     (true (vector-state-p name) "~D inside a channel, forced: no vectors" n)))))))
    ;; 8 wide inside each of 4 channels, 32 in all: the scalar code.
    (with-inside-ugens
      (eval '(nami:defugen simd-rule-eight (x) (mix (onepole (* x (list 1 2 3 4 5 6 7 8)) 900))))
      (define `(simd-rule-eight ,(inputs 4)))
      (let ((regions (nami:synthdef-regions 'simd-rule)))
        (true (every (lambda (r) (getf r :inner)) regions) "8 in each of 4 channels: ~S" regions)
        (is = 8 (reduce #'max regions :key (lambda (r) (getf r :width)))))
      (true (scalar-source-p 'simd-rule) "8 in each of 4 channels: not the scalar code"))
    ;; Many channels alone: the scalar code, also at a saw's width.
    (dolist (n '(2 4 8 32))
      (define `(lpf ,(inputs n) (+ 900 (* 300 ,(inputs n)))))
      (is equal `((:per-sample ,n)) (region-shapes 'simd-rule))
      (true (scalar-source-p 'simd-rule) "lpf at ~D: not the scalar code" n))))

(defun saw-and-pulse-cases (base beside &optional params)
  "Cases for CHECK-SIMD-EXACT, their names from BASE: a saw and a pulse, V in BESIDE."
  (loop for (what value) in '(("saw" (saw (+ 400 (* 100 x)))) ("pulse" (pulse (+ 400 (* 100 x)) 1/3)))
        for i from 0
        collect (list (define-inside-ugen (numbered-name base i) 1 `(let ((v ,value)) ,beside) params)
                      1 what 32)))

(defun check-simd-exact (cases inputs &key (runs '(())))
  "Checks CASES, ((name width what [region-width]) ...), synthdefs of
DEFINE-INSIDE-UGEN: that each is one region of its width, or REGION-WIDTH, that the
libraries run are vectors with SIMD (if narrower than 32, call it in WITH-NARROW-SIMD)
and not without, and that its outputs on the first of INPUTS are bit-equal with SIMD and without, in blocks of 1 and 64
samples, with each of RUNS, more arguments of RUN-SYNTHDEF."
  (dolist (block-size '(1 64))
    (dolist (simd '(t nil))
      (let ((nami:*simd* simd))
        (nami:build-synthdefs (mapcar #'first cases) :block-size block-size :split t))))
  (loop for (name w what region-width) in cases
        do (is equal `((:per-sample ,(or region-width w))) (region-shapes name) "~A, width ~D" what w)
           (dolist (block-size '(1 64))
             (true (built-vector-state-p name block-size) "~A, width ~D, block size ~D: no vectors" what w block-size)
             (false (built-vector-state-p name block-size nil) "~A, width ~D, block size ~D: vectors without SIMD"
                    what w block-size))
           (dolist (args runs)
             (flet ((run (block-size simd)
                      (apply #'am:run-synthdef name :frames (length (first inputs)) :inputs (subseq inputs 0 w)
                                                    :block-size block-size :simd simd args)))
               (let ((want (run 64 nil)))
                 (is = w (length want))
                 (true (every (lambda (c) (find-if-not #'zerop c)) want) "~A, width ~D, ~S: silent" what w args)
                 (loop for (block-size simd) in '((64 t) (1 t) (1 nil))
                       do (loop for got in (run block-size simd)
                                for c in want
                                for k from 0
                                do (false (first-mismatch got c)
                                          "~A, width ~D, channel ~D, ~S: block size ~D, ~:[scalar~;SIMD~]"
                                          what w k args block-size simd))))))))

(defun lpf-reference (x freq q)
  "LPF's Lisp reference over X at 48 kHz, FREQ and Q constant."
  (let ((ref (funcall (getf (nami:ugen-metadata 'lpf) :reference) 48000d0))
        (y (make-array (length x) :element-type 'double-float)))
    (dotimes (i (length x) y)
      (setf (aref y i) (funcall ref (list (aref x i) freq q))))))

(define-test simd-width-3-no-pad-leak
  ;; A width-3 lpf chain: one per-sample region three channels wide, in
  ;; four lanes (#simd[4]f64). It writes exactly three output channels, each
  ;; its channel's two filters in Lisp; mix of it is the sum of the three,
  ;; left to right, so the pad lane is never added.
  (at::with-scratch-synthdef-cache (cache)
    (let* ((frames 2048)
           (xs (loop for seed from 61 to 63 collect (noise-input frames seed)))
           (f1 '(300d0 1000d0 5000d0)) (q1 '(0.707d0 2d0 0.5d0))
           (f2 '(2000d0 800d0 7000d0)) (q2 '(0.5d0 1.5d0 1d0))
           (chain `(lpf (lpf (list (%input 0) (%input 1) (%input 2)) (list ,@f1) (list ,@q1))
                        (list ,@f2) (list ,@q2))))
      (nami::define-synthdef 'simd-chain3 '() `((out 0 ,chain)) :internal t)
      (nami::define-synthdef 'simd-mix3 '() `((out 0 (mix ,chain))) :internal t)
      (let ((regions (nami:synthdef-regions 'simd-chain3)))
        (is equal '(:per-sample) (mapcar (lambda (r) (getf r :kind)) regions))
        (is = 3 (getf (first regions) :width)))
      (is = 3 (nami:synthdef-num-outputs 'simd-chain3))
      ;; The region's values are four-lane vectors; the scalar build has none.
      (true (search "f64x4{" (segment-text 'simd-chain3 t)) "the SIMD segment has no f64x4 vector")
      (false (search "f64x" (segment-text 'simd-chain3 nil)) "the :simd nil segment has vectors")
      (true (search "#simd[4]f64" (at::emitted-source 'simd-chain3)))
      ;; No fourth output channel is written.
      (false (search "o3" (segment-text 'simd-chain3 t)) "a fourth output is written")
      (let* ((outs (check-simd-matches-scalar 'simd-chain3 "chain3" :frames frames :inputs xs))
             (wants (loop for x in xs for a in f1 for b in q1 for c in f2 for d in q2
                          collect (lpf-reference (lpf-reference x a b) c d))))
        (is = 3 (length outs))
        (true (every (lambda (o) (> (reduce #'max o :key #'abs) 0.01d0)) outs) "a channel is silent")
        (check-outputs outs wants "chain3 vs Lisp")
        (let ((mixed (check-simd-matches-scalar 'simd-mix3 "mix3" :frames frames :inputs xs))
              (sum (make-array frames :element-type 'double-float)))
          (dotimes (i frames)
            (setf (aref sum i) (+ (+ (aref (first wants) i) (aref (second wants) i))
                                  (aref (third wants) i))))
          (is = 1 (length mixed))
          (check-outputs mixed (list sum) "mix of chain3 vs the sum of its channels"))))))

(define-test simd-mid-block
  ;; A width-2 synth (two lpfs on two inputs, cutoffs from a parameter, and
  ;; a saw pair) started at sample 5, with parameter events 3 samples after
  ;; the start and in the next block: bit-equal to its :simd nil build. Its
  ;; state starts as the initial state image and reset restores it.
  (at::with-scratch-synthdef-cache (cache)
    (let* ((frames 300)
           (xs (list (noise-input frames 71) (noise-input frames 72)))
           (events '((8 :f 2500d0) (70 :f 400d0) (131 :g 3d0))))
      (nami::define-synthdef 'simd-mid '((f 1000d0) (g 1d0))
                           '((out 0 (+ (lpf (* (list (%input 0) (%input 1)) g) (list f (* f 1.5d0)) 0.9d0)
                                       (* 0.25d0 (lf-saw (list 110d0 (* g 165d0)))))))
                           :internal t)
      (is equal '((:per-sample 2)) (mapcar (lambda (r) (list (getf r :kind) (getf r :width)))
                                            (nami:synthdef-regions 'simd-mid)))
      (true (search "f64x2" (segment-text 'simd-mid t)) "the SIMD segment has no f64x2 vector")
      (let ((outs (check-simd-matches-scalar 'simd-mid "mid-block" :frames frames :inputs xs
                                                                    :events events :start-offset 5)))
        (is = 2 (length outs))
        (dolist (o outs)
          (true (every #'zerop (subseq o 0 5)) "output before the start")
          (true (> (reduce #'max o :key #'abs) 0.01d0) "a channel is silent")))
      (let ((lib (simd-library 'simd-mid t)))
        (unwind-protect
             (am:with-synthdef-instance (inst lib)
               (am:start-synthdef-instance inst :start-offset 5)
               (true (am:state-equals-image-p inst) "start changed the state")
               (am:render-synthdef-instance inst :frames frames :inputs xs :events events)
               (false (am:state-equals-image-p inst) "rendering left the state at the image")
               (am:reset-synthdef-instance inst)
               (true (am:state-equals-image-p inst) "reset did not restore the image"))
          (am:close-synthdef-library lib))))))

(define-test simd-wide-groups
  ;; Widths above 4 are groups of 4, then 2, then 1 lanes: 5 is 4 + 1, 6 is
  ;; 4 + 2, 7 is 4 + 2 + 1, 8 is 4 + 4. Each is bit-equal to its :simd nil
  ;; build and every channel to an onepole in Lisp. A cross-coupled fb
  ;; (each channel reads the next one's previous value) mixes lanes of
  ;; different groups.
  (at::with-scratch-synthdef-cache (cache)
    (let* ((frames 300)
           (xs (loop for seed from 81 to 88 collect (noise-input frames seed))))
      (loop for n from 5 to 8
            for name = (intern (format nil "SIMD-WIDE-~D" n) :nami-engine/measure-tests)
            for freqs = (loop for k below n collect (* 300d0 (1+ k)))
            do (nami::define-synthdef name '()
                                    `((out 0 (onepole (list ,@(loop for k below n collect `(%input ,k)))
                                                      (list ,@freqs))))
                                    :internal t)
               (let ((segment (segment-text name t)))
                 (true (search "f64x4" segment) "width ~D: no four-lane group" n)
                 (is eq (and (member n '(6 7)) t) (and (search "f64x2" segment) t)
                     "width ~D: a two-lane group" n))
               (let ((outs (check-simd-matches-scalar name (format nil "width ~D" n)
                                                      :frames frames :inputs (subseq xs 0 n))))
                 (is = n (length outs))
                 (check-outputs outs
                                (loop for k below n
                                      collect (reference-run 'onepole frames
                                                             (let ((x (nth k xs)) (f (nth k freqs)))
                                                               (lambda (i) (list (aref x i) f)))))
                                (format nil "width ~D vs Lisp" n))))
      (nami::define-synthdef 'simd-ring7 '()
                           `((out 0 (fb (y) (+ (list ,@(loop for k below 7 collect `(%input ,k)))
                                               (* 0.5d0 (list ,@(loop for k below 7
                                                                      collect `(chan y ,(mod (1+ k) 7)))))))))
                           :internal t)
      (let* ((outs (check-simd-matches-scalar 'simd-ring7 "ring of 7" :frames frames
                                                                      :inputs (subseq xs 0 7)))
             (wants (loop repeat 7 collect (make-array frames :element-type 'double-float)))
             (y (make-list 7 :initial-element 0d0)))
        (dotimes (i frames)
          (let ((v (loop for k below 7
                         collect (+ (aref (nth k xs) i) (* 0.5d0 (nth (mod (1+ k) 7) y))))))
            (loop for k below 7 do (setf (aref (nth k wants) i) (nth k v)))
            (setf y v)))
        (check-outputs outs wants "ring of 7 vs Lisp")))))

(define-test simd-run-options
  ;; RUN-SYNTHDEF of a synthdef name builds it with :simd and runs it; a
  ;; ugen spec takes :simd too.
  (at::with-scratch-synthdef-cache (cache)
    (nami::define-synthdef 'simd-by-name '() '((out 0 (lpf (list (%input 0) (%input 1)) 1000d0 0.7d0)))
                         :internal t)
    (let* ((xs (list (noise-input 256 91) (noise-input 256 92)))
           (a (am:run-synthdef 'simd-by-name :frames 256 :inputs xs :simd t))
           (b (am:run-synthdef 'simd-by-name :frames 256 :inputs xs :simd nil)))
      (is = 2 (length a))
      (loop for x in a for y in b for c from 0
            do (check-bit-equal x y (format nil "by name, channel ~D" c))))
    (let ((lib (simd-library 'simd-by-name t)))
      (unwind-protect
           (progn
             (fail (am:run-synthdef lib :frames 16 :simd nil) am:harness-error)
             (fail (am:run-synthdef lib :frames 16 :sample-rate 96000) am:harness-error))
        (am:close-synthdef-library lib)))
    (fail (am:run-synthdef "simd-by-name" :frames 16) am:harness-error)
    (fail (am:run-synthdef 42 :frames 16) am:harness-error)
    (fail (am:run-synthdef nil :frames 16) am:harness-error)
    ;; By name, the sample rate and block size are measure's *SAMPLE-RATE*
    ;; and *BLOCK-SIZE* unless given.
    (nami::define-synthdef 'simd-rate '() '((out 0 (sample-rate))) :internal t)
    (let ((am:*sample-rate* 96000)
          (am:*block-size* 32))
      (is = 96000d0 (aref (first (am:run-synthdef 'simd-rate :frames 8)) 7))
      (true (nami::cached-library (nami:synthdef-hash 'simd-rate 32)) "not built for block size 32")
      (false (nami::cached-library (nami:synthdef-hash 'simd-rate 64)) "built for block size 64")
      (is = 44100d0 (aref (first (am:run-synthdef 'simd-rate :frames 8 :sample-rate 44100
                                                              :block-size 64))
                          7)))
    (multiple-value-bind (name params simd) (am:ugen-spec '(lpf :freq 1000 :simd nil))
      (is eq 'lpf name)
      (is equal '(:freq 1000d0) params)
      (is eq nil simd))
    (is eq t (nth-value 2 (am:ugen-spec '(lpf :freq 1000))))
    (fail (am:ugen-spec '(lpf :simd 1)) am:measurement-error)
    (let ((am:*block-size* 64))
      (let ((x (noise-input 512 93)))
        (check-bit-equal (am:ugen-output '(lpf :freq 700 :simd nil) 512 :inputs (list x))
                         (am:ugen-output '(lpf :freq 700) 512 :inputs (list x))
                         "ugen-output, :simd nil vs t")))))

;;; Cost: ns per sample by block, SIMD gain and denormal cost (Task 15).
;;; Timing values are printed so the test log records them.

(defun cost-ns (cost) (getf cost :ns-per-sample))

(defun finite-positive-p (x)
  (and (realp x) (plusp x) (< x sb-ext:double-float-positive-infinity)))

(define-test measure-cost-plausible
  (with-measurement-cache
    (let* ((cost (am:measure-cost '(lpf :freq 1000)))
           (ns (cost-ns cost))
           (blocks (- (/ 480000 64) 16)))
      (format t "~&measure-cost (lpf :freq 1000): ~,3F ns/sample, ~,1F ns/block, ~D ns/block max, ~D blocks, ~D groups of ~D blocks~%"
              ns (getf cost :ns-per-block) (getf cost :max-ns-per-block) (getf cost :blocks)
              (getf cost :groups) (getf cost :group-blocks))
      (true (finite-positive-p ns) "~A ns per sample" ns)
      ;; Blocks counted after the warm-up; whole groups of them.
      (is = blocks (getf cost :blocks))
      (true (typep (getf cost :group-blocks) '(integer 1)))
      (is = (floor blocks (getf cost :group-blocks)) (getf cost :groups))
      (true (>= (getf cost :groups) 32))
      (is = (getf cost :ns-per-block) (* 64 ns))
      (true (<= (getf cost :ns-per-block) (getf cost :max-ns-per-block))))
    ;; Other block sizes; the first 16 blocks are never counted.
    (let ((am:*block-size* 32))
      (is = (- 15000 16) (getf (am:measure-cost '(lpf)) :blocks)))
    (is = (- 3750 16) (getf (am:measure-cost '(lpf) :block-size 128) :blocks))
    ;; A synthdef by name.
    (nami::define-synthdef 'cost-by-name '() '((out 0 (lpf (saw 220) 1000))) :internal t)
    (let ((cost (am:measure-cost 'cost-by-name :simd nil)))
      (true (finite-positive-p (cost-ns cost)))
      (is = (- 7500 16) (getf cost :blocks)))
    ;; Fewer than 16 + 32 blocks, too few for 32 groups of about 10 us, or
    ;; not whole blocks.
    (fail (am:measure-cost '(lpf) :frames (* 47 64)) am:measurement-error)
    (fail (am:measure-cost '(lpf) :frames (* 48 64)) am:measurement-error)
    (fail (am:measure-cost '(lpf) :frames (* 200 64)) am:measurement-error)
    (fail (am:measure-cost '(lpf) :frames 480001) am:measurement-error)
    (fail (am:measure-cost '(lpf) :frames 0) am:measurement-error)
    (fail (am:measure-cost '(lpf :simd nil) :simd t) am:measurement-error)
    (fail (am:measure-cost 42) am:measurement-error)))

(define-test cost-summary-slowest-block
  ;; Made-up timings, in ns: 16 warm-up blocks, then the counted ones; and
  ;; groups of 4 blocks of 64 frames.
  (flet ((summary (counted group-ns)
           (am::cost-summary (list :block-ns (coerce (append (loop repeat 16 collect 9000) counted) 'vector)
                                   :group-blocks 4 :group-ns (coerce group-ns 'vector))
                             64)))
    ;; The grouped run was slower: one of the 4 blocks that took 3061 ns
    ;; together took 766 or more.
    (let ((cost (summary '(500 583 510 490) '(3060 3056 3061))))
      (is eql 766 (getf cost :max-ns-per-block))
      (is = 765 (getf cost :ns-per-block))
      (is = 4 (getf cost :blocks))
      (is = 3 (getf cost :groups)))
    ;; The per-block run had the slowest block; the warm-up is not counted.
    (is eql 1200 (getf (summary '(500 1200 510 490) '(3060 3056 3061)) :max-ns-per-block))
    ;; All groups alike: the median is the slowest.
    (let ((cost (summary '(500 500 500 500) '(3001 3001 3001))))
      (true (<= (getf cost :ns-per-block) (getf cost :max-ns-per-block)) "~S" cost))))

(define-test cost-groups-are-timed
  ;; test_run_grouped's guarantees through MEASURE-COST's runs: at least 32
  ;; groups, every group's time positive, their sum at most the wall time
  ;; around the ah_run_grouped call, and the grouped run's output bit-equal
  ;; to the per-block run's over the same frames.
  (with-measurement-cache
    (let* ((data (am::cost-data '(lpf) :frames 480000 :block-size 64 :sample-rate 48000))
           (group-ns (getf data :group-ns))
           (group-blocks (getf data :group-blocks))
           (counted (- 7500 16))
           (out (first (getf data :group-outputs))))
      (format t "~&cost-groups-are-timed (lpf): ~D groups of ~D blocks, median group ~,0F ns~%"
              (length group-ns) group-blocks (am::median group-ns))
      (is = 7500 (length (getf data :block-ns)))
      (is = (floor counted group-blocks) (length group-ns))
      (true (>= (length group-ns) 32))
      (true (every #'plusp group-ns))
      (true (<= (reduce #'+ group-ns) (getf data :group-wall-ns)))
      (is = (* (length group-ns) group-blocks 64) (length out))
      (check-bit-equal out (subseq (first (getf data :block-outputs)) 1024 (+ 1024 (length out)))
                       "grouped run vs per-block run"))))

(define-test cost-grouped-matches-large-blocks
  ;; The per-sample cost at 64-frame blocks is within 25% of the cost at
  ;; 4096-frame blocks (onepole, best of 3 alternating runs each). A clock
  ;; read inside the timed region of every 64-frame block would inflate it:
  ;; by about 86% in a Linux VM, where clock_gettime is slow. The real
  ;; per-call overhead of 64-frame blocks is a few percent (measured 1.7-6.6%
  ;; on macOS and in the Linux VM). Timing-dependent: reported but not
  ;; asserted when CI is set.
  (with-measurement-cache
    (multiple-value-bind (small large)
        (am::alternate-costs 3
                             (lambda () (am:measure-cost '(onepole)))
                             (lambda () (am:measure-cost '(onepole) :block-size 4096 :frames (* 4096 200))))
      (let ((ratio (/ (cost-ns small) (cost-ns large))))
        (format t "~&cost-grouped-matches-large-blocks (onepole): ~,3F ns/sample at 64-frame blocks, ~,3F at 4096 (~D groups), ratio ~,3F~%"
                (cost-ns small) (cost-ns large) (getf large :groups) ratio)
        (true (finite-positive-p ratio))
        (true (>= (getf large :groups) 32) "~D groups at 4096-frame blocks" (getf large :groups))
        (if (at::ci-p)
            (format t "~&cost-grouped-matches-large-blocks: ratio ~,3F (not asserted on CI)~%" ratio)
            (true (< (/ 1 1.25d0) ratio 1.25d0)
                  "64-frame / 4096-frame cost ratio ~,3F, not within 25%" ratio))))))

(define-test simd-gain-reports
  ;; The gain is reported, not asserted.
  (with-measurement-cache
    (let* ((gain (am:simd-gain '(lpf) :width 4))
           (scalar (getf gain :scalar))
           (simd (getf gain :simd)))
      (format t "~&simd-gain (lpf) width 4: scalar ~,3F ns/sample, SIMD ~,3F ns/sample, ratio ~,3F~%"
              (cost-ns scalar) (cost-ns simd) (getf gain :ratio))
      (true (finite-positive-p (cost-ns scalar)))
      (true (finite-positive-p (cost-ns simd)))
      (true (finite-positive-p (getf gain :ratio)))
      (is = (getf gain :ratio) (/ (cost-ns scalar) (cost-ns simd)))
      (is = (- (/ 480000 64) 16) (getf scalar :blocks))
      (is = (- (/ 480000 64) 16) (getf simd :blocks)))
    (fail (am:simd-gain '(lpf :simd nil) :width 2) am:measurement-error)))

(define-test denormal-tail-input-keeps-onepole-subnormal
  ;; DENORMAL-COST's decaying input: silence over the 16 warm-up blocks, then
  ;; a DENORMAL-TAIL. The decay into the subnormal range happens in counted
  ;; frames: without flush-to-zero, onepole (1000 Hz) is silent in the
  ;; warm-up, normal at the first counted frame, and from its first subnormal
  ;; sample on, it stays subnormal to the end (b*z rounds back to z), so
  ;; nearly every counted block computes with subnormals. With FTZ those
  ;; samples are all zero.
  (with-measurement-cache
    (let* ((frames 480000)
           (warm-up (* 16 64))
           (x (am::decaying-input frames 64))
           (lib (am:open-synthdef-library (nth-value 1 (nami:ugen-test-synthdef 'onepole :block-size 64))
                                          :block-size 64)))
      (is = 0 (count-if-not #'zerop x :end warm-up))
      (is = 1d0 (aref x warm-up))
      (unwind-protect
           (flet ((run (ftz)
                    (first (am:run-synthdef lib :frames frames :inputs (list x) :ftz ftz))))
             (let* ((off (run nil))
                    (first-subnormal (position-if (lambda (v) (plusp (subnormal-count (vector v)))) off)))
               (is = 0 (count-if-not #'zerop off :end warm-up))
               (true (>= (abs (aref off warm-up)) least-positive-normalized-double-float))
               (true (and first-subnormal (< warm-up first-subnormal (/ frames 8)))
                     "first subnormal output sample ~A" first-subnormal)
               (is = (- frames first-subnormal) (subnormal-count (subseq off first-subnormal)))
               (true (every #'zerop (subseq (run t) first-subnormal)))))
        (am:close-synthdef-library lib)))))

(define-test denormal-cost-with-ftz
  ;; Timing-dependent: reported but not asserted when CI is set. With FTZ
  ;; off the ratio is reported only (Apple silicon computes subnormals at
  ;; full speed, so no spike is asserted).
  (with-measurement-cache
    (let* ((on (am:denormal-cost '(onepole) :ftz t))
           (off (am:denormal-cost '(onepole) :ftz nil)))
      (dolist (c (list on off))
        (true (finite-positive-p (cost-ns (getf c :normal))))
        (true (finite-positive-p (cost-ns (getf c :decaying))))
        (is = (getf c :ratio) (/ (cost-ns (getf c :decaying)) (cost-ns (getf c :normal)))))
      (format t "~&denormal-cost (onepole): FTZ on: normal ~,3F, decaying ~,3F ns/sample, ratio ~,3F; ~
FTZ off: normal ~,3F, decaying ~,3F ns/sample, ratio ~,3F (max ns/block decaying: ~D on, ~D off)~%"
              (cost-ns (getf on :normal)) (cost-ns (getf on :decaying)) (getf on :ratio)
              (cost-ns (getf off :normal)) (cost-ns (getf off :decaying)) (getf off :ratio)
              (getf (getf on :decaying) :max-ns-per-block) (getf (getf off :decaying) :max-ns-per-block))
      (if (at::ci-p)
          (format t "~&denormal-cost-with-ftz: ratio ~,3F (not asserted on CI)~%" (getf on :ratio))
          (true (< (getf on :ratio) 1.5) "FTZ on: decaying/normal ratio ~,3F" (getf on :ratio))))))

;;; Measurement functions and FFT-REAL take any vector or list of reals,
;;; converted to double-float, and give the same results as on the
;;; equivalent double-float vector.
(define-test measurements-accept-real-vectors
  (let* ((ints #(0 3 -2 7 1 0 -5 4))
         (ratios (list 1/2 -3/4 0 2 1/8 -1 3 5/2))
         (doubles (lambda (x) (map '(simple-array double-float (*)) (lambda (e) (float e 1d0)) x))))
    (dolist (x (list ints ratios (map 'vector (lambda (e) (float e 1f0)) ints)))
      (let ((d (funcall doubles x)))
        (is equalp (multiple-value-list (am:fft-real d)) (multiple-value-list (am:fft-real x)))
        (is eql (am:dc-offset d) (am:dc-offset x))
        (is eql (am:onset-sample d) (am:onset-sample x))
        (is eql (am:stable-p d) (am:stable-p x))
        (is eql (am:snr d (funcall doubles ints)) (am:snr x ints))))
    (let* ((scaled (coerce (loop for i below 8192
                                 collect (round (* 30000 (sin (/ (* 2 pi 1234.5d0 i) 48000)))))
                           'vector))
           (d (funcall doubles scaled)))
      (is eql (am:thd d 48000 1234.5d0) (am:thd scaled 48000 1234.5d0))
      (is eql (am:alias-energy d 48000 1234.5d0) (am:alias-energy scaled 48000 1234.5d0)))
    (fail (am:fft-real #(1 :x 0 0)) am:harness-error)
    (fail (am:dc-offset (list 1 "a")) am:measurement-error)))

;;; Stability checks (LOAD-CHECK), as LOAD computes them: the harness opens no
;;; library with a synthdef whose check fails at its rate.

(defun load-check-failure (name &optional (sample-rate 48000))
  "The message of the check that fails when synthdef NAME is opened at SAMPLE-RATE,
or NIL when it opens."
  (multiple-value-bind (library hash) (nami:build-synthdef name :block-size 64)
    (let ((prefix (format nil "open-synthdef-library: ~A: " hash)))
      (handler-case
          (progn (am:close-synthdef-library
                  (am:open-synthdef-library library :block-size 64 :sample-rate sample-rate))
                 nil)
        (am:harness-error (e)
          (let ((text (princ-to-string e)))
            (is eql 0 (search prefix text) "~A" text)
            (subseq text (length prefix))))))))

(defun checks-failure (&rest body)
  "LOAD-CHECK-FAILURE of a synthdef with the forms BODY."
  (nami::define-synthdef 'lc-harness '((x 1d0)) body)
  (unwind-protect (load-check-failure 'lc-harness)
    (remhash 'lc-harness nami::*synthdefs*)))

(define-test load-check-harness
  (at::with-scratch-synthdef-cache (cache)
    (at::with-checked-string ()
      (is equal "dx 0.01 is below the minimum 0.0154195" (load-check-failure 'at::checked-string 22050))
      (false (load-check-failure 'at::checked-string 48000))
      (let ((out (first (am:run-synthdef 'at::checked-string :frames 4800))))
        (true (some #'plusp out))
        (true (every (lambda (y) (< (abs y) 10)) out))))))

(define-test load-check-order
  (at::with-scratch-synthdef-cache (cache)
    ;; The first to fail, in the order written, wherever the others are.
    (is equal "second" (checks-failure '(load-check 1 "first") '(load-check 0 "second") '(out 0 x)
                                       '(load-check 0 "third")))
    (is equal "2 a" (checks-failure '(load-check 0 "~A a" 2) '(load-check 0 "~A b" 1) '(out 0 x)))
    (is equal "1 b" (checks-failure '(load-check 0 "~A b" 1) '(load-check 0 "~A a" 2) '(out 0 x)))
    ;; 0, -0 and NaN fail; every other number holds, infinity too.
    (loop for (test holds) in '((1 t) (0 nil) (-0d0 nil) (1/2 t) (-1 t) (1d-300 t) ((i64 0) nil) ((i64 -3) t)
                                ((/ 0 (- (sample-rate) (sample-rate))) nil)
                                ((sqrt -1) nil)
                                ((/ 1 (- (sample-rate) (sample-rate))) t)
                                ((< 1 2) t) ((< 2 1) nil))
          do (is equal (if holds nil "failed") (checks-failure `(load-check ,test "failed") '(out 0 x))
                 "test ~S" test))
    ;; Arguments: numbers of every kind, eight of them.
    (is equal "1 -2.5 0.333333 48000 NaN 7 1e+20 8"
        (checks-failure '(load-check 0 "~A ~A ~A ~A ~A ~A ~A ~A" 1 -2.5d0 1/3 (sample-rate) (sqrt -1) (i32 7)
                                       1d20 8)
                        '(out 0 x)))))

(define-test load-check-ugens
  (at::with-scratch-synthdef-cache (cache)
    (unwind-protect
         (progn
           (eval '(nami:defugen lc-inner (x (limit :default 2))
                   (load-check (< limit 5) "limit ~A is not below 5" limit)
                   (+ x limit)))
           (eval '(nami:defugen lc-outer (x top) (load-check (< top 100) "top ~A" top) (lc-inner x (* 2 top))))
           (false (checks-failure '(out 0 (lc-inner x))))
           (is equal "limit 6 is not below 5" (checks-failure '(out 0 (list (lc-inner x) (lc-inner x 6)))))
           (is equal "limit 8 is not below 5" (checks-failure '(out 0 (lc-outer x 4))))
           (is equal "top 100" (checks-failure '(out 0 (lc-outer x 100))))
           ;; The channel that fails, in ugens and in a synthdef's own check.
           (is equal "limit 7 is not below 5" (checks-failure '(out 0 (lc-inner x (list 1 7 9)))))
           (is equal "limit 9 is not below 5" (checks-failure '(out 0 (lc-inner (list x x) (list 1 9)))))
           (is equal "b 20" (checks-failure '(load-check (list 1 0) "b ~A" (list 10 20 30)) '(out 0 x)))
           (is equal "b 10" (checks-failure '(load-check (< (* (list 1 2) (sample-rate)) 50000) "b ~A" 10)
                                            '(out 0 x)))
           ;; A branch that is not taken has no checks.
           (false (checks-failure '(out 0 (let () (when nil (load-check 0 "never")) x)))))
      (remhash "LC-INNER" nami::*ugens*)
      (remhash "LC-OUTER" nami::*ugens*))))

(define-test load-check-leaves-output
  ;; A check that holds changes no sample, with or without other work in LOAD.
  (at::with-scratch-synthdef-cache (cache)
    (unwind-protect
         (flet ((outputs (check signal)
                  (nami::define-synthdef 'lc-same '((freq 441)) `(,@check (out 0 ,signal)))
                  (am:run-synthdef 'lc-same :frames 1000)))
           (dolist (signal '(freq (lpf (lf-saw freq) 1000 1)))
             (is equalp (outputs '() signal)
                 (outputs '((load-check 1 "plain") (load-check (< (/ 340 (sample-rate)) 1) "~A" (sample-rate)))
                          signal))))
      (remhash 'lc-same nami::*synthdefs*))))

(define-test load-check-message-text
  (at::with-scratch-synthdef-cache (cache)
    (dolist (text (at::load-check-hard-texts))
      (is equal text (checks-failure `(load-check 0 ,(at::tilde-doubled text)) '(out 0 x))))))
