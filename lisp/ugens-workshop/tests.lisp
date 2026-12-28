;;;; The workshop's tests (lisp/ugens-workshop/test.sh runs them): the
;;;; docstring examples, the documentation rule, contract tests for every
;;;; workshop ugen, and for the example ugen its reference comparison across
;;;; sample rates and block sizes, a null test against the built-in ONEPOLE
;;;; and the measurements of docs/guides/writing-ugens.md, with the bounds
;;;; the guide asserts.

(defpackage #:nami-ugens-workshop/tests
  (:use #:cl #:parachute)
  (:local-nicknames (#:measure #:nami-engine/measure)
                    (#:w #:nami-ugens-workshop)))

(in-package #:nami-ugens-workshop/tests)

;;; Documentation

(defun has-examples-p (doc)
  (with-input-from-string (s doc)
    (loop for line = (read-line s nil nil)
          while line
          thereis (string= (string-trim " " line) "Examples:"))))

(defun ugen-examples (sym)
  "The examples of SYM's documentation as a ugen, as
NAMI-DOC-TOOLS:DOC-EXAMPLES gives those of its other docstrings, less any it
has as a function too."
  (let ((doc (documentation sym 'nami:ugen)))
    (when (and doc (not (equal doc (documentation sym 'function))))
      (nami-doc-tools:parse-example-text doc (nami-doc-tools:ensure-user-package :nami-ugens-workshop)))))

(define-test every-export-documented
  ;; As a function or, a member of a DEFINE-UGEN-FAMILY, as a ugen.
  (do-external-symbols (sym :nami-ugens-workshop)
    (let ((doc (or (documentation sym 'function) (documentation sym 'nami:ugen))))
      (true (and doc (has-examples-p doc))
            "~S has no docstring with an Examples: section." sym))))

(define-test docstring-examples
  (let ((failures (nami-doc-tools:run-doc-examples :nami-ugens-workshop)))
    (do-external-symbols (sym :nami-ugens-workshop)
      (setf failures (append failures (nami-doc-tools::run-examples-list
                                       sym (ugen-examples sym)
                                       (nami-doc-tools:ensure-user-package :nami-ugens-workshop) nil))))
    (dolist (f failures)
      (destructuring-bind (sym form expected actual) f
        (format t "~&~S: ~A~%  expected ~A~%  got ~A~%" sym form expected actual)))
    (is = 0 (length failures))))

(define-test ugen-family-documentation
  ;; A mode's :DOCUMENTATION is its documentation as a ugen, in place of any
  ;; :DESCRIPTION, and its examples run; no function is documented.
  (loop for (sym start) in '((w:env-follow-ar-peak "Ugen: the level of IN") (w:env-follow-ar-rms "Ugen: the RMS level"))
        for doc = (documentation sym 'nami:ugen)
        do (is eql 0 (search start doc) "~S: ~S" sym doc)
           (is equal doc (getf (nami:ugen-metadata sym) :description))
           (is eq nil (documentation sym 'function))
           (is = 1 (length (ugen-examples sym))))
  (eval '(w:define-ugen-family test-family-doc (x) (:description "Shared.")
          (a x)
          (b :description "Its own." (* 2 x))
          (c :description "Its own." :documentation "Its documentation." (* 3 x))
          (d :documentation "Its documentation." (* 4 x))
          ;; NIL is as if not given.
          (e :documentation nil (* 5 x))
          (f :description "Its own." :documentation nil (* 6 x))))
  (is equal '("Shared." "Its own." "Its documentation." "Its documentation." "Shared." "Its own.")
      (mapcar (lambda (s) (documentation s 'nami:ugen))
              '(test-family-doc-a test-family-doc-b test-family-doc-c test-family-doc-d
                test-family-doc-e test-family-doc-f))))

;;; Contract tests, from each ugen's metadata. They compare a ugen with its
;;; :REFERENCE at 48 kHz, 64-sample blocks, on noise and at two values of each
;;; parameter; other rates, block sizes, values and signals are below.

(measure:define-contract-tests
 :ugens (w:clamp w:freq-clamp w:hz->pole w:tau->coeff w:t60->coeff w:workshop-lowpass
         w:polyblep w:polyblamp w:hermite4 w:lagrange-interp w:tanh-fast
         w:phase-advance w:tpt-1pole w:allpass-1 w:thiran-1
         w:env-follow-ar-peak w:env-follow-ar-rms w:adaa-1
         w:hadamard-4 w:hadamard-8 w:householder-4 w:householder-8 w:householder-mix)
 :input-widths ((w:householder-mix :x 3)))

(define-test householder-mix-contract-at-4-and-8
  ;; DEFINE-CONTRACT-TESTS makes one test per ugen, at one width. This is the
  ;; body of the tests it would make at the other two.
  (dolist (width '(4 8))
    (measure::run-contract-checks 'w:householder-mix 1 (list :x width))))

(define-test fixed-width-matrices-refuse-other-widths
  (loop for (ugen width) in '((w:hadamard-4 4) (w:hadamard-8 8) (w:householder-4 4) (w:householder-8 8))
        do (dolist (given (list (1- width) (1+ width)))
             (let ((message (handler-case
                                (progn (eval `(nami:defsynth wrong-width ()
                                                (out 0 (,ugen (list ,@(loop for i below given collect i))))))
                                       "")
                              (error (e) (princ-to-string e)))))
               (dolist (part (list (string-downcase ugen) (format nil "~D" width) (format nil "~D" given)))
                 (true (search part message :test #'char-equal)
                       "~A given ~D channels: ~S is not in ~S" ugen given part message))))))

;;; Compiled output against the :REFERENCE, beyond the contract tests' one run:
;;; at any sample rate, block size and parameter values.

(defun noise-reference-mismatch (ugen params &key (frames 4096) (sample-rate 48000) (block-size 64))
  "The first sample where UGEN's compiled output and its :REFERENCE differ, or
NIL when they agree bit for bit on all FRAMES samples. UGEN's first input is
its audio input, fed white noise (seed 1); PARAMS lists the values of its
others, in order."
  (let* ((noise (measure:white-noise frames :seed 1))
         (keys (mapcar (lambda (input) (intern (symbol-name (first input)) :keyword))
                       (rest (getf (nami:ugen-metadata ugen) :inputs))))
         (got (let ((measure:*block-size* block-size))
                (measure:ugen-output (cons ugen (mapcan #'list keys params)) frames
                                     :inputs (list noise) :sample-rate sample-rate)))
         (ref (funcall (getf (nami:ugen-metadata ugen) :reference) sample-rate))
         (want (map '(vector double-float) (lambda (x) (funcall ref (cons x params))) noise)))
    (mismatch got want)))

(nami:defugen test-wrong-reference (in (g :range (0 1) :default 1/2))
  :description "G times IN; its reference is wrong from sample 100 on."
  :reference (lambda (sample-rate)
               (declare (ignore sample-rate))
               (let ((n -1))
                 (lambda (inputs)
                   (* (if (< (incf n) 100) 1d0 (+ 1d0 double-float-epsilon double-float-epsilon))
                      (first inputs) (second inputs)))))
  (* g in))

(define-test noise-reference-mismatch-compares
  (false (noise-reference-mismatch 'onepole '(1234.5d0)))
  (false (noise-reference-mismatch 'onepole '(1234.5d0) :sample-rate 96000 :block-size 1))
  (is = 100 (noise-reference-mismatch 'test-wrong-reference '(1/2))))

;;; The example ugen against its reference, and against ONEPOLE.

(define-test workshop-lowpass-matches-reference
  (dolist (sample-rate '(44100 48000 96000))
    (dolist (block-size '(1 64 256))
      (dolist (freq '(1d0 1234.5d0 20000d0))
        (false (noise-reference-mismatch 'w:workshop-lowpass (list freq)
                                         :sample-rate sample-rate :block-size block-size)
               "Mismatch at ~D Hz, block size ~D, freq ~A."
               sample-rate block-size freq)))))

(define-test workshop-lowpass-nulls-against-onepole
  (let* ((noise (measure:white-noise 4096 :seed 2))
         (ours (measure:ugen-output '(w:workshop-lowpass :freq 1234.5) 4096 :inputs (list noise)))
         (theirs (measure:ugen-output '(onepole :freq 1234.5) 4096 :inputs (list noise))))
    (is = 0 (getf (w:measure-null-test ours theirs) :max-difference))))

;;; Measurements, as in the guide.

(defun one-pole (hz cutoff &key (sample-rate 48000))
  "The one-pole lowpass's response at HZ, a complex number."
  (let ((b (exp (/ (* -2 pi cutoff) sample-rate)))
        (z (cis (/ (* -2 pi hz) sample-rate))))
    (/ (- 1 b) (- 1 (* b z)))))

(defun sine (frames hz &key (sample-rate 48000))
  (let ((x (make-array frames :element-type 'double-float)))
    (dotimes (i frames x)
      (setf (aref x i) (sin (/ (* 2 pi hz i) sample-rate))))))

(define-test workshop-lowpass-response
  (let ((response (measure:measure-response '(w:workshop-lowpass :freq 1000))))
    (is string= (format nil "~,1F" (* 20 (log (abs (one-pole 1234.5 1000)) 10)))
        (format nil "~,1F" (measure:magnitude-at response 1234.5)))
    (is string= (format nil "~,3F" (phase (one-pole 1234.5 1000)))
        (format nil "~,3F" (measure:phase-at response 1234.5)))))

(define-test workshop-lowpass-distortion
  (let ((out (subseq (measure:ugen-output '(w:workshop-lowpass :freq 1000) 16384
                                          :inputs (list (sine 16384 5432.1d0)))
                     8192)))
    (true (< (measure:thd out 48000 5432.1d0) -100))
    (true (< (measure:alias-energy out 48000 5432.1d0) -200))))

(define-test workshop-lowpass-cost
  (let ((ns (measure:cost-ns-per-sample '(w:workshop-lowpass :freq 1000))))
    (format t "~&workshop-lowpass: ~,1F ns/sample~%" ns)
    (true (< ns 1000))))

;;; Building blocks against their references. Ugens whose first input is
;;; their only audio input and whose others are parameters go through
;;; NOISE-REFERENCE-MISMATCH (white noise in). The others run in a pair of synths
;;; on the same oscillator sources: one outputs the sources, one the ugen
;;; called on them; the reference runs on the first synth's output.

(defparameter *grid* '((44100 1) (48000 64) (96000 256))
  "(sample-rate block-size) pairs the reference comparisons run at.")

(defun synth-reference-mismatch (ugen sources &key (call (lambda (args) `(,ugen ,@args)))
                                                   (reference-inputs #'identity)
                                                   (frames 4096) (sample-rate 48000) (block-size 64))
  "The first sample where UGEN called (by CALL) on SOURCES, a list of
synth-language forms, differs from its reference run on the sources'
values (mapped by REFERENCE-INPUTS to the reference's input list), on any
output channel; or NIL."
  (let ((source-synth (intern (format nil "REF-SOURCES/~A" ugen)))
        (ugen-synth (intern (format nil "REF-UGEN/~A" ugen))))
    (eval `(nami:defsynth ,source-synth () (out 0 (list ,@sources))))
    (eval `(nami:defsynth ,ugen-synth () (out 0 ,(funcall call sources))))
    (let* ((values (measure:run-synthdef source-synth :frames frames :sample-rate sample-rate
                                                      :block-size block-size))
           (got (measure:run-synthdef ugen-synth :frames frames :sample-rate sample-rate
                                                 :block-size block-size))
           (ref (funcall (getf (nami:ugen-metadata ugen) :reference) sample-rate)))
      (dotimes (i frames)
        (let* ((want (funcall ref (funcall reference-inputs (mapcar (lambda (v) (aref v i)) values))))
               (want (if (listp want) want (list want))))
          (unless (every (lambda (w channel) (eql w (aref channel i))) want got)
            (return i)))))))

(define-test parameter-ugens-match-references
  (loop for (ugen . params-list) in '((w:tpt-1pole (1d0) (1234.5d0) (30000d0))
                                      (w:allpass-1 (-0.9d0) (0.3d0) (0.95d0))
                                      (w:thiran-1 (0.5d0) (0.77d0) (1.5d0) (3d0))
                                      (w:env-follow-ar-peak (0.001d0 0.05d0) (0.0001d0 1d0))
                                      (w:env-follow-ar-rms (0.001d0 0.05d0) (0.0001d0 1d0))
                                      (w:adaa-1 ())
                                      (w:tanh-fast ()))
        do (dolist (params params-list)
             (loop for (sample-rate block-size) in *grid*
                   do (false (noise-reference-mismatch ugen params :sample-rate sample-rate
                                                                   :block-size block-size)
                             "~A ~A at ~D Hz, block size ~D." ugen params sample-rate block-size)))))

(define-test ranges-follow-nyquist
  (dolist (ugen '(w:hz->pole w:phase-advance))
    (let* ((freq (rest (find "FREQ" (getf (nami:ugen-metadata ugen) :inputs)
                             :key #'first :test #'string=)))
           ;; :RANGE is the widest over all rates; :RANGE-FORM, for a range that
           ;; uses the sample rate, is it as written.
           (range (or (getf freq :range-form) (getf freq :range))))
      (loop for (sample-rate nyquist) in '((44100 22050d0) (48000 24000d0) (96000 48000d0))
            do (is equal (list 0d0 nyquist)
                   (multiple-value-list (nami:range-at range sample-rate))
                   "~A at ~D Hz" ugen sample-rate)))))

(defparameter *swept-freq* '(+ 3000 (* 2500 (sin-osc 7.3d0)))
  "A frequency between 500 and 5500 Hz, for ramps whose increment varies.")

(define-test source-ugens-match-references
  (let ((cases
          `((w:polyblep ((w:phase-advance ,*swept-freq*) (/ ,*swept-freq* (sample-rate))))
            (w:polyblamp ((w:phase-advance ,*swept-freq*) (/ ,*swept-freq* (sample-rate))))
            (w:hermite4 ((w:phase-advance 51.3d0) (saw 97.3d0) (sin-osc 211.7d0)
                         (* 1/2 (saw 333.1d0)) (sin-osc 1234.5d0)))
            (w:lagrange-interp ((w:phase-advance 51.3d0) (saw 97.3d0) (sin-osc 211.7d0)
                                (* 1/2 (saw 333.1d0)) (sin-osc 1234.5d0)))
            (w:tanh-fast ((* 5 (sin-osc 1234.5d0))))
            (w:adaa-1 ((* 5 (sin-osc 1234.5d0))))
            (w:phase-advance ((* 3000 (sin-osc 1.7d0)) (lf-saw 37.1d0))))))
    (loop for (ugen sources) in cases
          do (loop for (sample-rate block-size) in *grid*
                   do (false (synth-reference-mismatch ugen sources :sample-rate sample-rate
                                                                    :block-size block-size)
                             "~A at ~D Hz, block size ~D." ugen sample-rate block-size)))))

(defparameter *matrices* '((w:hadamard-4 4) (w:hadamard-8 8) (w:householder-4 4) (w:householder-8 8)
                           (w:householder-mix 1) (w:householder-mix 3) (w:householder-mix 4)
                           (w:householder-mix 8))
  "(ugen width): each mixing matrix, and HOUSEHOLDER-MIX at several widths.")

(defun matrix-sources (width)
  (loop for i below width
        collect `(* ,(/ (1+ i) width) (saw ,(+ 97.3d0 (* 41.9d0 i))))))

(define-test matrix-ugens-match-references
  (loop for (ugen width) in *matrices*
        do (loop for (sample-rate block-size) in *grid*
                 do (false (synth-reference-mismatch
                            ugen (matrix-sources width)
                            :call (lambda (args) `(,ugen (list ,@args)))
                            :reference-inputs #'list
                            :sample-rate sample-rate :block-size block-size)
                           "~A, ~D channels, at ~D Hz, block size ~D." ugen width sample-rate block-size))))

(define-test householder-mix-is-the-fixed-width-ugens
  (loop for (fixed width) in '((w:householder-4 4) (w:householder-8 8))
        for sources = (matrix-sources width)
        do (eval `(nami:defsynth mix-against-fixed ()
                    (out 0 (w:householder-mix (list ,@sources)))
                    (out ,width (,fixed (list ,@sources)))))
           (let ((channels (measure:run-synthdef 'mix-against-fixed :frames 4096)))
             (is = (* 2 width) (length channels))
             (loop for a in channels
                   for b in (nthcdr width channels)
                   do (true (some #'plusp a))
                      (false (mismatch a b) "~A" fixed)))))

;;; Exact algebraic checks (dyadic values, so the arithmetic is exact).

(defun matrix-run (ugen inputs)
  "UGEN's outputs (a list) for the constant INPUTS (a list of numbers)."
  (let ((name (intern (format nil "MATRIX-RUN/~A" ugen))))
    (eval `(nami:defsynth ,name () (out 0 (,ugen (list ,@inputs)))))
    (mapcar (lambda (channel) (aref channel 0)) (measure:run-synthdef name :frames 1))))

(defun sum-squares (xs) (reduce #'+ xs :key (lambda (x) (* x x))))

(define-test matrix-ugens-are-orthogonal
  (dolist (xs '((1 2 3 4) (-7 0 5 1/2) (3/4 -1/8 9 -2)))
    (let ((xs (mapcar (lambda (x) (float x 1d0)) xs)))
      (dolist (ugen '(w:hadamard-4 w:householder-4 w:householder-mix))
        (let ((once (matrix-run ugen xs)))
          (is = (sum-squares xs) (sum-squares once) "~A keeps the energy of ~A." ugen xs)
          (is equal xs (matrix-run ugen once) "~A is its own inverse on ~A." ugen xs))))))

(define-test householder-8-is-orthogonal
  (dolist (ugen '(w:householder-8 w:householder-mix))
    (dolist (xs '((1 2 3 4 5 6 7 8) (-7 0 5 1/2 3 -3 1/4 2)))
      (let* ((xs (mapcar (lambda (x) (float x 1d0)) xs))
             (once (matrix-run ugen xs)))
        (is = (sum-squares xs) (sum-squares once) "~A keeps the energy of ~A." ugen xs)
        (is equal xs (matrix-run ugen once) "~A is its own inverse on ~A." ugen xs)))))

(define-test householder-mix-edges
  ;; One channel: x - 2x. Two: the channels swapped and negated.
  (is equal '(-3d0) (matrix-run 'w:householder-mix '(3)))
  (is equal '(-5d0 -3d0) (matrix-run 'w:householder-mix '(3 5))))

(define-test hadamard-8-is-the-sylvester-matrix
  ;; Each output is (1/sqrt 8) times the exact integer sum
  ;; sum_j (-1)^popcount(i AND j) x_j, rounded once.
  (let* ((xs '(1 2 3 4 5 6 7 8))
         (got (matrix-run 'w:hadamard-8 (mapcar (lambda (x) (float x 1d0)) xs)))
         (k (/ 1d0 (sqrt 8d0))))
    (is equal (loop for i below 8
                    collect (* k (float (loop for j below 8 for x in xs
                                              sum (if (evenp (logcount (logand i j))) x (- x)))
                                        1d0)))
        got)))

(defun interp-at (ugen frac ys)
  (aref (measure:ugen-output (list ugen :frac frac) 1
                             :inputs (mapcar (lambda (y) (measure:dc 1 y)) ys))
        0))

(define-test hermite4-is-exact-on-quadratics
  (dolist (coeffs '((1 0 0) (0 1 0) (0 0 1) (3 -2 5)))
    (destructuring-bind (a b c) coeffs
      (flet ((p (x) (+ a (* b x) (* c x x))))
        (dolist (frac '(0 1/4 1/2 3/4 1))
          (is = (p frac) (interp-at 'w:hermite4 frac (mapcar #'p '(-1 0 1 2)))
              "~A at ~A" coeffs frac))))))

(define-test lagrange-interp-is-exact-on-cubics
  (dolist (coeffs '((1 0 0 0) (0 1 0 0) (0 0 1 0) (0 0 0 1) (3 -2 5 -1)))
    (destructuring-bind (a b c d) coeffs
      (flet ((p (x) (+ a (* b x) (* c x x) (* d x x x))))
        (dolist (frac '(0 1/2 1))
          (is = (p frac) (interp-at 'w:lagrange-interp frac (mapcar #'p '(-1 0 1 2)))
              "~A at ~A" coeffs frac))))))

(define-test tanh-fast-is-odd-monotonic-and-bounded
  (let* ((xs (loop for i from -4000 to 4000 collect (/ i 500d0)))
         (signal (map '(vector double-float) #'identity xs))
         (ys (measure:ugen-output '(w:tanh-fast) (length signal) :inputs (list signal)))
         (negated (measure:ugen-output '(w:tanh-fast) (length signal)
                                       :inputs (list (map '(vector double-float) #'- signal)))))
    (true (every #'<= ys (subseq ys 1)) "monotonic")
    (true (every (lambda (y) (<= -1 y 1)) ys) "within [-1, 1]")
    (true (every (lambda (a b) (= a (- b))) ys negated) "odd")))

(define-test delays-at-whole-samples-are-exact
  ;; thiran-1 at a delay of 1, and allpass-1 with coefficient 0, are a
  ;; one-sample delay exactly.
  (let ((noise (measure:white-noise 256 :seed 3)))
    (dolist (spec '((w:thiran-1 :delay 1) (w:allpass-1 :coeff 0)))
      (let ((out (measure:ugen-output spec 256 :inputs (list noise))))
        (is = 0 (aref out 0))
        (false (mismatch (subseq out 1) (subseq noise 0 255)) "~A" spec)))))

(define-test ugen-family-members-are-plain-ugens
  ;; A member compiles to the same IR as the same DEFUGEN written by hand.
  (eval '(w:define-ugen-family test-family (in (g :range (0 1) :default 1/2)) ()
          (scaled (* g in))
          (offset (+ g in))))
  (eval '(nami:defugen test-family-by-hand (in (g :range (0 1) :default 1/2)) (* g in)))
  (eval '(nami:defsynth test-family-synth ((g 1/4)) (out 0 (test-family-scaled (saw 100) g))))
  (eval '(nami:defsynth test-by-hand-synth ((g 1/4)) (out 0 (test-family-by-hand (saw 100) g))))
  (is equal (nami:synthdef-ir 'test-by-hand-synth) (nami:synthdef-ir 'test-family-synth))
  (true (nami:ugen-metadata 'test-family-offset)))

(define-test filters-stay-stable-under-a-sweep
  (dolist (spec '((w:tpt-1pole) (w:workshop-lowpass)))
    (true (getf (w:measure-filter-sweep spec :seconds 1 :probes '()) :stable) "~A" spec)))

;;; Measured bounds (approved by Cian, December 2026).

(defun sig (xs) (map '(vector double-float) (lambda (x) (float x 1d0)) xs))
(defun db (x) (* 20 (log (abs x) 10)))
(defun finite-p (x) (not (or (sb-ext:float-nan-p x) (sb-ext:float-infinity-p x))))

(define-test tanh-fast-error
  ;; The formula's own error: 0.02352 at x = 1.566.
  (let* ((xs (loop for i from -50000 to 50000 collect (/ i 10000d0)))
         (ys (measure:ugen-output '(w:tanh-fast) (length xs) :inputs (list (sig xs))))
         (worst (loop for x in xs for y across ys maximize (abs (- y (tanh x))))))
    (true (<= worst 0.025) "largest error ~A" worst)))

(define-test hadamard-8-keeps-energy
  ;; Rounding only: 8.7e-16 measured.
  (let* ((sources (matrix-sources 8))
         (x (progn (eval `(nami:defsynth energy-sources () (out 0 (list ,@sources))))
                   (measure:run-synthdef 'energy-sources :frames 48000)))
         (y (progn (eval `(nami:defsynth energy-hadamard () (out 0 (w:hadamard-8 (list ,@sources)))))
                   (measure:run-synthdef 'energy-hadamard :frames 48000)))
         (worst 0d0))
    (dotimes (i 48000)
      (let ((ex (reduce #'+ x :key (lambda (c) (expt (aref c i) 2))))
            (ey (reduce #'+ y :key (lambda (c) (expt (aref c i) 2)))))
        (when (plusp ex) (setf worst (max worst (/ (abs (- ey ex)) ex))))))
    (true (<= worst 1d-14) "largest relative error ~A" worst)))

(defun exact-energy (channels i)
  "The sum of the squares of sample I of CHANNELS, a rational."
  (reduce #'+ channels :key (lambda (c) (expt (rational (aref c i)) 2))))

(defun energy-inputs (kind width frames)
  "WIDTH channels of FRAMES samples: :NOISE, white noise; :SCALED, white noise
times a power of two from 2^-20 to 2^20 of its own at every sample; :ALIKE,
1 plus white noise / 1000, so that the sum is as large as it can be."
  (loop for c below width
        for noise = (measure:white-noise frames :seed (+ 11 c))
        for exponents = (measure:white-noise frames :seed (+ 111 c))
        collect (ecase kind
                  (:noise noise)
                  (:scaled (map '(simple-array double-float (*))
                                (lambda (x e) (scale-float x (round (* 20 e)))) noise exponents))
                  (:alike (map '(simple-array double-float (*)) (lambda (x) (+ 1 (/ x 1000))) noise)))))

(defun energy-error (ugen width kind &key (frames 4096))
  "The largest relative difference, over FRAMES samples, between the energy of
UGEN's output channels and its input's, both summed exactly."
  (let* ((x (energy-inputs kind width frames))
         (y (measure:run-synthdef
             (nami:ugen-test-synthdef ugen :input-widths (when (eq ugen 'w:householder-mix) (list :x width)))
             :frames frames :inputs x)))
    (loop for i below frames
          for ex = (exact-energy x i)
          when (plusp ex)
            maximize (float (/ (abs (- (exact-energy y i) ex)) ex) 1d0))))

(define-test matrix-ugens-energy
  ;; The limit is M3 of plan 3b2, approved by Cian: measured at most 1.4e-15.
  (loop for (ugen width) in *matrices*
        for errors = (loop for kind in '(:noise :scaled :alike) collect (energy-error ugen width kind))
        do (format t "~&~(~A~), ~D channel~:P: relative energy error ~{~,2E (noise), ~,2E (scaled noise), ~,2E (channels alike)~}~%"
                   ugen width errors)
           (dolist (e errors)
             (true (and (finite-p e) (<= e 1d-14)) "~A, ~D channels: ~A" ugen width e))))

(defun tpt-h (hz cutoff sample-rate)
  "The exact response at HZ of the bilinear one-pole lowpass at CUTOFF."
  (let ((g (tan (/ (* pi cutoff) sample-rate)))
        (z1 (cis (/ (* -2 pi hz) sample-rate))))
    (/ (* g (+ 1 z1)) (+ (+ 1 g) (* (- g 1) z1)))))

(define-test tpt-1pole-response
  ;; Measured 5.5e-7 dB and 2.6e-8 rad (interpolation between bins).
  (dolist (cutoff '(1000 5000))
    (let ((r (measure:measure-response `(w:tpt-1pole :freq ,cutoff))))
      (dolist (hz '(123.4d0 1234.5d0 5432.1d0 15432.1d0))
        (let ((h (tpt-h hz cutoff 48000)))
          (true (<= (abs (- (measure:magnitude-at r hz) (db h))) 1d-4) "~A Hz, cutoff ~A" hz cutoff)
          (true (<= (abs (- (measure:phase-at r hz) (phase h))) 1d-5) "~A Hz, cutoff ~A" hz cutoff))))))

(define-test allpass-1-is-flat
  ;; Measured 4.4e-15 dB.
  (dolist (c '(-0.9d0 0d0 0.5d0 0.95d0))
    (let ((r (measure:measure-response `(w:allpass-1 :coeff ,c))))
      (loop for hz from 20.3d0 below 23900 by 97.1d0
            do (true (<= (abs (measure:magnitude-at r hz)) 1d-9) "coeff ~A at ~A Hz" c hz)))))

(define-test thiran-1-group-delay
  ;; Measured at most 8.1e-5 samples (at a delay of 1.5).
  (dolist (d '(0.5d0 0.77d0 1d0 1.3d0 1.5d0))
    (let ((gd (measure:group-delay-at (measure:measure-response `(w:thiran-1 :delay ,d)) 100.3d0)))
      (true (<= (abs (- gd d)) 1d-3) "delay ~A: group delay ~A" d gd))))

(define-test env-followers-attack-and-release
  ;; Peak: measured within 1.6e-5 s, no overshoot. RMS: the smoothed square
  ;; crosses 1 − 1/e at the time constant, so its level crosses sqrt of that
  ;; rising and sqrt(1/e) falling; release measured 0.85% short at 0.2 s.
  (dolist (ar '((1/100 1/20) (1/1000 1/5)))
    (destructuring-bind (a r) ar
      (let ((p (w:measure-attack-release `(w:env-follow-ar-peak :attack ,a :release ,r) :seconds 2))
            (ra (getf (w:measure-attack-release `(w:env-follow-ar-rms :attack ,a :release ,r)
                                                :seconds 2 :fraction (sqrt (- 1 (exp -1d0))))
                      :attack))
            (rr (getf (w:measure-attack-release `(w:env-follow-ar-rms :attack ,a :release ,r)
                                                :seconds 2 :fraction (- 1 (sqrt (exp -1d0))))
                      :release)))
        (true (<= (abs (- (getf p :attack) a)) 1d-4) "peak attack ~A" ar)
        (true (<= (abs (- (getf p :release) r)) 1d-4) "peak release ~A" ar)
        (is = 0 (getf p :overshoot))
        (true (<= (abs (- ra a)) 1d-4) "rms attack ~A: ~A" ar ra)
        (format t "~&env-follow-ar-rms release ~A s: measured ~,7F s, error ~,3F%~%"
                r rr (* 100 (/ (- rr r) r)))
        (true (<= (abs (- rr r)) (* 1/100 r)) "rms release ~A: ~A" ar rr)))))

(define-test adaa-1-reduces-aliasing
  ;; Measured 5.1 dB (1234.5 Hz) and 6.5 dB (5432.1 Hz) less than tanh.
  (dolist (hz '(1234.5d0 5432.1d0))
    (let* ((in (w::sine-signal 16384 hz 4 48000))
           (adaa (subseq (measure:ugen-output '(w:adaa-1) 16384 :inputs (list in)) 8192))
           (tanh (subseq (measure:ugen-output '(w::tanh-exp) 16384 :inputs (list in)) 8192))
           (gain (- (measure:alias-energy tanh 48000 hz) (measure:alias-energy adaa 48000 hz))))
      (true (>= gain 3) "~A Hz: ~A dB" hz gain))))

(define-test adaa-1-swept-aliasing
  ;; The limit is M2 of plan 3b2, approved by Cian: measured 7.34 dB less than
  ;; tanh at the default sweep and level 4, with tanh 57 dB and ADAA-1 50 dB
  ;; above ADAA-1's floor. A sine
  ;; of level 1/100 makes almost no harmonics, so what ADAA-1 reads there is
  ;; its floor, set by its half-sample delay and its rolloff (tanh reads
  ;; -114 dB there).
  (let ((floor (measure:sweep-alias-energy '(w:adaa-1) :input :in :level 1/100))
        (tanh (measure:sweep-alias-energy '(w::tanh-exp) :input :u :level 4))
        (adaa (measure:sweep-alias-energy '(w:adaa-1) :input :in :level 4)))
    (format t "~&swept aliasing at level 4: tanh ~,2F dB, adaa-1 ~,2F dB, ~,2F dB less; adaa-1's floor ~,2F dB~%"
            tanh adaa (- tanh adaa) floor)
    (dolist (x (list floor tanh adaa))
      (true (finite-p x)))
    (true (>= (- tanh adaa) 6.8d0) "~A dB less than tanh" (- tanh adaa))))

(define-test filter-sweep-tracking
  ;; Measured at most 8.6 cents (tpt-1pole) and 12.0 cents (lpf).
  (dolist (spec '((w:tpt-1pole) (lpf :q 0.7071067811865476d0)))
    (let ((r (w:measure-filter-sweep spec)))
      (true (getf r :stable))
      (loop for (probe cutoff cents) in (getf r :tracking)
            do (true (and cents (<= (abs cents) 25)) "~A at ~A Hz: ~A cents" spec probe cents)))))

(nami:defugen test-compressor (in (threshold :range (-60 0) :default -20) (ratio :range (1 20) :default 4))
  :description "Hard-knee compressor for the gain-curve test."
  (let* ((level (w:env-follow-ar-rms in 1/10 1/10))
         (l (amp->db (max level 1/1000000)))
         (gain (select (> l threshold) (* (- l threshold) (- (/ 1 ratio) 1)) 0)))
    (* in (db->amp gain))))

(define-test gain-reduction-curve
  ;; Measured within 0.005 dB of the ideal hard-knee curve.
  (dolist (row (w:measure-gain-reduction '(test-compressor :threshold -20 :ratio 4)
                                         :levels-db '(-60 -40 -30 -25 -20 -15 -10 -5 0)))
    (destructuring-bind (in out gain) row
      (declare (ignore gain))
      (let ((ideal (if (> in -20) (+ -20 (/ (- in -20) 4)) in)))
        (true (<= (abs (- out ideal)) 0.05) "in ~A: out ~A, ideal ~A" in out ideal)))))

(nami:defugen test-comb (in (t60 :range (1/10 10) :default 1))
  :description "A comb whose decay is set by t60->coeff, for the RT60 test."
  (local-feedback (y :delay 48) (+ in (* (w:t60->coeff (/ t60 48)) y))))

(define-test rt60
  (let ((h (make-array 48000 :element-type 'double-float)))
    (dotimes (i 48000) (setf (aref h i) (expt 10 (/ (* -3 i) 24000d0))))
    (true (<= (abs (- (w:measure-rt60 h) 0.5)) 1d-3) "exponential"))
  (let ((h (measure:impulse-response '(test-comb :t60 1) :n 96000)))
    (true (<= (abs (- (w:measure-rt60 h) 1)) 0.01) "comb")
    (true (<= (abs (- (w:measure-rt60 h :band 1000) 1)) 0.01) "comb, 1 kHz band"))
  (let ((noise (measure:white-noise 144000 :seed 5))
        (h (make-array 144000 :element-type 'double-float)))
    (dotimes (i 144000)
      (setf (aref h i) (* (aref noise i) (expt 10 (/ (* -3 i) (* 1.2d0 48000))))))
    (true (<= (abs (- (w:measure-rt60 h) 1.2)) (* 0.02 1.2)) "noise")
    (true (<= (abs (- (w:measure-rt60 h :band 1000) 1.2)) (* 0.02 1.2)) "noise, 1 kHz band")))
