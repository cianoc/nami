(defpackage #:nami-engine/contract-tests
  (:use #:cl #:parachute #:nami-engine/measure)
  (:local-nicknames (#:at #:nami-engine/tests))
  (:export #:run))

(in-package #:nami-engine/contract-tests)

;;;; Contract tests generated from ugen metadata (lisp/measure/contracts.lisp),
;;;; the spec's DEFTEST-UGEN example, and checks that a broken ugen fails
;;;; its contract. RUN runs them with a scratch synthdef cache, shared by
;;;; every test so that each wrapper is built once.

(defun run (&key (report 'plain))
  "Runs this package's tests with a scratch synthdef cache; returns the report."
  (at::with-scratch-synthdef-cache (cache)
    (test :nami-engine/contract-tests :report report)))

;;; Every registered ugen: contract/saw, contract/lpf, ...

(define-contract-tests)

(defparameter *built-in-ugens* '(saw sin-osc pulse lpf hpf bpf onepole db->amp amp->db))

(define-test contract-tests-generated
  (dolist (ugen *built-in-ugens*)
    (true (find-test (intern (format nil "CONTRACT/~A" (symbol-name ugen))))
          "no contract test for ~A" ugen)))

(define-test contract-5-runs
  ;; Check 5 (SIMD vs scalar) runs for every built-in ugen, at widths 2, 3
  ;; (a pad lane) and 4, and passes: it is not skipped.
  (dolist (ugen *built-in-ugens*)
    (multiple-value-bind (failed passed)
        (run-quietly (find-test (intern (format nil "CONTRACT/~A" (symbol-name ugen)))))
      (is equal '() failed "~A failed: ~S" ugen failed)
      (dolist (width '(2 3 4))
        (true (some (lambda (d) (and (search "contract 5 (simd vs scalar)" d)
                                     (search (format nil "width ~D" width) d)))
                    passed)
              "~A: no passed contract 5 result at width ~D" ugen width)))))

(define-test contract-5-catches-a-simd-difference
  ;; With two-lane vector additions made one ulp off (b * (1 + 2^-52)), in a
  ;; cache of their own, onepole fails check 5 at width 2, and only there:
  ;; each failure names the width, the lane, the parameters, the seed and
  ;; the first differing sample.
  (let ((cache (merge-pathnames (format nil "build/test-lisp-synthdefs-~D-simd-mutant/"
                                        (cffi:foreign-funcall "getpid" :int))
                                (nami:repository-root)))
        (original (fdefinition 'nami::node-expression)))
    (unwind-protect
         (let ((nami:*synthdef-cache-directory* cache))
           (setf (fdefinition 'nami::node-expression)
                 (lambda (op args &key lanes)
                   (if (and (eql lanes 2) (eq op :+))
                       (format nil "(~A + ~A * 1.0000000000000002)" (first args) (second args))
                       (funcall original op args :lanes lanes))))
           (let ((failed (run-quietly (find-test 'contract/onepole))))
             (is = 2 (length failed) "failures: ~S" failed)
             (loop for d in failed
                   for lane from 0
                   do (true (search "contract 5 (simd vs scalar) onepole: width 2" d) "not check 5 at width 2: ~A" d)
                      (true (search (format nil "lane ~D" lane) d) "no lane: ~A" d)
                      (true (search "params (:freq " d) "no parameters: ~A" d)
                      (true (search "seed 1" d) "no seed: ~A" d)
                      (true (search "SIMD and scalar first differ at sample " d) "no sample: ~A" d))))
      (setf (fdefinition 'nami::node-expression) original)
      (uiop:delete-directory-tree cache :validate t :if-does-not-exist :ignore))))

;;; Special values through parameters (check 2).

(define-test special-values-through-parameters
  ;; For saw (freq is a wrapper parameter) the contract run covers NaN, +inf,
  ;; -inf, 1d300 and -1d300, each as a start argument and as an event, and
  ;; completes for every one. A saw at NaN frequency is non-finite: that is a
  ;; note naming the first non-finite sample, which passes.
  (multiple-value-bind (failed passed) (run-quietly (find-test 'contract/saw))
    (is equal '() failed "saw failed: ~S" failed)
    (dolist (value '("nan" "+inf" "-inf" "1d300" "-1d300"))
      (dolist (mode '("start" "event"))
        (let ((hits (remove-if-not
                     (lambda (d) (and (search "contract 2 (bounded)" d)
                                      (search (format nil "parameter :freq = ~A at ~A:" value mode) d)))
                     passed)))
          (is = 1 (length hits) "saw freq = ~A at ~A: ~S" value mode hits))))
    (let ((d (find-if (lambda (d) (search "parameter :freq = nan at start:" d)) passed)))
      (true (and d (search "non-finite output at sample " d) (search "reported, not a failure" d))
            "no note for NaN at start: ~A" d))
    ;; The event note names a sample at or after the event frame (1000): an
    ;; event sent at frame 0 would name sample 0 or 1.
    (let* ((d (find-if (lambda (d) (search "parameter :freq = nan at event:" d)) passed))
           (sample (and d (number-after "non-finite output at sample " d))))
      (true (and sample (>= sample 1000))
            "NaN event note names sample ~S, not one at or after frame 1000: ~A" sample d))))

;;; The spec's example (docs/spec.md, Testing and measuring ugens).

(deftest-ugen lpf-basics
  (let ((r (measure-response (lpf :freq 1000 :q 0.707) :sample-rate 48000)))
    (assert-db (magnitude-at r 1000) -3.01 :tolerance 0.1)
    (assert-db (magnitude-at r 10000) -40 :at-most t)))

(deftest-ugen deftest-ugen-bindings
  (is = 48000 *sample-rate*)
  (is = 64 *block-size*)
  ;; A ugen form evaluates to a spec; its arguments are evaluated, and a
  ;; single float means the double of the same decimal.
  (is equal '(lpf :freq 1000 :q 0.707) (lpf :freq (* 2 500) :q 0.707))
  (multiple-value-bind (name params) (ugen-spec (lpf :freq 1000 :q 0.707))
    (is eq 'lpf name)
    (is equal '(:freq 1000d0 :q 0.707d0) params))
  (fail (ugen-spec '(no-such-ugen :freq 1)) measurement-error)
  (fail (ugen-spec '(lpf :freq)) measurement-error)
  (fail (ugen-spec '(lpf :freq "x")) measurement-error))

;;; Broken ugens: their generated contract tests must fail, at the check
;;; that catches them and nowhere else.

(defun define-bad-ugens ()
  ;; y = 1e7 * x: white noise makes it exceed :max-output (1e6).
  (nami:defugen bad-gain ((in))
    :reference (lambda (sr)
                 (declare (ignore sr))
                 (lambda (inputs) (* 1d7 (first inputs))))
    :description "Test only: a gain of 1e7."
    (* 1d7 in))
  ;; A saw whose phase advances by freq/48000, whatever the sample rate.
  (nami:defugen drifting-osc ((freq :range (0d0 24000d0) :default 440d0 :units "Hz"))
    :reference (lambda (sr)
                 (declare (ignore sr))
                 (let ((phase 0d0))
                   (lambda (inputs)
                     (let ((y (- (* 2 phase) 1)))
                       (incf phase (/ (first inputs) 48000d0))
                       (decf phase (ffloor phase))
                       y))))
    :characteristic (:fundamental freq)
    :description "Test only: a saw that ignores the sample rate."
    (state (phase 0d0))
    (let ((y (- (* 2d0 phase) 1d0)))
      (setf phase (+ phase (/ freq 48000d0)))
      (setf phase (- phase (floor phase)))
      y)))

(defun remove-bad-ugens ()
  (remhash "BAD-GAIN" nami::*ugens*)
  (remhash "DRIFTING-OSC" nami::*ugens*))

(defun leaf-results (result)
  "The results under RESULT that are not themselves parents."
  (remove-duplicates
   (if (typep result 'parent-result)
       (loop for child across (results result) append (leaf-results child))
       (list result))
   :test #'eq))

(defun run-quietly (test)
  "Runs TEST outside the current test (its results must not count here) and
returns (values failed-descriptions passed-descriptions)."
  (let* ((report (let ((org.shirakumo.parachute::*parent* nil)
                       (org.shirakumo.parachute::*context* nil))
                   (test test :report 'quiet)))
         (leaves (leaf-results report)))
    (values (loop for r in leaves when (eq (status r) :failed) collect (or (description r) ""))
            (loop for r in leaves when (eq (status r) :passed) collect (or (description r) "")))))

(defun number-after (prefix string)
  "The real printed right after PREFIX in STRING, or NIL."
  (let ((start (search prefix string)))
    (when start
      (let ((*read-default-float-format* 'double-float)
            (*read-eval* nil))
        (let ((x (ignore-errors (read-from-string string nil nil :start (+ start (length prefix))))))
          (and (realp x) x))))))

(define-test contract-catches-a-bad-ugen
  (let ((package (make-package (format nil "NAMI-ENGINE/CONTRACT-TESTS/BAD-~D" (get-universal-time))
                               :use '())))
    (unwind-protect
         (progn
           (define-bad-ugens)
           (let ((*package* package))
             (eval '(nami-engine/measure:define-contract-tests
                     :ugens (nami-engine/contract-tests::bad-gain nami-engine/contract-tests::drifting-osc))))
           (let ((bad-gain (find-symbol "CONTRACT/BAD-GAIN" package))
                 (drifting-osc (find-symbol "CONTRACT/DRIFTING-OSC" package)))
             (true bad-gain "no contract/bad-gain test")
             (true drifting-osc "no contract/drifting-osc test")
             (when bad-gain
               (let ((failed (run-quietly (find-test bad-gain package))))
                 (true failed "bad-gain passed its contract")
                 ;; Each failure is the bound check proper, with the peak it
                 ;; measured (1e7 times white noise), not an error or a run
                 ;; that did not finish.
                 (dolist (d failed)
                   (true (search "contract 2 (bounded)" d) "bad-gain failed elsewhere: ~A" d)
                   (true (search "output must be finite with |y| <= 1000000.0; peak |y| = " d)
                         "bad-gain: not the bound check: ~A" d)
                   (let ((peak (number-after "peak |y| = " d)))
                     (true (and peak (< 1d6 peak 1d7)) "bad-gain: peak ~S in ~A" peak d)))
                 (when failed
                   (let ((d (first failed)))
                     (true (search "BAD-GAIN" (string-upcase d)) "~A does not name the ugen" d)
                     (true (search "white-noise" d) "~A does not name the input" d)
                     (true (search "params" d) "~A does not give the parameters" d)
                     (true (search "seed 1" d) "~A does not give the seed" d)))))
             (when drifting-osc
               (let ((failed (run-quietly (find-test drifting-osc package))))
                 (true failed "drifting-osc passed its contract")
                 ;; Each failure is the frequency comparison, not a measurement
                 ;; error: at rate sr it runs at 1000 sr / 48000 Hz.
                 (dolist (d failed)
                   (true (search "contract 4 (sample rate)" d) "drifting-osc failed elsewhere: ~A" d)
                   (let ((sr (number-after ": at " d))
                         (f (number-after "fundamental frequency " d)))
                     (true (and sr f (<= (abs (- f (/ (* 1000d0 sr) 48000))) 0.05d0))
                           "drifting-osc: not the frequency comparison, or the wrong frequency: ~A" d)))
                 ;; It is right at 48 kHz only.
                 (is = 2 (length failed) "failures: ~S" failed)
                 (true (some (lambda (d) (search "44100" d)) failed) "44.1 kHz not reported: ~S" failed)
                 (true (some (lambda (d) (search "96000" d)) failed) "96 kHz not reported: ~S" failed)))))
      (remove-bad-ugens)
      (remove-all-tests-in-package package)
      (delete-package package))))
