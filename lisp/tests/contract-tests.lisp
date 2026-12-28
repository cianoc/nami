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
  "Runs this package's tests with a scratch synthdef cache; returns the report.
The wrappers of the generated contracts are built first, together."
  (at::with-scratch-synthdef-cache (cache)
    ;; An error here is not lost: the ugen's own contract test meets it again.
    (handler-case (prebuild-contracts (nami-engine/measure::registered-ugen-names))
      (error (e) (format *error-output* "~&Building the contracts' wrappers together: ~A~%" e)))
    (test :nami-engine/contract-tests :report report)))

;;; Building several synthdefs at once. An `odin build` costs about the same
;;; for one synthdef as for a few, so a test that runs many builds them first.

(defun prebuild-synthdefs (names &key (block-size *block-size*) (simd t))
  "Builds the synthdefs NAMES (names or SYNTHDEF objects) for BLOCK-SIZE, with
BUILD-SYNTHDEF's SIMD, in one batch, so that later RUN-SYNTHDEF calls find
them in the cache. That needs the same cache, block size and SIMD: any other
call builds as if this had not run. A name stands for its definition now, so
each synthdef of the batch has a name of its own."
  (let ((nami:*simd* (and simd t)))
    (nami:build-synthdefs names :block-size block-size)))

(defun contract-wrappers (ugen &optional input-widths)
  "The test wrappers a whole contract of UGEN runs for the values of its literal
inputs in NAMI-ENGINE/MEASURE::*LITERALS*, as (width block-size simd) lists:
check 3's two block sizes, and what CHECK-SIMD compares."
  (let* ((object (nami::find-ugen ugen))
         (expands (some #'nami::input-expands-p (nami::ugen-inputs object)))
         (multichannel (nami-engine/measure::multichannel-p ugen input-widths))
         (widths (append (when (and multichannel (or (not expands) (nami-engine/measure::random-p ugen))) '(1))
                         (when expands '(2 3 4)))))
    (list* (list 1 64 t)
           (list 1 (nami::ugen-min-block-size object) t)
           (loop for width in widths
                 collect (list width 64 t) collect (list width 64 nil)))))

(defun prebuild-contracts (ugens &key width-1 also)
  "PREBUILD-SYNTHDEFS for the test wrappers that the contracts of UGENS run,
and for the width-1 wrappers of the ugens WIDTH-1, whose other checks (3 and
5) are not run, all for every value of their literal inputs that a contract
runs. One of UGENS may be (ugen :input width ...), for a contract with those
input widths. ALSO: other SYNTHDEF objects, for 64-sample blocks, with SIMD. A
wrapper this misses is built when it is run."
  (let ((batches (list (list* '(64 t) (copy-list also))))) ; ((block-size simd) . synthdefs)
    (flet ((add (ugen width block-size simd &optional input-widths)
             (let ((key (list block-size simd)))
               (unless (assoc key batches :test #'equal)
                 (push (list key) batches))
               (push (nami::define-ugen-test-synthdef ugen :width width :input-widths input-widths
                                                           :literals nami-engine/measure::*literals*)
                     (rest (assoc key batches :test #'equal))))))
      (loop for entry in ugens
            for (ugen . input-widths) = (if (consp entry) entry (list entry))
            do (dolist (nami-engine/measure::*literals* (nami-engine/measure::literal-variants ugen))
                 (loop for (width block-size simd) in (contract-wrappers ugen input-widths)
                       do (add ugen width block-size simd input-widths))))
      (dolist (ugen width-1)
        (dolist (nami-engine/measure::*literals* (nami-engine/measure::literal-variants ugen))
          (add ugen 1 64 t))))
    (loop for ((block-size simd) . synthdefs) in batches
          when synthdefs
          do (prebuild-synthdefs synthdefs :block-size block-size :simd simd))))

;;; Every registered ugen: contract/saw, contract/lpf, ...

(define-contract-tests)

(defparameter *built-in-ugens* '(saw sin-osc pulse lf-saw lf-pulse lpf hpf bpf onepole db->amp amp->db))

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
           (prebuild-contracts '(bad-gain drifting-osc))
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

;;; Multichannel ugens (3b2 Task 7): :expand nil inputs at their width, and
;;; every output channel in every check.

(defun run-with-skips (test)
  "Runs TEST outside the current test; (values failed passed skip-reasons
printed-output), the first three lists of descriptions. A test that an error
ended counts as failed, though none of its results did."
  (let* ((report nil)
         (printed (with-output-to-string (*standard-output*)
                    (setf report (let ((org.shirakumo.parachute::*parent* nil)
                                       (org.shirakumo.parachute::*context* nil))
                                   (test test :report 'quiet)))))
         (skips '()))
    (labels ((walk (r)
               (when (and (eq (status r) :skipped) (description r))
                 (pushnew (description r) skips :test #'equal))
               (when (typep r 'parent-result)
                 (loop for child across (results r) do (walk child)))))
      (walk report))
    (flet ((with-status (status)
             (loop for r in (leaf-results report)
                   when (eq (status r) status) collect (or (description r) (princ-to-string r)))))
      (values (or (with-status :failed)
                  (when (eq (status report) :failed) (list "the test did not finish")))
              (with-status :passed) skips printed))))

(defun run-generated-contract (ugen &optional input-widths)
  "Generates UGEN's contract test with DEFINE-CONTRACT-TESTS, in a package of
its own, and runs it as RUN-WITH-SKIPS does. INPUT-WIDTHS is a plist."
  (let ((package (make-package (format nil "NAMI-ENGINE/CONTRACT-TESTS/~A" (gensym "GENERATED")) :use '())))
    (unwind-protect
         (progn
           (let ((*package* package))
             (eval `(define-contract-tests :ugens (,ugen)
                                           ,@(when input-widths
                                               `(:input-widths ((,ugen ,@input-widths)))))))
           (run-with-skips (find-test (find-symbol (format nil "CONTRACT/~A" (symbol-name ugen)) package)
                                      package)))
      (remove-all-tests-in-package package)
      (delete-package package))))

(defun run-checks (ugen checks &optional input-widths)
  "Runs only CHECKS, the names of check functions of the contracts, on UGEN,
with seed 1; returns what RUN-GENERATED-CONTRACT does. It builds only the
wrappers those checks use."
  (let ((package (make-package (format nil "NAMI-ENGINE/CONTRACT-TESTS/~A" (gensym "CHECKS")) :use '())))
    (unwind-protect
         (let ((test (intern "CHECKS" package)))
           (let ((*package* package))
             (eval `(define-test ,test
                      (let ((*sample-rate* 48000) (*block-size* 64))
                        ,@(loop for check in checks collect `(,check ',ugen 1 ',input-widths))))))
           (run-with-skips (find-test test package)))
      (remove-all-tests-in-package package)
      (delete-package package))))

(defun run-check-7 (ugen &optional input-widths)
  (run-checks ugen '(nami-engine/measure::check-reference) input-widths))

(defun check-4 (ugen seed input-widths)
  "CHECK-SAMPLE-RATE, which takes no seed, with the arguments of the others."
  (declare (ignore seed))
  (nami-engine/measure::check-sample-rate ugen input-widths))

(defun run-check-4 (ugen)
  (run-checks ugen '(check-4)))

(defun run-check-8 (ugen &optional input-widths)
  (run-checks ugen '(nami-engine/measure::check-output-range) input-widths))

(defmacro with-test-ugens ((&rest definitions) &body body)
  "Runs BODY with the ugens DEFINITIONS (DEFUGEN's arguments) defined."
  `(unwind-protect
        (progn ,@(loop for d in definitions collect `(eval '(nami:defugen ,@d)))
               ,@body)
     (dolist (name ',(mapcar (lambda (d) (symbol-name (first d))) definitions))
       (remhash name nami::*ugens*))))

(defun with-text (descriptions &rest parts)
  "The DESCRIPTIONS that contain every string of PARTS."
  (remove-if-not (lambda (d) (every (lambda (p) (search p d)) parts)) descriptions))

(defun check-only-fails (failed check &rest parts)
  "Checks that something failed, and that every failure is of CHECK (a
number) and contains every string of PARTS."
  (true failed "nothing failed in check ~D" check)
  (dolist (d failed)
    (dolist (part (cons (format nil "contract ~D (" check) parts))
      (true (search part d) "~S is not in the failure: ~A" part d))))

;;; Ugens whose loop collects or goes across what differs by channel, which are inlined
;;; once per channel (nami::once-per-channel-p): the test wrapper of several channels
;;; holds the whole contract, with a loop's state, and with random numbers.

(define-test contract-once-per-channel
  (with-test-ugens ((once-collect ((x :range (-1 1)) (level :range (0 1) :default 1/2))
                      (let ((c (loop for i below 4 when (> (* x (+ i 1)) level)
                                     collect (onepole (* x (+ i 1)) 1000))))
                        (+ (aref c 0) (* 1/8 (length c)))))
                    (once-across ((x :range (-1 1)) (n :range (0 3) :default 3 :expand nil))
                      (let ((v (vec x (* 1/2 x) (* 1/4 (white-noise)))))
                        (loop for e across v for i below (i64 n) :max 3 when (> e 0) sum e))))
    (dolist (ugen '(once-collect once-across))
      (multiple-value-bind (failed passed) (run-generated-contract ugen)
        (is equal '() failed)
        (true (some (lambda (d) (search "SIMD" d)) passed) "~A: SIMD not compared: ~S" ugen passed)))))

(define-test contract-hadamard
  ;; Four channels in and four out pass, and every check that applies ran on
  ;; each of the four.
  (with-test-ugens ((had4 ((x :expand nil :width 4))
                      (let ((a (chan x 0)) (b (chan x 1)) (c (chan x 2)) (d (chan x 3)))
                        (* 0.5d0 (list (+ a b c d) (- (+ a c) (+ b d)) (- (+ a b) (+ c d)) (- (+ a d) (+ b c)))))))
    (is = 4 (nami:synthdef-num-outputs (nami:ugen-test-synthdef 'had4)))
    (multiple-value-bind (failed passed skips printed) (run-generated-contract 'had4)
      (is equal '() failed)
      (dotimes (c 4)
        (is = 1 (length (with-text passed "contract 1 (" (format nil "output channel ~D:" c))) "channel ~D" c)
        (is = 1 (length (with-text passed "contract 1 (" (format nil "input channel ~D:" c))) "input ~D" c)
        (is = 32 (length (with-text passed "contract 2 (" (format nil "output channel ~D:" c) "peak |y|")))
        (dolist (check '(3 5 6))
          (is = 1 (length (with-text passed (format nil "contract ~D (" check) (format nil "output channel ~D:" c)))
              "check ~D, channel ~D" check c)))
      (true (with-text passed "contract 5 (" "SIMD and scalar are bit-identical"))
      ;; Only the checks of what it does not declare are skipped.
      (is = 3 (length skips) "skips: ~S" skips)
      (true (with-text skips "contract 4 (" "no :characteristic"))
      (true (with-text skips "contract 7 (" "no :reference"))
      (true (with-text skips "contract 8 (" "no :output-range"))
      (false (search "fallback" printed)))))

(define-test contract-any-width
  (with-test-ugens ((hh ((x :expand nil)) (- x (* (/ 2 (f64 (length x))) (mix x)))))
    (multiple-value-bind (failed passed skips printed) (run-generated-contract 'hh '(:x 5))
      (declare (ignore skips))
      (is equal '() failed)
      (dolist (check '(1 2 3 5 6))
        (true (with-text passed (format nil "contract ~D (" check) "output channel 4:") "check ~D" check)
        (false (with-text passed (format nil "contract ~D (" check) "output channel 5:") "check ~D" check))
      (false (search "fallback" printed))
      (false (with-text passed "fallback")))))

(define-test contract-fallback-width-noted
  ;; A pass at width 1 because nothing gave a width is noted, once per input,
  ;; in the printed output and as a result; a width given, even 1, is not.
  (with-test-ugens ((hh ((x :expand nil)) (- x (* (/ 2 (f64 (length x))) (mix x))))
                    (hh1 ((x :expand nil :width 1)) (* 0.5d0 x)))
    (multiple-value-bind (failed passed skips printed) (run-generated-contract 'hh)
      (declare (ignore skips))
      (is equal '() failed)
      (dolist (texts (list (list printed) passed))
        (is = 1 (length (with-text texts "contract hh: input x: run at the fallback width 1; declare :width or give :input-widths")))))
    (dolist (run (list (multiple-value-list (run-generated-contract 'hh '(:x 1)))
                       (multiple-value-list (run-generated-contract 'hh1))))
      (destructuring-bind (failed passed skips printed) run
        (declare (ignore skips))
        (is equal '() failed)
        (false (with-text passed "fallback"))
        (false (search "fallback" printed))))))

(define-test contract-input-widths-errors
  (with-test-ugens ((iw ((x :expand nil) (y :expand nil :width 2) (z)) (+ (mix x) (mix y) z)))
    (flet ((message (input-widths)
             (handler-case (progn (nami:ugen-test-synthdef 'iw :input-widths input-widths) "")
               (error (e) (princ-to-string e)))))
      (is string= "" (message '(:x 3 :y 2)))
      (loop for (widths . parts) in '(((:y 3) "Y" "3" ":width 2")
                                      ((:z 2) "Z" "not declared :expand nil")
                                      ((:w 2) "no input" "W")
                                      ((:x 0) "X" "0" "positive integer")
                                      ((:x 2 :x 3) "X" "twice")
                                      ((:x) "plist"))
            do (dolist (part parts)
                 (true (search part (message widths)) "~S: ~S not in ~S" widths part (message widths)))))
    ;; DEFINE-CONTRACT-TESTS refuses them when expanded, and an entry for a
    ;; ugen it does not test, or two for one.
    (dolist (bad '(((iw :y 3)) ((onepole)) ((iw :x 2) (iw :x 3)) (iw)))
      (fail (macroexpand-1 `(define-contract-tests :ugens (iw) :input-widths ,bad)) error "~S" bad))))

;;; A range that follows the sample rate is that of the rate of the run.

(define-test contract-draws-at-rate
  (with-test-ugens ((rated (x (f :range (20 (min 20000 (:nyquist 98/100))) :default 440 :units "Hz")
                              (g :range ((/ 1000 (sample-rate)) (/ (sample-rate) 1000)) :default 8))
                      (* x f g)))
    (flet ((ranges (rate)
             (list (multiple-value-list (nami:range-at '(20 (min 20000 (:nyquist 98/100))) rate))
                   (multiple-value-list (nami:range-at '((/ 1000 (sample-rate)) (/ (sample-rate) 1000)) rate))))
           ;; The values of F, then of G, that check 2 draws, that the events of
           ;; checks 3 and 7 move to, and that check 1 sets.
           (values-of (params) (list (getf params :f) (getf params :g))))
      (dolist (*sample-rate* '(22050 44100 48000))
        (destructuring-bind ((f-lo f-hi) (g-lo g-hi)) (ranges *sample-rate*)
          (let ((draws (mapcar #'values-of (nami-engine/measure::draw-params 'rated '() 400 1)))
                (settings (loop for (nil . args) in (rest (nami-engine/measure::latency-settings 'rated '()))
                                collect (values-of args))))
            (dolist (values (list* (mapcar #'second (nami-engine/measure::event-params 'rated '()))
                                   (mapcar #'second (nami-engine/measure::distinct-event-params 'rated '()))
                                   draws))
              (destructuring-bind (f g) values
                (true (<= f-lo f f-hi) "f ~A at ~D Hz" f *sample-rate*)
                (true (<= g-lo g g-hi) "g ~A at ~D Hz" g *sample-rate*)))
            ;; They reach across it, and check 1 its ends.
            (true (> (reduce #'max draws :key #'first) (* 0.95d0 f-hi)) "~D Hz" *sample-rate*)
            (true (> (reduce #'max draws :key #'second) (* 0.95d0 g-hi)) "~D Hz" *sample-rate*)
            (is equal (list (list f-lo g-lo) (list f-hi g-hi)) settings)))))))

;;; A declared default is tested as declared: a call that omits the input plays
;;; it. DEFUGEN refuses one outside the input's range, but at a rate it does not
;;; check the range may still leave it out. One that the tests choose, for an
;;; input without a default, is in the range at the rate of the run. The wrapper
;;; and the reference's inputs have the same value.

(define-test contract-default-values
  (with-test-ugens ((off-range (x (f :range ((:nyquist 1/100) (:nyquist 1/2)))
                                  (g :range (1 (+ 1 (max (- (sample-rate) 22050) (- 22050 (sample-rate)))))
                                     :default 12000 :expand nil))
                      :reference (lambda (sr)
                                   (declare (ignore sr))
                                   (lambda (in) (destructuring-bind (x f g) in (+ (* x f) g))))
                      (+ (* x f) g)))
    ;; F has no default: the wrapper's own is 40, the lowest F gets. G's is
    ;; above its range at 22050 Hz, which is then (1 1).
    (is equal '(1d0 1d0) (let ((*sample-rate* 22050))
                           (nami-engine/measure::input-range-now
                            (third (nami::ugen-inputs (nami::find-ugen 'off-range))))))
    (loop with g = 12000d0
          for (*sample-rate* f) in '((22050 110.25d0) (48000 240d0) (96000 480d0))
          for noise = (nami-engine/measure::noise-inputs 'off-range '() 1100 1)
          for out = (first (nami-engine/measure::reference-run 'off-range 1 64 '() :frames 1100))
          for readers = (nami-engine/measure::reference-input-readers 'off-range '() noise 1000)
          do (is equal (list f g) (mapcar (lambda (reader) (funcall reader 999)) (rest readers)))
             (is = (+ (* (aref (first noise) 999) f) g) (aref out 999) "~D Hz" *sample-rate*)
             ;; Each lane's F, and the one G of all lanes.
             (nami-engine/measure::with-wrapper (lib 'off-range :width 2)
               (is equal (list (+ f g) (+ f g))
                   (mapcar (lambda (out) (aref out 0))
                           (nami-engine/measure::run-outputs lib 1 :inputs (list (nami-engine/measure::dc 1 1)
                                                                                 (nami-engine/measure::dc 1 1))))))
             ;; A value given takes the place of the chosen one.
             (nami-engine/measure::with-wrapper (lib 'off-range)
               (is = (+ 7d0 g)
                   (aref (first (nami-engine/measure::run-outputs lib 1 :inputs (list (nami-engine/measure::dc 1 1))
                                                                        :args '(:f 7d0)))
                         0))))
    (multiple-value-bind (failed passed) (run-check-7 'off-range)
      (is equal '() failed)
      (true (with-text passed "contract 7" "default params with (:f 240.0), moved at")))
    (true (with-text (nth-value 1 (run-check-1 'off-range))
            "onset at sample 0 (default params with (:f 240.0))")))
  ;; One outside the range at every rate DEFUGEN checks cannot be defined.
  (fail (eval '(nami:defugen off-range (x (g :range (1 (:nyquist 1/2)) :default 100000 :expand nil)) (+ x g))))
  (false (nami::find-ugen 'off-range)))

(define-test contract-default-held
  ;; A default outside its range at 8 kHz: the wrapper and the reference are given
  ;; what a call that leaves the input out gets.
  (with-test-ugens ((held-range (x (f :range (20 (:nyquist 98/100)) :default 5000))
                      :reference (lambda (sr)
                                   (declare (ignore sr))
                                   (lambda (in) (+ (first in) (second in))))
                      (+ x f)))
    (loop for (*sample-rate* f warned) in '((8000 3920d0 t) (48000 5000d0 nil))
          for noise = (nami-engine/measure::noise-inputs 'held-range '() 1100 1)
          for warnings = 0
          for out = (handler-bind ((nami:default-clamped (lambda (c) (incf warnings) (muffle-warning c))))
                      (first (nami-engine/measure::reference-run 'held-range 1 64 '() :frames 1100)))
          for readers = (nami-engine/measure::reference-input-readers 'held-range '() noise 1000)
          do (is = f (funcall (second readers) 999))
             (is = (+ (aref (first noise) 999) f) (aref out 999) "~D Hz" *sample-rate*)
             (is eq warned (plusp warnings)))))

(define-test contract-default-faults
  ;; A fault only near a declared default, not at the ends of the range.
  (with-test-ugens ((dry-default (in (mix :range (0 1) :default 1/2)) :latency 48
                      (select (< (abs (- mix 1/2)) 1/1000) in (delay-n in 1/1000 :max 1/1000)))
                    (loud-default (in (g :range (0 1) :default 1/2))
                      :reference (lambda (sr)
                                   (declare (ignore sr))
                                   (lambda (in) (* (first in) (second in))))
                      (* in (select (< (abs (- g 1/2)) 1/1000) 3 g))))
    (check-only-fails (run-check-1 'dry-default) 1
                      "output onset at sample 0 (default params), sample 48 (ranged params at minimum), sample 48 (ranged params at maximum), declared latency 48")
    (check-only-fails (run-check-7 'loud-default) 7
                      "default params, moved at" "compiled and reference first differ at sample 0")))

(define-test wrapper-channels
  ;; Three lanes of a ugen with an expanding input, a shared two-channel one, a
  ;; shared three-channel parameter and two output channels: outputs lane by
  ;; lane, the shared inputs' channels once.
  (with-test-ugens ((wrapped (a (x :expand nil :width 2) (g :range (0 10) :default 1 :expand nil :width 3))
                      (list (+ (* a (chan g 0)) (* (chan x 0) (chan g 1)))
                            (+ (* a (chan g 2)) (chan x 1)))))
    (multiple-value-bind (name path) (nami:ugen-test-synthdef 'wrapped :width 3 :block-size 64)
      (is = 6 (nami:synthdef-num-outputs name))
      (is equal '(("g/0" 1d0) ("g/1" 1d0) ("g/2" 1d0)) (nami:synthdef-params name))
      (let ((lib (open-synthdef-library path :sample-rate 48000 :block-size 64)))
        (unwind-protect
             (is equalp
                 (loop for a in '(1d0 2d0 3d0)
                       collect (vector (+ (* a 2) (* 10 3))) collect (vector (+ (* a 4) 20)))
                 (run-synthdef lib :frames 1 :args '(:g/0 2 :g/1 3 :g/2 4)
                                   :inputs (mapcar (lambda (x) (make-array 1 :element-type 'double-float
                                                                             :initial-element x))
                                                   '(1d0 2d0 3d0 10d0 20d0))))
          (close-synthdef-library lib))))
    ;; A spec's value for the shared parameter goes to each of its channels.
    (is equalp #(2d0) (ugen-output '(wrapped :g 2) 1 :inputs (list (impulse 1))))
    ;; Its whole contract passes, each lane of check 5 against a width-1 run.
    (multiple-value-bind (failed passed) (run-generated-contract 'wrapped)
      (is equal '() failed)
      (is = (* 2 (+ 2 3 4)) (length (with-text passed "contract 5 (" "SIMD and scalar are bit-identical"
                                      "bit-identical to a width-1 run"))))))

;;; Review Focus 2. For each check, a fault only in the last output channel,
;;; and one only in a non-first input channel, fails that check and no other.

(defmacro with-function ((name (original &rest lambda-list) &body definition) &body body)
  "Runs BODY with the global function NAME replaced by one of LAMBDA-LIST and
DEFINITION, in which ORIGINAL is bound to the function replaced."
  `(let ((,original (fdefinition ',name)))
     (declare (ignorable ,original))
     (unwind-protect
          (progn (setf (fdefinition ',name) (lambda ,lambda-list ,@definition))
                 ,@body)
       (setf (fdefinition ',name) ,original))))

(define-test contract-multichannel-latency
  (with-test-ugens ((late-out ((x :expand nil :width 4))
                      (list (chan x 0) (chan x 1) (chan x 2) (z1 (chan x 3))))
                    (late-last (in) (list in in in (z1 in)))
                    (late-in ((x :expand nil :width 4))
                      (+ (chan x 0) (chan x 1) (chan x 2) (z1 (chan x 3))))
                    (late-pair ((x :expand nil :width 2))
                      (list (+ (chan x 0) (* 0.5d0 (z1 (chan x 1)))) (chan x 1)))
                    (picks ((x :expand nil :width 2)) (chan x 0))
                    (silent-out ((x :expand nil :width 2)) (list (chan x 0) (* 0d0 (chan x 1)))))
    (prebuild-contracts '(late-out late-last late-in late-pair picks silent-out))
    (let ((failed (run-generated-contract 'late-out)))
      (check-only-fails failed 1 "channel 3" "sample 1")
      (is = 1 (length (with-text failed "output channel 3:"))))
    (check-only-fails (run-generated-contract 'late-last) 1 "output channel 3:" "sample 1")
    (check-only-fails (run-generated-contract 'late-in) 1 "input channel 3:" "sample 1")
    ;; Crossfeed that arrives later than the direct sound is no fault, but it
    ;; is reported; so is an input channel that reaches no output.
    (multiple-value-bind (failed passed) (run-generated-contract 'late-pair)
      (is equal '() failed)
      (is = 1 (length (with-text passed "contract 1 (" "input channel 1 reaches output channel 0 at sample 1"))))
    (multiple-value-bind (failed passed) (run-generated-contract 'picks)
      (is equal '() failed)
      (is = 1 (length (with-text passed "contract 1 (" "input channel 1 reaches no output"))))
    (check-only-fails (run-generated-contract 'silent-out) 1 "output channel 1:" "no sample")))

;;; Check 1 sends its impulse into every audio input.

(defun check-1 (ugen seed input-widths)
  "CHECK-LATENCY, which takes no seed, with the arguments of the others."
  (declare (ignore seed))
  (nami-engine/measure::check-latency ugen input-widths))

(defun run-check-1 (ugen)
  (run-checks ugen '(check-1)))

(defun failing-inputs (failed)
  "The inputs that FAILED, failures of check 1, name, in order."
  (loop for d in failed
        for start = (search ": input " d)
        when start
          collect (let ((from (+ start (length ": input "))))
                    (subseq d from (position #\: d :start from)))))

(define-test latency-every-input
  (with-test-ugens ((late-b (a b) (+ a (z1 b)))
                    (ring (a b) (* a b))
                    (ring-late (a b) (* a (z1 b)))
                    (early-a (a b) :latency 1 (+ a (z1 b)))
                    (late-both (a b) :latency 1 (+ (z1 a) (z1 b)))
                    ;; B does nothing at all, or only with C above 1.
                    (dead (a b) (+ a (* 0 b)))
                    (needs-two (a b c) (+ a c (* b (max 0 (- c 1)))))
                    (all-dead (a b) (* 0 a b))
                    (late-side ((x :expand nil :width 2) side) (list (+ (chan x 0) side) (+ (chan x 1) (z1 side))))
                    (late-key ((x :expand nil :width 2) key)
                      (list (+ (chan x 0) (* (z1 key) (chan x 1))) (chan x 1)))
                    ;; Finite alone, infinite with the other at 1.
                    (blows-up (a b) (* a b 1d300 1d300))
                    ;; Late by nearly a second: not silent.
                    (very-late (a b) (+ a (delay-n b 1 :max 1))))
    (prebuild-contracts '(late-b ring)
                        :width-1 '(ring-late early-a late-both dead needs-two all-dead late-side late-key
                                   blows-up very-late))
    ;; One input late: its own failure, naming it, in the whole contract.
    (let ((failed (run-generated-contract 'late-b)))
      (is = 1 (length failed) "~S" failed)
      (check-only-fails failed 1 "late-b: input b: " "output onset at sample 1 (default params), declared latency 0; "
                        ":align nil"))
    ;; Silent alone: the onset is that with the other input at 1.
    (multiple-value-bind (failed passed) (run-generated-contract 'ring)
      (is equal '() failed)
      (dolist (input '("a" "b"))
        (is = 1 (length (with-text passed (format nil "contract 1 (latency) ring: input ~A: " input)
                          "output onset at sample 0 (default params, the other audio inputs at 1), declared latency 0"))))
      (false (with-text passed "is not checked")))
    (let ((failed (run-check-1 'ring-late)))
      (is equal '("b") (failing-inputs failed))
      (true (with-text failed "input b: " "onset at sample 1 (default params, the other audio inputs at 1), declared latency 0"))
      (is = 1 (length (with-text (nth-value 1 (run-check-1 'ring-late)) "input a: " "onset at sample 0 (default params, the other audio inputs at 1)"))))
    (let ((failed (run-check-1 'early-a)))
      (is equal '("a") (failing-inputs failed))
      (true (with-text failed "input a: " "onset at sample 0 (default params), declared latency 1")))
    (multiple-value-bind (failed passed) (run-check-1 'late-both)
      (is equal '() failed)
      (is = 2 (length (with-text passed "input " ": output onset at sample 1 (default params), declared latency 1"))))
    ;; Still silent: a note, unless nothing reaches the output.
    (dolist (ugen '(dead needs-two))
      (multiple-value-bind (failed passed) (run-check-1 ugen)
        (is equal '() failed)
        (is = 1 (length (with-text passed "is not checked")))
        (is = 1 (length (with-text passed "input b reaches no output" "its latency is not checked")))))
    (multiple-value-bind (failed passed) (run-check-1 'all-dead)
      (is = 1 (length failed) "~S" failed)
      (check-only-fails failed 1 "output onset at no sample (default params), declared latency 0")
      ;; Once: no note says the same of the inputs.
      (false (with-text passed "reaches no output")))
    (multiple-value-bind (failed passed) (run-check-1 'late-side)
      (is equal '() failed)
      (is = 1 (length (with-text passed "input channel 2 (side) reaches output channel 1 at sample 1"))))
    (let ((failed (run-check-1 'late-key)))
      (is = 1 (length failed) "~S" failed)
      (check-only-fails failed 1 "input channel 2 (key): " "at sample 1 (default params, the other audio inputs at 1)"))
    (let ((failed (run-check-1 'blows-up)))
      (is = 2 (length failed) "~S" failed)
      (is equal '("a" "b") (failing-inputs failed))
      (check-only-fails failed 1 "the other audio inputs at 1" "non-finite output at sample 0 (+inf)"))
    (let ((failed (run-check-1 'very-late)))
      (is equal '("b") (failing-inputs failed))
      (true (with-text failed "input b: " "onset at sample 48000 (default params)")))))

;;; The onset is the first change the impulse makes, whatever the ugen puts out
;;; without it, and with the other inputs silent, at 1 or noise, whichever is
;;; earliest.

(define-test latency-early-key
  ;; A key read ahead of a delayed input, through a product: the delayed input
  ;; is silent, or not yet there, when the key first acts.
  (with-test-ugens ((limiter (in key) :latency 48
                      (* (delay-n in 1/1000 :max 1/1000) (- 1 (min 1 (onepole (abs key) 1/2)))))
                    (limiter-nil (in (key :align nil)) :latency 48
                      (* (delay-n in 1/1000 :max 1/1000) (- 1 (min 1 (onepole (abs key) 1/2)))))
                    (product (in key) :latency 48 (* (delay-n in 1/1000 :max 1/1000) key))
                    (product-nil (in (key :align nil)) :latency 48 (* (delay-n in 1/1000 :max 1/1000) key))
                    ;; The key delayed too: right.
                    (limiter-late (in key) :latency 48
                      (* (delay-n in 1/1000 :max 1/1000)
                         (- 1 (min 1 (onepole (abs (delay-n key 1/1000 :max 1/1000)) 1/2)))))
                    (product-late (in key) :latency 48
                      (* (delay-n in 1/1000 :max 1/1000) (delay-n key 1/1000 :max 1/1000))))
    (prebuild-contracts '() :width-1 '(limiter limiter-nil product product-nil limiter-late product-late))
    (dolist (ugen '(limiter product))
      (let ((failed (run-check-1 ugen)))
        (is equal '("key") (failing-inputs failed) "~A" ugen)
        (is = 1 (length (with-text failed "input key: impulse at sample 48048, "
                          "output onset at sample 0 (default params, the other audio inputs at 1), declared latency 48"))
            "~A: ~S" ugen failed)))
    (dolist (ugen '(limiter-nil product-nil))
      (multiple-value-bind (failed passed) (run-check-1 ugen)
        (is equal '() failed "~A" ugen)
        (is = 1 (length (with-text passed "input key is declared :align nil")) "~A" ugen)
        (is = 1 (length (with-text passed "input in: " "output onset at sample 48 (")) "~A" ugen)))
    (dolist (ugen '(limiter-late product-late))
      (multiple-value-bind (failed passed) (run-check-1 ugen)
        (is equal '() failed "~A" ugen)
        (dolist (input '("in" "key"))
          (is = 1 (length (with-text passed (format nil "input ~A: " input) "output onset at sample 48 (")) "~A" ugen))))))

(define-test latency-own-output
  ;; Output that is not zero on silence is not a response.
  (with-test-ugens ((noise-late (in) (+ (white-noise) (z1 in)))
                    (offset-late (in) (+ 1 (z1 in)))
                    (cos-late (in) (cos (z1 in)))
                    ;; The gain is 1 until the key arrives.
                    (gain-late (key) (- 1 (min 1 (abs (delay-n key 1/100 :max 1/100)))))
                    (tone-and (in (freq :range (20 2000) :default 440 :units "Hz")) (+ (sin-osc freq) in)))
    (prebuild-contracts '() :width-1 '(noise-late offset-late cos-late gain-late tone-and))
    (loop for (ugen input onset) in '((noise-late "in" 1) (offset-late "in" 1) (cos-late "in" 1) (gain-late "key" 480))
          do (let ((failed (run-check-1 ugen)))
               (is equal (list input) (failing-inputs failed) "~A" ugen)
               (is = 1 (length (with-text failed (format nil "input ~A: " input)
                                 (format nil "output onset at sample ~D (default params), declared latency 0" onset)))
                   "~A: ~S" ugen failed)))
    (multiple-value-bind (failed passed) (run-check-1 'tone-and)
      (is equal '() failed)
      (is = 1 (length (with-text passed "input in: " "output onset at sample 0 (default params), declared latency 0"))))))

(define-test latency-silent-or-held
  ;; Late alone, at once with the other input at 1.
  (with-test-ugens ((both-ways (a b) (+ (* a b) (z1 b)))
                    (both-ways-1 (a b) :latency 1 (+ (* a b) (z1 b)))
                    (sum-product (a b) (list (+ a b) (* a b)))
                    (sum-late-product (a b) (list (+ a b) (* a (z1 b))))
                    ;; A acts at once, though B's delayed 1 takes a second to come.
                    (after-a-second (a b) (* a (delay-n b 1 :max 1))))
    (prebuild-contracts '() :width-1 '(both-ways both-ways-1 sum-product sum-late-product after-a-second))
    (multiple-value-bind (failed passed) (run-check-1 'both-ways)
      (is equal '() failed)
      (is = 1 (length (with-text passed "input b: " "output onset at sample 0 (default params, the other audio inputs at 1)"))))
    ;; B's own response is on time, so its early one through A is a note.
    (multiple-value-bind (failed passed) (run-check-1 'both-ways-1)
      (is equal '("a") (failing-inputs failed))
      (is = 1 (length (with-text failed "input a: " "output onset at sample 0 (")) "~S" failed)
      (is = 1 (length (with-text passed "input b: " "output onset at sample 1 (default params), declared latency 1")))
      (is = 1 (length (with-text passed "input b acts earlier through the other inputs, at sample 0 "
                        "(default params, the other audio inputs at 1)"))))
    (multiple-value-bind (failed passed) (run-check-1 'sum-product)
      (is equal '() failed)
      (false (with-text passed "later than")))
    (multiple-value-bind (failed passed) (run-check-1 'sum-late-product)
      (is equal '() failed)
      (is = 1 (length (with-text passed "input channel 1 (b) reaches output channel 1 at sample 1")))
      (is = 1 (length (with-text passed "later than"))))
    (multiple-value-bind (failed passed) (run-check-1 'after-a-second)
      (is equal '("b") (failing-inputs failed))
      (is = 1 (length (with-text failed "input b: " "output onset at sample 48000 (")))
      (is = 1 (length (with-text passed "input a: " "output onset at sample 0 ("))))))

(define-test latency-noise-pair
  ;; A gain that a steady input doesn't open, and one that noise doesn't.
  (with-test-ugens ((steady-shut (in key) (* (z1 in) (- key (onepole key 100))))
                    (steady-shut-key (in key) (+ key (* (z1 in) (- key (onepole key 100)))))
                    (early-shut (in key) :latency 48
                      (let ((d (delay-n in 1/1000 :max 1/1000))) (* (- d (onepole d 100)) key)))
                    (early-shut-nil (in (key :align nil)) :latency 48
                      (let ((d (delay-n in 1/1000 :max 1/1000))) (* (- d (onepole d 100)) key)))
                    (steady-shut-0 (in key) (* in (- key (onepole key 100))))
                    ;; Shut with SIDE silent and IN silent, and with SIDE at 1.
                    (side-shut (in key side) :latency 48
                      (* (delay-n in 1/1000 :max 1/1000) key (- 1 (delay-n side 1/1000 :max 1/1000))))
                    ;; Open only with KEY near 1, where noise seldom is.
                    (noise-shut (in key) (* (z1 in) (max 0 (- key 99/100)))))
    (prebuild-contracts '() :width-1 '(steady-shut steady-shut-key early-shut early-shut-nil steady-shut-0
                                       side-shut noise-shut))
    (loop for (ugen input onset latency others)
            in '((steady-shut "in" 1 0 "white noise in the other audio inputs")
                 (steady-shut-key "in" 1 0 "white noise in the other audio inputs")
                 (early-shut "key" 0 48 "white noise in the other audio inputs")
                 (side-shut "key" 0 48 "white noise in the other audio inputs")
                 (noise-shut "in" 1 0 "the other audio inputs at 1"))
          do (let ((failed (run-check-1 ugen)))
               (is equal (list input) (failing-inputs failed) "~A" ugen)
               (is = 1 (length (with-text failed (format nil "input ~A: " input)
                                 (format nil "output onset at sample ~D (default params, ~A), declared latency ~D"
                                         onset others latency)))
                   "~A: ~S" ugen failed)))
    (multiple-value-bind (failed passed) (run-check-1 'early-shut-nil)
      (is equal '() failed)
      (is = 1 (length (with-text passed "input key is declared :align nil"))))
    (multiple-value-bind (failed passed) (run-check-1 'steady-shut-0)
      (is equal '() failed)
      (is = 2 (length (with-text passed ": input " "output onset at sample 0 (")))
      (false (with-text passed "is not checked")))))

(define-test latency-shared-gain
  ;; A look-ahead limiter: each input lowers the gain of both at once, which
  ;; changes the other's delayed signal before its own arrives.
  (with-test-ugens ((linked-max (l r) :latency 48
                      (let ((g (/ 1/2 (max 1/2 (max (abs l) (abs r))))))
                        (list (* g (delay-n l 1/1000 :max 1/1000)) (* g (delay-n r 1/1000 :max 1/1000)))))
                    (linked-sum (l r) :latency 48
                      (let ((g (/ 1/2 (max 1/2 (+ (abs l) (abs r))))))
                        (list (* g (delay-n l 1/1000 :max 1/1000)) (* g (delay-n r 1/1000 :max 1/1000)))))
                    ;; L not delayed: wrong.
                    (linked-max-0 (l r) :latency 48
                      (let ((g (/ 1/2 (max 1/2 (max (abs l) (abs r))))))
                        (list (* g l) (* g (delay-n r 1/1000 :max 1/1000)))))
                    (linked-sum-0 (l r) :latency 48
                      (let ((g (/ 1/2 (max 1/2 (+ (abs l) (abs r))))))
                        (list (* g l) (* g (delay-n r 1/1000 :max 1/1000))))))
    (prebuild-contracts '() :width-1 '(linked-max linked-sum linked-max-0 linked-sum-0))
    ;; With the other input at 1 the maximum doesn't move.
    (loop for (ugen others) in '((linked-max "white noise in the other audio inputs")
                                 (linked-sum "the other audio inputs at 1"))
          for early = (format nil "at sample 0 (default params, ~A), before the declared latency 48" others)
          do (multiple-value-bind (failed passed) (run-check-1 ugen)
               (is equal '() failed "~A" ugen)
               (dolist (input '("input channel 0 (l)" "input channel 1 (r)"))
                 (is = 1 (length (with-text passed (format nil "~A: " input)
                                   "output onset at sample 48 (default params), declared latency 48"))
                     "~A: ~S" ugen passed)
                 (is = 1 (length (with-text passed (format nil "~A acts earlier through the other inputs, " input) early))
                     "~A: ~S" ugen passed))
               (dolist (output '("output channel 0: " "output channel 1: "))
                 (is = 1 (length (with-text passed output
                                   "earliest output onset at sample 48 (default params), declared latency 48"))
                     "~A: ~S" ugen passed)
                 (is = 1 (length (with-text passed output "an input acts earlier through the others, " early))
                     "~A: ~S" ugen passed))))
    (dolist (ugen '(linked-max-0 linked-sum-0))
      (let ((failed (run-check-1 ugen)))
        (is = 2 (length failed) "~A: ~S" ugen failed)
        (is = 1 (length (with-text failed "input channel 0 (l): "
                          "output onset at sample 0 (default params), declared latency 48"))
            "~A: ~S" ugen failed)
        (is = 1 (length (with-text failed "output channel 0: "
                          "earliest output onset at sample 0 (default params), declared latency 48"))
            "~A: ~S" ugen failed)))))

(define-test latency-non-finite-at-range-end
  ;; Not finite at the maximum: a note when the other settings give the
  ;; latency, and otherwise a failure that doesn't advise :align nil.
  (with-test-ugens ((nan-at-max (in (g :range (0 1) :default 0)) (/ in (- 1 g)))
                    (nan-late (in (g :range (0 1) :default 0)) (/ (z1 in) (- 1 g)))
                    ;; Late but at the minimum, where B's impulse gives an infinity.
                    (inf-from-b (a b (g :range (0 1) :default 1))
                      (+ (* (- 1 g) a) (* g (z1 a)) (z1 (/ b (- 1 (* b (- 1 g))))))))
    (prebuild-contracts '() :width-1 '(nan-at-max nan-late inf-from-b))
    (multiple-value-bind (failed passed) (run-check-1 'nan-at-max)
      (is equal '() failed)
      ;; The input, and the output.
      (is = 2 (length (with-text passed "output is not finite with ranged params at maximum" "not checked there")) "~S" passed)
      (is = 1 (length (with-text passed "input in: " "not checked there"))))
    (let ((failed (with-text (run-check-1 'nan-late) "input in: ")))
      (is = 1 (length failed))
      (is = 1 (length (with-text failed "non-finite output (ranged params at maximum)" "output is not finite with ranged params at maximum"))
          "~S" failed)
      (false (with-text failed ":align nil")))
    ;; A is in time there, but the output is not judged by A alone.
    (let ((failed (run-check-1 'inf-from-b)))
      (is equal '("b") (failing-inputs failed))
      (is = 1 (length (with-text failed "earliest output onset at sample 1 (default params), non-finite output (ranged params at minimum), sample 1 (ranged params at maximum), declared latency 0"))
          "~S" failed))))

(define-test latency-non-finite-placed
  ;; The sample is counted from the impulse, or, before it, from the start.
  (with-test-ugens ((grows (a b) (+ (* 0 b) (fb (y) (+ a (* 2 y))))))
    (prebuild-contracts '() :width-1 '(grows))
    (let ((failed (run-check-1 'grows)))
      (is = 2 (length failed) "~S" failed)
      (is = 1 (length (with-text failed "input a: " "default params: non-finite output at sample 1024 (+inf) after the impulse")))
      ;; A is at 1 from the start, long before B's impulse.
      (is = 1 (length (with-text failed "input b: " "the other audio inputs at 1: non-finite output at sample 1023 (+inf) of the run, before the impulse"))))))

(define-test latency-dead-outputs
  ;; An output channel that no input reaches fails, :align nil or not, once.
  (with-test-ugens ((dead-out (in (key :align nil)) (list (+ in key) (* 0 in)))
                    (dead-nil ((in :align nil)) (* 0 in))
                    (dead-one (in) (* 0 in)))
    (prebuild-contracts '() :width-1 '(dead-out dead-nil dead-one))
    (let ((failed (run-check-1 'dead-out)))
      (is = 1 (length failed) "~S" failed)
      (check-only-fails failed 1 "output channel 1: " "output onset at no sample (default params), declared latency 0"))
    (dolist (ugen '(dead-nil dead-one))
      (multiple-value-bind (failed passed) (run-check-1 ugen)
        (is = 1 (length failed) "~A: ~S" ugen failed)
        (check-only-fails failed 1 "output onset at no sample (default params), declared latency 0")
        (false (with-text passed "reaches no output") "~A" ugen)))))

(define-test latency-unreached-outputs
  ;; An output channel that no input reaches fails when it is silent, and is a
  ;; note when it is not, in any of the runs without the impulse.
  (with-test-ugens ((dead-and-noise (in) (list in (* 0 in) (white-noise)))
                    ;; Silent but for the maximum of G.
                    (noise-at-max (in (g :range (0 1) :default 0)) (list in (* g (white-noise))))
                    ;; Silent but where B is held at 1, and for longer than the check waits.
                    (far-late (a b) (list (+ a b) (delay-n b 2 :max 2))))
    (prebuild-contracts '() :width-1 '(dead-and-noise noise-at-max far-late))
    (flet ((unreached (diagnostics channel)
             (length (with-text diagnostics (format nil "output channel ~D: " channel)
                       "no audio input changes the output" "not silent"))))
      (multiple-value-bind (failed passed) (run-check-1 'dead-and-noise)
        (is = 1 (length failed) "~S" failed)
        (check-only-fails failed 1 "output channel 1: " "output onset at no sample (default params), declared latency 0")
        (is = 0 (unreached passed 1))
        (is = 1 (unreached passed 2)))
      (dolist (ugen '(noise-at-max far-late))
        (multiple-value-bind (failed passed) (run-check-1 ugen)
          (is equal '() failed)
          (is = 1 (unreached passed 1) "~A" ugen))))))

(define-test latency-align-nil
  ;; An input delayed on purpose, or read ahead, fails unless it is declared
  ;; :align nil, and is then noted.
  (with-test-ugens (;; Only the delayed sound, 10 ms by default.
                    (echo (in (time :range (1/1000 1/2) :default 1/100)) (delay-l in time :max 1/2))
                    (echo-nil ((in :align nil) (time :range (1/1000 1/2) :default 1/100)) (delay-l in time :max 1/2))
                    ;; A sidechain key a parameter delays, and one a constant does.
                    (duck (in key (time :range (1/1000 1/100) :default 1/200)) (+ in (delay-l key time :max 1/100)))
                    (duck-nil (in (key :align nil) (time :range (1/1000 1/100) :default 1/200))
                      (+ in (delay-l key time :max 1/100)))
                    (fixed (in key) (+ in (delay-n key 1/1000 :max 1/1000)))
                    (fixed-nil (in (key :align nil)) (+ in (delay-n key 1/1000 :max 1/1000)))
                    ;; Read ahead of the input, which is delayed to match.
                    (ahead (in key) :latency 48 (+ (delay-n in 1/1000 :max 1/1000) key))
                    (ahead-nil (in (key :align nil)) :latency 48 (+ (delay-n in 1/1000 :max 1/1000) key))
                    ;; :align nil on one input excuses no other.
                    (wrong-one ((in :align nil) key) (+ in (z1 key)))
                    ;; An output that only the key reaches.
                    (key-out (in (key :align nil)) (list in (z1 key)))
                    (wide-nil (in (x :expand nil :width 2 :align nil)) (+ in (z1 (chan x 0)) (z1 (chan x 1)))))
    (prebuild-contracts '(echo-nil duck-nil)
                        :width-1 '(echo duck fixed fixed-nil ahead ahead-nil wrong-one key-out wide-nil))
    (loop for (ugen input . onsets)
            in '((echo "in" "sample 480 (default params), sample 48 (ranged params at minimum), sample 24000 (ranged params at maximum), declared latency 0")
                 (duck "key" "sample 240 (default params), sample 48 (ranged params at minimum), sample 480 (ranged params at maximum), declared latency 0")
                 (fixed "key" "sample 48 (default params), declared latency 0")
                 (ahead "key" "sample 0 (default params), declared latency 48")
                 (wrong-one "key" "sample 1 (default params), declared latency 0"))
          do (let ((failed (run-check-1 ugen)))
               (is equal (list input) (failing-inputs failed) "~A" ugen)
               (is = 1 (length (apply #'with-text failed (format nil "input ~A: " input) ":align nil" onsets)) "~A: ~S" ugen failed)))
    (loop for (ugen input whole) in '((echo-nil "in" t) (duck-nil "key" t) (fixed-nil "key") (ahead-nil "key")
                                      (key-out "key") (wide-nil "x"))
          do (multiple-value-bind (failed passed) (if whole (run-generated-contract ugen) (run-check-1 ugen))
               (is equal '() failed "~A" ugen)
               (is = 1 (length (with-text passed (format nil "input ~A is declared :align nil: its latency is not checked" input)))
                   "~A" ugen)))
    ;; The other input is still checked.
    (is = 1 (length (with-text (nth-value 1 (run-check-1 'ahead-nil)) "input in: " "sample 48 (default params), declared latency 48")))
    (is = 1 (length (with-text (nth-value 1 (run-check-1 'key-out)) "output channel 1: only inputs declared :align nil reach the output")))))

(define-test latency-at-range-ends
  ;; An input passes when the ranges' minimum or maximum, all together, give
  ;; the declared latency, though the defaults don't, unless it is early at any
  ;; of the three.
  (with-test-ugens ((echo-0 (in (time :range (0 1/2) :default 1/100)) (delay-l in time :max 1/2))
                    (duck-0 (in key (time :range (0 1/100) :default 1/200)) (+ in (delay-l key time :max 1/100)))
                    ;; Immediate at the maximum only.
                    (nearness (in (near :range (0 1/100) :default 0)) (delay-n in (- 1/100 near) :max 1/100))
                    ;; Its onset is 1 only at the default, and 0 at both ends: a delay
                    ;; its parameter sets, as THIRAN-1's, and no latency.
                    (thiran (in (delay :range (1/2 3/2) :default 1)) :latency 1
                      (state (x1 0) (y1 0))
                      (let* ((a (/ (- 1 delay) (+ 1 delay)))
                             (y (- (+ (* a in) x1) (* a y1))))
                        (setf x1 in)
                        (setf y1 y)
                        y))
                    (thiran-0 (in (delay :range (1/2 3/2) :default 1))
                      (state (x1 0) (y1 0))
                      (let* ((a (/ (- 1 delay) (+ 1 delay)))
                             (y (- (+ (* a in) x1) (* a y1))))
                        (setf x1 in)
                        (setf y1 y)
                        y))
                    ;; Silent at the default.
                    (closed (in (g :range (0 1) :default 0)) (* g in))
                    (closed-late (in (g :range (0 1) :default 0)) (* g (z1 in)))
                    ;; Immediate between the ends only, which is not tried.
                    (between (in (time :range (0 1) :default 0)) (delay-n in (abs (- time 1/2)) :max 1)))
    (prebuild-contracts '() :width-1 '(echo-0 duck-0 nearness thiran thiran-0 closed closed-late between))
    (loop for (ugen input onsets)
            in '((echo-0 "in" "sample 480 (default params), sample 0 (ranged params at minimum), declared latency 0")
                 (duck-0 "key" "sample 240 (default params), sample 0 (ranged params at minimum), declared latency 0")
                 (nearness "in" "sample 480 (default params), sample 480 (ranged params at minimum), sample 0 (ranged params at maximum), declared latency 0")
                 (thiran-0 "in" "sample 1 (default params), sample 0 (ranged params at minimum), declared latency 0")
                 (closed "in" "no sample (default params), no sample (ranged params at minimum), sample 0 (ranged params at maximum), declared latency 0"))
          do (multiple-value-bind (failed passed) (run-check-1 ugen)
               (is equal '() failed "~A" ugen)
               (is = 1 (length (with-text passed (format nil "input ~A: " input) (concatenate 'string "output onset at " onsets)))
                   "~A: ~S" ugen passed)))
    (let ((failed (run-check-1 'thiran)))
      (is equal '("in") (failing-inputs failed))
      (is = 1 (length (with-text failed "input in: " "output onset at sample 1 (default params), sample 0 (ranged params at minimum), sample 0 (ranged params at maximum), declared latency 1"))
          "~S" failed))
    (is equal '("in") (failing-inputs (run-check-1 'closed-late)))
    (is equal '("in") (failing-inputs (run-check-1 'between)))))

(define-test latency-early-mix
  ;; Early at any of the three settings fails, though others give the latency:
  ;; the dry signal of a mix has to be delayed too.
  (with-test-ugens ((mix-fx (in (mix :range (0 1) :default 1/2)) :latency 48
                      (+ (* (- 1 mix) (delay-n in 1/1000 :max 1/1000)) (* mix in)))
                    (mix-swapped (in (wet :range (0 1) :default 1/2)) :latency 48
                      (+ (* (- 1 wet) in) (* wet (delay-n in 1/1000 :max 1/1000))))
                    ;; Early at the minimum only, the maximum only, the default only.
                    (mix-wet (in (wet :range (0 1) :default 1)) :latency 48
                      (+ (* (- 1 wet) in) (* wet (delay-n in 1/1000 :max 1/1000))))
                    (mix-fx-0 (in (mix :range (0 1) :default 0)) :latency 48
                      (+ (* (- 1 mix) (delay-n in 1/1000 :max 1/1000)) (* mix in)))
                    (mix-middle (in (mix :range (0 1) :default 1/2)) :latency 48
                      (+ (delay-n in 1/1000 :max 1/1000) (* mix (- 1 mix) in)))
                    ;; Both delayed: right.
                    (mix-right (in (mix :range (0 1) :default 1/2)) :latency 48
                      (+ (* (- 1 mix) (delay-n in 1/1000 :max 1/1000))
                         (* mix (delay-n (* in in) 1/1000 :max 1/1000))))
                    (mix-late (in (mix :range (0 1) :default 1/2)) :latency 47
                      (* (+ 1 mix) (delay-n in 1/1000 :max 1/1000))))
    (prebuild-contracts '() :width-1 '(mix-fx mix-swapped mix-wet mix-fx-0 mix-middle mix-right mix-late))
    (loop for (ugen default minimum maximum early)
            in '((mix-fx 0 48 0 "default params, ranged params at maximum")
                 (mix-swapped 0 0 48 "default params, ranged params at minimum")
                 (mix-wet 48 0 48 "ranged params at minimum")
                 (mix-fx-0 48 48 0 "ranged params at maximum")
                 (mix-middle 0 48 48 "default params"))
          for onsets = (format nil "output onset at sample ~D (default params), sample ~D (ranged params at minimum), ~
                                    sample ~D (ranged params at maximum), declared latency 48"
                               default minimum maximum)
          do (let ((failed (run-check-1 ugen)))
               ;; The input, and the output.
               (is = 2 (length failed) "~A: ~S" ugen failed)
               (is equal '("in") (failing-inputs failed) "~A" ugen)
               (is = 1 (length (with-text failed "input in: " onsets (format nil "; too early with ~A: " early)
                                 "not delayed to match" "declared :latency is too high"))
                   "~A: ~S" ugen failed)
               (is = 1 (length (with-text failed "of each audio input in turn" (concatenate 'string "earliest " onsets)))
                   "~A: ~S" ugen failed)))
    (multiple-value-bind (failed passed) (run-check-1 'mix-right)
      (is equal '() failed)
      (is = 1 (length (with-text passed "input in: " "output onset at sample 48 (default params), declared latency 48"))))
    ;; The advice for an input that is late is another.
    (let ((late (with-text (run-check-1 'mix-late) "input in: ")))
      (is = 1 (length late))
      (is = 1 (length (with-text late "if it is meant to be delayed" ":align nil")))
      (false (with-text late "too early")))))

(define-test latency-muted-input
  ;; Unlike the mixes above, right: a stereo-linked limiter with a balance
  ;; control, which mutes one input at an end of its range. There that input
  ;; acts only through the other, by the gain they share, early: a note.
  (with-test-ugens ((balance (l r (bal :range (0 1) :default 1/2)) :latency 48
                      (let ((g (/ 1/2 (max 1/2 (+ (abs l) (abs r)))))
                            (dl (delay-n l 1/1000 :max 1/1000))
                            (dr (delay-n r 1/1000 :max 1/1000)))
                        (list (* g (- 1 bal) dl) (* g bal dr))))
                    ;; L muted by default.
                    (balance-1 (l r (bal :range (0 1) :default 1)) :latency 48
                      (let ((g (/ 1/2 (max 1/2 (+ (abs l) (abs r)))))
                            (dl (delay-n l 1/1000 :max 1/1000))
                            (dr (delay-n r 1/1000 :max 1/1000)))
                        (list (* g (- 1 bal) dl) (* g bal dr))))
                    (balance-mono (l r (bal :range (0 1) :default 1/2)) :latency 48
                      (let ((g (/ 1/2 (max 1/2 (+ (abs l) (abs r)))))
                            (dl (delay-n l 1/1000 :max 1/1000))
                            (dr (delay-n r 1/1000 :max 1/1000)))
                        (+ (* g (- 1 bal) dl) (* g bal dr))))
                    ;; L not delayed: wrong.
                    (balance-early (l r (bal :range (0 1) :default 1/2)) :latency 48
                      (let ((g (/ 1/2 (max 1/2 (+ (abs l) (abs r)))))
                            (dl l)
                            (dr (delay-n r 1/1000 :max 1/1000)))
                        (list (* g (- 1 bal) dl) (* g bal dr)))))
    (prebuild-contracts '() :width-1 '(balance balance-1 balance-mono balance-early))
    (loop for (ugen outputs . inputs) in '((balance 2 "input channel 0 (l)" "input channel 1 (r)")
                                           (balance-1 2 "input channel 0 (l)" "input channel 1 (r)")
                                           (balance-mono 1 "input l" "input r"))
          do (multiple-value-bind (failed passed) (run-check-1 ugen)
               (is equal '() failed "~A" ugen)
               (dolist (input inputs)
                 (is = 1 (length (with-text passed (format nil "~A acts earlier through the other inputs, at sample 0 (" input)))
                     "~A: ~S" ugen passed)
                 (is = 1 (length (with-text passed (format nil "~A: " input) "sample 48 (" "declared latency 48"))
                     "~A: ~S" ugen passed))
               (is = outputs (length (with-text passed "an input acts earlier through the others, at sample 0 ("))
                   "~A: ~S" ugen passed)))
    (let ((failed (run-check-1 'balance-early)))
      (is = 2 (length failed) "~S" failed)
      (is = 1 (length (with-text failed "input channel 0 (l): " "output onset at sample 0 (default params)" "too early with default params")))
      (is = 1 (length (with-text failed "output channel 0: " "earliest output onset at sample 0 (default params)"))))))

(define-test contract-multichannel-bounded
  (with-test-ugens ((loud-out ((x :expand nil :width 4))
                      (list (chan x 0) (chan x 1) (chan x 2) (* 1d7 (chan x 3))))
                    (loud-in ((x :expand nil :width 4))
                      (+ (chan x 0) (chan x 1) (chan x 2) (* 1d7 (chan x 3))))
                    (nan-out ((x :expand nil :width 2) (g :range (0 1) :default 1/2 :expand nil :width 3))
                      (list (* (chan x 0) (max 0d0 (min 1d0 (+ (chan g 0) (chan g 1)))))
                            (/ (chan x 1) (+ 1d0 (chan g 2))))))
    (prebuild-contracts '(loud-out loud-in nan-out))
    (let ((failed (run-generated-contract 'loud-out)))
      (check-only-fails failed 2 "output channel 3:" "peak |y| = ")
      (is = 32 (length failed)))
    (is = 32 (let ((failed (run-generated-contract 'loud-in)))
               (check-only-fails failed 2 "peak |y| = ")
               (length failed)))
    ;; Special values: through each channel of a parameter, and the notes name
    ;; the output channel.
    (multiple-value-bind (failed passed) (run-generated-contract 'nan-out)
      (is equal '() failed)
      (dolist (key '(":g/0" ":g/1" ":g/2"))
        (is = 14 (length (remove-duplicates
                          (loop for d in (with-text passed (format nil "parameter ~A = " key) "output channel 1:")
                                collect (subseq d 0 (search ": output" d)))
                          :test #'string=))))
      (true (with-text passed "parameter :g/2 = nan at start" "output channel 1: non-finite"))
      (false (with-text passed "parameter :g/2 = nan" "output channel 0: non-finite"))
      (true (with-text passed "output channel 1: input :nan (64 samples" "non-finite")))))

(define-test contract-multichannel-block-size
  ;; (local-feedback (y :block) ...) depends on the block size, and the check
  ;; skips a ugen that uses it; here it is the fault, so the skip is off.
  (with-test-ugens ((block-out ((x :expand nil :width 4))
                      (list (chan x 0) (chan x 1) (chan x 2)
                            (local-feedback (y :block) (+ (chan x 3) (* 0.5d0 y)))))
                    (block-in ((x :expand nil :width 4))
                      (+ (chan x 0) (chan x 1) (chan x 2)
                         (local-feedback (y :block) (+ (chan x 3) (* 0.5d0 y))))))
    (with-function (nami-engine/measure::block-size-check-skip-reason (original &rest args)
                     (declare (ignore args)) nil)
      (let ((failed (run-generated-contract 'block-out)))
        (check-only-fails failed 3 "output channel 3:" "first differ at sample")
        (is = 1 (length failed)))
      (check-only-fails (run-generated-contract 'block-in) 3 "first differ at sample"))
    (true (with-text (nth-value 2 (run-generated-contract 'block-out)) "contract 3 (" ":BLOCK"))))

(define-test contract-multichannel-sample-rate
  (with-test-ugens ((bank ((x :expand nil :width 3) (freq :range (20 20000) :default 1000 :units "Hz"))
                      :characteristic (:cutoff freq)
                      (lpf x freq 0.707d0))
                    (off-out ((x :expand nil :width 3) (freq :range (20 20000) :default 1000 :units "Hz"))
                      :characteristic (:cutoff freq)
                      (list (lpf (chan x 0) freq 0.707d0) (lpf (chan x 1) freq 0.707d0)
                            (lpf (chan x 2) (* 1.1d0 freq) 0.707d0)))
                    (off-in ((x :expand nil :width 3) (freq :range (20 20000) :default 1000 :units "Hz"))
                      :characteristic (:cutoff freq)
                      (+ (lpf (chan x 0) freq 0.707d0) (lpf (chan x 1) freq 0.707d0)
                         (lpf (chan x 2) (* 1.1d0 freq) 0.707d0)))
                    (off-osc ((freq :range (20 20000) :default 1000 :units "Hz" :expand nil :width 3))
                      :characteristic (:fundamental freq)
                      (list (sin-osc (chan freq 0)) (sin-osc (chan freq 1)) (sin-osc (* 1.1d0 (chan freq 2)))))
                    (off-mono (in (freq :range (20 20000) :default 1000 :units "Hz"))
                      :characteristic (:cutoff freq)
                      (list (lpf in freq 0.707d0) (lpf in (* 1.1d0 freq) 0.707d0)))
                    ;; Lower cutoffs: the wrong path has the least energy.
                    (low-in ((x :expand nil :width 3) (freq :range (20 20000) :default 1000 :units "Hz"))
                      :characteristic (:cutoff freq)
                      (+ (lpf (chan x 0) freq 0.707d0) (lpf (chan x 1) freq 0.707d0)
                         (lpf (chan x 2) (* 0.9d0 freq) 0.707d0)))
                    (low-mono (in (freq :range (20 20000) :default 1000 :units "Hz"))
                      :characteristic (:cutoff freq)
                      (list (lpf in freq 0.707d0) (lpf in (* 0.9d0 freq) 0.707d0)))
                    ;; An octave off on one path, weaker than the right ones
                    ;; into the same output and from the same input.
                    (weak-path ((x :expand nil :width 2) (freq :range (20 20000) :default 1000 :units "Hz"))
                      :characteristic (:cutoff freq)
                      (list (+ (lpf (chan x 0) freq 0.707d0) (* 0.5d0 (lpf (chan x 1) (* 2 freq) 0.707d0)))
                            (* 2d0 (lpf (chan x 1) freq 0.707d0))))
                    ;; The same 160 dB down: weak, but a path.
                    (faint-path ((x :expand nil :width 2) (freq :range (20 20000) :default 1000 :units "Hz"))
                      :characteristic (:cutoff freq)
                      (list (+ (lpf (chan x 0) freq 0.707d0) (* 1d-8 (lpf (chan x 1) (* 2 freq) 0.707d0)))
                            (lpf (chan x 1) freq 0.707d0)))
                    ;; Two inputs and one output: the second is measured too.
                    (off-second (a b (freq :range (20 20000) :default 1000 :units "Hz"))
                      :characteristic (:cutoff freq)
                      (+ (lpf a freq 0.707d0) (* 0.5d0 (lpf b (* 2 freq) 0.707d0))))
                    ;; Channels that cancel but for rounding: a note.
                    (residue ((x :expand nil :width 2) (freq :range (20 20000) :default 1000 :units "Hz"))
                      :characteristic (:cutoff freq)
                      (list (+ (lpf (chan x 0) freq 0.707d0) (* 1d-15 (chan x 1))) (lpf (chan x 1) freq 0.707d0)))
                    (unreached (in (freq :range (20 20000) :default 1000 :units "Hz"))
                      :characteristic (:cutoff freq)
                      (list (lpf in freq 0.707d0) (* 0d0 in)))
                    (under-floor (in (freq :range (20 20000) :default 1000 :units "Hz"))
                      :characteristic (:cutoff freq)
                      (list (lpf in freq 0.707d0) (* 1d-15 in)))
                    (off-one (in (freq :range (20 20000) :default 1000 :units "Hz"))
                      :characteristic (:cutoff freq)
                      (lpf in (* 1.1d0 freq) 0.707d0))
                    ;; A dry path has no cutoff to measure.
                    (dry-path (in (freq :range (20 20000) :default 1000 :units "Hz"))
                      :characteristic (:cutoff freq)
                      (list (lpf in freq 0.707d0) in)))
    (prebuild-contracts '(bank off-out off-in off-osc off-mono low-in low-mono weak-path faint-path
                          off-second residue unreached)
                        :width-1 '(dry-path off-one under-floor))
    (multiple-value-bind (failed passed) (run-generated-contract 'bank)
      (is equal '() failed)
      (dotimes (c 3)
        (is = 3 (length (with-text passed "contract 4 (" (format nil "output channel ~D:" c))))))
    (loop for (ugen . parts) in '((off-out "input channel 2, output channel 2:")
                                  (off-in "input channel 2, output channel 0:")
                                  (off-osc "output channel 2:")
                                  (off-mono "output channel 1:")
                                  (low-in "input channel 2, output channel 0:")
                                  (low-mono "output channel 1:")
                                  (weak-path "input channel 1, output channel 0:" "cutoff frequency")
                                  (faint-path "input channel 1, output channel 0:" "cutoff frequency")
                                  (off-second "input channel 1, at " "cutoff frequency"))
          do (let ((failed (run-generated-contract ugen)))
               (apply #'check-only-fails failed 4 "(error " parts)
               (is = 3 (length failed) "~A: ~S" ugen failed)
               ;; With several paths a failure says what they all need.
               (is = (if (eq ugen 'off-osc) 0 3)
                   (length (with-text failed "every path from an input to an output must have the :characteristic" "must omit it"))
                   "~A: ~S" ugen failed)))
    (is = 3 (length (with-text (run-check-4 'dry-path) "contract 4 (" "output channel 1:" "must omit it")))
    (let ((failed (run-check-4 'off-one)))
      (is = 3 (length failed))
      (false (with-text failed "every path")))
    (multiple-value-bind (failed passed) (run-generated-contract 'residue)
      (is equal '() failed)
      (is = 3 (length (with-text passed "contract 4 (" "input channel 1, output channel 0:" "not measured"))))
    (is = 3 (length (with-text (run-generated-contract 'unreached)
                      "contract 4 (" "output channel 1:" "no input channel reaches the output;")))
    (is = 3 (length (with-text (run-check-4 'under-floor)
                      "contract 4 (" "output channel 1:" "no input channel reaches the output above the floor;")))))

(define-test contract-non-finite-output
  ;; NaN or infinite output fails checks 1 and 4 by channel, and does not end
  ;; the test: the later checks still run.
  (with-test-ugens ((nan-last (in) (list in in (/ (- in in) (- in in))))
                    (nan-only (in) (/ (- in in) (- in in)))
                    (inf-only (in) (fb (y) (+ in (* 2 y))))
                    (nan-bank (in (freq :range (20 20000) :default 1000 :units "Hz"))
                      :characteristic (:cutoff freq)
                      (list (lpf in freq 0.707d0) (/ (- in in) (- in in))))
                    (nan-osc ((freq :range (20 20000) :default 1000 :units "Hz"))
                      :characteristic (:fundamental freq)
                      (/ (- freq freq) (- freq freq)))
                    ;; Finite, but its energy is not.
                    (huge-bank (in (freq :range (20 20000) :default 1000 :units "Hz"))
                      :characteristic (:cutoff freq)
                      (* 1d200 (lpf in freq 0.707d0))))
    (prebuild-contracts '(nan-last nan-only inf-only nan-bank nan-osc huge-bank))
    (flet ((later-checks-ran (passed)
             (dolist (check '(3 5 6))
               (true (with-text passed (format nil "contract ~D (" check)) "check ~D did not run" check))))
      (multiple-value-bind (failed passed) (run-generated-contract 'nan-last)
        (let ((latency (with-text failed "contract 1 (")))
          (is = 1 (length latency))
          (true (with-text latency "output channel 2:" "input channel 0" "non-finite output at sample 0 (NaN)")))
        (dotimes (c 2)
          (is = 1 (length (with-text passed "contract 1 (" (format nil "output channel ~D:" c)))))
        (is = 32 (length (with-text failed "contract 2 (" "output channel 2:")))
        (is = 33 (length failed))
        (later-checks-ran passed))
      (dolist (ugen '(nan-only inf-only))
        (multiple-value-bind (failed passed) (run-generated-contract ugen)
          (is = 1 (length (with-text failed "contract 1 (" "non-finite output at sample ")) "~A: ~S" ugen failed)
          (is = 32 (length (with-text failed "contract 2 (")))
          (later-checks-ran passed)))
      (multiple-value-bind (failed passed) (run-generated-contract 'nan-bank)
        (is = 3 (length (with-text failed "contract 4 (" "output channel 1:" "non-finite output at sample 0 (NaN)")))
        (is = 3 (length (with-text passed "contract 4 (" "output channel 0:" "cutoff frequency")))
        (later-checks-ran passed))
      (dolist (ugen '(nan-osc huge-bank))
        (multiple-value-bind (failed passed) (run-generated-contract ugen)
          (is = 3 (length (with-text failed "contract 4 (")) "~A: ~S" ugen failed)
          (later-checks-ran passed))))))

(define-test contract-distinct-channels
  ;; Faults that show only while the channels of an input, or of a parameter,
  ;; have values of their own.
  (with-test-ugens ((loud-diff ((x :expand nil :width 2)) (+ (chan x 0) (* 1d8 (- (chan x 1) (chan x 0)))))
                    (block-diff ((x :expand nil :width 2) (g :range (0 1) :default 0 :expand nil :width 2))
                      (+ (chan x 0)
                         (local-feedback (y :block) (+ (- (chan g 1) (chan g 0)) (* 0.5d0 y))))))
    (is = 32 (length (with-text (run-generated-contract 'loud-diff) "contract 2 (" "peak |y| = ")))
    (with-function (nami-engine/measure::block-size-check-skip-reason (original &rest args)
                     (declare (ignore args)) nil)
      (check-only-fails (run-generated-contract 'block-diff) 3 "first differ at sample"))))

(defun read-after (prefix string)
  "The Lisp object printed right after PREFIX in STRING, its floats doubles."
  (let ((*read-default-float-format* 'double-float)
        (*read-eval* nil))
    (read-from-string string t nil :start (+ (search prefix string) (length prefix)))))

(define-test contract-messages-reproduce
  ;; The seeds, parameters and moves in a check 5 message give, on the width-1
  ;; wrapper, the output the check compared: shared parameters and several
  ;; audio channels included.
  (with-test-ugens ((shared (a (x :expand nil :width 2) (h :range (0 1) :default 0) (g :range (0 9) :default 1 :expand nil :width 2))
                      (list (+ (* a (chan g 0)) (chan x 0) h) (+ (* a (chan g 1)) (* h (chan x 1))))))
    (let ((runs '()))
      (multiple-value-bind (failed passed)
          (with-function (nami-engine/measure::run-outputs (original lib frames &rest args)
                           (let ((outs (apply original lib frames args)))
                             (when (and (= frames 8192) (= (length outs) 2)) (push outs runs))
                             outs))
            (run-generated-contract 'shared))
        (is equal '() failed)
        (let ((messages (with-text passed "contract 5 (" "output channel 1:" "width 3,"))
              (lib (open-synthdef-library (nth-value 1 (nami:ugen-test-synthdef 'shared :block-size 64))
                                          :sample-rate 48000 :block-size 64)))
          (is = 3 (length messages))
          (unwind-protect
               (loop for d in messages
                     for lane = (read-after "lane " (remove #\, d))
                     for seeds = (let ((start (+ (search "(seeds " d) 7)))
                                   (read-from-string
                                    (format nil "(~A)" (subseq d start (search " by input channel" d)))))
                     for params = (read-after "params " d)
                     for moved = (read-after "moved at sample 1000 to " d)
                     for outs = (run-synthdef lib :frames 8192 :args params
                                                  :events (loop for (k v) on moved by #'cddr collect (list 1000 k v))
                                                  :inputs (loop for s in seeds collect (white-noise 8192 :seed s)))
                     do (is equal (list (+ 1 lane) 5 9) seeds)
                        (is equal '(:h :g/0 :g/1) (loop for (k) on moved by #'cddr collect k))
                        (false (loop for (k v) on moved by #'cddr thereis (= v (getf params k))) "~A" d)
                        (true (member outs runs :test #'equalp) "not a run of the check: ~A" d))
            (close-synthdef-library lib)))
        ;; Checks 2, 3 and 6 give theirs.
        (dolist (check '(2 3 6))
          (true (with-text passed (format nil "contract ~D (" check) "white-noise (seeds 1 2 3 by input channel)")
                "check ~D" check))))))

;;; Array inputs.

(defun element (array i)
  "Element I of ARRAY as (AREF array i) reads it in a ugen: I is clamped, and
an empty array gives 0."
  (let ((n (length array)))
    (if (zerop n) 0d0 (aref array (max 0 (min i (1- n)))))))

(defun lengths-in (description)
  "The lengths of the array inputs that DESCRIPTION, of a contract result,
gives, in order: ((length [sample length]) ...)."
  (loop for start = (search "; array input " description) then (search "; array input " description :start2 (1+ start))
        while start
        collect (let* ((text (subseq description start (search "; array input " description :start2 (1+ start))))
                       (at (number-after "moved at sample " text)))
                  (list* (number-after "length " text)
                         (when at (list at (number-after "length " (subseq text (search "moved at" text)))))))))

(define-test contract-array-input
  ;; An array input is a parameter, neither an audio input nor channels, and
  ;; the contract passes with arrays of every length.
  (with-test-ugens ((table ((a :type (array :max 4)) (g :range (0 1) :default 1)) (* g (mix (channels a))))
                    (table-in (in (a :type (array :max 4)) (g :range (0 1) :default 1))
                      (* in g (mix (channels a)))))
    (prebuild-contracts '(table table-in))
    (is equal '(nil 1) (nami::ugen-input-channels (nami::find-ugen 'table)))
    (dolist (ugen '(table table-in))
      (multiple-value-bind (failed passed skips printed) (run-generated-contract ugen)
        (is equal '() failed)
        (false (with-text passed "no shorter array is checked"))
        (false (search "fallback" printed))
        (is eq (eq ugen 'table) (and (with-text skips "contract 1 (" "no audio input") t))
        ;; One output and no wide input: not multichannel.
        (false (with-text passed "channel"))
        (dolist (check '(2 3 5 6))
          (true (with-text passed (format nil "contract ~D (" check)) "~A: check ~D" ugen check))))))

(define-test contract-arrays-full
  ;; The arrays are full in every run of every check but 2, 7 and 8, at every
  ;; width; no two elements are equal, within an array or across the inputs.
  (let ((elements (concatenate 'list (nami-engine/measure::contract-array 5 0)
                               (nami-engine/measure::contract-array 1024 1))))
    (is = 1029 (length (remove-duplicates elements)))
    (true (every (lambda (x) (< 0 x 1)) elements))
    (false (apply #'< (subseq elements 0 5)))
    (false (apply #'> (subseq elements 0 5))))
  (with-test-ugens ((two-tables (in (a :type (array :max 5)) (g :range (0 1) :default 1) (b :type (array :max 3)))
                      :reference (lambda (sr)
                                   (declare (ignore sr))
                                   (lambda (inputs)
                                     (destructuring-bind (in a g b) inputs
                                       (+ (* in (+ (* 5 (element a 1)) (element a 4))) (* g (- (element b 0) (element b 2)))
                                          (length a) (length b)))))
                      (+ (* in (+ (* 5 (aref a 1)) (aref a 4))) (* g (- (aref b 0) (aref b 2)))
                         (length a) (length b))))
    (let ((check nil) (runs '()))       ; ((check a-lengths b-lengths) ...)
      (flet ((lengths (name position args events)
               ;; The lengths NAME has in a run, checking the elements.
               (loop for elements in (cons (loop for (k v) on args by #'cddr when (string-equal k name) return v)
                                           (loop for (nil k v) in events when (string-equal k name) collect v))
                     do (is equalp (nami-engine/measure::contract-array (length elements) position) elements)
                     collect (length elements))))
        (multiple-value-bind (failed passed)
            (with-function (nami-engine/measure::check-label (original number ugen)
                             ;; Each check records its results after its runs.
                             (setf runs (loop for (c . rest) in runs collect (cons (or c number) rest)))
                             (funcall original number ugen))
              (with-function (nami-engine/measure::run-synthdef (original lib &rest args)
                               (push (list check (lengths "a" 0 (getf args :args) (getf args :events))
                                           (lengths "b" 1 (getf args :args) (getf args :events)))
                                     runs)
                               (apply original lib args))
                (run-generated-contract 'two-tables)))
          (is equal '() failed)
          (dolist (number '(1 3 5 6))
            (let ((mine (remove number runs :key #'first :test-not #'eql)))
              (true mine "check ~D did not run" number)
              (dolist (run mine)
                (is equal '((5) (3)) (rest run) "check ~D" number))))
          (is = 9 (length (with-text passed "contract 5 (" "bit-identical to a width-1 run")))
          (is = 5 (length (with-text passed "contract 7 (" "bit-identical on 8192 samples")))))))
  ;; A failure gives forms that return the elements.
  (with-test-ugens ((loud-table (in (a :type (array :max 5)) (b :type (array :max 3))) (* 1d9 in (+ 1 (aref a 0) (aref b 0)))))
    (let ((failed (run-checks 'loud-table '(nami-engine/measure::check-bounded))))
      (is = 32 (length failed))
      (check-only-fails failed 2 "; array input a: (nami-engine/measure::contract-array "
                        "; array input b: (nami-engine/measure::contract-array ")
      (true (with-text failed "; array input a: (nami-engine/measure::contract-array 5 0), length 5"
                       "; array input b: (nami-engine/measure::contract-array 3 1), length 3"))
      (is equalp (nami-engine/measure::contract-array 3 1)
          (eval (read-after "array input b: " (first (with-text failed "contract-array 3 1")))))
      (dolist (d failed)
        (is equal (lengths-in d)
            (list (list (length (eval (read-after "array input a: " d)))) (list (length (eval (read-after "array input b: " d))))))))))

(define-test array-lengths-checked
  ;; The lengths each check runs: the lists are those of the messages, and the
  ;; wrapper got arrays of those lengths, at those samples.
  (with-test-ugens ((one-a (in (a :type (array :max 4))) :output-range (-8 8)
                      :reference (lambda (sr) (declare (ignore sr)) (lambda (x) (+ (first x) (length (second x)))))
                      (+ in (length a)))
                    (tiny (in (a :type (array :max 1)) (b :type (array :max 1))) :output-range (-8 8)
                      :reference (lambda (sr) (declare (ignore sr))
                                   (lambda (x) (+ (first x) (length (second x)) (* 3 (length (third x))))))
                      (+ in (length a) (* 3 (length b))))
                    (three (in (a :type (array :max 4)) (b :type (array :max 4)) (c :type (array :max 2))) :output-range (-64 64)
                      :reference (lambda (sr) (declare (ignore sr))
                                   (lambda (x) (+ (first x) (length (second x)) (* 3 (length (third x))) (* 5 (length (fourth x))))))
                      (+ in (length a) (* 3 (length b)) (* 5 (length c)))))
    (prebuild-contracts '() :width-1 '(one-a tiny three))
    (loop for (ugen . lengths)
            in '((one-a ((4 1000 3)) ((3 1000 1)) ((1 1000 0)) ((0 1000 4)))
                 (tiny ((1 1000 0) (1 1000 0)) ((0 1000 1) (0 1000 1))
                       ((1 1000 0) (0 1000 1)))
                 (three ((4 1000 3) (4 1000 3) (2 1000 1)) ((3 1000 1) (3 1000 1) (1 1000 0))
                        ((1 1000 0) (1 1000 0) (0 1000 0)) ((0 1000 4) (0 1000 4) (0 1000 2))
                        ;; All different, then all different again.
                        ((4 1000 1) (3 1000 4) (2 1000 0))))
          do (let ((runs '()))
               (multiple-value-bind (failed passed)
                   (with-function (nami-engine/measure::run-synthdef (original lib &rest args)
                                    (push (loop for (k v) on (getf args :args) by #'cddr
                                                for (at key moved) in (getf args :events)
                                                do (is eq k key)
                                                collect (list (length v) at (length moved)))
                                          runs)
                                    (apply original lib args))
                     (run-check-7 ugen))
                 (is equal '() failed)
                 (is equal lengths (reverse runs) "~A" ugen)
                 (is equal lengths (mapcar #'lengths-in (with-text passed "contract 7 (" "bit-identical on 8192 samples"))
                     "~A" ugen))))
    ;; Checks 2 and 8: all the arrays at max, max - 1, 1 and 0, then lengths
    ;; drawn one by one, and in check 8 a move to the next draw's.
    (let* ((bounded (with-text (nth-value 1 (run-checks 'three '(nami-engine/measure::check-bounded))) "peak |y|"))
           (ranged (with-text (nth-value 1 (run-check-8 'three)) "contract 8 ("))
           (two (mapcar #'lengths-in bounded))
           (eight (mapcar #'lengths-in ranged)))
      (is = 32 (length two))
      (is equal '(((4) (4) (2)) ((3) (3) (1)) ((1) (1) (0)) ((0) (0) (0))) (subseq two 0 4))
      (loop for position from 0 for max in '(4 4 2)
            for drawn = (mapcar (lambda (run) (first (nth position run))) (subseq two 4))
            do (is equal (loop for n from 0 to max collect n) (sort (remove-duplicates drawn) #'<)))
      (true (find-if (lambda (run) (/= (first (first run)) (first (second run)))) two))
      (is equal two (mapcar (lambda (run) (mapcar (lambda (a) (list (first a))) run)) eight))
      (is equal (append (rest two) (list (first two)))
          (mapcar (lambda (run) (mapcar (lambda (a) (list (third a))) run)) eight))
      (dolist (run eight)
        (dolist (a run) (is = 48040 (second a)))))))

(define-test reference-short-arrays
  ;; References right at full length only: each fails at a shorter one, and
  ;; the message gives it.
  (with-test-ugens ((by-max (in (a :type (array :max 4)))
                      :reference (lambda (sr) (declare (ignore sr))
                                   (lambda (x) (* (first x) (loop for i below 4 sum (aref (second x) i)))))
                      (* in (loop for x across a sum x)))
                    ;; As BY-MAX, past the end as the ugen language reads it.
                    (by-max-clamped (in (a :type (array :max 4)))
                      :reference (lambda (sr) (declare (ignore sr))
                                   (lambda (x) (* (first x) (loop for i below 4 sum (element (second x) i)))))
                      (* in (loop for x across a sum x)))
                    (over-max (in (a :type (array :max 4)))
                      :reference (lambda (sr) (declare (ignore sr))
                                   (lambda (x) (/ (* (first x) (reduce #'+ (second x) :initial-value 0d0)) 4)))
                      (/ (* in (loop for x across a sum x)) (max 1 (length a))))
                    (right (in (a :type (array :max 4)))
                      :reference (lambda (sr) (declare (ignore sr))
                                   (lambda (x) (/ (* (first x) (reduce #'+ (second x) :initial-value 0d0))
                                                  (max 1 (length (second x))))))
                      (/ (* in (loop for x across a sum x)) (max 1 (length a))))
                    ;; A's length for B's: seen only when they differ.
                    (wrong-length (in (a :type (array :max 4)) (b :type (array :max 4)))
                      :reference (lambda (sr) (declare (ignore sr)) (lambda (x) (* (first x) (length (second x)))))
                      (+ (* in (length b)) (* 0 (aref a 0))))
                    ;; The shorter of the two, for B's: seen only while A is
                    ;; the shorter.
                    (shorter-length (in (a :type (array :max 4)) (b :type (array :max 4)))
                      :reference (lambda (sr) (declare (ignore sr))
                                   (lambda (x) (* (first x) (min (length (second x)) (length (third x))))))
                      (+ (* in (length b)) (* 0 (aref a 0))))
                    ;; Wrong for a full array that was shorter before.
                    (first-length (in (a :type (array :max 4)))
                      :reference (lambda (sr) (declare (ignore sr))
                                   (let ((n nil))
                                     (lambda (x) (unless n (setf n (length (second x)))) (* n (first x)))))
                      (* in (length a))))
    (prebuild-contracts '(right by-max) :width-1 '(by-max-clamped over-max wrong-length shorter-length first-length))
    (flet ((failures (ugen)
             ;; The lengths of the failing runs, and their descriptions.
             (let ((failed (run-check-7 ugen)))
               (check-only-fails failed 7)
               (values (mapcar #'lengths-in failed) failed))))
      (multiple-value-bind (lengths failed) (failures 'by-max)
        (is equal '(((4 1000 3)) ((3 1000 1)) ((1 1000 0)) ((0 1000 4))) lengths)
        (check-only-fails failed 7 "the reference failed at sample ")
        ;; At full length nothing is wrong: it fails at the change.
        (true (search "failed at sample 1000: " (first failed)) "~A" (first failed))
        (true (search "array input a: (nami-engine/measure::contract-array 3 0), length 3" (second failed))))
      ;; No other check sees it.
      (check-only-fails (run-generated-contract 'by-max) 7)
      (multiple-value-bind (lengths failed) (failures 'by-max-clamped)
        (is equal '(((4 1000 3)) ((3 1000 1)) ((1 1000 0))) lengths)
        (true (search "first differ at sample 1000: " (first failed)) "~A" (first failed))
        (true (search "first differ at sample 0: " (second failed)) "~A" (second failed)))
      (is equal '(((4 1000 3)) ((3 1000 1)) ((1 1000 0))) (failures 'over-max))
      (is equal '(((4 1000 1) (3 1000 4))) (failures 'wrong-length))
      (multiple-value-bind (lengths failed) (failures 'shorter-length)
        (is equal '(((4 1000 1) (3 1000 4))) lengths)
        (true (search "first differ at sample 1000: " (first failed)) "~A" (first failed)))
      (is equal '(((4 1000 3)) ((3 1000 1)) ((1 1000 0)) ((0 1000 4))) (failures 'first-length)))
    (multiple-value-bind (failed passed) (run-generated-contract 'right)
      (is equal '() failed)
      (is = 4 (length (with-text passed "contract 7 (" "bit-identical on 8192 samples"))))))

(define-test bounded-empty-array
  (with-test-ugens ((mean (in (a :type (array :max 4))) (/ (* in (mix (channels a))) (length a)))
                    ;; Loud at two elements, a length between the usual ones.
                    (loud-at-two (in (a :type (array :max 4))) (select (= (length a) 2) (* 1d9 in) in)))
    (prebuild-contracts '(mean) :width-1 '(loud-at-two))
    (let ((failed (run-generated-contract 'mean)))
      (check-only-fails failed 2 "peak |y| = " "; array input a: (nami-engine/measure::contract-array 0 0), length 0")
      (true (every (lambda (d) (equal '((0)) (lengths-in d))) failed)))
    (let ((failed (run-checks 'loud-at-two '(nami-engine/measure::check-bounded))))
      (check-only-fails failed 2 "length 2"))))

;;; Check 7: the compiled output is the :reference's, bit for bit.

(defun off-by-an-ulp (y)
  "The double after Y, away from zero."
  (let ((bits (1+ (nami::double-bits y))))
    (sb-kernel:make-double-float (let ((high (ash bits -32))) (if (logbitp 31 high) (- high (ash 1 32)) high))
                                 (ldb (byte 32 0) bits))))

(defun faulty-reference (outputs channel samples)
  "A :REFERENCE whose closure returns what the function OUTPUTS returns for the
inputs, a number or a list, but in CHANNEL one ulp off at each sample index for
which SAMPLES, a function, returns true."
  (lambda (sample-rate)
    (declare (ignore sample-rate))
    (let ((i -1))
      (lambda (inputs)
        (incf i)
        (let ((y (funcall outputs inputs)))
          (cond ((not (funcall samples i)) y)
                ((listp y) (loop for v in y for c from 0
                                 collect (if (= c channel) (off-by-an-ulp v) v)))
                (t (off-by-an-ulp y))))))))

(defun reads-back-p (description)
  "True when the two values a check 7 failure prints have the bits it prints."
  (let ((values (subseq description (search " at sample " description :from-end t))))
    (flet ((agrees (prefix)
             (let ((hex (search "(#x" values :start2 (search prefix values))))
               (= (nami::double-bits (read-after prefix values))
                  (parse-integer values :start (+ hex 3) :end (+ hex 19) :radix 16)))))
      (and (agrees ": compiled ") (agrees ", reference ")))))

(define-test reference-off-by-one-sample
  (with-test-ugens ((off-2000 (in) :reference (faulty-reference (lambda (inputs) (* 0.5d0 (first inputs))) 0 (lambda (i) (= i 2000)))
                      (* 0.5d0 in)))
    (let ((failed (run-generated-contract 'off-2000)))
      (check-only-fails failed 7 "white-noise (seed 1)" "compiled and reference first differ at sample 2000: compiled ")
      (is = 1 (length failed))
      (let* ((d (first failed))
             (x (* 0.5d0 (aref (white-noise 8192 :seed 1) 2000))))
        (is = x (read-after "sample 2000: compiled " d))
        (is = (off-by-an-ulp x) (read-after ", reference " d))
        (true (reads-back-p d))))))

(define-test reference-mid-block
  ;; Review Focus 1: the reference sees the moved value from sample 1000,
  ;; offset 40 of a block, on. One that moves at the block's start, 960, or
  ;; one sample to either side, fails there.
  (with-test-ugens ((gain (in (g :range (0 4) :default 1/3))
                      :reference (lambda (sr) (declare (ignore sr))
                                   (lambda (inputs) (* (second inputs) (first inputs))))
                      (* g in)))
    (multiple-value-bind (failed passed) (run-generated-contract 'gain)
      (is equal '() failed)
      (is = 1 (length (with-text passed "contract 7 (reference) gain: white-noise (seed 1), default params, moved at sample 1000 to (:g 1.0):"
                        "bit-identical on 8192 samples"))))
    (dolist (at '(960 999 1001 1024))
      (with-function (nami-engine/measure::reference-input-readers (original ugen widths noise event-at)
                       (declare (ignore event-at))
                       (funcall original ugen widths noise at))
        (check-only-fails (run-check-7 'gain) 7
                          (format nil "first differ at sample ~D:" (min at 1000)))))))

(define-test reference-faults-found
  ;; One ulp, in one channel only: the last, a middle one; and only after the
  ;; parameters move, or only on the last sample. No other check sees it: the
  ;; whole contract of one of them shows that.
  (with-test-ugens ((four-last (in) :reference (faulty-reference (lambda (x) (loop for g from 1 to 4 collect (* g (first x)))) 3 (constantly t))
                      (list in (* 2 in) (* 3 in) (* 4 in)))
                    (four-middle (in) :reference (faulty-reference (lambda (x) (loop for g from 1 to 4 collect (* g (first x)))) 1 (constantly t))
                      (list in (* 2 in) (* 3 in) (* 4 in)))
                    (four-end (in) :reference (faulty-reference (lambda (x) (loop for g from 1 to 4 collect (* g (first x)))) 2 (lambda (i) (= i 8191)))
                      (list in (* 2 in) (* 3 in) (* 4 in)))
                    ;; Wrong for any value of G but the default.
                    (moved (in (g :range (0 4) :default 2)) :reference (lambda (sr) (declare (ignore sr)) (lambda (x) (* 2 (first x))))
                      (* g in))
                    ;; As MOVED, for the last channel of a wide parameter.
                    (moved-wide (in (g :range (0 4) :default 2 :expand nil :width 3))
                      :reference (lambda (sr) (declare (ignore sr))
                                   (lambda (x) (destructuring-bind (in (a b c)) x (declare (ignore c)) (* in (+ a b 2)))))
                      (* in (+ (chan g 0) (chan g 1) (chan g 2)))))
    (prebuild-contracts '(four-end) :width-1 '(four-last four-middle moved moved-wide))
    (loop for (ugen channel sample) in '((four-last "output channel 3:" 0) (four-middle "output channel 1:" 0)
                                         (four-end "output channel 2:" 8191) (moved "" 1000) (moved-wide "" 1000))
          do (let ((failed (if (eq ugen 'four-end) (run-generated-contract ugen) (run-check-7 ugen))))
               (check-only-fails failed 7 channel (format nil "first differ at sample ~D:" sample))
               (is = 1 (length failed) "~A: ~S" ugen failed)
               (true (every #'reads-back-p failed) "~A: ~S" ugen failed)))))

(defvar *seen* '() "The input lists a :REFERENCE was given, the last first.")

(define-test reference-input-shapes
  ;; S5: a number for an input one channel wide, whatever gave the width; a list
  ;; for a wider one, audio or parameter; the arrays; in declaration order.
  (let ((*seen* '()))
    (with-test-ugens ((shapes ((x :expand nil :width 2) (g :range (0 9) :default 1 :expand nil :width 3) in
                               (one :expand nil :width 1) (any :expand nil) (a :type (array :max 3)) (h :range (0 4) :default 2))
                        :reference (lambda (sr)
                                     (assert (eql sr 48000))
                                     (lambda (inputs)
                                       (push inputs *seen*)
                                       (destructuring-bind ((x0 x1) (g0 g1 g2) in one (any0 any1) a h) inputs
                                         (list (+ (* x0 g0) (* x1 g2) (* in h)) (+ (* one g1) (- any0 any1) (element a 2))))))
                        (list (+ (* (chan x 0) (chan g 0)) (* (chan x 1) (chan g 2)) (* in h))
                              (+ (* one (chan g 1)) (- (chan any 0) (chan any 1)) (aref a 2)))))
      (multiple-value-bind (failed passed) (run-check-7 'shapes '(:any 2))
        (is equal '() failed)
        ;; Two output channels, at array lengths 3, 2, 1 and 0.
        (is = 8 (length (with-text passed "contract 7 (" "white-noise (seeds 1 2 3 4 5 6 by input channel)"
                          "bit-identical on 8192 samples"))))
      (is = (* 4 8192) (length *seen*))
      ;; The array the closure sees is the current elements, and no others.
      (is equalp (loop for n in '(3 2 2 1 1 0 0 3) collect (nami-engine/measure::contract-array n))
          (loop for run from 3 downto 0
                collect (sixth (nth (+ (* run 8192) (- 8191 999)) *seen*))
                collect (sixth (nth (+ (* run 8192) (- 8191 1000)) *seen*))))
      (setf *seen* (last *seen* 8192))  ; the first run
      (let ((noise (loop for s from 1 to 6 collect (aref (white-noise 1000 :seed s) 999))))
        (is equalp (list (subseq noise 0 2) '(1d0 1d0 1d0) (nth 2 noise) (nth 3 noise) (subseq noise 4)
                         (nami-engine/measure::contract-array 3) 2d0)
            (nth (- 8191 999) *seen*))
        (is equalp (list (loop for c below 3 collect (* 9d0 (+ 0.25d0 (* 0.5d0 (/ c 3))))) 1d0)
            (let ((x (nth (- 8191 1000) *seen*))) (list (second x) (seventh x))))))))

(define-test reference-failures-named
  ;; NaN and infinity fail, on either side or both; a :reference that signals
  ;; an error, or returns something else, fails too. None ends the test.
  (with-test-ugens ((nan-both (in) :reference (lambda (sr) (declare (ignore sr)) (lambda (x) (/ (- (first x) (first x)) 0d0)))
                      (/ (- in in) (- in in)))
                    (nan-ref (in) :reference (lambda (sr) (declare (ignore sr))
                                               (let ((i -1)) (lambda (x) (if (= (incf i) 70) (/ (- (first x) (first x)) 0d0) (first x)))))
                      in)
                    (inf-pair (in) :reference (lambda (sr) (declare (ignore sr)) (lambda (x) (list (first x) (/ 1d0 (- (first x) (first x))))))
                      (list in in))
                    (signals (in) :reference (lambda (sr) (declare (ignore sr))
                                               (let ((i -1)) (lambda (x) (if (= (incf i) 70) (error "no more") (first x)))))
                      in)
                    (no-closure (in) :reference (lambda () nil) in)
                    (short-list (in) :reference (lambda (sr) (declare (ignore sr)) (lambda (x) (list (first x) (first x))))
                      (list in in in))
                    (one-for-two (in) :reference (lambda (sr) (declare (ignore sr)) #'first) (list in in))
                    (nothing (in) :reference (lambda (sr) (declare (ignore sr)) (constantly nil)) in)
                    ;; Exact values of other number types, and a list of one.
                    (integers (in) :reference (lambda (sr) (declare (ignore sr)) (constantly '(3 1/2 0.25f0)))
                      (list (+ 3 (* 0 (abs in))) (+ 1/2 (* 0 (abs in))) (+ 1/4 (* 0 (abs in)))))
                    (one-list (in) :reference (lambda (sr) (declare (ignore sr)) (lambda (x) (list (first x)))) in)
                    (minus-zero (in) :reference (lambda (sr) (declare (ignore sr)) (constantly -0d0))
                      (* -1 (* 0 (abs in))))
                    ;; -0.0 where IN is negative, until G moves off 0.
                    (closed (in (g :range (0 1) :default 0)) :reference (lambda (sr) (declare (ignore sr)) (lambda (x) (* (second x) (first x))))
                      (* g in)))
    (prebuild-contracts '(signals)
                        :width-1 '(nan-both nan-ref inf-pair no-closure short-list one-for-two nothing
                                   integers one-list minus-zero closed))
    (progn
      (loop for (ugen count . parts)
              in '((nan-both 1 "non-finite output at sample 0: compiled NaN (#x" "reference NaN (#x")
                   (nan-ref 1 "non-finite output at sample 70: compiled " "reference NaN (#x")
                   (inf-pair 1 "output channel 1:" "non-finite output at sample 0: compiled " "reference +inf (#x7FF0000000000000)")
                   (signals 1 "the reference failed at sample 70: no more")
                   (no-closure 1 "the reference failed at sample 0: ")
                   (short-list 3 "the reference failed at sample 0: it returned (" "not a list of 3 numbers")
                   (one-for-two 2 "it returned 0.40584366631770097d0, not a list of 2 numbers")
                   (nothing 1 "it returned NIL, not a number")
                   (integers 0) (one-list 0)
                   ;; OUT adds to a silent bus: -0.0 comes out as 0.0.
                   (minus-zero 0) (closed 0))
            do (let ((failed (run-check-7 ugen)))
                 (is = count (length failed) "~A: ~S" ugen failed)
                 (is = count (length (apply #'with-text failed parts)) "~A: ~S" ugen failed)))
      ;; In a whole contract, check 8 still ran, and Lisp's traps are back.
      (multiple-value-bind (failed passed skips) (run-generated-contract 'signals)
        (declare (ignore passed))
        (check-only-fails failed 7 "the reference failed at sample 70: no more")
        (true (with-text skips "contract 8 (" "no :output-range")))
      (true (nami-engine/measure-tests::lisp-traps-division-by-zero-p)))))

(define-test reference-subnormal
  ;; Compiled code flushes subnormal numbers to zero, as in the engine; Lisp
  ;; does not. The two differ, so the check fails; it says why only when the
  ;; compiled code run without flushing matches the reference.
  (with-test-ugens (;; Right, and decays into the subnormal numbers.
                    (decays ((r :range (0 1) :default 0.9d0))
                      :reference (lambda (sr) (declare (ignore sr))
                                   (let ((z 1d0)) (lambda (x) (prog1 z (setf z (* z (first x)))))))
                      (state (z 1))
                      (let ((y z)) (setf z (* z r)) y))
                    ;; Only the state is subnormal, never the output.
                    (small-state ((r :range (0 1) :default 0.9d0))
                      :reference (lambda (sr) (declare (ignore sr))
                                   (let ((z 1d-290) (n 0))
                                     (lambda (x)
                                       (prog1 (if (< n 500) (+ 1 (* 1d300 z)) 1)
                                         (incf n)
                                         (setf z (* z (first x)))))))
                      (state (z 1d-290) (n 0))
                      (let ((y (select (< n 500) (+ 1 (* 1d300 z)) 1)))
                        (setf n (+ n 1))
                        (setf z (* z r))
                        y))
                    ;; Wrong; that the reference is subnormal is not why.
                    (wrong (in) :reference (lambda (sr) (declare (ignore sr)) (constantly 1d-310)) in)
                    ;; Right but for one ulp at the last sample.
                    (nearly ((r :range (0 1) :default 0.9d0))
                      :reference (faulty-reference (let ((z 1d0)) (lambda (x) (prog1 z (setf z (* z (first x)))))) 0 (lambda (i) (= i 8191)))
                      (state (z 1))
                      (let ((y z)) (setf z (* z r)) y))
                    ;; One channel right, one wrong: each says its own.
                    (half ((r :range (0 1) :default 0.9d0))
                      :reference (lambda (sr) (declare (ignore sr))
                                   (let ((z 1d0)) (lambda (x) (prog1 (list 1d-310 z) (setf z (* z (first x)))))))
                      (state (z 1))
                      (let ((y z)) (setf z (* z r)) (list 1 y))))
    (prebuild-contracts '() :width-1 '(decays small-state wrong nearly half))
    (let ((why "the compiled code matches the reference when run without flushing subnormal numbers to zero"))
      (let ((d (first (run-check-7 'decays))))
        (true (search why d))
        (true (search "compiled 0.0d0" d))
        (true (reads-back-p d)))
      (let* ((d (first (run-check-7 'small-state))) (values (subseq d (search " at sample " d :from-end t))))
        (true (search why d) "~A" d)
        (is = 1 (read-after ": compiled " values))
        (true (< 1 (read-after ", reference " values))))
      (dolist (ugen '(wrong nearly))
        (let ((failed (run-check-7 ugen)))
          (is = 1 (length failed))
          (false (with-text failed why) "~A" failed)))
      (let ((failed (run-check-7 'half)))
        (is = 2 (length failed))
        (is = 1 (length (with-text failed "output channel 1:" why)))
        (is = 1 (length (with-text failed why)))))))

(define-test reference-distinct-inputs
  ;; Two mono inputs have noise of their own, in every check that uses noise:
  ;; their difference is not silent, and one read for the other shows.
  (with-test-ugens ((diff (a b) :output-range (-1 1) :reference (lambda (sr) (declare (ignore sr)) (constantly 0d0))
                      (* 3 (- a b)))
                    (takes-a (a b) :reference (lambda (sr) (declare (ignore sr)) #'second) (+ a (* 0 b)))
                    (loud-mono (a b (g :range (0 1) :default 0)) (+ a (* 1d8 (- b a)))))
    (prebuild-contracts '(diff loud-mono) :width-1 '(takes-a))
    (let ((failed (run-generated-contract 'diff)))
      (is = 1 (length (with-text failed "contract 7 (" "white-noise (seeds 1 2 by input channel)" "first differ at sample 0")))
      (is = 32 (length (with-text failed "contract 8 (" "white-noise (seeds 1 2 by input channel)")))
      (is = 33 (length failed)))
    (check-only-fails (run-check-7 'takes-a) 7 "first differ at sample 0")
    (multiple-value-bind (failed passed) (run-generated-contract 'loud-mono)
      (is = 32 (length (with-text failed "contract 2 (" "input white-noise (seeds 1 2 by input channel), params")))
      (is = 14 (length (with-text passed "contract 2 (" "parameter :g = " ", white-noise (seeds 1 2 by input channel): ")))
      (dolist (check '(3 6))
        (is = 1 (length (with-text passed (format nil "contract ~D (" check) "white-noise (seeds 1 2 by input channel)"))))
      (is = 1 (length (with-text passed "contract 5 (" "width 3, lane 1," "white-noise (seeds 2 6 by input channel)"))))))

(define-test reference-distinct-moves
  ;; Parameters alike in range and default move to values of their own in check
  ;; 7, so that one read for another shows.
  (with-test-ugens ((follower (in (atk :range (0 1) :default 0.1d0) (rel :range (0 1) :default 0.1d0))
                      :reference (lambda (sr) (declare (ignore sr))
                                   (let ((z 0d0))
                                     (lambda (x) (destructuring-bind (i a r) x
                                                   (setf z (+ z (* (if (> i z) r a) (- i z))))))))
                      (state (z 0))
                      (setf z (+ z (* (select (> in z) atk rel) (- in z))))
                      z)
                    (three-12 (in (a :range (0 1) :default 0) (b :range (0 1) :default 0) (c :range (0 1) :default 0))
                      :reference (lambda (sr) (declare (ignore sr)) (lambda (x) (destructuring-bind (i a b c) x (+ i (* 2 b) (* 3 a) (* 5 c)))))
                      (+ in (* 2 a) (* 3 b) (* 5 c)))
                    (three-23 (in (a :range (0 1) :default 0) (b :range (0 1) :default 0) (c :range (0 1) :default 0))
                      :reference (lambda (sr) (declare (ignore sr)) (lambda (x) (destructuring-bind (i a b c) x (+ i (* 2 a) (* 3 c) (* 5 b)))))
                      (+ in (* 2 a) (* 3 b) (* 5 c)))
                    (three-13 (in (a :range (0 1) :default 0) (b :range (0 1) :default 0) (c :range (0 1) :default 0))
                      :reference (lambda (sr) (declare (ignore sr)) (lambda (x) (destructuring-bind (i a b c) x (+ i (* 2 c) (* 3 b) (* 5 a)))))
                      (+ in (* 2 a) (* 3 b) (* 5 c)))
                    ;; Right, with two parameters alike.
                    (alike (in (a :range (0 1) :default 0) (b :range (0 1) :default 0))
                      :reference (lambda (sr) (declare (ignore sr)) (lambda (x) (destructuring-bind (i a b) x (+ i (* 2 a) (* 3 b)))))
                      (+ in (* 2 a) (* 3 b)))
                    (many (in (p :range (0 1) :default 1/2 :expand nil :width 9) (q :range (0 1) :default 3/8 :expand nil :width 9)
                              (one :range (2 2) :default 2) (two :range (2 2) :default 2))
                      (+ in (mix p) (mix q) one two)))
    (prebuild-contracts '() :width-1 '(follower three-12 three-23 three-13 alike))
    (dolist (ugen '(follower three-12 three-23 three-13))
      (let ((failed (run-check-7 ugen)))
        (check-only-fails failed 7 "first differ at sample 1000:")
        (is = 1 (length failed))))
    (multiple-value-bind (failed passed) (run-check-7 'alike)
      (is equal '() failed)
      (is = 1 (length (with-text passed "contract 7 (" "bit-identical on 8192 samples"))))
    ;; The message gives the values used.
    (true (with-text (run-check-7 'three-12) "moved at sample 1000 to (:a 0.25 :b 0.5 :c 0.75)"))
    ;; Any number of them: distinct, in the range, and not the default.
    (let ((moves (nami-engine/measure::distinct-event-params 'many nil)))
      (is = 20 (length moves))
      (is = 18 (length (remove-duplicates (subseq (mapcar #'second moves) 0 18))))
      (true (every (lambda (m) (<= 0 (second m) 1)) (subseq moves 0 18)))
      (false (find 0.5d0 (subseq moves 0 9) :key #'second))
      (false (find 0.375d0 (subseq moves 9 18) :key #'second))
      ;; A range of one value leaves nothing to choose.
      (is equal '(2d0 2d0) (mapcar #'second (subseq moves 18))))
    ;; Checks 3 and 6 keep the moves they had.
    (is equal '((:a 0.25d0) (:b 0.25d0) (:c 0.25d0)) (nami-engine/measure::event-params 'three-12 nil))
    (multiple-value-bind (failed passed) (run-checks 'three-12 '(nami-engine/measure::check-block-size))
      (is equal '() failed)
      (true (with-text passed "contract 3 (" "to (:a 0.25 :b 0.25 :c 0.25)")))))

(define-test reference-says-little
  ;; A pass on an output that is silent, or constant once the parameters have
  ;; moved, is noted, by channel; one that varies to the end is not.
  (with-test-ugens ((quiet-pair (in (g :range (0 1) :default 0.1d0))
                      :reference (lambda (sr) (declare (ignore sr)) (lambda (x) (list (first x) 0 (second x))))
                      (list in (* 0 in) g))
                    ;; The last sample is the only other one.
                    (last-moves (in) :reference (lambda (sr) (declare (ignore sr)) (let ((i -1)) (lambda (x) (declare (ignore x)) (if (= (incf i) 8191) 2 1))))
                      (state (n 0))
                      (let ((y (select (= n 8191) 2d0 1d0))) (setf n (+ n 1)) (+ y (* 0 in)))))
    (multiple-value-bind (failed passed skips printed) (run-check-7 'quiet-pair)
      (declare (ignore skips))
      (is equal '() failed)
      (is = 3 (length (with-text passed "bit-identical on 8192 samples")))
      (is = 5 (length passed))
      (dolist (text '("contract 7 (reference) quiet-pair: output channel 1: the compared output is 0.0 at every sample"
                      "contract 7 (reference) quiet-pair: output channel 2: the compared output is 0.25d0 at every sample from sample 1000 on"))
        (is = 1 (length (with-text passed text)))
        (true (search text printed))))
    (is = 1 (length (nth-value 1 (run-check-7 'last-moves))))))

;;; Check 8: every output sample is in the :output-range.

(define-test output-range-escape
  (with-test-ugens (;; 1.0000001 for G above 1/2.
                    (over (in (g :range (0 1) :default 0)) :output-range (-1 1)
                      (select (> g 0.5d0) 1.0000001d0 (* 0.5d0 in)))
                    (under (in) :output-range (-1/2 2) in)
                    (nan-out (in) :output-range (-1 1) (/ (- in in) (- in in)))
                    (inf-out (in) :output-range (-1 1) (/ 1d0 (- in in)))
                    ;; One ulp out, on either side; and just on the bounds.
                    (ulp-over (in) :output-range (-1 1) (+ 1.0000000000000002d0 (* 0 in)))
                    (ulp-under (in) :output-range (-1 1) (- -1.0000000000000002d0 (* 0 in)))
                    (at-bounds (in) :output-range (-1 1) (select (> in 0) 1d0 -1d0)))
    (prebuild-contracts '(over) :width-1 '(under nan-out inf-out ulp-over ulp-under at-bounds))
    (multiple-value-bind (failed passed) (run-generated-contract 'over)
      (check-only-fails failed 8 "white-noise (seed 1)" "params (:g " "moved at sample 48040 to (:g " "seed 1:"
                        " is 1.0000001d0, not in the :output-range (-1.0d0 1.0d0)")
      (is = 32 (+ (length failed) (length (with-text passed "contract 8 (" "every sample is in the :output-range"))))
      ;; Each names the first sample outside, from its own draw or the next.
      (dolist (d failed)
        (is eql (if (> (getf (read-after "params " d) :g) 0.5d0) 0 48040) (number-after ": sample " d) "~A" d))
      ;; Both kinds occurred, and draws that stay inside.
      (true (with-text failed ": sample 0 is"))
      (true (with-text failed ": sample 48040 is"))
      (true (< (length failed) 32)))
    (dolist (run '((ulp-over ": sample 0 is 1.0000000000000002d0, not in") (ulp-under ": sample 0 is -1.0000000000000002d0, not in")))
      (is = 32 (length (with-text (run-check-8 (first run)) "contract 8 (" (second run)))))
    (is = 32 (length (with-text (nth-value 1 (run-check-8 'at-bounds)) "every sample is in the :output-range")))
    (let* ((failed (run-check-8 'under))
           (noise (white-noise 8192 :seed 1))
           (i (position-if (lambda (x) (< x -0.5d0)) noise)))
      (check-only-fails failed 8 (format nil "sample ~D is ~S, not in the :output-range (-0.5d0 2.0d0)" i (aref noise i))))
    (loop for (ugen text) in '((nan-out ": sample 0 is NaN, not in") (inf-out ": sample 0 is +inf, not in"))
          do (is = 32 (length (with-text (run-check-8 ugen) "contract 8 (" text))))))

(define-test output-range-faults-found
  ;; Outside in one channel only, the last or a middle one; and only on the
  ;; last sample, or only once the parameters have moved.
  (with-test-ugens ((wide-last (in) :output-range (-1 1) (list in in in (* 1.5d0 in)))
                    (wide-middle (in) :output-range (-1 1) (list in (* 1.5d0 in) in in))
                    (at-the-end (in) :output-range (-1 1)
                      (state (n 0))
                      (let ((y (select (= n 56231) 1.5d0 in)))
                        (setf n (+ n 1))
                        (list in y in)))
                    (on-a-move (in (g :range (0 1) :default 0)) :output-range (-1 1)
                      (state (last -1))
                      (let ((y (select (< last 0) in (select (= last g) in 1.5d0))))
                        (setf last g)
                        y)))
    (prebuild-contracts '(at-the-end) :width-1 '(wide-last wide-middle on-a-move))
    (is = 56232 nami-engine/measure::+range-frames+)
    (loop for (ugen . parts) in '((wide-last "output channel 3: ") (wide-middle "output channel 1: ")
                                  (at-the-end "output channel 1: " ": sample 56231 is 1.5d0")
                                  (on-a-move ": sample 48040 is 1.5d0"))
          do (let ((failed (if (eq ugen 'at-the-end) (run-generated-contract ugen) (run-check-8 ugen))))
               (apply #'check-only-fails failed 8 parts)
               (is = 32 (length failed) "~A: ~S" ugen failed)))))

(define-test contract-7-8-messages-reproduce
  ;; The seeds, parameters and moves in the messages give, on the width-1
  ;; wrapper, the values the messages report.
  (with-test-ugens ((shown (a (x :expand nil :width 2) (h :range (0 1) :default 1/3) (g :range (0 9) :default 1 :expand nil :width 2))
                      :output-range (-4 4)
                      :reference (faulty-reference
                                  (lambda (inputs)
                                    (destructuring-bind (a (x0 x1) h (g0 g1)) inputs
                                      (list (+ (* a g0) x0) (+ (* h g1) x1))))
                                  1 (lambda (i) (>= i 3000)))
                      (list (+ (* a (chan g 0)) (chan x 0)) (+ (* h (chan g 1)) (chan x 1)))))
    (let ((failed (run-checks 'shown '(nami-engine/measure::check-reference nami-engine/measure::check-output-range)))
          (lib (open-synthdef-library (nth-value 1 (nami:ugen-test-synthdef 'shown :block-size 64))
                                      :sample-rate 48000 :block-size 64)))
      (is = 1 (length (with-text failed "contract 7 (" "output channel 1:" "first differ at sample 3000")))
      (true (with-text failed "contract 8 (" "output channel 0:"))
      (true (with-text failed "contract 8 (" "output channel 1:"))
      (is = (length failed) (+ 1 (length (with-text failed "contract 8 ("))))
      (unwind-protect
           (dolist (d failed)
             (let* ((seven (search "contract 7 (" d))
                    (channel (read-after "output channel " (remove #\: d)))
                    (seeds (let ((start (+ (search "(seeds " d) 7)))
                             (read-from-string (format nil "(~A)" (subseq d start (search " by input channel" d))))))
                    (at (number-after "moved at sample " d))
                    (frames (if seven 8192 56232))
                    (outs (run-synthdef lib :frames frames
                                            :args (unless seven (read-after ", params " d))
                                            :events (loop for (k v) on (read-after (format nil "moved at sample ~D to " at) d) by #'cddr
                                                          collect (list at k v))
                                            :inputs (loop for s in seeds collect (white-noise frames :seed s))))
                    (prefix (if seven "differ at sample " ": sample "))
                    (sample (read-after prefix (remove #\: d :start (+ (search prefix d) (length prefix)))))
                    (value (read-after (format nil (if seven "sample ~D: compiled " "sample ~D is ") sample) d)))
               (is equal '(1 2 3) seeds)
               (is = value (aref (nth channel outs) sample) "~A" d)))
        (close-synthdef-library lib)))))

(define-test library-references
  ;; Each library ugen with a :reference or an :output-range runs the check for
  ;; it and passes; the others skip it with a reason.
  (let ((referenced '(saw sin-osc pulse lf-saw lf-pulse lpf hpf bpf onepole db->amp amp->db delay-n delay-l delay-c))
        (ranged '(saw sin-osc pulse lf-saw lf-pulse white-noise rand-bipolar dust lf-noise0 lf-noise1))
        (neither '(rand-uniform irand)))
    (dolist (ugen (union referenced (union ranged neither)))
      ;; The other checks of each run in its own contract test.
      (multiple-value-bind (failed passed skips)
          (run-checks ugen '(nami-engine/measure::check-reference nami-engine/measure::check-output-range))
        (is equal '() failed)
        (is eq (and (member ugen referenced) t) (and (getf (nami:ugen-metadata ugen) :reference) t) "~A" ugen)
        (is eq (and (member ugen ranged) t) (and (getf (nami:ugen-metadata ugen) :output-range) t) "~A" ugen)
        (is = (if (member ugen referenced) 1 0)
            (length (with-text passed "contract 7 (" "bit-identical on 8192 samples")) "~A" ugen)
        (is = (if (member ugen ranged) 32 0)
            (length (with-text passed "contract 8 (" "every sample is in the :output-range")) "~A" ugen)
        (is eq (not (member ugen referenced)) (and (with-text skips "contract 7 (reference)" "no :reference") t) "~A" ugen)
        (is eq (not (member ugen ranged)) (and (with-text skips "contract 8 (output range)" "no :output-range") t) "~A" ugen)))
    ;; No ugen of the library is missing from the lists.
    (loop for ugen being the hash-values of nami::*ugens*
          for name = (nami::ugen-name ugen)
          when (and (eq (symbol-package name) (find-package '#:nami))
                    (or (nami::ugen-reference ugen) (nami::ugen-output-range ugen)))
            do (true (member name (append referenced ranged) :test #'string=) "~A is not in this test" name))))

(defun call-with-emitter-mutant (mutate fn)
  "Calls FN with every SIMD arithmetic expression passed through MUTATE, a
function of the operator, the operand expressions, the lanes and the
expression that returns an expression; in a synthdef cache of its own."
  (let ((cache (merge-pathnames (format nil "build/test-lisp-synthdefs-~D-channel-mutant/"
                                        (cffi:foreign-funcall "getpid" :int))
                                (nami:repository-root))))
    (unwind-protect
         (let ((nami:*synthdef-cache-directory* cache))
           (with-function (nami::node-expression (original op args &key lanes)
                            (let ((expression (funcall original op args :lanes lanes)))
                              (if lanes (funcall mutate op args lanes expression) expression)))
             (funcall fn)))
      (uiop:delete-directory-tree cache :validate t :if-does-not-exist :ignore))))

(define-test contract-multichannel-simd
  (with-test-ugens (;; State makes the vector lanes channels, not samples.
                    (quad ((x :expand nil :width 4)) (fb (y) (+ x (* 0.7d0 y))))
                    (quad-sum ((x :expand nil :width 4)) (mix (fb (y) (+ x (* 0.7d0 y)))))
                    (tri (in (g :range (0 1) :default 1/2)) (* g (+ in (list 0.1d0 0.2d0 0.3d0)))))
    ;; One ulp in the last vector lane of the sums: the last channel only.
    (call-with-emitter-mutant
     (lambda (op args lanes expression)
       (declare (ignore args))
       (if (and (eq op :+) (= lanes 4))
           (format nil "(~A * #simd[4]f64{1, 1, 1, 1.0000000000000002})" expression)
           expression))
     (lambda ()
       (prebuild-contracts '(quad quad-sum))
       (let ((failed (run-generated-contract 'quad)))
         (check-only-fails failed 5 "output channel 3:" "SIMD and scalar first differ at sample")
         (is = 1 (length failed)))
       (check-only-fails (run-generated-contract 'quad-sum) 5 "SIMD and scalar first differ at sample")))
    ;; The last lane reads the lane before it: seen only because the channels
    ;; of an input carry different signals.
    (call-with-emitter-mutant
     (lambda (op args lanes expression)
       (declare (ignore args))
       (if (and (eq op :+) (= lanes 4))
           (format nil "intrinsics.simd_shuffle(~A, ~:*~A, 0, 1, 2, 2)" expression)
           expression))
     (lambda ()
       (let ((failed (run-generated-contract 'quad)))
         (check-only-fails failed 5 "output channel 3:" "SIMD and scalar first differ at sample")
         (is = 1 (length failed)))))
    ;; Every one of W x k channels is compared, with the scalar build and with
    ;; the width-1 run.
    (prebuild-contracts '(tri))
    (multiple-value-bind (failed passed) (run-generated-contract 'tri)
      (is equal '() failed)
      (loop for width in '(2 3 4)
            do (dotimes (lane width)
                 (dotimes (c 3)
                   (is = 1 (length (with-text passed "contract 5 ("
                                     (format nil "width ~D, lane ~D, output channel ~D:" width lane c)
                                     "SIMD and scalar are bit-identical"
                                     "bit-identical to a width-1 run")))))))
    ;; A fault in the last channel of the last lane, the same in both builds:
    ;; only the comparison with the width-1 run sees it.
    (with-function (nami-engine/measure::run-outputs (original &rest args)
                     (let ((outs (apply original args)))
                       (when (> (length outs) 3)
                         (incf (aref (first (last outs)) 17) 1d-9))
                       outs))
      (let ((failed (run-generated-contract 'tri)))
        (check-only-fails failed 5 "output channel 2:" "SIMD and scalar are bit-identical"
                          "first differs from a width-1 run at sample 17 ")
        (is = 3 (length failed))
        (loop for width in '(2 3 4)
              do (is = 1 (length (with-text failed (format nil "width ~D, lane ~D," width (1- width))))))))))

(define-test contract-output-count-checked
  ;; A wrapper that gives fewer channels than the ugen has is an error, not a
  ;; comparison of the channels there are.
  (with-test-ugens ((pair-out (in) (list in (* 0.5d0 in))))
    (with-function (nami-engine/measure::output-channels (original &rest args)
                     (1+ (apply original args)))
      (is equal '("the test did not finish") (run-generated-contract 'pair-out)))))

(define-test contract-multichannel-random
  ;; A random ugen with several output channels: SIMD vs scalar on all W x k,
  ;; and no lane-vs-width-1 comparison, so the width-1 build is compared too.
  (with-test-ugens ((noise-pair (in) (list (* in (white-noise)) (white-noise))))
    (multiple-value-bind (failed passed skips) (run-generated-contract 'noise-pair)
      (is equal '() failed)
      (is = (* 2 (+ 1 2 3 4)) (length (with-text passed "contract 5 (" "SIMD and scalar are bit-identical"
                                      "not compared with a width-1 run")))
      (is = 1 (length (with-text skips "contract 5 (" "draws random numbers"))))))

(define-test contract-multichannel-determinism
  (with-test-ugens ((drift-out ((x :expand nil :width 4))
                      (list (chan x 0) (chan x 1) (chan x 2) (* (chan x 3) (white-noise))))
                    (drift-in ((x :expand nil :width 4))
                      (+ (chan x 0) (chan x 1) (chan x 2) (* (chan x 3) (white-noise)))))
    (prebuild-contracts '(drift-out drift-in))
    ;; Each run of the block-64 wrapper gets a seed of its own, so that two
    ;; runs differ where the output is random; checks 3 and 5 see it too.
    (let ((seed 0))
      (with-function (nami-engine/measure::run-synthdef (original lib &rest args)
                       (apply original lib :seed (incf seed) args))
        (flet ((check-6 (ugen)
                 (remove-if-not (lambda (d) (search "contract 6 (" d)) (run-generated-contract ugen))))
          (let ((failed (check-6 'drift-out)))
            (check-only-fails failed 6 "output channel 3:" "first differ at sample")
            (is = 1 (length failed)))
          (check-only-fails (check-6 'drift-in) 6 "first differ at sample"))))))

;;; Literal inputs (DEFUGEN's :one-of): every check runs for each value of each
;;; one, the others at their defaults.

(defmacro with-literal-ugens (&body body)
  "Runs BODY with the ugens of the literal-input tests defined and what those
tests run built: all of it in one batch, so only the first test takes long."
  `(with-test-ugens ((li-good (in (mode :one-of (:plain :x4)) (drive :range (0 1) :default 1/2)
                                  (n :one-of (1 2) :default 2))
                       :output-range (-4 4)
                       :reference (lambda (sample-rate)
                                    (declare (ignore sample-rate))
                                    ;; The values as the :one-of has them.
                                    (lambda (inputs)
                                      (destructuring-bind (in mode drive n) inputs
                                        (ecase mode
                                          (:plain (* n in))
                                          (:x4 (* drive (if (eql n 1) in (* 1/2 in))))))))
                       (ecase mode (:plain (* n in)) (:x4 (* drive (if (= n 1) in (* 1/2 in))))))
                     ;; A fault in each mode but the first, for a check each.
                     (li-bad (in (mode :one-of (:plain :loud :late :wrong) :default :plain))
                       :reference (lambda (sample-rate)
                                    (declare (ignore sample-rate))
                                    (let ((last 0d0))
                                      (lambda (inputs)
                                        (destructuring-bind (in mode) inputs
                                          (ecase mode
                                            (:plain in)
                                            (:loud (* 1d7 in))
                                            (:late (shiftf last in))
                                            (:wrong (* 2 in)))))))
                       (ecase mode (:plain in) (:loud (* 1d7 in)) (:late (z1 in)) (:wrong (* 3 in))))
                     (li-noisy (in (mode :one-of (:plain :noisy))) (if (eq mode :noisy) (* in (white-noise)) (* 2 in)))
                     (li-wide ((x :expand nil) (mode :one-of (:sum :all))) (if (eq mode :sum) (mix x) (* 2 x)))
                     (li-w ((mode :one-of (:plain :x4)) in (g :range (0 10) :default 3)
                            (on :one-of (t nil) :default nil) (n :one-of (1 2.0d0)))
                       (+ (if (eq mode :x4) (* 100 in) in) (* g (if on 1000 1)) (* 10000 n)))
                     (li-osc ((freq :range (0 24000) :default 440) (shape :one-of (:sine :saw)))
                       (if (eq shape :sine) (sin-osc freq) (lf-saw freq)))
                     (li-clip (in (how :one-of (:none :hard) :default :none))
                       (if (eq how :hard) (max -1/2 (min 1/2 in)) in)))
     (prebuild-literal-ugens)
     ,@body))

(defun prebuild-literal-ugens ()
  "Builds what the tests of WITH-LITERAL-UGENS run: the contracts' wrappers, and
the wrappers and sweeps of the measurements."
  (flet ((wrapper (ugen width &rest literals)
           (nami::define-ugen-test-synthdef ugen :width width :literals literals))
         (sweep (ugen &rest literals)
           (let ((object (nami::find-ugen ugen)))
             (nami-engine/measure::define-sweep-synthdef
              object (nami-engine/measure::named-input object :freq) literals))))
    (prebuild-contracts '(li-good li-bad li-noisy li-wide (li-wide :x 3))
                        :width-1 '(li-w li-clip)
                        :also (list (sweep 'lf-saw) (sweep 'sin-osc) (sweep 'li-osc) (sweep 'li-osc :shape :saw)
                                    (wrapper 'lf-saw 2) (wrapper 'sin-osc 2)
                                    (wrapper 'li-osc 2) (wrapper 'li-osc 2 :shape :saw)))))

(define-test literal-input-contracts
  (with-literal-ugens
    (multiple-value-bind (failed passed) (run-generated-contract 'li-good)
      (is equal '() failed)
      ;; The defaults (the first value where there is none), then each other value.
      (dolist (values '("(:mode :plain :n 2)" "(:mode :x4 :n 2)" "(:mode :plain :n 1)"))
        (dolist (check '(1 2 3 5 6 7 8))
          (true (with-text passed (format nil "contract ~D (" check) (format nil " li-good ~A: " values))
                "check ~D, ~A" check values)))
      (false (with-text passed "(:mode :x4 :n 1)"))
      (is = (length (with-text passed "contract 2 (" "(:mode :plain :n 2)"))
          (length (with-text passed "contract 2 (" "(:mode :x4 :n 2)"))))
    (let ((failed (run-generated-contract 'li-bad)))
      (loop for (mode check part) in '((":loud" 2 "peak |y|") (":late" 1 "onset at sample 1") (":wrong" 7 "first differ"))
            for of-mode = (with-text failed (format nil "li-bad (:mode ~A):" mode))
            do (check-only-fails of-mode check part))
      (is equal '() (with-text failed "(:mode :plain)")))))

(define-test literal-input-contracts-kinds
  ;; Check 5 leaves out the lane-vs-width-1 comparison only for the value that
  ;; draws random numbers; the note on a fallback width is given once.
  (with-literal-ugens
    (multiple-value-bind (failed passed skips) (run-generated-contract 'li-noisy)
      (is equal '() failed)
      (is = (+ 2 3 4) (length (with-text passed "contract 5 (" "(:mode :plain)" "bit-identical to a width-1 run")))
      (is = (+ 2 3 4) (length (with-text passed "contract 5 (" "(:mode :noisy)" "not compared with a width-1 run")))
      (is equal '() (with-text skips "contract 5 (" "(:mode :plain)"))
      (is = 1 (length (with-text skips "contract 5 (" "(:mode :noisy)" "draws random numbers"))))
    (multiple-value-bind (failed passed) (run-generated-contract 'li-wide)
      (is equal '() failed)
      (is = 1 (length (with-text passed "input x: run at the fallback width 1")))
      (is = 1 (length (with-text passed "fallback width"))))
    ;; The outputs of each value's own wrapper: one channel or three.
    (multiple-value-bind (failed passed) (run-generated-contract 'li-wide '(:x 3))
      (is equal '() failed)
      (true (with-text passed "contract 6 (" "(:mode :all)" "output channel 2:"))
      (false (with-text passed "contract 6 (" "(:mode :sum)" "output channel")))))

(define-test literal-input-wrappers
  ;; :LITERALS picks the values of a test wrapper; a value missing is the
  ;; default, or the first one. A keyword cannot be given by position, so what
  ;; follows it in the wrapper's call goes by name.
  (with-literal-ugens
    (flet ((message (literals)
             (handler-case (progn (nami:ugen-test-synthdef 'li-w :literals literals) "")
               (error (e) (princ-to-string e)))))
      (loop for (want . spec) in '((10005d0) (20005d0 :n 2) (10202d0 :mode :x4 :g 2) (13002d0 :on t)
                                   (13002d0 :on t :mode :plain :g 3))
            do (is equalp (vector want) (ugen-output (cons 'li-w spec) 1 :inputs (list (dc 1 2))) "~S" spec))
      (is equal '(("g" 3d0)) (nami:synthdef-params (nami:ugen-test-synthdef 'li-w :literals '(:mode :x4))))
      (loop for (literals . parts) in '(((:mode :x8) "MODE" ":PLAIN, :X4" ":X8")
                                        ((:g 2) "G" "literal")
                                        ((:nope 2) "no input" "NOPE")
                                        ((:mode :x4 :mode :x4) "MODE" "twice")
                                        ((:mode) "plist"))
            do (dolist (part parts)
                 (true (search part (message literals)) "~S: ~S not in ~S" literals part (message literals)))))
    ;; A measurement spec takes one like any other input.
    (multiple-value-bind (name params simd literals) (ugen-spec '(li-w :mode :x4 :g 2 :n 2 :simd nil))
      (is eq 'li-w name)
      (is equal '(:g 2d0) params)
      (is eq nil simd)
      (is equal '(:mode :x4 :n 2d0) literals))
    (loop for (spec . parts) in '(((li-w :mode :x8) "MODE" ":PLAIN, :X4" ":X8")
                                  ((li-w :n 3) "N" "1, 2.0d0" "3")
                                  ((li-w :mode :x4 :mode :plain) "twice")
                                  ((li-w :g :x4) ":X4 is not a parameter name and a number"))
          for message = (handler-case (progn (ugen-spec spec) "") (measurement-error (e) (princ-to-string e)))
          do (dolist (part parts)
               (true (search part message :test #'char-equal) "~S: ~S not in ~S" spec part message)))
    (is equalp (ugen-output '(li-w :mode :x4) 64 :inputs (list (white-noise 64)))
        (let ((n (white-noise 64))) (map 'vector (lambda (x) (+ (+ (* 100 x) 3) 10000)) n)))))

(define-test literal-input-measurements
  ;; The sweeps and the cost runs build the wrapper of the spec's values.
  (with-literal-ugens
    (flet ((sweep (&rest args)
             (apply #'sweep-alias-energy (append args '(:from 2000 :seconds 1/2)))))
      (is = (sweep '(lf-saw)) (sweep '(li-osc :shape :saw)))
      (is = (sweep '(sin-osc)) (sweep '(li-osc)))
      (true (< (sweep '(li-clip) :input :in) (- (sweep '(li-clip :how :hard) :input :in) 40)))
      (dolist (args '(((li-osc) :param :shape) ((li-clip) :input :how)))
        (let ((message (handler-case (progn (apply #'sweep args) "") (measurement-error (e) (princ-to-string e)))))
          (true (search "literal input: it cannot be swept" message) "~A" message))))
    (flet ((outputs (spec)
             (first (getf (nami-engine/measure::cost-data spec :frames 480000 :block-size 64 :sample-rate 48000 :width 2)
                          :block-outputs))))
      (is equalp (outputs '(sin-osc)) (outputs '(li-osc)))
      (is equalp (outputs '(lf-saw)) (outputs '(li-osc :shape :saw))))))
