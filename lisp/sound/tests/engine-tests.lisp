(in-package #:nami-sound/engine-tests)

;;; Harness and offline-render integration tests (detect-onsets, apply-synth,
;;; render-sound).

(define-test harness-available-smoke
  :parent nami-sound/engine-tests
  (true (stringp (measure:load-harness-library))))

(define-test detect-onsets-smoke-tests
  :parent nami-sound/engine-tests
  (let* ((sr 48000)
         (n 48000)
         (arr (make-array n :element-type 'double-float :initial-element 0.0d0)))
    (dolist (t0 '(4800 24000))
      (dotimes (k 4800)
        (let ((env (exp (/ (- (float k 1.0d0)) 1200.0d0))))
          (setf (aref arr (+ t0 k)) (* 0.8d0 env (sin (/ (* 2.0d0 pi 997.0d0 k) sr)))))))
    (let* ((s (make-sound-from-arrays arr :sample-rate sr :format :f64))
           (onsets (detect-onsets s :fft-size 1024 :hop 256))
           (reg-s (regions-from-onsets s :fft-size 1024 :hop 256)))
      (is = 2 (length onsets))
      (is = 2 (length (sound-marks reg-s)))
      (is = 2 (length (sound-regions reg-s))))))

(define-test apply-synth-and-render-sound-tests
  :parent nami-sound/engine-tests
  ;; 1. apply-synth with mono ugen over stereo sound + :tail
  (engine:defugen s1a-test-gain (in (gain :range (0 4) :default 1/2))
    (* gain in))
  (let* ((l (make-array 256 :element-type 'double-float :initial-element 0.8d0))
         (r (make-array 256 :element-type 'double-float :initial-element -0.4d0))
         (st (make-sound-from-arrays (list l r) :sample-rate 48000 :format :f64))
         (proc (apply-synth st 's1a-test-gain :args '(:gain 1/4) :tail (engine:samples 64)))
         (ch (sound-samples proc)))
    (is = 320 (sound-frames proc))
    (is = 2 (sound-channels proc))
    (true (< (abs (- (aref (aref ch 0) 0) 0.2d0)) 1d-12))
    (true (< (abs (- (aref (aref ch 1) 0) -0.1d0)) 1d-12))
    (is = 0.0d0 (aref (aref ch 0) 300)))
  ;; 2. apply-synth with built-in lpf ugen on a :region
  (let* ((s (make-sound-from-arrays (make-array 200 :element-type 'double-float :initial-element 1.0d0)
                                    :sample-rate 48000 :format :f64))
         (proc (apply-synth s 's1a-test-gain :args '(:gain 1/2)
                                             :region (list (engine:samples 50) (engine:samples 150))
                                             :crossfade 0))
         (v (aref (sound-samples proc) 0)))
    (is = 1.0d0 (aref v 10))
    (true (< (abs (- (aref v 100) 0.5d0)) 1d-12))
    (is = 1.0d0 (aref v 180)))
  ;; 3. render-sound wraps nami:render-offline and returns an immutable sound
  (engine:defsynth s1a-test-tone ((freq 440) (amp 1/4))
    (out 0 (let ((v (* amp (sin-osc freq)))) (list v v))))
  (let* ((s (render-sound (lambda ()
                            (let ((n (engine:play 's1a-test-tone :at 0)))
                              (engine:free n :at 1/10)))
                          :duration 1/10 :sample-rate 48000 :format :f64))
         (st (stat s)))
    (is = 4800 (sound-frames s))
    (is = 2 (sound-channels s))
    (true (> (getf st :peak) 0.2d0)))
  ;; 4. apply-synth on the second synthdef of a batch built with build-synthdefs
  (engine:defsynth s1a-batch-first ()
    (out 0 13/64))
  (engine:defsynth s1a-batch-second ()
    (out 0 (list 17/64 -23/64)))
  (engine:build-synthdefs '(s1a-batch-first s1a-batch-second) :block-size 64)
  (let* ((s (make-sound-from-arrays (make-array 64 :element-type 'double-float :initial-element 0.0d0)
                                    :sample-rate 48000 :format :f64))
         (proc (apply-synth s 's1a-batch-second :block-size 64))
         (ch (sound-samples proc)))
    (is = 64 (sound-frames proc))
    (is = 2 (sound-channels proc))
    (true (< (abs (- (aref (aref ch 0) 0) 0.265625d0)) 1d-12))
    (true (< (abs (- (aref (aref ch 1) 0) -0.359375d0)) 1d-12))))

(define-test detect-onsets-measured-accuracy-tests
  :parent nami-sound/engine-tests
  ;; Approved measured assertions: 4 decaying 997 Hz bursts at known offsets,
  ;; fft-size 1024, hop 256 -> 4/4 detected, 0 false positives, error <= +/- 256 frames.
  ;; Symmetric +/- 256 (+/- 1 hop) bound: spectral flux peaks at the Hann window
  ;; centre, so abrupt attacks peak early (measured -192..0 frames) while slower
  ;; attacks can peak late; the method does not guarantee strictly early detection.
  (let* ((sr 48000)
         (n 96000)
         (targets '(4800 24000 48000 72000))
         (arr (make-array n :element-type 'double-float :initial-element 0.0d0)))
    (dolist (t0 targets)
      (dotimes (k 4800)
        (let ((env (exp (/ (- (float k 1.0d0)) 1200.0d0))))
          (setf (aref arr (+ t0 k)) (* 0.8d0 env (sin (/ (* 2.0d0 pi 997.0d0 k) sr)))))))
    (let* ((s (make-sound-from-arrays arr :sample-rate sr :format :f64))
           (detected (detect-onsets s :fft-size 1024 :hop 256)))
      (is = 4 (length detected))
      (loop for d in detected
            for tr in targets
            do (true (<= (abs (- d tr)) 256)
                     "Onset ~D differed from target ~D by ~D frames (> 256)" d tr (- d tr))))))

(define-test engine-doc-examples
  :parent nami-sound/engine-tests
  (is equal '()
      (uiop:symbol-call :nami-doc-tools :run-doc-examples "nami-sound" :engine t)))

(define-test sound-guide-examples
  :parent nami-sound/engine-tests
  (is equal '()
      (uiop:symbol-call :nami-doc-tools :run-guide-examples
                        (merge-pathnames "docs/guides/sound.md"
                                         (asdf:system-relative-pathname :nami-sound "../../"))
                        :system "nami-sound")))
