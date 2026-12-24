(in-package #:nami-sound/tests)

;;;; Tests for S1b Task 9: sound-future cooperative progress & cancellation on
;;;; S1b whole-buffer ops (including :region), mixed S1a+S1b segment-map chains,
;;;; and ratio speed checks.

(define-test s1b-futures-progress-and-cancellation-tests
  :parent nami-sound/tests
  ;; 1. Cooperative progress reporting during long S1b ops via pull-frames & eval-async
  (let* ((s (make-sine-sound 440.0d0 0.5d0 :sample-rate 48000 :amplitude 0.5d0 :channels 2))
         (st (time-stretch s 1.5d0 :method :rubberband))
         (rs (resample s 44100 :method :best))
         (seen-st '())
         (seen-rs '()))
    (nami-sound::pull-frames st 0 (sound-frames st)
                             :progress-fn (lambda (p) (push p seen-st)))
    (nami-sound::pull-frames rs 0 (sound-frames rs)
                             :progress-fn (lambda (p) (push p seen-rs)))
    ;; Rubber Band reports intermediate progress across study (0..0.5) and process (0.5..1.0)
    (true (some (lambda (p) (< 0.0d0 p 1.0d0)) seen-st))
    (is = 1.0d0 (first seen-st))
    ;; libsamplerate reports intermediate progress across chunks
    (true (some (lambda (p) (< 0.0d0 p 1.0d0)) seen-rs))
    (is = 1.0d0 (first seen-rs)))

  ;; 2. eval-async completes cleanly on S1b ops including :region-scoped stretch
  (let* ((s (add-region (make-sine-sound 440.0d0 0.2d0 :sample-rate 48000 :amplitude 0.5d0)
                        :mid (engine:samples 2400) (engine:samples 7200)))
         (st-reg (time-stretch s 1.5d0 :region :mid :crossfade 0))
         (f (eval-async st-reg))
         (res (await-sound f)))
    (true (sound-future-done-p f))
    (false (sound-future-cancelled-p f))
    (is = 1.0d0 (future-progress f))
    (is = 12000 (length (aref res 0))))

  ;; 3. Mid-run cancellation aborts cleanly without poisoning whole-buffer cache:
  ;;    a subsequent evaluation succeeds with exact frame count.
  (let* ((s (make-sine-sound 440.0d0 0.5d0 :sample-rate 48000 :amplitude 0.5d0))
         (st (time-stretch s 1.5d0 :method :rubberband))
         (checks 0))
    (fail (nami-sound::pull-frames st 0 (sound-frames st)
                                   :cancel-check-fn (lambda ()
                                                      (incf checks)
                                                      (> checks 2)))
          sound-cancelled)
    (false (nami-sound::sound-whole-computed-p st))
    (let ((v (sound-samples st)))
      (true (nami-sound::sound-whole-computed-p st))
      (is = 36000 (length (aref v 0)))))
  (clear-cache))

(define-test s1b-mixed-chain-annotation-tests
  :parent nami-sound/tests
  ;; Mixed S1a + S1b chain: S1a annotations & BWF :time-reference survive
  ;; normalize-loudness -> limit-true-peak -> time-stretch -> pitch-shift ->
  ;; varispeed -> resample -> dither-noise-shaped -> trim -> reverse-sound.
  (let* ((raw (make-sine-sound 440.0d0 0.5d0 :sample-rate 48000 :amplitude 0.5d0 :channels 2))
         (s (make-sound-from-arrays (list (aref (sound-samples raw) 0)
                                          (aref (sound-samples raw) 1))
                                    :sample-rate 48000 :format :f64
                                    :metadata '(:bwf (:time-reference 48000)
                                                :loops ((:mode :forward :start 4000 :end 16000 :count 0)))))
         (s (add-region s :body (engine:samples 4000) (engine:samples 16000)))
         (s (add-mark s :mid (engine:samples 10000)))
         ;; S1b mastering (in-place: length 24000)
         (s1 (normalize-loudness s :target-lufs -18.0d0))
         (s2 (limit-true-peak s1 :ceiling -1.0d0))
         ;; S1b time-stretch 1.5x -> 36000 fr (body [6000, 24000), mark 15000, loop [6000, 24000))
         (s3 (time-stretch s2 1.5d0 :method :ola))
         ;; S1b pitch-shift +5 st -> 36000 fr (loops & regions stay in place!)
         (s4 (pitch-shift s3 5 :method :ola))
         ;; S1b varispeed 2.0x -> 18000 fr (body [3000, 12000), mark 7500, loop [3000, 12000))
         (s5 (varispeed s4 2.0d0 :method :tape))
         ;; S1b resample 48000 -> 24000 Hz -> 9000 fr (body [1500, 6000), mark 3750, loop [1500, 6000), BWF 24000)
         (s6 (resample s5 24000 :method :linear))
         ;; S1b dither-noise-shaped -> 9000 fr, exact at 16 bits
         (s7 (dither-noise-shaped s6 :bits 16)))
    (is = 24000 (sound-rate s7))
    (is = 9000 (sound-frames s7))
    (is = 16 (nami-sound::sound-exact-pcm-bits s7))
    (is = 24000 (getf (getf (sound-metadata s7) :bwf) :time-reference))
    (is = 1500 (region-start (find-region s7 :body)))
    (is = 6000 (region-end (find-region s7 :body)))
    (is = 3750 (mark-position (find-mark s7 :mid)))
    (is equal '((1500 6000))
        (mapcar (lambda (lp) (list (getf lp :start) (getf lp :end)))
                (getf (sound-metadata s7) :loops)))
    ;; S1a reverse-sound preserves exactness and mirrors region & mark
    (let ((s8 (reverse-sound s7)))
      (is = 16 (nami-sound::sound-exact-pcm-bits s8))
      (is = 3000 (region-start (find-region s8 :body)))
      (is = 7500 (region-end (find-region s8 :body)))
      (is = 5249 (mark-position (find-mark s8 :mid)))))
  (clear-cache))

(define-test s1b-ratio-speed-tests
  :parent nami-sound/tests
  ;; Speed ratios only (fastest of 3 runs): crude methods are faster than
  ;; high-quality native methods on the same input.
  (flet ((best-time-ns (thunk)
           (loop repeat 3
                 minimize (let ((t0 (get-internal-real-time)))
                            (funcall thunk)
                            (- (get-internal-real-time) t0)))))
    (let ((s (make-sine-sound 440.0d0 0.5d0 :sample-rate 48000 :amplitude 0.5d0)))
      (let ((t-drop (best-time-ns (lambda () (sound-samples (resample s 44100 :method :drop)))))
            (t-best (best-time-ns (lambda () (sound-samples (resample s 44100 :method :best))))))
        (true (< t-drop t-best)))
      (let ((t-rep (best-time-ns (lambda () (sound-samples (time-stretch s 1.5d0 :method :drop-repeat)))))
            (t-rb  (best-time-ns (lambda () (sound-samples (time-stretch s 1.5d0 :method :rubberband))))))
        (true (< t-rep t-rb)))))
  (clear-cache))
