(in-package #:nami-sound/tests)

;;;; Lazy construction, validation, metadata, and reference-model segment-map
;;;; tests for S2a Task 1 (analyse / resynthesise / spectral).

(define-test spectral-core-lazy-and-metadata-tests
  :parent nami-sound/tests
  ;; Construction is lazy and preserves metadata accurately
  (let* ((s (make-sound-from-arrays (list (make-array 5000 :element-type 'double-float :initial-element 0.25d0)
                                          (make-array 5000 :element-type 'double-float :initial-element -0.25d0))
                                    :sample-rate 48000 :format :f64))
         (sp (analyse s :size 2048 :hop 512 :window :hann))
         (rs (resynthesise sp)))
    (true (spectralp sp))
    (false (spectralp s))
    (is = 48000 (spectral-rate sp))
    (is = 2 (spectral-channels sp))
    (is = 2048 (spectral-fft-size sp))
    (is = 512 (spectral-hop sp))
    (is eq :hann (spectral-window sp))
    (is = 1025 (spectral-bin-count sp))
    (is = 5000 (spectral-audio-frames sp))
    (is = (/ 5000 48000) (spectral-duration sp))
    ;; Full-overlap frame count: floor((5000 - 1 + 2048) / 512) = floor(7047 / 512) = 13
    (is = 13 (spectral-frame-count sp))
    (is eq :f64 (spectral-format sp))
    (is eq nil (spectral-parent sp))
    (is eq :analyse (first (spectral-operation sp)))
    ;; resynthesise returns a lazy :whole-buffer sound without evaluating immediately
    (true (soundp rs))
    (is = 5000 (sound-frames rs))
    (is = 48000 (sound-rate rs))
    (is = 2 (sound-channels rs))
    (is eq :f64 (sound-format rs))
    (is eq s (sound-parent rs))
    (false (nami-sound::sound-whole-computed-p rs)))

  ;; Empty sound: 0 frames -> 0 STFT frames
  (let* ((empty (make-silence (engine:samples 0) :sample-rate 48000 :format :f64))
         (sp (analyse empty :size 1024 :hop 256))
         (rs (resynthesise sp)))
    (is = 0 (spectral-frame-count sp))
    (is = 0 (spectral-audio-frames sp))
    (is = 0 (sound-frames rs)))

  ;; Short sound (L = 1 < N = 2048): keeps requested fft-size, M = floor(2048/512) = 4
  (let* ((tiny (make-sound-from-arrays #(0.75d0) :sample-rate 48000 :format :f64))
         (sp (analyse tiny :size 2048 :hop 512)))
    (is = 2048 (spectral-fft-size sp))
    (is = 4 (spectral-frame-count sp))
    (is = 1 (spectral-audio-frames sp)))

  ;; Invalid arguments signal sound-error
  (let ((s (make-silence 0.05d0 :sample-rate 48000 :format :f64)))
    (fail (analyse s :size 1000) sound-error)
    (fail (analyse s :size 1) sound-error)
    (fail (analyse s :size 1024 :hop 0) sound-error)
    (fail (analyse s :size 1024 :hop 1025) sound-error)
    (fail (analyse s :window :bogus-window) sound-error)
    (fail (analyse s :window '(:hann 1)) sound-error)
    (fail (analyse s :window '(:gaussian 0)) sound-error)
    (fail (analyse s :window '(:tukey 2)) sound-error)
    (fail (analyse s :format :i16) sound-error)))

(define-test spectral-core-reference-model-tests
  :parent nami-sound/tests
  ;; resynthesise(analyse(s)) uses identity-map with kept=nil:
  ;; regions, marks, labels, and loops stay in place; exactness is dropped.
  (let ((mismatches '()))
    (dolist (seed '(2101 2102))
      (let ((rng (sb-ext:seed-random-state seed)))
        (dotimes (trial 30)
          (multiple-value-bind (s0 m)
              (random-annotated-pair (+ 80 (random 60 rng)) (1+ (random 2 rng)) rng 16)
            (multiple-value-bind (rs warnings)
                (collecting-warnings (resynthesise (analyse s0 :size 64 :hop 16 :window :hann)))
                (multiple-value-bind (new-m lost)
                    (ref-edit (list m) (lambda (x) x))
                  (when (nami-sound::sound-exact-pcm-bits rs)
                    (push (list :seed seed :trial trial :exact-not-dropped) mismatches))
                  (unless (equal (sort-rows (mapcar (lambda (l) (apply #'loop-warning l)) lost))
                                 (sort-rows warnings))
                    (push (list :seed seed :trial trial :warnings-mismatch) mismatches))
                  (dolist (kind '(:region :label :mark :loop))
                    (unless (equal (ref-view new-m kind) (sound-view rs kind))
                      (push (list :seed seed :trial trial kind) mismatches)))))))))
    (is equal '() mismatches)))

(define-test spectral-fft-size-nil-with-region-error-tests
  :parent nami-sound/tests
  (let ((s (make-silence 0.2d0 :sample-rate 48000 :format :f64))
        (reg '(0.02d0 0.15d0)))
    (fail (analyse s :size nil) sound-error)
    (fail (blur-spectrum s 0.05d0 :fft-size nil :region reg) sound-error)
    (fail (freeze-spectrum s :at 0.02d0 :duration 0.1d0 :fft-size nil :region reg) sound-error)
    (fail (shift-spectrum s 50.0d0 :fft-size nil :region reg) sound-error)
    (fail (time-stretch s 1.5d0 :method :phase-vocoder :fft-size nil :region reg) sound-error)
    (fail (time-stretch s 1.5d0 :method :paulstretch :fft-size nil :region reg) sound-error)
    (fail (time-stretch s 1.5d0 :method :nessstretch :min-fft-size nil :region reg) sound-error)
    (fail (time-stretch s 1.5d0 :method :nessstretch :max-fft-size nil :region reg) sound-error)
    (fail (pitch-shift s 7 :method :phase-vocoder :fft-size nil :region reg) sound-error)))
