(in-package #:nami-sound/engine-tests)

;;;; S2a Task 6 end-to-end integration tests:
;;;; - Laziness, eval-async progress/cancellation without cache poisoning, and
;;;;   :region scoping across every S2a operation.
;;;; - Multi-stage fused spectral pipelines (analyse -> blur -> shift,
;;;;   analyse -> blur -> freeze -> shift) and cross-op audio+spectral chains.

(define-test s2a-all-ops-laziness-eval-async-and-region-tests
  :parent nami-sound/engine-tests
  (measure:load-harness-library)
  (let* ((sr 48000)
         (n 24000) ; 0.5 s stereo off-bin sound
         (l (make-array n :element-type 'double-float))
         (r (make-array n :element-type 'double-float)))
    (dotimes (i n)
      (setf (aref l i) (+ (* 0.30d0 (sin (/ (* 2.0d0 pi 437.3d0 i) sr)))
                          (* 0.15d0 (sin (/ (* 2.0d0 pi 1511.7d0 i) sr))))
            (aref r i) (+ (* 0.25d0 (sin (/ (* 2.0d0 pi 437.3d0 i) sr)))
                          (* 0.18d0 (sin (/ (* 2.0d0 pi 1511.7d0 i) sr))))))
    (let* ((orig-l (copy-seq l))
           (orig-r (copy-seq r))
           (s (make-sound-from-arrays (list l r) :sample-rate sr :format :f64))
           (reg (list (engine:samples 6000) (engine:samples 18000)))
           (specs
             (list
              (list :analyse-resynthesise
                    (lambda (src) (resynthesise (analyse src :size 1024 :hop 256)))
                    nil)
              (list :pv-stretch
                    (lambda (src) (time-stretch src 1.25d0 :method :phase-vocoder :fft-size 1024 :hop 256))
                    (lambda (src) (time-stretch src 1.25d0 :method :phase-vocoder :fft-size 1024 :hop 256
                                                :region reg :crossfade 0)))
              (list :paulstretch
                    (lambda (src) (time-stretch src 2.0d0 :method :paulstretch :fft-size 2048 :seed 77))
                    (lambda (src) (time-stretch src 2.0d0 :method :paulstretch :fft-size 2048 :seed 77
                                                :region reg :crossfade 0)))
              (list :nessstretch
                    (lambda (src) (time-stretch src 2.0d0 :method :nessstretch
                                                :min-fft-size 256 :max-fft-size 2048 :seed 77))
                    (lambda (src) (time-stretch src 2.0d0 :method :nessstretch
                                                :min-fft-size 256 :max-fft-size 2048 :seed 77
                                                :region reg :crossfade 0)))
              (list :blur-spectrum
                    (lambda (src) (blur-spectrum src 0.04d0 :fft-size 1024 :hop 256 :seed 77))
                    (lambda (src) (blur-spectrum src 0.04d0 :fft-size 1024 :hop 256 :seed 77
                                                 :region reg :crossfade 0)))
              (list :freeze-spectrum
                    (lambda (src) (freeze-spectrum src :at 0.25d0 :duration 0.4d0 :fft-size 1024 :hop 256 :seed 77))
                    (lambda (src) (freeze-spectrum src :at 0.1d0 :duration 0.2d0 :fft-size 1024 :hop 256 :seed 77
                                                   :region reg :crossfade 0)))
              (list :pv-pitch-shift
                    (lambda (src) (pitch-shift src 5 :method :phase-vocoder :formants :shift :fft-size 1024 :hop 256))
                    (lambda (src) (pitch-shift src 5 :method :phase-vocoder :formants :shift :fft-size 1024 :hop 256
                                               :region reg :crossfade 0)))
              (list :pv-pitch-keep
                    (lambda (src) (pitch-shift src 5 :method :phase-vocoder :formants :keep :fft-size 1024 :hop 256))
                    (lambda (src) (pitch-shift src 5 :method :phase-vocoder :formants :keep :fft-size 1024 :hop 256
                                               :region reg :crossfade 0)))
              (list :shift-spectrum
                    (lambda (src) (shift-spectrum src 85.0d0 :fft-size 1024 :hop 256))
                    (lambda (src) (shift-spectrum src 85.0d0 :fft-size 1024 :hop 256
                                                  :region reg :crossfade 0))))))
      (dolist (spec specs)
        (destructuring-bind (name whole-fn region-fn) spec
          (clear-cache)
          ;; 1. Lazy construction + synchronous reference + eval-async with monotonic progress
          (let* ((snd (funcall whole-fn s))
                 (out-n (sound-frames snd)))
            (when (eq (nami-sound::sound-op-kind snd) :whole-buffer)
              (false (nami-sound::sound-whole-computed-p snd)
                     "~A computed eagerly on construction" name))
            (let* ((ref (sound-samples snd))
                   (snd2 (funcall whole-fn s))
                   (fut (eval-async snd2))
                   (got (await-sound fut))
                   (progs nil))
              (clear-cache)
              (nami-sound::pull-frames (funcall whole-fn s) 0 out-n
                                       :progress-fn (lambda (p) (push p progs)))
              (setf progs (nreverse progs))
              (is = 2 (length got))
              (is = out-n (length (aref got 0)))
              (is = 1.0d0 (future-progress fut))
              (is equalp (aref ref 0) (aref got 0))
              (is equalp (aref ref 1) (aref got 1))
              (true (and progs (every (lambda (p) (and (<= 0.0d0 p) (<= p 1.0d0))) progs)))
              (true (loop for (a b) on progs while b always (<= a (+ b 1.0d-9)))
                    "~A progress not monotonic: ~S" name progs)
              ;; 2. Mid-run cancellation does NOT poison cache
              (clear-cache)
              (let* ((snd-c (funcall whole-fn s))
                     (cancel-now nil))
                (fail (nami-sound::pull-frames
                       snd-c 0 out-n
                       :progress-fn (lambda (p) (when (> p 0.05d0) (setf cancel-now t)))
                       :cancel-check-fn (lambda () cancel-now))
                      sound-cancelled)
                (let ((after-cancel (await-sound (eval-async snd-c))))
                  (is equalp (aref ref 0) (aref after-cancel 0))
                  (is equalp (aref ref 1) (aref after-cancel 1))))))
          ;; 3. :region scoping via eval-async leaves prefix and suffix untouched
          (when region-fn
            (let* ((rsnd (funcall region-fn s))
                   (rsyn (sound-samples rsnd))
                   (rasy (await-sound (eval-async (funcall region-fn s))))
                   (rn (sound-frames rsnd)))
              (is equalp (aref rsyn 0) (aref rasy 0))
              (is equalp (aref rsyn 1) (aref rasy 1))
              ;; Prefix [0..6000) unchanged; suffix last 6000 frames unchanged
              (is = (aref orig-l 1000) (aref (aref rasy 0) 1000))
              (is = (aref orig-r 1000) (aref (aref rasy 1) 1000))
              (is = (aref orig-l (- n 1000)) (aref (aref rasy 0) (- rn 1000)))
              (is = (aref orig-r (- n 1000)) (aref (aref rasy 1) (- rn 1000)))))))
      ;; Source immutability across all ops
      (is equalp orig-l (aref (sound-samples s) 0))
      (is equalp orig-r (aref (sound-samples s) 1)))))

(define-test s2a-fused-spectral-pipelines-and-chaining-tests
  :parent nami-sound/engine-tests
  (measure:load-harness-library)
  (let* ((sr 48000)
         (n 24000)
         (tone-arr (let ((a (make-array n :element-type 'double-float)))
                     (dotimes (i n a)
                       (setf (aref a i) (* 0.4d0 (sin (/ (* 2.0d0 pi 437.3d0 i) sr)))))))
         (s0 (add-mark
              (add-region
               (make-sound-from-arrays
                tone-arr :sample-rate sr :format :f64
                :metadata '(:loops ((:mode :forward :start 2400 :end 21600 :count 0))))
               :mid 0.1d0 0.4d0)
              :m 0.25d0))
         (orig (copy-seq (aref (sound-samples s0) 0))))
    ;; 1. Fused in-place spectral chain: analyse -> blur -> shift -> resynthesise
    (let* ((sp (shift-spectrum (blur-spectrum (analyse s0 :size 1024 :hop 256) 0.04d0) 50.0d0))
           (out (resynthesise sp))
           (v (aref (await-sound (eval-async out)) 0))
           (f-meas (%estimate-offbin-freq (subseq v 6000 (- n 4000)) sr 487.3d0)))
      (true (spectralp sp))
      (is eq :identity (nami-sound::spectral-map-kind sp))
      (is = n (sound-frames out))
      (is = 1 (length (sound-regions out)))
      (is = 1 (length (sound-marks out)))
      (is = 1 (length (getf (sound-metadata out) :loops)))
      (true (<= (abs (- f-meas 487.3d0)) 1.0d0)))

    ;; 2. Fused synthetic chain: analyse -> blur -> freeze -> shift -> resynthesise
    ;;    Drops annotations, emits one loop-loss warning, runs :local, and shifts frozen pitch!
    (let* ((warn-count 0)
           (sp (shift-spectrum
                (freeze-spectrum
                 (blur-spectrum (analyse s0 :size 1024 :hop 256) 0.04d0)
                 :at 0.25d0 :duration 0.4d0)
                50.0d0))
           (out (handler-bind ((warning (lambda (w)
                                          (declare (ignore w))
                                          (incf warn-count)
                                          (muffle-warning))))
                  (resynthesise sp)))
           (v (aref (await-sound (eval-async out)) 0))
           (f-meas (%estimate-offbin-freq (subseq v 4000 16000) sr 487.3d0)))
      (is eq :synthetic (nami-sound::spectral-map-kind sp))
      (is eq :local (nami-sound::sound-op-kind out))
      (is = 1 warn-count)
      (is = 0 (length (sound-regions out)))
      (is = 0 (length (sound-marks out)))
      (is = 0 (length (getf (sound-metadata out) :loops)))
      (is = 19200 (sound-frames out))
      (true (<= (abs (- f-meas 487.3d0)) 1.0d0)))

    ;; 3. Cross-op chain: time-stretch :phase-vocoder -> pitch-shift :phase-vocoder -> shift-spectrum
    (let* ((st (time-stretch s0 1.5d0 :method :phase-vocoder :fft-size 1024 :hop 256))
           (ps (pitch-shift st 12 :method :phase-vocoder :formants :shift :fft-size 1024 :hop 256))
           (sh (shift-spectrum ps 25.0d0 :fft-size 1024 :hop 256))
           (v (aref (await-sound (eval-async sh)) 0))
           (exp-f (+ (* 437.3d0 2.0d0) 25.0d0))
           (f-meas (%estimate-offbin-freq (subseq v 8000 (- (length v) 8000)) sr exp-f)))
      (is = 36000 (sound-frames sh))
      (true (<= (abs (- f-meas exp-f)) 1.0d0)))

    ;; Source immutability
    (is equalp orig (aref (sound-samples s0) 0))))

(define-test s2b-t2-stacked-progress-no-jump-tests
  :parent nami-sound/engine-tests
  (measure:load-harness-library)
  (let* ((sr 48000)
         (n 48000) ; 1.0 s
         (arr (make-array n :element-type 'double-float))
         (tmp-wav (format nil "/tmp/nami-s2b-t2-prog-~D-~D-~D.wav"
                          (sb-posix:getpid) (get-internal-real-time) (random 1000000))))
    (dotimes (i n)
      (setf (aref arr i) (* 0.35d0 (sin (/ (* 2.0d0 pi 443.1d0 i) sr)))))
    (let ((s (make-sound-from-arrays arr :sample-rate sr :format :f64)))
      (write-sound s tmp-wav :bit-depth 24)
      (unwind-protect
           (let* ((f-snd (read-sound tmp-wav))
                  (cases
                    (list
                     ;; 1. whole-on-whole: pitch-shift on time-stretch (:phase-vocoder)
                     (cons :whole-on-whole
                           (pitch-shift (time-stretch s 1.25d0 :method :phase-vocoder :fft-size 2048 :hop 512)
                                        5 :method :phase-vocoder :formants :keep :fft-size 2048 :hop 512))
                     ;; 2. whole-on-local: pitch-shift (:keep) on gain & blur on shift-spectrum
                     (cons :whole-on-gain
                           (pitch-shift (gain s -3.0d0) 5 :method :phase-vocoder :formants :keep :fft-size 2048 :hop 512))
                     (cons :whole-on-shift
                           (blur-spectrum (shift-spectrum s 50.0d0 :fft-size 2048 :hop 512) 0.05d0 :fft-size 2048 :hop 512))
                     ;; 3. local-on-whole: shift-spectrum on pitch-shift & freeze-spectrum on pitch-shift
                     (cons :local-shift-on-whole
                           (shift-spectrum (pitch-shift s 5 :method :phase-vocoder :formants :shift :fft-size 2048 :hop 512)
                                           50.0d0 :fft-size 2048 :hop 512))
                     (cons :local-freeze-on-whole
                           (freeze-spectrum (pitch-shift s 5 :method :phase-vocoder :formants :shift :fft-size 2048 :hop 512)
                                            :at 0.25d0 :duration 0.5d0 :fft-size 2048 :hop 512))
                     ;; 4. whole-on-file: pitch-shift (:keep) on file-backed sound
                     (cons :whole-on-file
                           (pitch-shift f-snd 5 :method :phase-vocoder :formants :keep :fft-size 2048 :hop 512)))))
             (dolist (c cases)
               (destructuring-bind (tag . snd) c
                 (clear-cache)
                 (let ((progs '()))
                   (nami-sound::pull-frames snd 0 (sound-frames snd)
                                            :progress-fn (lambda (p) (push p progs)))
                   (let* ((asc (nreverse progs))
                          (first-pos (find-if #'plusp asc))
                          (max-jump (loop for (a b) on asc while b maximize (- b a))))
                     (format t "~&; S2b T2 progress (~22A): n=~3D first+=~,3F max-jump=~,3F last=~,3F~%"
                             tag (length asc) (or first-pos 0.0d0) max-jump (car (last asc)))
                     (is = 1.0d0 (car (last asc)))
                     (true (loop for (a b) on asc while b always (<= a (+ b 1.0d-9)))
                           "~A progress not monotonic" tag)
                     (true (and first-pos (<= first-pos 0.20d0))
                           "~A first positive progress ~,3F jumped > 0.20" tag first-pos)
                     (true (<= max-jump 0.20d0)
                           "~A progress jump ~,3F > 0.20" tag max-jump))))))
        (when (probe-file tmp-wav)
          (ignore-errors (delete-file tmp-wav)))))))
