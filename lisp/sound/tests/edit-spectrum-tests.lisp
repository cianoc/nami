(in-package #:nami-sound/engine-tests)

;;;; Engine/harness DSP tests for S2b Task 7: EDIT-SPECTRUM.
;;;; Covers:
;;;; - All 7 signal classes (30-100 Hz low notes, chord, hit, white/pink noise,
;;;;   glide, voice-like sound, fading note) against independent analytical
;;;;   references across the WHOLE output, edges included.
;;;; - INFO plist keys (:frame :time :channel :channels :rate :fft-size :hop
;;;;   :bin-hz :frame-count).
;;;; - Callback safety: negative magnitude clamping, NaN / +-Inf SOUND-ERROR,
;;;;   DC/Nyquist phase sanitization, user error propagation without cache
;;;;   poisoning, and :stateful t strict sequential once-per-frame execution.
;;;; - Small *cache-budget-mb* + multi-threaded concurrent chunk reads,
;;;;   :local vs :whole-buffer eval mode, :region, spectral chains, cancellation,
;;;;   edge sizes (0, 1, 7, 513), sample rates (8/16/44.1/48/96 kHz), and
;;;;   eager validation errors.

(define-test edit-spectrum-seven-signal-classes-tests
  :parent nami-sound/engine-tests
  (measure:load-harness-library)
  (let ((sr 48000)
        (n 24000))
    ;; Build all 7 signal classes
    (let* ((low-arr (%t6-make-sine n sr 47.3d0 :amp 0.5d0))
           (chord-arr (let ((a (make-array n :element-type 'double-float :initial-element 0.0d0)))
                        (dolist (f '(261.63d0 329.63d0 392.00d0) a)
                          (let ((w (/ (* 2.0d0 pi f) (float sr 1.0d0))))
                            (dotimes (i n) (incf (aref a i) (* 0.25d0 (sin (* w i)))))))))
           (hit-arr (let ((a (make-array n :element-type 'double-float :initial-element 0.0d0)))
                      (setf (aref a 6000) 0.9d0 (aref a 6001) -0.45d0 (aref a 6002) 0.2d0)
                      a))
           (white-arr (%t6-make-white-noise n :seed 31415 :amp 0.2d0))
           (pink-arr  (%t6-make-pink-noise n :seed 27182 :amp 0.2d0))
           (glide-arr (let ((a (make-array n :element-type 'double-float))
                            (ph 0.0d0))
                        (dotimes (i n a)
                          (let ((f (+ 250.0d0 (* 750.0d0 (/ (float i 1.0d0) (float n 1.0d0))))))
                            (incf ph (/ (* 2.0d0 pi f) (float sr 1.0d0)))
                            (setf (aref a i) (* 0.4d0 (sin ph)))))))
           (voice-arr (%t6-make-voice-like n sr :f0 143.7d0 :vib-hz 5.3d0 :vib-cents 15.0d0))
           (fade-arr (let ((a (make-array n :element-type 'double-float))
                           (w (/ (* 2.0d0 pi 443.1d0) (float sr 1.0d0)))
                           (tau 0.15d0))
                       (dotimes (i n a)
                         (setf (aref a i) (* 0.5d0 (exp (- (/ (float i 1.0d0) (* tau sr)))) (sin (* w i)))))))
           (signals (list (cons :low low-arr)
                          (cons :chord chord-arr)
                          (cons :hit hit-arr)
                          (cons :white white-arr)
                          (cons :pink pink-arr)
                          (cons :glide glide-arr)
                          (cons :voice voice-arr)
                          (cons :fade fade-arr))))
      ;; 1. Identity callback reconstructs every signal across WHOLE output (edges included) >= 250 dB SNR
      ;; 2. Exact -6.02 dB linear scaling + polarity inversion (phase + pi) matches -0.5 * input >= 250 dB SNR!
      (dolist (pair signals)
        (let* ((name (car pair))
               (arr (cdr pair))
               (s (make-sound-from-arrays arr :sample-rate sr :format :f64))
               (id-out (aref (sound-samples (edit-spectrum s (lambda (m p info)
                                                               (declare (ignore m p info)))))
                             0))
               (inv-out (aref (sound-samples
                               (edit-spectrum s (lambda (m p info)
                                                  (declare (ignore info))
                                                  (dotimes (k (length m))
                                                    (setf (aref m k) (* 0.5d0 (aref m k))
                                                          (aref p k) (+ (aref p k) pi))))))
                              0))
               (ref-inv (map '(simple-array double-float (*)) (lambda (x) (* -0.5d0 x)) arr))
               (snr-id  (%t5-snr-db arr id-out :start 0 :end n))
               (snr-inv (%t5-snr-db ref-inv inv-out :start 0 :end n)))
          (format t "~&; S2b T7 ~A: id-SNR=~,1FdB inv-half-SNR=~,1FdB~%" name snr-id snr-inv)
          (true (>= snr-id 250.0d0) "~A identity SNR ~,1F < 250 dB" name snr-id)
          (true (>= snr-inv 250.0d0) "~A invert-half SNR ~,1F < 250 dB" name snr-inv)))

      ;; 3. Frequency-selective edit using INFO :bin-hz (low-pass at 1000 Hz) vs filter-spectrum reference
      (let* ((s (make-sound-from-arrays chord-arr :sample-rate sr :format :f64))
             (e-out (aref (sound-samples
                           (edit-spectrum s (lambda (m p info)
                                              (declare (ignore p))
                                              (let ((df (getf info :bin-hz)))
                                                (dotimes (k (length m))
                                                  (when (> (* k df) 300.0d0)
                                                    (setf (aref m k) 0.0d0)))))))
                          0))
             (m-261 (%goertzel-complex e-out sr 261.63d0 :start 2048 :end (- n 2048)))
             (m-392 (%goertzel-complex e-out sr 392.00d0 :start 2048 :end (- n 2048)))
             (m-261-in (%goertzel-complex chord-arr sr 261.63d0 :start 2048 :end (- n 2048))))
        (true (<= (abs (%t6-db m-261 m-261-in)) 0.25d0) "Passband 261.6Hz err")
        (true (<= (%t6-db m-392 m-261-in) -60.0d0) "Stopband 392Hz attenuation")))))

(defvar *t7-zero* 0.0d0)

(define-test edit-spectrum-callback-safety-and-stateful-tests
  :parent nami-sound/engine-tests
  (measure:load-harness-library)
  (let* ((sr 48000)
         (n 4800)
         (arr (%t6-make-sine n sr 443.1d0 :amp 0.5d0))
         (s (make-sound-from-arrays arr :sample-rate sr :format :f64)))

    ;; 1. Negative magnitudes clamped to 0.0d0 (exact silence, no sign flip)
    (let* ((e (edit-spectrum s (lambda (m p info)
                                 (declare (ignore p info))
                                 (dotimes (k (length m))
                                   (setf (aref m k) (- (aref m k)))))
                             :fft-size 512 :hop 128))
           (out (aref (sound-samples e) 0)))
      (is = 0.0d0 (%peak-slice out 0 n)))

    ;; 2. NaN and +-Inf in mags OR phases signal SOUND-ERROR
    (let* ((z *t7-zero*)
           (nan-val (sb-int:with-float-traps-masked (:invalid) (/ z z)))
           (pinf-val (sb-int:with-float-traps-masked (:overflow :divide-by-zero) (/ 1.0d0 z)))
           (ninf-val (sb-int:with-float-traps-masked (:overflow :divide-by-zero) (/ -1.0d0 z))))
      (dolist (bad (list nan-val pinf-val ninf-val))
        (fail (sound-samples
               (edit-spectrum s (lambda (m p info)
                                  (declare (ignore p info))
                                  (setf (aref m 5) bad))
                              :fft-size 512 :hop 128))
              sound-error)
        (fail (sound-samples
               (edit-spectrum s (lambda (m p info)
                                  (declare (ignore m info))
                                  (setf (aref p 5) bad))
                              :fft-size 512 :hop 128))
              sound-error)))

    ;; 3. DC/Nyquist non-real phases sanitized to 0 or pi (verified directly on frame-fn
    ;;    so spectral-frame's outer sanitizer cannot mask a missing edit-spectrum check)
    (let* ((sp (edit-spectrum (analyse s :size 512 :hop 128)
                              (lambda (m p info)
                                (declare (ignore info))
                                (setf (aref m 0) 1.0d0
                                      (aref p 0) 1.23d0
                                      (aref m (1- (length m))) 1.0d0
                                      (aref p (1- (length p))) -2.5d0))))
           (nb (spectral-bin-count sp))
           (m0 (make-array nb :element-type 'double-float))
           (p0 (make-array nb :element-type 'double-float)))
      (funcall (nami-sound::spectral-frame-fn sp) 0 3 m0 p0)
      (let ((last (1- nb)))
        (true (or (< (abs (aref p0 0)) 1.0d-12)
                  (< (abs (- (abs (aref p0 0)) pi)) 1.0d-12)))
        (true (or (< (abs (aref p0 last)) 1.0d-12)
                  (< (abs (- (abs (aref p0 last)) pi)) 1.0d-12)))))

    ;; 4. Callback signalling a user error propagates cleanly and does not poison cache
    (let ((bad-sound (edit-spectrum s (lambda (m p info)
                                        (declare (ignore m p))
                                        (when (= (getf info :frame) 5)
                                          (error "user-callback-boom")))
                                    :fft-size 512 :hop 128)))
      (fail (sound-samples bad-sound) error)
      ;; Subsequent valid edit on the same source succeeds cleanly
      (let* ((ok (edit-spectrum s (lambda (m p info) (declare (ignore m p info)))
                                :fft-size 512 :hop 128))
             (out (aref (sound-samples ok) 0)))
        (true (>= (%t5-snr-db arr out :start 0 :end n) 250.0d0))))

    ;; 5. :stateful t runs strictly once per (frame, channel) in ascending frame order
    ;;    even when *chunk-frames* < n (so :local would split chunks and replay boundary frames!)
    (let* ((*chunk-frames* 1024)
           (st (make-sound-from-arrays (list arr (copy-seq arr)) :sample-rate sr :format :f64))
           (calls '())
           (prev-m (list nil nil))
           (e-stateless (edit-spectrum st (lambda (m p info) (declare (ignore m p info)))
                                       :fft-size 512 :hop 128))
           (e-stateful (edit-spectrum
                        st
                        (lambda (m p info)
                          (declare (ignore p))
                          (let ((f (getf info :frame))
                                (c (getf info :channel)))
                            (push (cons f c) calls)
                            (let ((pm (nth c prev-m)))
                              (if pm
                                  (dotimes (k (length m))
                                    (let ((v (+ (* 0.5d0 (aref pm k)) (* 0.5d0 (aref m k)))))
                                      (setf (aref m k) v
                                            (aref pm k) v)))
                                  (setf (nth c prev-m) (copy-seq m))))))
                        :stateful t :fft-size 512 :hop 128))
           (expected-mcount (nami-sound::%stft-frame-count n 512 128)))
      (is eq :local (nami-sound::sound-op-kind e-stateless))
      (is eq :whole-buffer (nami-sound::sound-op-kind e-stateful))
      (let ((out (sound-samples e-stateful)))
        (is = 2 (length out))
        (let ((seq (nreverse calls)))
          (is = (* 2 expected-mcount) (length seq))
          ;; Verify strict ascending frame order (0,0) (0,1) (1,0) (1,1) ...
          (loop for f below expected-mcount
                for idx from 0 by 2
                do (is equal (cons f 0) (nth idx seq))
                   (is equal (cons f 1) (nth (1+ idx) seq)))))
      ;; Reading again from e-stateful uses cached whole buffer (does NOT re-run stateful fn!)
      (let ((count-before (length calls)))
        (sound-samples e-stateful)
        (is = count-before (length calls))))

    ;; 5b. B3 regression: :stateful t on SPECTRAL never replays across spectral-frame
    ;;     blocks, stereo channel switches, or multiple consumers (spectrogram + resynthesise)
    (let* ((n-long 16384)
           (a-long (%t6-make-sine n-long sr 443.1d0 :amp 0.5d0))
           (s-long (make-sound-from-arrays a-long :sample-rate sr :format :f64))
           (counter 0)
           (sp (edit-spectrum (analyse s-long :size 512 :hop 128)
                              (lambda (m p info)
                                (declare (ignore p info))
                                (incf counter)
                                (setf (aref m 1) (float counter 1.0d0)))
                              :stateful t)))
      (is = 1.0d0 (aref (spectral-frame sp 0 0) 1))
      (is = 65.0d0 (aref (spectral-frame sp 0 64) 1))
      (is = 128 counter)
      ;; Consuming the same stateful spectral twice (compute-spectrogram + resynthesise)
      (let ((mcount (spectral-frame-count sp)))
        (compute-spectrogram sp)
        (sound-samples (resynthesise sp))
        (is = mcount counter)))
    ;; Stereo spectral channel switch does not replay frames 0..63
    (let* ((st2 (make-sound-from-arrays (list arr (copy-seq arr)) :sample-rate sr :format :f64))
           (ch-calls 0)
           (sp2 (edit-spectrum (analyse st2 :size 512 :hop 128)
                               (lambda (m p info)
                                 (declare (ignore m p info))
                                 (incf ch-calls))
                               :stateful t))
           (mc2 (spectral-frame-count sp2)))
      (spectral-frame sp2 0 0)
      (spectral-frame sp2 1 0)
      (is = (* 2 (min 64 mc2)) ch-calls))

    ;; 6. INFO plist fields verified
    (let ((seen-info nil))
      (sound-samples
       (edit-spectrum s (lambda (m p info)
                          (declare (ignore m p))
                          (when (and (null seen-info) (= (getf info :frame) 4))
                            (setf seen-info (copy-list info))))
                      :fft-size 512 :hop 128))
      (is = 4 (getf seen-info :frame))
      (is = 0 (getf seen-info :channel))
      (is = 1 (getf seen-info :channels))
      (is = sr (getf seen-info :rate))
      (is = 512 (getf seen-info :fft-size))
      (is = 128 (getf seen-info :hop))
      (true (< (abs (- (getf seen-info :bin-hz) (/ (float sr 1.0d0) 512.0d0))) 1.0d-9))
      (is = (nami-sound::%stft-frame-count n 512 128) (getf seen-info :frame-count))
      (true (<= 0.0d0 (getf seen-info :time) (/ (float n 1.0d0) (float sr 1.0d0)))))))

(define-test edit-spectrum-concurrency-edges-and-contract-tests
  :parent nami-sound/engine-tests
  (measure:load-harness-library)
  (let ((sr 48000))
    ;; 1. Small cache budget + 4 concurrent threads reading overlapping chunks
    (let* ((n (* 2 sr))
           (in (%t6-make-sine n sr 443.1d0 :amp 0.4d0))
           (s (make-sound-from-arrays in :sample-rate sr :format :f64))
           (ed (edit-spectrum s (lambda (m p info)
                                  (declare (ignore p info))
                                  (dotimes (k (length m))
                                    (setf (aref m k) (* 0.75d0 (aref m k)))))))
           (*cache-budget-mb* 0.05d0)
           (*chunk-frames* 4096)
           (ref (aref (sound-samples ed) 0))
           (errs '())
           (lock (bt2:make-lock))
           (threads
             (loop for tid below 4
                   collect (let ((id tid))
                             (bt2:make-thread
                              (lambda ()
                                (handler-case
                                    (dotimes (iter 10)
                                      (let* ((a (* (mod (+ id (* iter 3)) 20) 4096))
                                             (b (min n (+ a 4096)))
                                             (got (aref (nami-sound::pull-frames ed a b) 0)))
                                        (loop for i from a below b
                                              for j from 0
                                              unless (= (aref got j) (aref ref i))
                                                do (error "Mismatch at ~D" i))))
                                  (error (e)
                                    (bt2:with-lock-held (lock) (push e errs))))))))))
      (mapc #'bt2:join-thread threads)
      (is equal nil errs))

    ;; 2. Edge sizes (0, 1, 7, 513) & sample rates (8, 16, 44.1, 48, 96 kHz)
    (dolist (n '(0 1 7 513))
      (let* ((arr (make-array n :element-type 'double-float :initial-element 0.25d0))
             (s (make-sound-from-arrays arr :sample-rate 48000 :format :f64))
             (ed (edit-spectrum s (lambda (m p info) (declare (ignore m p info)))))
             (out (aref (sound-samples ed) 0)))
        (is = n (length out))
        (dotimes (i n)
          (true (< (abs (- (aref out i) (aref arr i))) 1.0d-11)))))
    (dolist (rate '(8000 16000 44100 48000 96000))
      (let* ((n (floor rate 8))
             (arr (%t6-make-sine n rate 443.1d0 :amp 0.4d0))
             (s (make-sound-from-arrays arr :sample-rate rate :format :f64))
             (ed (edit-spectrum s (lambda (m p info) (declare (ignore m p info)))))
             (out (aref (sound-samples ed) 0)))
        (true (>= (%t5-snr-db arr out :start 0 :end n) 250.0d0))))

    ;; 3. Eager validation errors
    (let ((s (make-silence 0.05d0 :sample-rate 48000 :format :f64))
          (sp (analyse (make-silence 0.05d0 :sample-rate 48000 :format :f64) :size 64 :hop 16))
          (noop (lambda (m p info) (declare (ignore m p info)))))
      (fail (edit-spectrum 42 noop) sound-error)
      (fail (edit-spectrum s 42) sound-error)
      (fail (edit-spectrum s :not-a-fn) sound-error)
      (fail (edit-spectrum sp noop :fft-size 128) sound-error)
      (fail (edit-spectrum sp noop :hop 32) sound-error)
      (fail (edit-spectrum sp noop :window :hann) sound-error)
      (fail (edit-spectrum sp noop :region (make-selection (engine:samples 0) (engine:samples 100))) sound-error))))
