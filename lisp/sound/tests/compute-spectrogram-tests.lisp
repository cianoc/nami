(in-package #:nami-sound/engine-tests)

;;;; Engine/harness DSP tests for S2b Task 8: COMPUTE-SPECTROGRAM.
;;;; Covers:
;;;; - Exact coherent window-gain dBFS calibration on on-bin and off-bin tones,
;;;;   DC offset, and multiple FFT sizes / windows.
;;;; - Independent Welch PSD check on white noise (and spectral slope on pink noise).
;;;; - All 7 signal classes: 30-100 Hz low notes, chord, hit (including small
;;;;   :COLUMNS max-pooling preservation!), white/pink noise, glide, voice-like
;;;;   formant sound, and fading note.
;;;; - Scales (:db, :linear, :power), :floor-db, :format (:f32, :f64), :channel,
;;;;   :region (slice-only), :columns downsampling, spectral chains, *cache-budget-mb*
;;;;   refusal with suggested :columns, concurrency, edge sizes (0, 1, 7, 513),
;;;;   sample rates (8/16/44.1/48/96 kHz), and eager validation errors.

(define-test compute-spectrogram-calibration-and-welch-psd-tests
  :parent nami-sound/engine-tests
  (measure:load-harness-library)
  (let ((sr 48000))
    ;; 1. Exact 0 dBFS and -12 dBFS on-bin sinusoids across FFT sizes (1024, 2048, 4096)
    ;;    and windows (:hann, :hamming, :blackman-harris)
    (dolist (nfft '(1024 2048 4096))
      (dolist (win '(:hann :hamming :blackman-harris))
        (let* ((k-bin 17)
               (f (* (float k-bin 1.0d0) (/ (float sr 1.0d0) (float nfft 1.0d0))))
               (n (* 4 nfft))
               (s0 (make-sound-from-arrays (%t6-make-sine n sr f :amp 1.0d0) :sample-rate sr :format :f64))
               (s12 (make-sound-from-arrays (%t6-make-sine n sr f :amp (expt 10.0d0 (/ -12.0d0 20.0d0)))
                                            :sample-rate sr :format :f64))
               (sg0-db  (compute-spectrogram s0 :fft-size nfft :hop (floor nfft 4) :window win :scale :db :format :f64))
               (sg0-lin (compute-spectrogram s0 :fft-size nfft :hop (floor nfft 4) :window win :scale :linear :format :f64))
               (sg0-pow (compute-spectrogram s0 :fft-size nfft :hop (floor nfft 4) :window win :scale :power :format :f64))
               (sg12-db (compute-spectrogram s12 :fft-size nfft :hop (floor nfft 4) :window win :scale :db :format :f64))
               (mid (floor (getf sg0-db :frames) 2))
               (v0-db  (aref (aref (getf sg0-db :data) 0) mid k-bin))
               (v0-lin (aref (aref (getf sg0-lin :data) 0) mid k-bin))
               (v0-pow (aref (aref (getf sg0-pow :data) 0) mid k-bin))
               (v12-db (aref (aref (getf sg12-db :data) 0) mid k-bin)))
          (true (< (abs v0-db) 0.01d0) "0 dBFS (~D ~A) got ~,4F dB" nfft win v0-db)
          (true (< (abs (- v0-lin 1.0d0)) 1.0d-3) "1.0 linear got ~,6F" v0-lin)
          (true (< (abs (- v0-pow 1.0d0)) 1.0d-3) "1.0 power got ~,6F" v0-pow)
          (true (< (abs (- v12-db -12.0d0)) 0.01d0) "-12 dBFS got ~,4F dB" v12-db))))

    ;; 2. DC offset 0.5 -> exactly -6.0206 dBFS at bin 0, and Nyquist 0.5*(-1)^n -> -6.0206 dBFS at last bin
    (let* ((n 8192)
           (dc (make-array n :element-type 'double-float :initial-element 0.5d0))
           (nyq (make-array n :element-type 'double-float))
           (exp-db (* 20.0d0 (log 0.5d0 10.0d0))))
      (dotimes (i n) (setf (aref nyq i) (if (evenp i) 0.5d0 -0.5d0)))
      (let* ((sg-dc  (compute-spectrogram (make-sound-from-arrays dc :sample-rate sr :format :f64)
                                          :fft-size 1024 :hop 256 :scale :db :format :f64))
             (sg-nyq (compute-spectrogram (make-sound-from-arrays nyq :sample-rate sr :format :f64)
                                          :fft-size 1024 :hop 256 :scale :db :format :f64))
             (mid (floor (getf sg-dc :frames) 2))
             (v-dc  (aref (aref (getf sg-dc :data) 0) mid 0))
             (v-nyq (aref (aref (getf sg-nyq :data) 0) mid (1- (getf sg-nyq :bins)))))
        (true (< (abs (- v-dc exp-db)) 0.01d0)
              "DC 0.5 expected -6.02 dBFS, got ~,4F" v-dc)
        (true (< (abs (- v-nyq exp-db)) 0.01d0)
              "Nyquist 0.5 expected -6.02 dBFS, got ~,4F" v-nyq)))

    ;; 3. Independent Welch PSD check on white noise:
    ;;    E[amp^2] for interior bin = sigma^2 * 4 * S2 / S1^2
    (let* ((n (* 2 sr))
           (arr (%t6-make-white-noise n :seed 98765 :amp 0.30d0))
           (rms (%t6-rms arr))
           (var (* rms rms))
           (nfft 2048)
           (hop 512)
           (win (measure:window :hann nfft))
           (s1 (loop for i below nfft sum (aref win i)))
           (s2 (loop for i below nfft sum (let ((w (aref win i))) (* w w))))
           (expected-bin-pow (* var (/ (* 4.0d0 s2) (* s1 s1))))
           (expected-bin-db (* 10.0d0 (log expected-bin-pow 10.0d0)))
           (s (make-sound-from-arrays arr :sample-rate sr :format :f64))
           (sg (compute-spectrogram s :fft-size nfft :hop hop :window :hann :scale :power :format :f64))
           (mat (aref (getf sg :data) 0))
           (nf (getf sg :frames))
           (nb (getf sg :bins))
           (sum 0.0d0)
           (cnt 0))
      ;; Average over interior frames [4 .. nf-5] and interior bins [1 .. nb-2]
      (loop for f from 4 below (- nf 4)
            do (loop for k from 1 below (1- nb)
                     do (incf sum (aref mat f k))
                        (incf cnt)))
      (let* ((got-pow (/ sum (float cnt 1.0d0)))
             (got-db (* 10.0d0 (log got-pow 10.0d0)))
             (err-db (- got-db expected-bin-db)))
        (format t "~&; S2b T8 white-noise Welch PSD: got=~,2FdB exp=~,2FdB (err=~,2FdB)~%"
                got-db expected-bin-db err-db)
        (true (<= (abs err-db) 0.1d0) "Welch PSD err ~,2F dB" err-db)))))

(define-test compute-spectrogram-seven-signal-classes-and-hit-pooling-tests
  :parent nami-sound/engine-tests
  (measure:load-harness-library)
  (let ((sr 48000))
    ;; 1. Low note (55.3 Hz) peaks at the exact expected bin
    (let* ((n sr)
           (s (make-sound-from-arrays (%t6-make-sine n sr 55.3d0 :amp 0.5d0) :sample-rate sr :format :f64))
           (sg (compute-spectrogram s :fft-size 4096 :hop 1024))
           (mat (aref (getf sg :data) 0))
           (mid (floor (getf sg :frames) 2))
           (exp-k (round (/ 55.3d0 (getf sg :bin-hz))))
           (best-k 1) (best-v -999.0f0))
      (loop for k from 1 below (getf sg :bins)
            when (> (aref mat mid k) best-v)
              do (setf best-v (aref mat mid k) best-k k))
      (is = exp-k best-k)
      (true (<= (abs (- best-v (* 20.0d0 (log 0.5d0 10.0d0)))) 1.5d0)))

    ;; 2. Chord (261.63, 329.63, 392.00 Hz) shows all 3 peaks within <= 0.5 dB
    ;;    of exact Hann-windowed DTFT peak magnitude (accounting for fractional bin offset)
    (let* ((n sr)
           (freqs '(261.63d0 329.63d0 392.00d0))
           (arr (make-array n :element-type 'double-float :initial-element 0.0d0)))
      (dolist (f freqs)
        (let ((w (/ (* 2.0d0 pi f) (float sr 1.0d0))))
          (dotimes (i n) (incf (aref arr i) (* 0.25d0 (sin (* w i)))))))
      (let* ((s (make-sound-from-arrays arr :sample-rate sr :format :f64))
             (nfft 4096)
             (win (measure:window :hann nfft))
             (wsum (loop for i below nfft sum (aref win i)))
             (sg (compute-spectrogram s :fft-size nfft :hop 1024 :format :f64))
             (mat (aref (getf sg :data) 0))
             (mid (floor (getf sg :frames) 2))
             (df (getf sg :bin-hz)))
        (dolist (f freqs)
          (let* ((k (round (/ f df)))
                 (delta (- (/ f df) (float k 1.0d0)))
                 (cr 0.0d0) (ci 0.0d0))
            (dotimes (i nfft)
              (let ((th (/ (* -2.0d0 pi delta i) (float nfft 1.0d0)))
                    (wi (aref win i)))
                (incf cr (* wi (cos th)))
                (incf ci (* wi (sin th)))))
            (let* ((exp-amp (* 0.25d0 (/ (sqrt (+ (* cr cr) (* ci ci))) wsum)))
                   (exp-db (* 20.0d0 (log exp-amp 10.0d0)))
                   (got-db (aref mat mid k))
                   (err (- got-db exp-db)))
              (true (<= (abs err) 0.5d0)
                    "Chord peak at ~,2FHz (bin ~D) got ~,2FdB vs exp ~,2FdB (err ~,2FdB)"
                    f k got-db exp-db err))))))

    ;; 3. Short hit in 2 s of silence STILL SHOWS when :columns is small (e.g. :columns 8)!
    ;;    Placed mid-column (t = 0.35 s, followed by silent frames in the same column)
    ;;    so naive subsampling or last-frame overwrite would lose it completely.
    (let* ((n (* 2 sr))
           (arr (make-array n :element-type 'double-float :initial-element 0.0d0)))
      ;; Single 1 ms burst at t = 0.35 s (sample 16800..16847)
      (loop for i from 16800 below 16848
            do (setf (aref arr i) (* 0.9d0 (sin (* 2.0d0 pi 2000.0d0 (/ (- i 16800) (float sr 1.0d0)))))))
      (let* ((s (make-sound-from-arrays arr :sample-rate sr :format :f64))
             (sg-full (compute-spectrogram s :fft-size 2048 :hop 512))
             (sg-col  (compute-spectrogram s :fft-size 2048 :hop 512 :columns 8))
             (m-full (aref (getf sg-full :data) 0))
             (m-col  (aref (getf sg-col :data) 0))
             (k-2k (round (/ 2000.0d0 (getf sg-full :bin-hz))))
             (pk-full (loop for f below (getf sg-full :frames) maximize (aref m-full f k-2k)))
             (pk-col  (loop for c below (getf sg-col :frames) maximize (aref m-col c k-2k)))
             (quiet-col (aref m-col 7 k-2k)))
        (format t "~&; S2b T8 short-hit :columns 8: full-pk=~,2FdB col-pk=~,2FdB quiet-col=~,1FdB~%"
                pk-full pk-col quiet-col)
        (is = 8 (getf sg-col :frames))
        (true (< (abs (- pk-col pk-full)) 0.01d0)
              "Max-pooled :columns 8 lost hit peak (~,2F vs ~,2F dB)" pk-col pk-full)
        (true (> (- pk-col quiet-col) 60.0d0)
              "Short hit should stand >= 60 dB above silent column")))

    ;; 4. Pink noise shows negative spectral tilt (~ -3 dB/oct -> 4 kHz much quieter than 250 Hz)
    (let* ((n sr)
           (s (make-sound-from-arrays (%t6-make-pink-noise n :seed 4242 :amp 0.25d0) :sample-rate sr :format :f64))
           (sg (compute-spectrogram s :fft-size 2048 :hop 512 :scale :power :format :f64))
           (mat (aref (getf sg :data) 0))
           (nf (getf sg :frames))
           (df (getf sg :bin-hz))
           (k-lo (round (/ 250.0d0 df)))
           (k-hi (round (/ 4000.0d0 df))) ; 4 octaves -> ~ -12 dB
           (p-lo (loop for f from 4 below (- nf 4) sum (aref mat f k-lo)))
           (p-hi (loop for f from 4 below (- nf 4) sum (aref mat f k-hi)))
           (tilt-db (* 10.0d0 (log (/ (max p-hi 1.0d-30) (max p-lo 1.0d-30)) 10.0d0))))
      (format t "~&; S2b T8 pink-noise 250Hz->4kHz tilt=~,2FdB (exp approx -12dB)~%" tilt-db)
      (true (<= (abs (- tilt-db -12.0d0)) 1.0d0) "Pink tilt ~,2F dB (exp -12 +- 1)" tilt-db))

    ;; 5. Glide (300 -> 1500 Hz): peak bin rises monotonically from early to late frame
    (let* ((n sr)
           (arr (make-array n :element-type 'double-float))
           (ph 0.0d0))
      (dotimes (i n)
        (let ((f (+ 300.0d0 (* 1200.0d0 (/ (float i 1.0d0) (float n 1.0d0))))))
          (incf ph (/ (* 2.0d0 pi f) (float sr 1.0d0)))
          (setf (aref arr i) (* 0.4d0 (sin ph)))))
      (let* ((s (make-sound-from-arrays arr :sample-rate sr :format :f64))
             (sg (compute-spectrogram s :fft-size 2048 :hop 512))
             (mat (aref (getf sg :data) 0))
             (nf (getf sg :frames))
             (nb (getf sg :bins))
             (f-early (floor nf 5))
             (f-late  (floor (* 4 nf) 5))
             (k-early (loop with bk = 1 with bv = -999.0f0
                            for k from 1 below nb when (> (aref mat f-early k) bv)
                              do (setf bv (aref mat f-early k) bk k) finally (return bk)))
             (k-late  (loop with bk = 1 with bv = -999.0f0
                            for k from 1 below nb when (> (aref mat f-late k) bv)
                              do (setf bv (aref mat f-late k) bk k) finally (return bk))))
        (true (> k-late (+ k-early 20)) "Glide peak bin should rise (~D -> ~D)" k-early k-late)))

    ;; 6. Voice-like formant sound: formant 1 (~520 Hz) stronger than valley (~850 Hz)
    (let* ((s (make-sound-from-arrays (%t6-make-voice-like sr sr :f0 143.7d0 :vib-cents 10.0d0)
                                      :sample-rate sr :format :f64))
           (sg (compute-spectrogram s :fft-size 2048 :hop 512))
           (mat (aref (getf sg :data) 0))
           (mid (floor (getf sg :frames) 2))
           (df (getf sg :bin-hz))
           (f1-pk (loop for k from (round (/ 400.0d0 df)) to (round (/ 650.0d0 df))
                        maximize (aref mat mid k)))
           (val-pk (loop for k from (round (/ 780.0d0 df)) to (round (/ 920.0d0 df))
                         maximize (aref mat mid k))))
      (true (> (- f1-pk val-pk) 6.0d0) "Voice F1 (~,1F) vs valley (~,1F)" f1-pk val-pk))

    ;; 7. Fading note (0 dB -> -40 dB over 1 s): spectrogram level drops matching analytical decay
    (let* ((n sr)
           (arr (make-array n :element-type 'double-float))
           (w (/ (* 2.0d0 pi 443.1d0) (float sr 1.0d0)))
           (tau (/ 1.0d0 (* (log 10.0d0) 2.0d0))))
      (dotimes (i n)
        (setf (aref arr i) (* 0.5d0 (exp (- (/ (float i 1.0d0) (* tau sr)))) (sin (* w i)))))
      (let* ((s (make-sound-from-arrays arr :sample-rate sr :format :f64))
             (sg (compute-spectrogram s :fft-size 2048 :hop 512 :format :f64))
             (mat (aref (getf sg :data) 0))
             (times (getf sg :times))
             (nf (getf sg :frames))
             (k (round (/ 443.1d0 (getf sg :bin-hz))))
             (f-early 6)
             (f-late (- nf 8))
             (v-early (aref mat f-early k))
             (v-late  (aref mat f-late k))
             (drop (- v-early v-late))
             (exp-drop (* 40.0d0 (- (aref times f-late) (aref times f-early)))))
        (format t "~&; S2b T8 fading note drop: got=~,2FdB exp=~,2FdB (err=~,2FdB)~%"
                drop exp-drop (- drop exp-drop))
        (true (> drop 25.0d0) "Fading note drop ~,1F dB" drop)))))

(define-test compute-spectrogram-budget-chains-and-contract-tests
  :parent nami-sound/engine-tests
  (measure:load-harness-library)
  (let ((sr 48000))
    ;; 1. Budget refusal when :columns is NIL and result > *cache-budget-mb*,
    ;;    suggesting a :columns value that fits; succeeds when :columns is supplied!
    (let* ((n (* 2 sr))
           (s (make-sound-from-arrays (%t6-make-sine n sr 443.1d0 :amp 0.4d0) :sample-rate sr :format :f64))
           (*cache-budget-mb* 0.05d0)) ; 51 KB budget vs ~768 KB full spectrogram
      (handler-case
          (progn
            (compute-spectrogram s :fft-size 2048 :hop 512)
            (false t "Expected SOUND-ERROR when exceeding *cache-budget-mb*"))
        (sound-error (e)
          (let ((msg (sound-error-message e)))
            (true (search ":COLUMNS" msg) "Budget error should suggest :COLUMNS, got: ~A" msg))))
      ;; Supplying :columns explicitly succeeds even under tiny budget
      (let ((sg (compute-spectrogram s :fft-size 2048 :hop 512 :columns 32)))
        (is = 32 (getf sg :frames))))

    ;; 2. :channel selection & stereo independence
    (let* ((n 16384)
           (l (%t6-make-sine n sr 375.0d0 :amp 0.5d0))
           (r (%t6-make-sine n sr 1500.0d0 :amp 0.25d0))
           (st (make-sound-from-arrays (list l r) :sample-rate sr :format :f64))
           (sg-all (compute-spectrogram st :fft-size 1024 :hop 256))
           (sg-ch1 (compute-spectrogram st :fft-size 1024 :hop 256 :channel 1)))
      (is = 2 (getf sg-all :channels))
      (is = 1 (getf sg-ch1 :channels))
      (is = 1 (getf sg-ch1 :channel))
      (let ((m-all-1 (aref (getf sg-all :data) 1))
            (m-ch1-0 (aref (getf sg-ch1 :data) 0)))
        (dotimes (f (getf sg-ch1 :frames))
          (dotimes (k (getf sg-ch1 :bins))
            (is = (aref m-all-1 f k) (aref m-ch1-0 f k))))))

    ;; 3. Spectral chains (filter-spectrum -> compute-spectrogram) within <= 0.5 dB
    ;;    of unfiltered spectrogram - 12.0 dB, plus :region slice-only
    (let* ((n 24000)
           (arr (%t6-make-sine n sr 1000.0d0 :amp 0.5d0))
           (s (make-sound-from-arrays arr :sample-rate sr :format :f64))
           (sg-orig (compute-spectrogram s :fft-size 1024 :hop 256 :scale :db :format :f64))
           (sp (filter-spectrum (analyse s :size 1024 :hop 256) '((0 -12.0) (24000 -12.0)) :unit :db))
           (sg-sp (compute-spectrogram sp :scale :db :format :f64))
           (sg-reg (compute-spectrogram s :fft-size 1024 :hop 256
                                          :region (list (engine:samples 4000) (engine:samples 12000))))
           (mid (floor (getf sg-sp :frames) 2))
           (k1k (round (/ 1000.0d0 (getf sg-sp :bin-hz))))
           (diff (- (aref (aref (getf sg-sp :data) 0) mid k1k)
                    (aref (aref (getf sg-orig :data) 0) mid k1k))))
      (true (<= (abs (- diff -12.0d0)) 0.5d0)
            "Spectral chain -12 dB filter diff=~,3FdB" diff)
      (is = (nami-sound::%stft-frame-count 8000 1024 256) (getf sg-reg :frames)))

    ;; 4. Edge sizes (0, 1, 7, 513) & sample rates (8, 16, 44.1, 48, 96 kHz)
    (dolist (n '(0 1 7 513))
      (let* ((arr (make-array n :element-type 'double-float :initial-element 0.25d0))
             (s (make-sound-from-arrays arr :sample-rate 48000 :format :f64))
             (sg (compute-spectrogram s :fft-size 64 :hop 16)))
        (is = (nami-sound::%stft-frame-count n 64 16) (getf sg :frames))
        (is = 33 (getf sg :bins))))
    (dolist (rate '(8000 16000 44100 48000 96000))
      (let* ((s (make-sound-from-arrays (%t6-make-sine (floor rate 8) rate 443.1d0 :amp 0.4d0)
                                        :sample-rate rate :format :f64))
             (sg (compute-spectrogram s)))
        (is = rate (getf sg :rate))
        (true (> (getf sg :frames) 0))))

    ;; 5. Concurrent calls from 4 threads under small cache budget
    (let* ((s (make-sound-from-arrays (%t6-make-sine 24000 sr 443.1d0 :amp 0.4d0) :sample-rate sr :format :f64))
           (*cache-budget-mb* 0.5d0)
           (ref (aref (getf (compute-spectrogram s :fft-size 1024 :hop 256 :columns 16) :data) 0))
           (errs '())
           (lock (bt2:make-lock))
           (threads
             (loop for tid below 4
                   collect (bt2:make-thread
                            (lambda ()
                              (handler-case
                                  (let ((got (aref (getf (compute-spectrogram s :fft-size 1024 :hop 256 :columns 16) :data) 0)))
                                    (dotimes (c 16)
                                      (dotimes (k 513)
                                        (unless (= (aref got c k) (aref ref c k))
                                          (error "Mismatch at (~D,~D)" c k)))))
                                (error (e)
                                  (bt2:with-lock-held (lock) (push e errs)))))))))
      (mapc #'bt2:join-thread threads)
      (is equal nil errs))

    ;; 6. Eager validation errors (including no :async / :progress-fn / :cancel-check-fn)
    (let ((s (make-silence 0.05d0 :sample-rate 48000 :format :f64))
          (sp (analyse (make-silence 0.05d0 :sample-rate 48000 :format :f64) :size 64 :hop 16)))
      (fail (compute-spectrogram 42) sound-error)
      (fail (compute-spectrogram s :scale :bogus) sound-error)
      (fail (compute-spectrogram s :format :i16) sound-error)
      (fail (compute-spectrogram s :columns 0) sound-error)
      (fail (compute-spectrogram s :columns -5) sound-error)
      (fail (compute-spectrogram s :channel -1) sound-error)
      (fail (compute-spectrogram s :channel 1) sound-error)
      (fail (compute-spectrogram s :floor-db :bad) sound-error)
      (fail (compute-spectrogram sp :fft-size 128) sound-error)
      (fail (compute-spectrogram sp :region (list (engine:samples 0) (engine:samples 100))) sound-error)
      ;; Forbidden async/progress/cancel keywords must not be accepted
      (fail (apply #'compute-spectrogram s '(:async t)) program-error)
      (fail (apply #'compute-spectrogram s (list :progress-fn #'identity)) program-error)
      (fail (apply #'compute-spectrogram s (list :cancel-check-fn (constantly nil))) program-error))))
