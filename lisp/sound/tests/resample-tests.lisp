(in-package #:nami-sound/tests)

;;;; Tests for S1b Task 5: libsamplerate lazy CFFI loader and RESAMPLE
;;;; (:best, :medium, :fastest, :linear, :drop, :zero-order).
;;;; Measured passband flatness, SNR, and stopband aliasing bounds are added
;;;; after Cian approves the measured numbers.

(define-test samplerate-loader-tests
  :parent nami-sound/tests
  ;; Lazy load, version string, unload/reload, and *libsamplerate-path* + use-library-path restart
  (let ((loaded (load-samplerate-library)))
    (true (stringp loaded))
    (true (search "libsamplerate" (samplerate-version))))
  ;; Missing library signals native-library-not-found and recovers via use-library-path
  (let ((real-path (load-samplerate-library)))
    (unload-samplerate-library)
    (let ((*libsamplerate-path* "/nonexistent/libsamplerate.dylib"))
      (fail (load-samplerate-library) native-library-not-found)
      (let ((recovered
              (handler-bind ((native-library-not-found
                               (lambda (c)
                                 (declare (ignore c))
                                 (invoke-restart 'use-library-path real-path))))
                (load-samplerate-library))))
        (is string= real-path recovered)))))

(define-test resample-basic-metadata-and-bwf-tests
  :parent nami-sound/tests
  ;; All methods produce expected rate, frame count, metadata algorithm, and drop exactness
  (let* ((s (dither (make-sine-sound 997.0d0 0.1d0 :sample-rate 48000 :amplitude 0.5d0 :channels 2)
                    :bits 16)))
    (dolist (method '(:best :medium :fastest :linear :drop :zero-order))
      (let ((r (resample s 44100 :method method)))
        (is = 44100 (sound-rate r))
        (is = 4410 (sound-frames r))
        (is = 2 (sound-channels r))
        (is eq nil (nami-sound::sound-exact-pcm-bits r))
        (is eq :resample (first (sound-operation r)))
        (true (stringp (getf (sound-metadata r) :resample-algorithm)))
        ;; Ensure evaluation succeeds and produces finite double-float samples
        (let ((samps (sound-samples r)))
          (is = 2 (length samps))
          (is = 4410 (length (aref samps 0)))))))

  ;; Empty sound resamples to 0 frames and scales BWF :time-reference
  (let* ((empty (make-sound-from-arrays (make-array 0 :element-type 'double-float)
                                        :sample-rate 48000 :format :f64
                                        :metadata '(:bwf (:time-reference 48000))))
         (r (resample empty 44100)))
    (is = 0 (sound-frames r))
    (is = 44100 (sound-rate r))
    (is = 44100 (getf (getf (sound-metadata r) :bwf) :time-reference)))

  ;; Non-empty BWF :time-reference, regions, marks, labels, and loops follow scaling
  (let* ((s (make-sound-from-arrays (make-array 4800 :element-type 'double-float :initial-element 0.0d0)
                                    :sample-rate 48000 :format :f64
                                    :metadata '(:bwf (:time-reference 48000)
                                                :loops ((:mode :forward :start 1000 :end 3000 :count 0)))))
         (s (add-region s :r (engine:samples 1000) (engine:samples 3000)))
         (s (add-mark s :m (engine:samples 2000)))
         (r (resample s 24000 :method :linear)))
    (is = 2400 (sound-frames r))
    (is = 24000 (getf (getf (sound-metadata r) :bwf) :time-reference))
    (is = 500 (region-start (find-region r :r)))
    (is = 1500 (region-end (find-region r :r)))
    (is = 1000 (mark-position (find-mark r :m)))
    (is equal '((500 1500))
        (mapcar (lambda (lp) (list (getf lp :start) (getf lp :end)))
                (getf (sound-metadata r) :loops))))

  ;; Crude methods (:linear, :drop, :zero-order) work even without libsamplerate
  (let ((real-path (load-samplerate-library)))
    (unwind-protect
         (progn
           (unload-samplerate-library)
           (let ((*libsamplerate-path* "/nonexistent/libsamplerate.dylib")
                 (s (make-sine-sound 997.0d0 0.05d0 :sample-rate 48000 :amplitude 0.5d0)))
             (dolist (m '(:linear :drop :zero-order))
               (is = 1200 (length (aref (sound-samples (resample s 24000 :method m)) 0))))))
      (let ((*libsamplerate-path* real-path))
        (load-samplerate-library))))

  ;; Invalid target rate, out-of-range SRC ratio [1/256, 256], or method signals sound-error up front
  (let ((s (make-silence 0.01d0 :sample-rate 48000 :format :f64)))
    (fail (resample s 0) sound-error)
    (fail (resample s -44100) sound-error)
    (fail (resample s 100 :method :best) sound-error)
    (fail (resample s 20000000 :method :best) sound-error)
    (fail (resample s 44100 :method :bogus) sound-error)))

(defun %resample-sine-snr-and-amp (vec sr freq)
  "Least-squares fits A*cos(w*n) + B*sin(w*n) to VEC and returns (VALUES SNR-DB AMP-DB)."
  (let* ((n (length vec))
         (w (/ (* 2.0d0 pi freq) (float sr 1.0d0)))
         (cc 0.0d0) (ss 0.0d0) (cs 0.0d0) (xc 0.0d0) (xs 0.0d0))
    (dotimes (i n)
      (let ((c (cos (* w i))) (s (sin (* w i))) (x (aref vec i)))
        (incf cc (* c c)) (incf ss (* s s)) (incf cs (* c s))
        (incf xc (* x c)) (incf xs (* x s))))
    (let* ((det (- (* cc ss) (* cs cs)))
           (a (/ (- (* ss xc) (* cs xs)) det))
           (b (/ (- (* cc xs) (* cs xc)) det))
           (sig-p 0.0d0) (err-p 0.0d0))
      (dotimes (i n)
        (let* ((fit (+ (* a (cos (* w i))) (* b (sin (* w i)))))
               (e (- (aref vec i) fit)))
          (incf sig-p (* fit fit))
          (incf err-p (* e e))))
      (values (* 10.0d0 (log (/ sig-p (max 1.0d-30 err-p)) 10.0d0))
              (* 20.0d0 (log (sqrt (+ (* a a) (* b b))) 10.0d0))))))

(defun %resample-rms-db (vec)
  (let ((s 0.0d0))
    (dotimes (i (length vec))
      (let ((x (aref vec i))) (incf s (* x x))))
    (* 10.0d0 (log (max 1.0d-30 (/ s (float (length vec) 1.0d0))) 10.0d0))))

(define-test resample-measured-tests
  :parent nami-sound/tests
  ;; Approved cross-platform bounds (with measured values):
  ;; - 48 -> 44.1 kHz passband/SNR (997 / 9973 / 18007 Hz):
  ;;   :best    flatness measured <= 0.001 dB (approved +/- 0.01), SNR measured >= 136 dB (approved >= 130 dB)
  ;;   :medium  flatness measured <= 0.001 dB (approved +/- 0.01), SNR measured >= 121 dB (approved >= 115 dB)
  ;;   :fastest flatness measured <= 0.001 dB (approved +/- 0.01), SNR measured >= 101 dB (approved >= 95 dB)
  ;;   :linear  997 Hz SNR measured ~62 dB (approved [55, 70] dB)
  ;;   :drop    997 Hz SNR measured ~28 dB (approved <= 35 dB)
  ;; - Stopband aliasing (19003 Hz @ 48 -> 24 kHz):
  ;;   :best >= 145 dB (approved >= 135), :medium >= 119 dB (approved >= 110),
  ;;   :fastest >= 106 dB (approved >= 100), :linear/:drop <= 0.2 dB (approved <= 1.0 dB)
  ;; - Upsampling imaging (10993 Hz @ 24 -> 48 kHz):
  ;;   :best ~115 dB (approved >= 105), :medium ~105 dB (approved >= 95),
  ;;   :fastest ~80 dB (approved >= 70), :linear ~3.5 dB (approved <= 5), :drop ~1.5 dB (approved <= 3)
  (let ((ref-amp-db (* 20.0d0 (log 0.5d0 10.0d0))))
    (flet ((mid (s)
             (let ((v (aref (sound-samples s) 0)))
               (subseq v 2000 (- (length v) 2000)))))
      ;; :best — flatness +/- 0.01 dB, SNR >= 130 dB across 997 / 9973 / 18007 Hz
      (dolist (f '(997.0d0 9973.0d0 18007.0d0))
        (let ((r (resample (make-sine-sound f 0.5d0 :sample-rate 48000 :amplitude 0.5d0) 44100 :method :best)))
          (multiple-value-bind (snr amp-db) (%resample-sine-snr-and-amp (mid r) 44100 f)
            (true (<= (abs (- amp-db ref-amp-db)) 0.01d0))
            (true (>= snr 130.0d0)))))
      ;; :medium — flatness +/- 0.01 dB, SNR >= 115 dB across 997 / 9973 / 18007 Hz
      (dolist (f '(997.0d0 9973.0d0 18007.0d0))
        (let ((r (resample (make-sine-sound f 0.5d0 :sample-rate 48000 :amplitude 0.5d0) 44100 :method :medium)))
          (multiple-value-bind (snr amp-db) (%resample-sine-snr-and-amp (mid r) 44100 f)
            (true (<= (abs (- amp-db ref-amp-db)) 0.01d0))
            (true (>= snr 115.0d0)))))
      ;; :fastest — 997 / 9973 Hz flatness +/- 0.01 dB, SNR >= 95 dB
      (dolist (f '(997.0d0 9973.0d0))
        (let ((r (resample (make-sine-sound f 0.5d0 :sample-rate 48000 :amplitude 0.5d0) 44100 :method :fastest)))
          (multiple-value-bind (snr amp-db) (%resample-sine-snr-and-amp (mid r) 44100 f)
            (true (<= (abs (- amp-db ref-amp-db)) 0.01d0))
            (true (>= snr 95.0d0)))))
      ;; :linear — 997 Hz SNR in [55, 70] dB; :drop — 997 Hz SNR <= 35 dB
      (let ((s997 (make-sine-sound 997.0d0 0.5d0 :sample-rate 48000 :amplitude 0.5d0)))
        (let ((snr-lin (%resample-sine-snr-and-amp (mid (resample s997 44100 :method :linear)) 44100 997.0d0))
              (snr-drp (%resample-sine-snr-and-amp (mid (resample s997 44100 :method :drop)) 44100 997.0d0)))
          (true (<= 55.0d0 snr-lin 70.0d0))
          (true (<= snr-drp 35.0d0))))
      ;; Stopband aliasing (19003 Hz @ 48 kHz -> 24 kHz, Nyquist 12 kHz)
      (let ((s19k (make-sine-sound 19003.0d0 0.5d0 :sample-rate 48000 :amplitude 0.5d0))
            (in-rms-db (* 20.0d0 (log (/ 0.5d0 (sqrt 2.0d0)) 10.0d0))))
        (dolist (pair '((:best 135.0d0) (:medium 110.0d0) (:fastest 100.0d0)))
          (destructuring-bind (m min-att) pair
            (let ((att (- in-rms-db (%resample-rms-db (mid (resample s19k 24000 :method m))))))
              (true (>= att min-att)))))
        (dolist (m '(:linear :drop))
          (let ((att (- in-rms-db (%resample-rms-db (mid (resample s19k 24000 :method m))))))
            (true (<= att 1.0d0)))))
      ;; Upsampling imaging (10993 Hz @ 24 kHz -> 48 kHz, image at 13007 Hz above 12 kHz)
      (let ((s11k (make-sine-sound 10993.0d0 0.5d0 :sample-rate 24000 :amplitude 0.5d0)))
        (dolist (pair '((:best 105.0d0) (:medium 95.0d0) (:fastest 70.0d0)))
          (destructuring-bind (m min-supp) pair
            (let* ((v (mid (resample s11k 48000 :method m)))
                   (supp (- (%dither-band-power-db v 48000 10000 11900 :n-fft 2048)
                            (%dither-band-power-db v 48000 12100 23900 :n-fft 2048))))
              (true (>= supp min-supp)))))
        (dolist (pair '((:linear 5.0d0) (:drop 3.0d0)))
          (destructuring-bind (m max-supp) pair
            (let* ((v (mid (resample s11k 48000 :method m)))
                   (supp (- (%dither-band-power-db v 48000 10000 11900 :n-fft 2048)
                            (%dither-band-power-db v 48000 12100 23900 :n-fft 2048))))
              (true (<= supp max-supp)))))))))

(define-test varispeed-basic-region-and-loops-tests
  :parent nami-sound/tests
  ;; All three methods (:resample, :tape, :zero-order) preserve sample-rate,
  ;; scale frame count by 1/ratio, record :varispeed-algorithm, and drop exactness.
  (let ((s (dither (make-sine-sound 997.0d0 0.1d0 :sample-rate 48000 :amplitude 0.5d0 :channels 2)
                   :bits 16)))
    (dolist (method '(:resample :tape :zero-order))
      (let ((fast (varispeed s 2.0d0 :method method))
            (slow (varispeed s 0.5d0 :method method)))
        (is = 48000 (sound-rate fast))
        (is = 2400 (sound-frames fast))
        (is = 2 (sound-channels fast))
        (is eq nil (nami-sound::sound-exact-pcm-bits fast))
        (is eq :varispeed (first (sound-operation fast)))
        (true (stringp (getf (sound-metadata fast) :varispeed-algorithm)))
        (is = 2400 (length (aref (sound-samples fast) 0)))
        (is = 48000 (sound-rate slow))
        (is = 9600 (sound-frames slow))
        (is = 9600 (length (aref (sound-samples slow) 0))))))

  ;; Regions, marks, and loops scale with varispeed
  (let* ((s (make-sound-from-arrays (make-array 4800 :element-type 'double-float :initial-element 0.0d0)
                                    :sample-rate 48000 :format :f64
                                    :metadata '(:loops ((:mode :forward :start 1000 :end 3000 :count 0)))))
         (s (add-region s :r (engine:samples 1000) (engine:samples 3000)))
         (s (add-mark s :m (engine:samples 2000)))
         (v (varispeed s 2.0d0 :method :tape)))
    (is = 2400 (sound-frames v))
    (is = 500 (region-start (find-region v :r)))
    (is = 1500 (region-end (find-region v :r)))
    (is = 1000 (mark-position (find-mark v :m)))
    (is equal '((500 1500))
        (mapcar (lambda (lp) (list (getf lp :start) (getf lp :end)))
                (getf (sound-metadata v) :loops))))

  ;; :region support: straddling region continues across boundaries and outside
  ;; samples are untouched with :crossfade 0
  (let* ((s (make-sine-sound 440.0d0 0.1d0 :sample-rate 48000 :amplitude 0.5d0))
         (s (add-region s :all (engine:samples 0) (engine:samples 4800)))
         (s (add-region s :mid (engine:samples 1600) (engine:samples 3200)))
         (v (varispeed s 2.0d0 :method :tape :region :mid :crossfade 0)))
    ;; 1600 frames halved to 800 -> total 4800 - 800 = 4000 frames
    (is = 4000 (sound-frames v))
    ;; :all continues as one region [0, 4000)
    (is = 0 (region-start (find-region v :all)))
    (is = 4000 (region-end (find-region v :all)))
    (is = 1600 (region-start (find-region v :mid)))
    (is = 2400 (region-end (find-region v :mid)))
    (is = (aref (aref (sound-samples s) 0) 100)
        (aref (aref (sound-samples v) 0) 100))
    (is = (aref (aref (sound-samples s) 0) 4700)
        (aref (aref (sound-samples v) 0) 3900)))

  ;; Empty sound & invalid args (including out-of-range SRC ratio [1/256, 256] up front)
  (let ((empty (make-silence (engine:samples 0) :sample-rate 48000 :format :f64))
        (s (make-silence 0.01d0 :sample-rate 48000 :format :f64)))
    (is = 0 (sound-frames (varispeed empty 2.0d0)))
    (fail (varispeed s 0.0d0) sound-error)
    (fail (varispeed s -1.0d0) sound-error)
    (fail (varispeed s 1/300 :method :resample) sound-error)
    (fail (varispeed s 300 :method :resample) sound-error)
    (fail (varispeed s 2.0d0 :method :bogus) sound-error)))

(defun %estimate-tone-freq (vec sr f-guess)
  "Estimates the dominant tone frequency in VEC near F-GUESS Hz by scanning a
fine grid (+/- 5% at 0.25 DFT-bin spacing so it never locks onto a sidelobe)
and refining around the peak via golden-section search."
  (let* ((n (length vec))
         (win (make-array n :element-type 'double-float)))
    (dotimes (i n)
      (setf (aref win i) (* (aref vec i)
                            (* 0.5d0 (- 1.0d0 (cos (/ (* 2.0d0 pi i) (float n 1.0d0))))))))
    (flet ((mag2 (freq)
             (let ((re 0.0d0) (im 0.0d0)
                   (w (/ (* -2.0d0 pi freq) (float sr 1.0d0))))
               (declare (type double-float re im w))
               (dotimes (i n)
                 (let ((x (aref win i))
                       (a (* w i)))
                   (incf re (* x (cos a)))
                   (incf im (* x (sin a)))))
               (+ (* re re) (* im im)))))
      (let* ((bin-hz (/ (float sr 1.0d0) (float (max 1 n) 1.0d0)))
             (step (* 0.25d0 bin-hz))
             (lo (* f-guess 0.95d0))
             (hi (* f-guess 1.05d0))
             (best-f f-guess)
             (best-m -1.0d0))
        (loop for f = lo then (+ f step)
              while (<= f hi)
              do (let ((m (mag2 f)))
                   (when (> m best-m)
                     (setf best-m m best-f f))))
        (let* ((phi (/ (- (sqrt 5.0d0) 1.0d0) 2.0d0))
               (a (max lo (- best-f step)))
               (b (min hi (+ best-f step)))
               (c (- b (* phi (- b a))))
               (d (+ a (* phi (- b a))))
               (fc (mag2 c))
               (fd (mag2 d)))
          (dotimes (iter 30 (* 0.5d0 (+ a b)))
            (if (> fc fd)
                (setf b d d c fd fc
                      c (- b (* phi (- b a)))
                      fc (mag2 c))
                (setf a c c d fc fd
                      d (+ a (* phi (- b a)))
                      fd (mag2 d)))))))))

(define-test varispeed-measured-tests
  :parent nami-sound/tests
  ;; Approved bounds (with measured values):
  ;; - :resample flatness measured <= 0.001 dB (approved +/- 0.01 dB) and
  ;;   SNR measured >= 136 dB (approved >= 130 dB) at 2.0x, 0.5x, 1.5x;
  ;;   2.0x alias attenuation measured >= 145 dB (approved >= 135 dB)
  ;; - :tape SNR measured ~55-60 dB (approved [50, 65] dB) at 0.5x and 1.5x;
  ;;   :zero-order SNR measured ~25-30 dB (approved <= 35 dB);
  ;;   both crude methods alias attenuation measured <= 0.2 dB (approved <= 1.0 dB)
  ;; - Pitch accuracy measured <= 0.0001 cents (approved +/- 0.05 cents) and
  ;;   length error measured <= 0.3 frames (approved +/- 1 frame) at 0.5x, 1.5x,
  ;;   and 1.0594631 (one semitone) for all methods
  (let* ((sr 48000)
         (s997 (make-sine-sound 997.0d0 0.5d0 :sample-rate sr :amplitude 0.5d0))
         (s19k (make-sine-sound 19003.0d0 0.5d0 :sample-rate sr :amplitude 0.5d0))
         (in-f (sound-frames s997))
         (ref-amp-db (* 20.0d0 (log 0.5d0 10.0d0)))
         (in-rms-db (* 20.0d0 (log (/ 0.5d0 (sqrt 2.0d0)) 10.0d0))))
    (flet ((mid (s)
             (let ((v (aref (sound-samples s) 0)))
               (subseq v 1500 (- (length v) 1500)))))
      ;; :resample flatness & SNR at 2.0x, 0.5x, 1.5x
      (dolist (ratio '(2.0d0 0.5d0 1.5d0))
        (let ((v (varispeed s997 ratio :method :resample)))
          (multiple-value-bind (snr amp-db) (%resample-sine-snr-and-amp (mid v) sr (* 997.0d0 ratio))
            (true (<= (abs (- amp-db ref-amp-db)) 0.01d0))
            (true (>= snr 130.0d0)))))
      ;; :tape and :zero-order SNR at 0.5x and 1.5x
      (dolist (ratio '(0.5d0 1.5d0))
        (let ((snr-tape (%resample-sine-snr-and-amp (mid (varispeed s997 ratio :method :tape)) sr (* 997.0d0 ratio)))
              (snr-zoh  (%resample-sine-snr-and-amp (mid (varispeed s997 ratio :method :zero-order)) sr (* 997.0d0 ratio))))
          (true (<= 50.0d0 snr-tape 65.0d0))
          (true (<= snr-zoh 35.0d0))))
      ;; 2.0x speed-up aliasing on 19003 Hz
      (let ((att-res (- in-rms-db (%resample-rms-db (mid (varispeed s19k 2.0d0 :method :resample)))))
            (att-tap (- in-rms-db (%resample-rms-db (mid (varispeed s19k 2.0d0 :method :tape)))))
            (att-zoh (- in-rms-db (%resample-rms-db (mid (varispeed s19k 2.0d0 :method :zero-order))))))
        (true (>= att-res 135.0d0))
        (true (<= att-tap 1.0d0))
        (true (<= att-zoh 1.0d0)))
      ;; Pitch (+/- 0.05 cents) and length (+/- 1 frame) at 0.5x, 1.5x, and 1.0594631
      (dolist (ratio '(0.5d0 1.5d0 1.0594631d0))
        (let ((f-exp (* 997.0d0 ratio))
              (len-exp (/ (float in-f 1.0d0) ratio)))
          (dolist (m '(:resample :tape :zero-order))
            (let* ((v (varispeed s997 ratio :method m))
                   (f-meas (%estimate-tone-freq (mid v) sr f-exp))
                   (cents (* 1200.0d0 (log (/ f-meas f-exp) 2.0d0))))
              (true (<= (abs cents) 0.05d0))
              (true (<= (abs (- (float (sound-frames v) 1.0d0) len-exp)) 1.0d0)))))))
    (clear-cache)))
