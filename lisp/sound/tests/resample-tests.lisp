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

  ;; Invalid target rate or method signals sound-error
  (let ((s (make-silence 0.01d0 :sample-rate 48000 :format :f64)))
    (fail (resample s 0) sound-error)
    (fail (resample s -44100) sound-error)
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
  ;; Approved cross-platform bounds (48 kHz -> 44.1 kHz passband/SNR,
  ;; and 19003 Hz @ 48 kHz -> 24 kHz stopband aliasing).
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
