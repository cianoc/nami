(in-package #:nami-sound/tests)

;;;; Tests for S1b Task 4: Noise-shaped dither (DITHER-NOISE-SHAPED and
;;;; DITHER :METHOD :NOISE-SHAPED). Structural, determinism, exactness, and
;;;; write-sound skip-dither tests live here; measured in-band noise vs TPDF
;;;; bounds are added after Cian approves the measured numbers.

(define-test dither-noise-shaped-basic-tests
  :parent nami-sound/tests
  ;; Empty sound
  (let* ((empty (make-silence (engine:samples 0) :sample-rate 48000 :channels 2 :format :f64))
         (d (dither-noise-shaped empty :bits 16)))
    (is = 0 (sound-frames d))
    (is = 16 (nami-sound::sound-exact-pcm-bits d))
    (is equal '(:dither :method :noise-shaped :bits 16 :seed 20261220) (sound-operation d)))

  ;; Determinism (same seed -> equalp; different seed -> not equalp) and
  ;; dispatch via (dither s :method :noise-shaped ...)
  (let* ((s (make-sine-sound 997.0d0 0.05d0 :sample-rate 48000 :amplitude 0.25d0 :channels 2))
         (d1 (dither-noise-shaped s :bits 16 :seed 42))
         (d2 (dither s :method :noise-shaped :bits 16 :seed 42))
         (d3 (dither s :method :noise-shaped :bits 16 :seed 43)))
    (is equalp (aref (sound-samples d1) 0) (aref (sound-samples d2) 0))
    (is equalp (aref (sound-samples d1) 1) (aref (sound-samples d2) 1))
    (false (equalp (aref (sound-samples d1) 0) (aref (sound-samples d3) 0))))

  ;; Quantisation levels are exact signed PCM steps at 8-bit and 16-bit
  (dolist (bits '(8 16))
    (let* ((s (make-sine-sound 997.0d0 0.02d0 :sample-rate 48000 :amplitude 0.5d0))
           (d (dither-noise-shaped s :bits bits))
           (v (aref (sound-samples d) 0))
           (scale (expt 2.0d0 (1- bits))))
      (is = bits (nami-sound::sound-exact-pcm-bits d))
      (true (every (lambda (x)
                     (let ((scaled (* x scale)))
                       (<= (abs (- scaled (round scaled))) 1.0d-9)))
                   v))))

  ;; Exactness skips re-dithering when writing to matching 16-bit WAV
  (let* ((s (make-sine-sound 997.0d0 0.02d0 :sample-rate 48000 :amplitude 0.25d0))
         (d (dither s :method :noise-shaped :bits 16 :seed 7))
         (path (make-temp-audio-path "noise-shaped-16" "wav")))
    (unwind-protect
         (progn
           (write-sound d path :bit-depth :pcm16)
           (let ((back (read-sound path :format :f64)))
             (is equalp (aref (sound-samples d) 0) (aref (sound-samples back) 0))))
      (when (probe-file path) (delete-file path))))

  ;; Invalid bit depth signals sound-error
  (let ((s (make-silence 0.01d0 :sample-rate 48000 :format :f64)))
    (fail (dither-noise-shaped s :bits 12) sound-error)))

(defun %dither-band-power-db (err sr f-lo f-hi &key (n-fft 1024))
  "Computes average Hann-windowed DFT power (dB) of ERR in [F-LO, F-HI] Hz."
  (let* ((n (length err))
         (n-frames (floor n n-fft))
         (k-lo (max 1 (ceiling (* f-lo n-fft) sr)))
         (k-hi (min (floor n-fft 2) (floor (* f-hi n-fft) sr)))
         (win (make-array n-fft :element-type 'double-float))
         (win-sq 0.0d0)
         (total-pwr 0.0d0))
    (dotimes (i n-fft)
      (let ((w (* 0.5d0 (- 1.0d0 (cos (/ (* 2.0d0 pi i) (float n-fft 1.0d0)))))))
        (setf (aref win i) w)
        (incf win-sq (* w w))))
    (dotimes (f n-frames)
      (let ((off (* f n-fft)))
        (loop for k from k-lo to k-hi
              do (let ((re 0.0d0) (im 0.0d0)
                       (ang (/ (* -2.0d0 pi k) (float n-fft 1.0d0))))
                   (declare (type double-float re im ang))
                   (dotimes (i n-fft)
                     (let ((xw (* (aref err (+ off i)) (aref win i))))
                       (incf re (* xw (cos (* ang i))))
                       (incf im (* xw (sin (* ang i))))))
                   (incf total-pwr (/ (+ (* re re) (* im im)) (* n-fft win-sq)))))))
    (* 10.0d0 (log (/ total-pwr (float (max 1 n-frames) 1.0d0)) 10.0d0))))

(define-test dither-noise-shaped-measured-tests
  :parent nami-sound/tests
  ;; Approved in-band and high-band noise-shaping bounds vs TPDF on a
  ;; non-bin-centred 997 Hz -12 dBFS sine at 48 kHz and 44.1 kHz (8 and 16 bits):
  ;; - 48 kHz (8/16b): measured 0-4 kHz <= -17.5 dB (approved <= -15.0 dB),
  ;;   0-6 kHz <= -16.1/-15.6 dB (approved <= -15.0/-14.5 dB),
  ;;   16-22 kHz >= +14.3 dB (approved >= +13.0 dB).
  ;; - 44.1 kHz (8/16b): measured 0-4 kHz <= -17.0 dB (approved <= -15.0 dB),
  ;;   0-6 kHz <= -14.7 dB (approved <= -13.5 dB),
  ;;   16-22 kHz >= +16.4 dB (approved >= +15.0 dB).
  (flet ((err-vec (orig dith)
           (let* ((a (aref (sound-samples orig) 0))
                  (b (aref (sound-samples dith) 0))
                  (n (length a))
                  (e (make-array n :element-type 'double-float)))
             (dotimes (i n e)
               (setf (aref e i) (- (aref b i) (aref a i)))))))
    (dolist (spec '((48000 8  -15.0d0 -15.0d0 13.0d0)
                    (48000 16 -15.0d0 -14.5d0 13.0d0)
                    (44100 8  -15.0d0 -13.5d0 15.0d0)
                    (44100 16 -15.0d0 -13.5d0 15.0d0)))
      (destructuring-bind (sr bits max-4k max-6k min-hf) spec
        (let* ((s (make-sine-sound 997.0d0 0.25d0 :sample-rate sr :amplitude 0.25d0))
               (et (err-vec s (dither-tpdf s :bits bits :seed 12345)))
               (en (err-vec s (dither-noise-shaped s :bits bits :seed 12345)))
               (diff-4k (- (%dither-band-power-db en sr 0 4000)
                           (%dither-band-power-db et sr 0 4000)))
               (diff-6k (- (%dither-band-power-db en sr 0 6000)
                           (%dither-band-power-db et sr 0 6000)))
               (diff-hf (- (%dither-band-power-db en sr 16000 22000)
                           (%dither-band-power-db et sr 16000 22000))))
          (true (<= diff-4k max-4k))
          (true (<= diff-6k max-6k))
          (true (>= diff-hf min-hf)))))))

(defun %dither-welch-psd (vec n-fft &key (window :hann))
  "Computes 50%-overlapping Welch PSD (length N-FFT/2 + 1) using a pure-Lisp
radix-2 FFT with :HANN or :BLACKMAN-HARRIS windowing."
  (let* ((n (length vec))
         (hop (floor n-fft 2))
         (n-frames (1+ (floor (- n n-fft) hop)))
         (nbins (1+ (floor n-fft 2)))
         (avg (make-array nbins :element-type 'double-float :initial-element 0.0d0))
         (win (make-array n-fft :element-type 'double-float))
         (re (make-array n-fft :element-type 'double-float))
         (im (make-array n-fft :element-type 'double-float))
         (win-sq 0.0d0))
    (dotimes (i n-fft)
      (let* ((a (/ (* 2.0d0 pi i) (float n-fft 1.0d0)))
             (w (ecase window
                  (:hann (* 0.5d0 (- 1.0d0 (cos a))))
                  (:blackman-harris
                   (+ 0.35875d0 (* -0.48829d0 (cos a))
                      (* 0.14128d0 (cos (* 2.0d0 a)))
                      (* -0.01168d0 (cos (* 3.0d0 a))))))))
        (setf (aref win i) w)
        (incf win-sq (* w w))))
    (dotimes (f n-frames)
      (let ((off (* f hop)))
        (dotimes (i n-fft)
          (setf (aref re i) (* (aref vec (+ off i)) (aref win i))
                (aref im i) 0.0d0))
        (let ((j 0))
          (dotimes (i n-fft)
            (when (< i j)
              (rotatef (aref re i) (aref re j))
              (rotatef (aref im i) (aref im j)))
            (let ((m (ash n-fft -1)))
              (loop while (and (>= m 1) (>= j m))
                    do (decf j m) (setf m (ash m -1)))
              (incf j m))))
        (loop for len = 2 then (* len 2)
              while (<= len n-fft)
              do (let* ((half (ash len -1))
                        (ang (/ (* -2.0d0 pi) (float len 1.0d0)))
                        (wlen-r (cos ang))
                        (wlen-i (sin ang)))
                   (loop for i from 0 below n-fft by len
                         do (let ((wr 1.0d0) (wi 0.0d0))
                              (dotimes (k half)
                                (let* ((u-r (aref re (+ i k)))
                                       (u-i (aref im (+ i k)))
                                       (v-r (- (* (aref re (+ i k half)) wr)
                                               (* (aref im (+ i k half)) wi)))
                                       (v-i (+ (* (aref re (+ i k half)) wi)
                                               (* (aref im (+ i k half)) wr))))
                                  (setf (aref re (+ i k)) (+ u-r v-r)
                                        (aref im (+ i k)) (+ u-i v-i)
                                        (aref re (+ i k half)) (- u-r v-r)
                                        (aref im (+ i k half)) (- u-i v-i))
                                  (let ((nwr (- (* wr wlen-r) (* wi wlen-i)))
                                        (nwi (+ (* wr wlen-i) (* wi wlen-r))))
                                    (setf wr nwr wi nwi))))))))
        (dotimes (b nbins)
          (incf (aref avg b)
                (/ (+ (* (aref re b) (aref re b)) (* (aref im b) (aref im b)))
                   (* n-fft win-sq))))))
    (dotimes (b nbins avg)
      (setf (aref avg b) (/ (aref avg b) (float (max 1 n-frames) 1.0d0))))))

(defun %dither-local-floor-db (psd k &key (guard 4) (span 20))
  (let ((nbins (length psd))
        (vals '()))
    (loop for j from (max 2 (- k span)) to (min (- nbins 2) (+ k span))
          unless (<= (abs (- j k)) guard)
          do (push (aref psd j) vals))
    (let* ((sorted (sort (coerce vals 'vector) #'<))
           (med (aref sorted (floor (length sorted) 2))))
      (* 10.0d0 (log (max 1.0d-30 med) 10.0d0)))))

(define-test dither-noise-shaped-harmonics-and-stability-tests
  :parent nami-sound/tests
  ;; 1. Harmonics: 16-bit, -60 dBFS 997 Hz sine, 4 s @ 48 kHz (4096-pt Hann Welch).
  ;;    Measured max harmonic excess <= +1.8 dB; approved <= +3.0 dB above local floor.
  (let* ((sr 48000)
         (n-fft 4096)
         (s (make-sine-sound 997.0d0 4.0d0 :sample-rate sr :amplitude (expt 10.0d0 -3.0d0)))
         (psd-t (%dither-welch-psd (aref (sound-samples (dither-tpdf s :bits 16 :seed 99)) 0) n-fft :window :hann))
         (psd-n (%dither-welch-psd (aref (sound-samples (dither-noise-shaped s :bits 16 :seed 99)) 0) n-fft :window :hann)))
    (flet ((bin-peak-db (psd k)
             (let ((nbins (length psd)) (mx 1.0d-30))
               (loop for j from (max 1 (- k 2)) to (min (1- nbins) (+ k 2))
                     do (when (> (aref psd j) mx) (setf mx (aref psd j))))
               (* 10.0d0 (log mx 10.0d0)))))
      (loop for h from 2 to 10
            do (let ((k (round (* h 997.0d0 n-fft) sr)))
                 (true (<= (- (bin-peak-db psd-t k) (%dither-local-floor-db psd-t k)) 3.0d0))
                 (true (<= (- (bin-peak-db psd-n k) (%dither-local-floor-db psd-n k)) 3.0d0))))))

  ;; 2. High-level stability: 997 Hz @ -0.1 & 0.0 dBFS, 8-bit and 16-bit, 2 s @ 48 kHz.
  ;;    Measured max error <= 8.5 LSB (no growth), non-harmonic peaks <= +3.2 dB;
  ;;    approved <= 12 LSB (growth <= +2 LSB) and non-harmonic peaks <= +5.0 dB.
  (dolist (bits '(8 16))
    (let ((step (expt 2.0d0 (- (1- bits)))))
      (dolist (db '(-0.1d0 0.0d0))
        (let* ((sr 48000)
               (n-fft 4096)
               (s (make-sine-sound 997.0d0 2.0d0 :sample-rate sr :amplitude (expt 10.0d0 (/ db 20.0d0))))
               (orig (aref (sound-samples s) 0))
               (out (aref (sound-samples (dither-noise-shaped s :bits bits :seed 99)) 0))
               (n (length orig))
               (half (floor n 2))
               (err (make-array n :element-type 'double-float))
               (max-err-1 0.0d0)
               (max-err-2 0.0d0))
          (dotimes (i n)
            (let* ((e (- (aref out i) (aref orig i)))
                   (ae (abs e)))
              (setf (aref err i) e)
              (if (< i half)
                  (when (> ae max-err-1) (setf max-err-1 ae))
                  (when (> ae max-err-2) (setf max-err-2 ae)))))
          (let ((lsb1 (/ max-err-1 step))
                (lsb2 (/ max-err-2 step)))
            (true (<= lsb1 12.0d0))
            (true (<= lsb2 12.0d0))
            (true (<= lsb2 (+ lsb1 2.0d0))))
          (let* ((psd (%dither-welch-psd err n-fft :window :blackman-harris))
                 (nbins (length psd))
                 (harm-bins (loop for h from 1 to 24 collect (round (* h 997.0d0 n-fft) sr)))
                 (max-spur -999.0d0))
            (loop for b from 6 below (- nbins 6)
                  unless (some (lambda (hb) (<= (abs (- b hb)) 5)) harm-bins)
                  do (let ((ex (- (* 10.0d0 (log (max 1.0d-30 (aref psd b)) 10.0d0))
                                  (%dither-local-floor-db psd b :guard 4 :span 24))))
                       (when (> ex max-spur) (setf max-spur ex))))
            (true (<= max-spur 5.0d0)))))))
  (clear-cache))
