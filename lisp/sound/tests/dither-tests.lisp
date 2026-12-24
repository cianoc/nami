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
  ;; non-bin-centred 997 Hz -12 dBFS sine at 48 kHz and 44.1 kHz (8 and 16 bits).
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
