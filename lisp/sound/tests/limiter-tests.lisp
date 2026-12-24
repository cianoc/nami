(in-package #:nami-sound/tests)

;;;; Tests for S1b Task 3: True-peak look-ahead limiter (LIMIT-TRUE-PEAK).
;;;; Structural, transparency, linking, region, and exactness tests live here;
;;;; measured true-peak compliance bounds are added after Cian approves the
;;;; measured numbers.

(define-test limiter-basic-and-transparency-tests
  :parent nami-sound/tests
  ;; Empty and silent sounds are unchanged
  (let* ((empty (make-silence (engine:samples 0) :sample-rate 48000 :channels 2 :format :f64))
         (lim-e (limit-true-peak empty :ceiling -1.0d0)))
    (is = 0 (sound-frames lim-e)))
  (let* ((sil (make-silence 0.2d0 :sample-rate 48000 :channels 2 :format :f64))
         (lim-s (limit-true-peak sil :ceiling -1.0d0))
         (samps (sound-samples lim-s)))
    (is = 0.0d0 (aref (aref samps 0) 0))
    (is = 0.0d0 (aref (aref samps 1) (1- (sound-frames lim-s)))))

  ;; Transparency 3 dB below ceiling: -4.0 dBFS 997 Hz sine with ceiling -1.0 dBTP
  ;; is bit-identical to input.
  (let* ((amp (expt 10.0d0 (/ -4.0d0 20.0d0)))
         (s (make-sine-sound 997.0d0 0.2d0 :sample-rate 48000 :amplitude amp :channels 2))
         (lim (limit-true-peak s :ceiling -1.0d0)))
    (is equalp (aref (sound-samples s) 0) (aref (sound-samples lim) 0))
    (is equalp (aref (sound-samples s) 1) (aref (sound-samples lim) 1)))

  ;; Invalid lookahead / release parameters signal sound-error
  (let ((s (make-silence 0.1d0 :sample-rate 48000 :format :f64)))
    (fail (limit-true-peak s :lookahead -0.001d0) sound-error)
    (fail (limit-true-peak s :release 0.0d0) sound-error)
    (fail (limit-true-peak s :release -0.01d0) sound-error)))

(define-test limiter-linking-region-and-exactness-tests
  :parent nami-sound/tests
  ;; Stereo linking: hot burst on ch 0 only, constant 0.25 on ch 1;
  ;; ch 1 is attenuated by the exact same gain factor as ch 0 at the burst.
  (let* ((n 4800)
         (c0 (make-array n :element-type 'double-float :initial-element 0.25d0))
         (c1 (make-array n :element-type 'double-float :initial-element 0.25d0)))
    (loop for i from 2000 below 2200 do (setf (aref c0 i) 2.0d0))
    (let* ((s (make-sound-from-arrays (list c0 c1) :sample-rate 48000 :format :f64))
           (lim (limit-true-peak s :ceiling -1.0d0 :lookahead 0.005d0 :release 0.02d0))
           (out (sound-samples lim))
           (g0 (/ (aref (aref out 0) 2100) 2.0d0))
           (g1 (/ (aref (aref out 1) 2100) 0.25d0)))
      (true (< g0 0.5d0))
      (is = g0 g1)))

  ;; :region support: limiting :hot with :crossfade 0 leaves :rest bit-identical
  ;; and preserves regions.
  (let* ((hot (make-sine-sound 997.0d0 0.1d0 :sample-rate 48000 :amplitude 2.0d0))
         (rest (make-sine-sound 997.0d0 0.1d0 :sample-rate 48000 :amplitude 1.5d0))
         (s (add-region (add-region (join-sounds (list hot rest))
                                    :hot (engine:samples 0) (engine:samples 4800))
                        :rest (engine:samples 4800) (engine:samples 9600)))
         (lim (limit-true-peak s :ceiling -1.0d0 :region :hot :crossfade 0))
         (orig-v (aref (sound-samples s) 0))
         (lim-v (aref (sound-samples lim) 0)))
    (true (find-region lim :hot))
    (true (find-region lim :rest))
    (true (< (true-peak lim :region :hot) (true-peak s :region :hot)))
    (is = (aref orig-v 6000) (aref lim-v 6000))
    (is = (aref orig-v 9599) (aref lim-v 9599)))

  ;; Exactness is dropped even when the signal is below ceiling
  (let* ((s (dither (make-sine-sound 997.0d0 0.05d0 :sample-rate 48000 :amplitude 0.25d0) :bits 16))
         (lim (limit-true-peak s :ceiling -1.0d0)))
    (is = 16 (nami-sound::sound-exact-pcm-bits s))
    (is eq nil (nami-sound::sound-exact-pcm-bits lim))))

;;; Independent 16x oversampling true-peak meter (Blackman-windowed sinc,
;;; 32 taps/phase, completely independent of NAMI-SOUND::*TRUE-PEAK-4X-PHASES*).

(defun independent-16x-true-peak (sound)
  "Measures true-peak (dBTP) using an independent 16x Blackman-windowed sinc
polyphase FIR (32 taps/phase) so limiter ceiling checks are not circular."
  (let* ((os 16)
         (taps 32)
         (half (floor taps 2))
         (n-total (* os taps))
         (phases (make-array os))
         (ch (sound-samples sound))
         (nch (length ch))
         (n (if (plusp nch) (length (aref ch 0)) 0)))
    (when (zerop n) (return-from independent-16x-true-peak nil))
    (dotimes (p os)
      (let ((c (make-array taps :element-type 'double-float :initial-element 0.0d0))
            (sum 0.0d0))
        (if (zerop p)
            (setf (aref c half) 1.0d0)
            (let ((frac (/ (float p 1.0d0) (float os 1.0d0))))
              (dotimes (k taps)
                (let* ((t-in (+ (float (- k half) 1.0d0) frac))
                       (u (+ 0.5d0 (/ (* t-in (float os 1.0d0)) (float n-total 1.0d0))))
                       (win (+ 0.42d0
                               (* -0.5d0 (cos (* 2.0d0 pi u)))
                               (* 0.08d0 (cos (* 4.0d0 pi u)))))
                       (sinc (if (< (abs t-in) 1.0d-12)
                                 1.0d0
                                 (/ (sin (* pi t-in)) (* pi t-in))))
                       (h (* sinc win)))
                  (setf (aref c k) h)
                  (incf sum h)))
              (dotimes (k taps) (setf (aref c k) (/ (aref c k) sum)))))
        (setf (aref phases p) c)))
    (let ((peak 0.0d0))
      (declare (type double-float peak))
      (dotimes (ci nch)
        (let ((v (aref ch ci)))
          (dotimes (i (+ n half))
            ;; Phase 0: exact sample
            (when (< i n)
              (let ((a0 (abs (float (aref v i) 1.0d0))))
                (when (> a0 peak) (setf peak a0))))
            ;; Phases 1..15
            (loop for p from 1 below os
                  do (let ((coeffs (aref phases p))
                           (acc 0.0d0))
                       (declare (type (simple-array double-float (*)) coeffs)
                                (type double-float acc))
                       (dotimes (k taps)
                         (let ((idx (+ (- i half) k)))
                           (when (and (>= idx 0) (< idx n))
                             (incf acc (* (float (aref v idx) 1.0d0) (aref coeffs k))))))
                       (let ((a (abs acc)))
                         (when (> a peak) (setf peak a))))))))
      (if (<= peak 0.0d0)
          nil
          (* 20.0d0 (log peak 10.0d0))))))

(define-test limiter-measured-tests
  :parent nami-sound/tests
  ;; Approved bounds (with measured values):
  ;; - Exact transparency (equalp) 3 dB below ceiling (-4 dBFS / -4 dBTP vs -1 dBTP)
  ;; - Ceiling compliance (8x detection): 4x measured <= ceiling + 0.0001 dB (approved <= +0.01 dB),
  ;;   independent 16x measured <= ceiling + 0.0484 dB (approved <= +0.06 dB),
  ;;   lower bound measured >= ceiling - 0.001 dB (approved >= -0.02 dB)
  ;; - Release recovery: measured err <= 0.001 linear gain (approved +/- 0.005)
  (flet ((db->lin (db) (expt 10.0d0 (/ db 20.0d0)))
         (check-ceiling (lim ceil)
           (let ((tp4 (true-peak lim))
                 (tp16 (independent-16x-true-peak lim)))
             (true (>= tp4 (- ceil 0.02d0)))
             (true (<= tp4 (+ ceil 0.01d0)))
             (true (<= tp16 (+ ceil 0.06d0))))))
    ;; Exact transparency 3 dB below ceiling (-4 dBFS 997 Hz & -4 dBTP fs/4 45 deg)
    (let* ((s1 (make-sine-sound 997.0d0 0.2d0 :sample-rate 48000 :amplitude (db->lin -4.0d0) :channels 2))
           (s2 (fade (make-sine-sound 12000.0d0 0.1d0 :sample-rate 48000 :amplitude (db->lin -4.0d0) :phase (/ pi 4.0d0))
                     :in 0.01d0 :out 0.01d0))
           (l1 (limit-true-peak s1 :ceiling -1.0d0))
           (l2 (limit-true-peak s2 :ceiling -1.0d0)))
      (is equalp (aref (sound-samples s1) 0) (aref (sound-samples l1) 0))
      (is equalp (aref (sound-samples s1) 1) (aref (sound-samples l1) 1))
      (is equalp (aref (sound-samples s2) 0) (aref (sound-samples l2) 0)))

    ;; Ceiling compliance on hot impulse, burst, fs/4 (faded, hard-cut, off-grid), and steady sine
    (dolist (sr '(48000 44100))
      (let ((arr (make-array (round (* 0.2d0 sr)) :element-type 'double-float :initial-element 0.0d0)))
        (setf (aref arr (round (* 0.05d0 sr))) 2.0d0)
        (let ((s (make-sound-from-arrays arr :sample-rate sr :format :f64)))
          (check-ceiling (limit-true-peak s :ceiling -1.0d0) -1.0d0)
          (check-ceiling (limit-true-peak s :ceiling -0.3d0) -0.3d0)))
      (let ((faded (fade (make-sine-sound (/ sr 4.0d0) 0.1d0 :sample-rate sr :amplitude (sqrt 2.0d0) :phase (/ pi 4.0d0))
                         :in 0.01d0 :out 0.01d0))
            (hard (make-sine-sound (/ sr 4.0d0) 0.1d0 :sample-rate sr :amplitude (sqrt 2.0d0) :phase (/ pi 4.0d0)))
            (offgrid (fade (make-sine-sound (/ sr 4.0d0) 0.1d0 :sample-rate sr :amplitude (sqrt 2.0d0) :phase (/ pi 8.0d0))
                           :in 0.01d0 :out 0.01d0)))
        (check-ceiling (limit-true-peak faded :ceiling -1.0d0) -1.0d0)
        (check-ceiling (limit-true-peak hard :ceiling -1.0d0) -1.0d0)
        (check-ceiling (limit-true-peak offgrid :ceiling -1.0d0) -1.0d0)))
    (let* ((sil (make-silence 0.05d0 :sample-rate 48000 :channels 2 :format :f64))
           (burst (make-sine-sound 997.0d0 0.02d0 :sample-rate 48000 :amplitude 2.0d0 :channels 2))
           (steady (make-sine-sound 997.0d0 0.2d0 :sample-rate 48000 :amplitude 2.0d0 :channels 2)))
      (check-ceiling (limit-true-peak (join-sounds (list sil burst sil)) :ceiling -1.0d0) -1.0d0)
      (check-ceiling (limit-true-peak steady :ceiling -1.0d0) -1.0d0))

    ;; Release recovery (20 ms tau after +6 dBFS impulse on 0.25 DC tail): +/- 0.005
    (let* ((n 9600)
           (arr (make-array n :element-type 'double-float :initial-element 0.25d0)))
      (setf (aref arr 1000) 2.0d0)
      (let* ((s (make-sound-from-arrays arr :sample-rate 48000 :format :f64))
             (l (limit-true-peak s :ceiling -1.0d0 :lookahead 0.005d0 :release 0.02d0))
             (v (aref (sound-samples l) 0))
             (g-peak (/ (aref v 1000) 2.0d0))
             (g-1tau (/ (aref v 1968) 0.25d0))
             (g-5tau (/ (aref v 5808) 0.25d0))
             (exp-1tau (- 1.0d0 (* (- 1.0d0 g-peak) (exp -1.0d0))))
             (exp-5tau (- 1.0d0 (* (- 1.0d0 g-peak) (exp -5.0d0)))))
        (true (<= (abs (- g-1tau exp-1tau)) 0.005d0))
        (true (<= (abs (- g-5tau exp-5tau)) 0.005d0))))))
