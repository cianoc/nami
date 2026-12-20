(in-package #:nami-sound/tests)

;;;; Tests for Task 7: gain, peak/RMS normalisation, fades, silence handling,
;;;; breakpoint envelopes, extraction, imposition, and warping.

(define-test levels-and-fades-tests
  :parent nami-sound/tests
  ;; Gain (:db and :linear, and :region)
  (let* ((s (make-sound-from-arrays #(0.5d0 -0.5d0 0.5d0 -0.5d0) :format :f64))
         (g1 (gain s -6.020599913279624d0))
         (g2 (gain s 2.0d0 :unit :linear)))
    (true (< (abs (- (aref (aref (sound-samples g1) 0) 0) 0.25d0)) 1d-6))
    (is equalp #(1.0d0 -1.0d0 1.0d0 -1.0d0) (aref (sound-samples g2) 0)))
  ;; Peak normalisation
  (let* ((s (make-sound-from-arrays #(0.1d0 -0.25d0 0.2d0) :format :f64))
         (n0 (normalize-peak s :target-db 0.0d0))
         (n6 (normalize-peak s :target-db -6.020599913279624d0)))
    (is = -1.0d0 (aref (aref (sound-samples n0) 0) 1))
    (true (< (abs (- (aref (aref (sound-samples n6) 0) 1) -0.5d0)) 1d-6)))
  ;; RMS normalisation
  (let* ((s (make-sound-from-arrays #(0.25d0 -0.25d0 0.25d0 -0.25d0) :format :f64))
         (n (normalize-rms s :target-db -6.020599913279624d0)))
    (true (< (abs (- (aref (aref (sound-samples n) 0) 0) 0.5d0)) 1d-6)))
  ;; Fades with all curve shapes
  (let ((s (make-sound-from-arrays (make-array 100 :element-type 'double-float :initial-element 1.0d0)
                                   :sample-rate 1000 :format :f64)))
    (dolist (curve '(:linear :cosine :exp :log :equal-power 3.0d0 -3.0d0))
      (let ((v (aref (sound-samples (fade s :in (engine:samples 20) :out (engine:samples 20) :curve curve)) 0)))
        (is = 0.0d0 (aref v 0))
        (is = 1.0d0 (aref v 50))
        (is = 0.0d0 (aref v 99))
        (true (< 0.0d0 (aref v 10) 1.0d0))
        (true (< 0.0d0 (aref v 90) 1.0d0))))))

(define-test silence-operations-tests
  :parent nami-sound/tests
  ;; make-silence
  (let ((sil (make-silence 0.01d0 :sample-rate 1000 :channels 2 :format :f64)))
    (is = 10 (sound-frames sil))
    (is = 2 (sound-channels sil))
    (is = 0.0d0 (aref (aref (sound-samples sil) 1) 9)))
  ;; detect-silence, trim-silence, truncate-silence (with region tracking!)
  (let ((arr (make-array 120 :element-type 'double-float :initial-element 0.0d0)))
    (loop for i from 20 below 40 do (setf (aref arr i) 0.5d0))
    (loop for i from 80 below 100 do (setf (aref arr i) 0.5d0))
    (let* ((s (add-region (make-sound-from-arrays arr :sample-rate 1000 :format :f64)
                          :second-burst (engine:samples 80) (engine:samples 100))))
      (is equal '((0 20) (40 80) (100 120))
          (detect-silence s :min-duration (engine:samples 15)))
      (let ((trimmed (trim-silence s)))
        (is = 80 (sound-frames trimmed))
        (is = 60 (region-start (find-region trimmed :second-burst)))
        (is = 80 (region-end (find-region trimmed :second-burst))))
      (let ((trunc (truncate-silence s :min-duration (engine:samples 25) :keep (engine:samples 10))))
        ;; Middle silence [40,80) (40 frames) shortened to 10 frames -> -30 frames total
        (is = 90 (sound-frames trunc))
        (is = 50 (region-start (find-region trunc :second-burst)))
        (is = 70 (region-end (find-region trunc :second-burst)))))))

(define-test envelope-tests
  :parent nami-sound/tests
  ;; Breakpoint struct & evaluation
  (let ((e (make-envelope '(0 1 0) '(0.5 0.5) :curves :linear)))
    (true (envelope-p e))
    (is = 1.0d0 (envelope-duration e))
    (is = 0.0d0 (envelope-at e 0.0d0))
    (is = 0.5d0 (envelope-at e 0.25d0))
    (is = 1.0d0 (envelope-at e 0.5d0))
    (is = 0.5d0 (envelope-at e 0.75d0))
    (is = 0.0d0 (envelope-at e 1.0d0))
    (is = 0.0d0 (envelope-at e 2.0d0)))
  ;; Extract envelope (peak, rms, ar) & impose on constant sound
  (let* ((sr 1000)
         (arr (make-array 1000 :element-type 'double-float)))
    (dotimes (i 1000)
      (setf (aref arr i) (if (< i 500) 0.25d0 0.75d0)))
    (let ((s (make-sound-from-arrays arr :sample-rate sr :format :f64)))
      (dolist (f '(:peak :rms :ar))
        (let ((env (extract-envelope s :follower f :window 0.02d0 :hop 0.01d0 :attack 0.005d0 :release 0.005d0)))
          (true (envelope-p env))
          (true (< (abs (- (envelope-at env 0.25d0) 0.25d0)) 0.05d0))
          (true (< (abs (- (envelope-at env 0.75d0) 0.75d0)) 0.05d0))))))
  ;; Impose envelope
  (let* ((ones (make-sound-from-arrays (make-array 100 :element-type 'double-float :initial-element 1.0d0)
                                       :sample-rate 100 :format :f64))
         (env (make-envelope '(0 1 0) '(0.5 0.5)))
         (shaped (impose-envelope ones env))
         (v (aref (sound-samples shaped) 0)))
    (is = 0.0d0 (aref v 0))
    (is = 1.0d0 (aref v 50))
    (true (< (abs (- (aref v 25) 0.5d0)) 1d-12)))
  ;; Warp envelope: invert, exaggerate, smooth, scale, time-scale
  (let ((e (make-envelope '(0.0d0 0.5d0 1.0d0) '(0.5d0 0.5d0))))
    (is equalp #(1.0d0 0.5d0 0.0d0) (envelope-levels (warp-envelope e :invert t)))
    (is equalp #(0.0d0 0.25d0 1.0d0) (envelope-levels (warp-envelope e :exaggerate 2.0d0)))
    (is = 2.0d0 (envelope-duration (warp-envelope e :time-scale 2.0d0)))
    (let ((sm (envelope-levels (warp-envelope (make-envelope '(0 1 0) '(1 1)) :smooth 1))))
      (true (< (aref sm 1) 1.0d0)))))
