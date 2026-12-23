(in-package #:nami-sound/tests)

;;;; Tests for Task 8: stat and peak-overview (no harness required).
;;;; Harness-backed detect-onsets tests live in engine-tests.lisp.

(define-test stat-and-peak-overview-tests
  :parent nami-sound/tests
  ;; Exact clipping count & positions
  (let* ((s (make-sound-from-arrays (list #(0.0d0 1.2d0 -0.5d0 -1.5d0)
                                          #(0.25d0 0.5d0 1.1d0 0.0d0))
                                    :sample-rate 48000 :format :f64))
         (st (stat s)))
    (is = 4 (getf st :frames))
    (is = 2 (getf st :channels))
    (is = 1.5d0 (getf st :peak))
    (is = -1.5d0 (getf st :min))
    (is = 1.2d0 (getf st :max))
    (is = 3 (getf st :clipping-count))
    (is equal '((0 1) (0 3) (1 2)) (getf st :clipping-positions))
    (is = 2 (length (getf st :per-channel))))
  ;; Region-scoped stat
  (let* ((s (make-sound-from-arrays #(10.0d0 0.5d0 -0.5d0 10.0d0) :format :f64))
         (st (stat s :region (list (engine:samples 1) (engine:samples 3)))))
    (is = 2 (getf st :frames))
    (is = 0.5d0 (getf st :peak))
    (is = 0 (getf st :clipping-count)))
  ;; Multi-zoom peak-overview
  (let* ((arr (make-array 1000 :element-type 'double-float))
         (s (progn
              (dotimes (i 1000)
                (setf (aref arr i) (sin (/ (* 2.0d0 pi 5.0d0 i) 1000.0d0))))
              (make-sound-from-arrays arr :sample-rate 1000 :format :f64)))
         (zooms (peak-overview s :levels '(10 50 200))))
    (is = 3 (length zooms))
    (is = 10 (getf (first zooms) :bins))
    (is = 50 (getf (second zooms) :bins))
    (is = 200 (getf (third zooms) :bins))
    ;; Global max across bins equals true peak
    (let* ((mx (aref (getf (first zooms) :max) 0))
           (mn (aref (getf (first zooms) :min) 0))
           (hi (reduce #'max mx))
           (lo (reduce #'min mn)))
      (true (> hi 0.99d0))
      (true (< lo -0.99d0)))))

(define-test stat-measured-accuracy-tests
  :parent nami-sound/tests
  ;; Approved measured assertions: 997 Hz @ 0.5 + 0.125 DC, 48000 frames;
  ;; peak, RMS, DC, and crest errors <= 1e-12.
  (let* ((sr 48000)
         (n 48000)
         (dc 0.125d0)
         (amp 0.5d0)
         (freq 997.0d0)
         (arr (make-array n :element-type 'double-float)))
    (dotimes (i n)
      (setf (aref arr i) (+ dc (* amp (sin (/ (* 2.0d0 pi freq i) sr))))))
    (let* ((s (make-sound-from-arrays arr :sample-rate sr :format :f64))
           (st (stat s))
           (expected-rms (sqrt (+ (* dc dc) (* 0.5d0 amp amp))))
           (expected-peak (+ dc amp))
           (expected-crest (/ expected-peak expected-rms)))
      (true (<= (abs (- (getf st :peak) expected-peak)) 1.0d-12))
      (true (<= (abs (- (getf st :rms) expected-rms)) 1.0d-12))
      (true (<= (abs (- (getf st :dc-offset) dc)) 1.0d-12))
      (true (<= (abs (- (getf st :crest-factor) expected-crest)) 1.0d-12)))))
