(in-package #:nami-sound/tests)

;;;; Tests for Task 8: stat and peak-overview (no harness required).
;;;; Harness-backed onset-detect tests live in engine-tests.lisp.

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
