(in-package #:nami-sound/engine-tests)

;;; Harness and offline-render integration tests (onset-detect, apply-synth,
;;; render-sound) are added in Tasks 8 and 9.

(define-test harness-available-smoke
  :parent nami-sound/engine-tests
  (true (stringp (measure:load-harness-library))))

(define-test onset-detect-smoke-tests
  :parent nami-sound/engine-tests
  (let* ((sr 48000)
         (n 48000)
         (arr (make-array n :element-type 'double-float :initial-element 0.0d0)))
    (dolist (t0 '(4800 24000))
      (dotimes (k 4800)
        (let ((env (exp (/ (- (float k 1.0d0)) 1200.0d0))))
          (setf (aref arr (+ t0 k)) (* 0.8d0 env (sin (/ (* 2.0d0 pi 997.0d0 k) sr)))))))
    (let* ((s (make-sound-from-arrays arr :sample-rate sr :format :f64))
           (onsets (onset-detect s :fft-size 1024 :hop 256))
           (reg-s (regions-from-onsets s :fft-size 1024 :hop 256)))
      (is = 2 (length onsets))
      (is = 2 (length (sound-marks reg-s)))
      (is = 2 (length (sound-regions reg-s))))))
