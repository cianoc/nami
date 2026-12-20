(in-package #:nami-play/tests)

(define-test beats-seconds
  :parent nami-play/tests
  (let ((tr (make-transport :bpm 120 :origin 2)))
    (is = 7/2 (beats->seconds tr 3))
    (set-transport-bpm tr 60 4)
    (is = 6 (beats->seconds tr 6))
    (is = 4 (beats->seconds tr 4))
    (is = 7/2 (beats->seconds tr 3))
    (is = 2 (beats->seconds tr 0))
    (fail (set-transport-bpm tr 90.0 8) 'nami-patterns:time-not-rational)
    (fail (set-transport-bpm tr 0 8) 'nami-patterns:pattern-error)
    (fail (set-transport-bpm tr 90 3) 'nami-patterns:pattern-error))
  (fail (make-transport :bpm 120.0) 'nami-patterns:time-not-rational))

(define-test seconds-beats
  :parent nami-play/tests
  (let ((tr (make-transport :bpm 120 :origin 2)))
    (set-transport-bpm tr 60 4)
    (set-transport-bpm tr 240 6)
    (dolist (beat '(0 1/3 3 4 5 6 13/2 10))
      (is = beat (seconds->beats tr (beats->seconds tr beat))))
    (is = 5 (seconds->beats tr 5))
    (fail (seconds->beats tr 0.5) 'nami-patterns:time-not-rational)))

(define-test boundaries
  :parent nami-play/tests
  (is = 4 +cycle+)
  (is equal '(0 4 4 4 8 8) (mapcar #'next-boundary '(0 1/2 4 7/2 5 8))))
