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

(define-test timeline-transport-no-loop
  :parent nami-play/tests
  (let ((tl (nami-patterns:make-timeline :tempo 120)))
    (nami-patterns:timeline-set tl :tempo 4 60)
    (let ((tr (nami-play::make-timeline-transport tl :origin 10)))
      (is = 10 (beats->seconds tr 0))
      (is = 12 (beats->seconds tr 4))
      (is = 14 (beats->seconds tr 6))
      (dolist (b '(0 1/3 3 4 5 6 10))
        (is = b (seconds->beats tr (beats->seconds tr b))))
      (fail (beats->seconds tr 0.5) 'nami-patterns:time-not-rational))))

(define-test timeline-transport-ramped-and-looped
  :parent nami-play/tests
  ;; Tempo ramp from 60 to 120 bpm over [0, 4), looped over [0, 4).
  (let ((tl (nami-patterns:make-timeline :tempo 60)))
    (nami-patterns:timeline-set tl :tempo 0 60 :kind :ramp :curve :linear)
    (nami-patterns:timeline-set tl :tempo 4 120)
    (nami-patterns:set-loop tl 0 4)
    (let* ((snap (nami-patterns:timeline-snapshot tl))
           (tr (nami-play::make-timeline-transport snap :origin 2))
           (loop-dur (beats->seconds snap 4)))
      ;; Pass 0: [0, 4), Pass 1: [4, 8), Pass 2: [8, 12)
      (true (<= (abs (- (+ 2 loop-dur) (beats->seconds tr 4))) 1d-9))
      (true (<= (abs (- (+ 2 (* 2 loop-dur)) (beats->seconds tr 8))) 1d-9))
      ;; Mid-loop point on pass 1 repeats the same ramp as pass 0.
      (let ((s1 (beats->seconds tr 2))
            (s2 (beats->seconds tr 6)))
        (true (<= (abs (- (- s2 s1) loop-dur)) 1d-9)))
      ;; Round-trip seconds->beats across passes (handles double-float).
      (dolist (b '(0 1 2 3 4 5 6 9 11))
        (true (<= (abs (- b (seconds->beats tr (beats->seconds tr b)))) 1d-7)))))
  ;; Intro [0, 4) at 120 bpm (2s), then loop [4, 8) at 60 bpm (4s/pass).
  (let ((tl (nami-patterns:make-timeline :tempo 120)))
    (nami-patterns:timeline-set tl :tempo 4 60)
    (nami-patterns:set-loop tl 4 8)
    (let ((tr (nami-play::make-timeline-transport tl :origin 0)))
      (is = 1 (beats->seconds tr 2))
      (is = 2 (beats->seconds tr 4))
      (is = 6 (beats->seconds tr 8))
      (is = 8 (beats->seconds tr 10))
      (is = 10 (beats->seconds tr 12))
      (dolist (b '(0 2 4 6 8 10 12 15))
        (is = b (seconds->beats tr (beats->seconds tr b)))))))
