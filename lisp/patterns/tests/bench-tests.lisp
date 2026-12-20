;;;; Tests for bench/bench.lisp: the benchmark runs, and its bytes per event
;;;; stay within the agreed garbage target (design doc, "Garbage").

(in-package #:nami-patterns/tests)

(define-test bench-runs
  :parent nami-patterns/tests
  (multiple-value-bind (events bytes per-event)
      (nami-patterns/bench:measure :bars 32)
    (true (> events 0))
    (true (>= bytes 0))
    (true (>= per-event 0)))
  (fail (nami-patterns/bench:measure :bars 16) 'pattern-error)
  ;; The agreed garbage target (design doc, "Garbage").
  (true (<= (nth-value 2 (nami-patterns/bench:measure)) 900))
  (true (<= (nth-value 2 (nami-patterns/bench:measure :window 1)) 650))
  (true (<= (nth-value 2 (nami-patterns/bench:measure-timeline)) 1800))
  (true (<= (nth-value 2 (nami-patterns/bench:measure-swing)) 2200))
  (true (<= (nth-value 2 (nami-patterns/bench:measure-swing-mixed)) 4000)))

;;; The agreed limit on bytes per resolved pitch, once its scale has seen it.
(define-test pitch-resolution-garbage
  :parent nami-patterns/tests
  (loop for (label bytes) in (nami-patterns/bench:measure-pitches :count 20000)
        do (true (<= bytes nami-patterns/bench:+pitch-byte-limit+) "~A: ~,1F bytes" label bytes)))
