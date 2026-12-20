(in-package #:nami-sound/engine-tests)

;;; Harness and offline-render integration tests (onset-detect, apply-synth,
;;; render-sound) are added in Tasks 8 and 9.

(define-test harness-available-smoke
  :parent nami-sound/engine-tests
  (true (stringp (measure:load-harness-library))))
