(defpackage #:nami-sound/engine-tests
  (:use #:cl #:parachute #:nami-sound)
  (:local-nicknames (#:engine #:nami)
                    (#:measure #:nami-engine/measure))
  (:export #:nami-sound/engine-tests))

(in-package #:nami-sound/engine-tests)

(define-test nami-sound/engine-tests)
