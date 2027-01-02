;;;; Nami sound: offline sound editing, envelopes, analysis, and mastering in
;;;; Common Lisp. Depends on nami-engine (read-only) and CFFI (libsndfile).

(defsystem "nami-sound"
  :description "Nami sound: offline audio editing, envelopes, analysis, and mastering."
  :version "0.1.0"
  :license "GPL-3.0-or-later"
  :depends-on ("nami-engine" "nami-engine/measure" "cffi" "bordeaux-threads" "uiop" "sb-posix")
  :pathname "src/"
  :serial t
  :components ((:file "package")
               (:file "conditions")
               (:file "ffi-sndfile")
               (:file "ffi-samplerate")
               (:file "ffi-rubberband")
               (:file "time")
               (:file "annotations")
               (:file "version")
               (:file "registry")
               (:file "cache")
               (:file "futures")
               (:file "segments")
               (:file "eval")
               (:file "dither")
               (:file "regions")
               (:file "io")
               (:file "splice")
               (:file "edit")
               (:file "channels")
               (:file "levels")
               (:file "loudness")
               (:file "resample")
               (:file "spectral-core")
               (:file "phase-vocoder")
               (:file "paulstretch")
               (:file "spectral-envelope")
               (:file "spectral-ops")
               (:file "stretch")
               (:file "envelopes")
               (:file "spectral-s2b")
               (:file "spectral-s2c")
               (:file "analysis")
               (:file "stream")
               (:file "audition"))
  :in-order-to ((test-op (test-op "nami-sound/tests"))))

(defsystem "nami-sound/tests"
  :description "Parachute tests for nami-sound (no engine process required)."
  :license "GPL-3.0-or-later"
  :depends-on ("nami-sound" "nami-patterns" "nami-play" "nami-scales"
               "nami-doc-tools" "parachute")
  :pathname "tests/"
  :serial t
  :components ((:file "package")
               (:file "core-tests")
               (:file "version-tests")
               (:file "eval-tests")
               (:file "io-tests")
               (:file "regions-tests")
               (:file "reference-model-tests")
               (:file "segment-map-tests")
               (:file "io-safety-tests")
               (:file "edit-tests")
               (:file "levels-envelopes-tests")
               (:file "loudness-tests")
               (:file "limiter-tests")
               (:file "dither-tests")
               (:file "resample-tests")
               (:file "stretch-tests")
               (:file "s1b-integration-tests")
               (:file "analysis-tests")
               (:file "spectral-core-segment-tests")
               (:file "s2a-segment-map-tests")
               (:file "s2c-segment-map-tests")
               (:file "audition-tests")
               (:file "doc-tests")
               ;; Last, since it leaves much garbage, and LOUDNESS-TESTS needs most of a 1 GB heap.
               (:file "channel-chain-tests"))
  :perform (test-op (o c)
             (let ((report (uiop:symbol-call :parachute :test :nami-sound/tests)))
               (unless (eq (uiop:symbol-call :parachute :status report) :passed)
                 (error "nami-sound/tests failed")))))

;; Not part of any test run: lisp/sound/test.sh stress.
(defsystem "nami-sound/stress"
  :description "Long checks of nami-sound's segment maps, run by hand: random chains
against the reference model, logs of two versions of the code to compare, and timings."
  :license "GPL-3.0-or-later"
  :depends-on ("nami-sound/tests" (:require "sb-md5"))
  :pathname "tests/"
  :components ((:file "stress")))

(defsystem "nami-sound/engine-tests"
  :description "Parachute tests for nami-sound that use the engine harness or offline render."
  :license "GPL-3.0-or-later"
  :depends-on ("nami-sound" "nami-engine/measure" "nami-doc-tools" "parachute")
  :pathname "tests/"
  :serial t
  :components ((:file "engine-package")
               (:file "engine-tests")
               (:file "spectral-core-tests")
               (:file "phase-vocoder-tests")
               (:file "blur-freeze-tests")
               (:file "paulstretch-tests")
               (:file "spectral-pitch-tests")
               (:file "spectral-envelope-tests")
               (:file "filter-spectrum-tests")
               (:file "gate-spectrum-tests")
               (:file "trace-partials-tests")
               (:file "average-spectrum-tests")
               (:file "edit-spectrum-tests")
               (:file "compute-spectrogram-tests")
               (:file "s2a-integration-tests")
               (:file "s2b-integration-tests")
               (:file "cross-synthesise-tests"))
  :perform (test-op (o c)
             (let ((report (uiop:symbol-call :parachute :test :nami-sound/engine-tests)))
               (unless (eq (uiop:symbol-call :parachute :status report) :passed)
                 (error "nami-sound/engine-tests failed")))))
