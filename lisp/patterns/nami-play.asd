;;;; Nami play: the minimal player for nami-patterns, on the Nami engine client.

(defsystem "nami-play"
  :description "Nami play: plays nami-patterns patterns on the Nami engine."
  :version "0.1.0"
  :license "GPL-3.0-or-later"
  :depends-on ("nami-patterns" "nami-scales" "nami-engine" "cffi") ; engine client name
  :pathname "play/"
  :serial t
  :components ((:file "package")
               (:file "log")
               (:file "transport")
               (:file "backend")
               (:file "notes")
               (:file "players")
               (:file "cues")
               (:file "scheduler")
               (:file "api")
               (:file "render"))
  :in-order-to ((test-op (test-op "nami-play/tests"))))

(defsystem "nami-play/tests"
  :description "Parachute tests for nami-play that need no engine."
  :license "GPL-3.0-or-later"
  :depends-on ("nami-play" "nami-play/measure" "nami-patterns/doc-tools" "parachute")
  :pathname "play/tests/"
  :serial t
  :components ((:file "package")
               (:file "log-tests")
               (:file "backend-tests")
               (:file "notes-tests")
               (:file "transport-tests")
               (:file "players-tests")
               (:file "pitch-tests")
               (:file "render-tests")
               (:file "scheduler-tests")
               (:file "timeline-scheduler-tests")
               (:file "cue-tests")
               (:file "alias-tests")
               (:file "memory-tests")
               (:file "doc-tests"))
  :perform (test-op (o c)
             (let ((report (uiop:symbol-call :parachute :test :nami-play/tests)))
               (unless (eq (uiop:symbol-call :parachute :status report) :passed)
                 (error "nami-play/tests failed")))))

(defsystem "nami-play/engine-tests"
  :description "Parachute tests for nami-play that boot the engine (they need
build/nami-engine and the client library: make engine client)."
  :license "GPL-3.0-or-later"
  :depends-on ("nami-play/tests" "nami-play/measure" "parachute")
  :pathname "play/tests/"
  :serial t
  :components ((:file "engine-package")
               (:file "wav")
               (:file "engine-support")
               (:file "engine-tests"))
  :perform (test-op (o c)
             (let ((report (uiop:symbol-call :parachute :test :nami-play/engine-tests)))
               (unless (eq (uiop:symbol-call :parachute :status report) :passed)
                 (error "nami-play/engine-tests failed")))))

(defsystem "nami-play/measure"
  :description "Measurement harness for the player: GC pauses during dense live
playback, and memory over a simulated long run. GC-PAUSE-RUN needs the engine."
  :license "GPL-3.0-or-later"
  :depends-on ("nami-play")
  :pathname "play/measure/"
  :components ((:file "measure")))
