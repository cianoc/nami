;;;; Nami: the Common Lisp side. The engine is a separate process (see
;;;; engine/main/main.odin); this system launches it and talks to it through
;;;; the C-ABI client library (client/client.odin) over shared-memory rings.

;;; The shared documentation tooling (nami-engine/doc-tests uses it).
(asdf:load-asd (merge-pathnames "tools/nami-doc-tools.asd"
                                (or *load-truename* *compile-file-truename*)))

(defsystem "nami-engine"
  :description "Client for the Nami audio engine."
  :version "0.1.0"
  :license "GPL-3.0-or-later"
  :depends-on ("cffi" "bordeaux-threads" "uiop")
  :pathname "src/"
  :serial t
  :components ((:file "package")
               (:file "ffi")
               (:file "protocol")
               (:file "futures")
               (:file "server")
               (:file "profile")
               (:file "compiler/ugens")
               (:file "compiler/graph")
               (:file "compiler/types")
               (:file "compiler/linalg")
               (:file "compiler/conditions")
               (:file "compiler/rate-ranges")
               (:file "compiler/defugen")
               (:file "compiler/delays")
               (:file "compiler/ugen-library")
               (:file "compiler/ugen-library-blep")
               (:file "compiler/ugen-library-random")
               (:file "compiler/params")
               (:file "compiler/defsynth")
               (:file "compiler/ranges")
               (:file "compiler/loop-ir")
               (:file "compiler/loops")
               (:file "compiler/newton")
               (:file "compiler/emit")
               (:file "compiler/graphviz")
               (:file "compiler/build")
               (:file "compiler/jobs")
               (:file "compiler/propagate")
               (:file "compiler/wrap")
               (:file "nodes")
               (:file "render"))
  :in-order-to ((test-op (test-op "nami-engine/tests"))))

(defsystem "nami-engine/tests"
  :description "Parachute tests for Nami."
  :license "GPL-3.0-or-later"
  :depends-on ("nami-engine" "parachute")
  :pathname "tests/"
  :serial t
  :components ((:file "package")
               (:file "test-run")
               (:file "protocol-tests")
               (:file "server-tests")
               (:file "compiler-tests")
               (:file "ranges-tests")
               (:file "reference")
               (:file "e2e-tests"))
  ;; Signals an error when any test fails, so `asdf:test-system` (and the
  ;; Makefile's test-lisp, which exits nonzero on an error) sees the failure.
  ;; A batched-build fallback fails the test it happens in, or, outside any
  ;; test, the check run last (see tests/test-run.lisp).
  :perform (test-op (o c)
             (let ((failed (uiop:symbol-call :nami-engine/test-run :run-named-suites
                                             "nami-engine/tests")))
               (when failed
                 (error "~{~A~^, ~} failed" failed)))))

(defsystem "nami-engine/realtime-tests"
  :description "Real-time smoke tests for Nami. They open the audio device
and play a tone; run them with `make test-realtime`, not `make test`."
  :license "GPL-3.0-or-later"
  :depends-on ("nami-engine" "parachute")
  :pathname "tests/"
  :components ((:file "realtime-tests"))
  :perform (test-op (o c)
             (let ((report (uiop:symbol-call :parachute :test :nami-engine/realtime-tests)))
               (unless (eq (uiop:symbol-call :parachute :status report) :passed)
                 (error "nami-engine/realtime-tests failed")))))

(defsystem "nami-engine/loopback-tests"
  :description "The loopback latency test: plays clicks on a loopback device
(BlackHole) and captures them with build/loopback-probe. It opens audio
devices; run it with `make test-loopback`, not `make test`."
  :license "GPL-3.0-or-later"
  :depends-on ("nami-engine" "nami-engine/tests" "parachute")
  :pathname "tests/"
  :components ((:file "loopback-tests"))
  :perform (test-op (o c)
             (let ((report (uiop:symbol-call :parachute :test :nami-engine/loopback-tests)))
               (unless (eq (uiop:symbol-call :parachute :status report) :passed)
                 (error "nami-engine/loopback-tests failed")))))

(defsystem "nami-engine/measure"
  :description "Measurement tools for Nami: the offline synthdef harness
(harness/harness.odin) and, built on it, test signals and measurements."
  :license "GPL-3.0-or-later"
  :depends-on ("nami-engine" "cffi" "parachute")
  :pathname "measure/"
  :serial t
  :components ((:file "package")
               (:file "harness")
               (:file "signals")
               (:file "export")
               (:file "measurements")
               (:file "contracts"))
  :in-order-to ((test-op (test-op "nami-engine/measure-tests"))))

(defsystem "nami-engine/measure-tests"
  :description "Parachute tests for nami-engine/measure, and the contract tests
generated from ugen metadata (run with one scratch synthdef cache)."
  :license "GPL-3.0-or-later"
  :depends-on ("nami-engine/measure" "nami-engine/tests" "parachute")
  :pathname "tests/"
  :serial t
  :components ((:file "measure-tests")
               (:file "contract-tests")
               (:file "types-tests")
               (:file "params-tests")
               (:file "loops-tests")
               (:file "delay-tests")
               (:file "random-tests")
               (:file "linalg-tests"))
  ;; Batched-build fallbacks are handled as in nami-engine/tests.
  :perform (test-op (o c)
             (let ((failed (uiop:symbol-call :nami-engine/test-run :run-named-suites
                                             "nami-engine/measure-tests" "nami-engine/contract-tests")))
               (when failed
                 (error "~{~A~^, ~} failed" failed)))))

(defsystem "nami-engine/doc-tests"
  :description "The documentation rule for nami-engine and nami-engine/measure:
every export documented with examples, the examples run (the engine ones on
the :null driver), and docs/reference/nami-engine.md and
nami-engine-measure.md up to date (`make docs` regenerates them)."
  :license "GPL-3.0-or-later"
  :depends-on ("nami-engine" "nami-engine/measure" "nami-engine/tests"
               "nami-doc-tools" "parachute")
  :pathname "tests/"
  :components ((:file "docs-tests"))
  ;; Batched-build fallbacks are handled as in nami-engine/tests.
  :perform (test-op (o c)
             (let ((failed (uiop:symbol-call :nami-engine/test-run :run-named-suites
                                             "nami-engine/doc-tests")))
               (when failed
                 (error "~{~A~^, ~} failed" failed)))))
