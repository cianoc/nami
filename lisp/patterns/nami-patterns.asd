;;;; Nami patterns: a library of patterns, functions of time, in Common Lisp.
;;;; It depends on nami-scales (for pitch values); the tests add Parachute.

(defsystem "nami-patterns"
  :description "Nami patterns: TidalCycles-style functions of exact time."
  :version "0.1.0"
  :license "GPL-3.0-or-later"
  :depends-on ("nami-scales")
  :pathname "src/"
  :serial t
  :components ((:file "package")
               (:file "conditions")
               (:file "time")
               (:file "meter")
               (:file "timeline")
               (:file "values")
               (:file "event")
               (:file "pattern")
               (:file "join")
               (:file "sequence")
               (:file "combine")
               (:file "random")
               (:file "transform")
               (:file "rhythm")
               (:file "generators")
               (:file "lanes")
               (:file "align"))
  :in-order-to ((test-op (test-op "nami-patterns/tests"))))

(defsystem "nami-patterns/bench"
  :description "Garbage benchmark for nami-patterns."
  :license "GPL-3.0-or-later"
  :depends-on ("nami-patterns")
  :pathname "bench/"
  :components ((:file "bench")))

(defsystem "nami-patterns/tests"
  :description "Parachute tests for nami-patterns."
  :license "GPL-3.0-or-later"
  :depends-on ("nami-patterns" "nami-patterns/bench" "nami-patterns/doc-tools"
               "parachute")
  :pathname "tests/"
  :serial t
  :components ((:file "package")
               (:file "helpers")
               (:file "smoke-tests")
               (:file "time-tests")
               (:file "meter-tests")
               (:file "timeline-tests")
               (:file "lane-tests")
               (:file "timeline-features-tests")
               (:file "context-timeline-tests")
               (:file "values-tests")
               (:file "pattern-tests")
               (:file "join-tests")
               (:file "sequence-tests")
               (:file "combine-tests")
               (:file "random-tests")
               (:file "transform-tests")
               (:file "rhythm-tests")
               (:file "generator-tests")
               (:file "length-tests")
               (:file "align-tests")
               (:file "bench-tests")
               (:file "doc-tests"))
  ;; Signals an error when any test fails, so `asdf:test-system` (and
  ;; test.sh, which exits nonzero on an error) sees the failure.
  :perform (test-op (o c)
             (let ((report (uiop:symbol-call :parachute :test :nami-patterns/tests)))
               (unless (eq (uiop:symbol-call :parachute :status report) :passed)
                 (error "nami-patterns/tests failed")))))

(defsystem "nami-patterns/doc-tools"
  :description "Documentation tooling for nami-patterns: the shared nami-doc-tools
(lisp/tools/nami-doc-tools.asd), whose package keeps this system's name as a
nickname."
  :license "GPL-3.0-or-later"
  :depends-on ("nami-patterns" "nami-doc-tools")
  :pathname "tools/"
  :components ((:file "patterns")))

(defsystem "nami-patterns/doc-tests"
  :description "Parachute tests for the nami-patterns documentation tooling."
  :license "GPL-3.0-or-later"
  :depends-on ("nami-patterns/doc-tools" "parachute")
  :pathname "tools/tests/"
  :components ((:file "doc-tools-tests"))
  :perform (test-op (o c)
             (let ((report (uiop:symbol-call :parachute :test :nami-patterns/doc-tests)))
               (unless (eq (uiop:symbol-call :parachute :status report) :passed)
                 (error "nami-patterns/doc-tests failed")))))
