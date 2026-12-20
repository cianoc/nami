;;;; The ugens workshop: helpers and example ugens tried out before any of
;;;; them becomes part of the engine. Not part of `make test` or CI; run
;;;; lisp/ugens-workshop/test.sh. See IDEAS.md for what may come next.

(defsystem "nami-ugens-workshop"
  :description "Workshop for ugen helpers and example ugens built on Nami."
  :license "GPL-3.0-or-later"
  :depends-on ("nami-engine" "nami-engine/measure")
  :serial t
  :components ((:file "package")
               (:file "helpers")
               (:file "family")
               (:file "building-blocks")
               (:file "measurements")
               (:file "example"))
  :in-order-to ((test-op (test-op "nami-ugens-workshop/tests"))))

(defsystem "nami-ugens-workshop/tests"
  :description "The workshop's tests: docstring examples, contract tests,
the reference comparison and measurements of the example ugen."
  :license "GPL-3.0-or-later"
  :depends-on ("nami-ugens-workshop" "nami-doc-tools" "parachute")
  :components ((:file "tests"))
  :perform (test-op (o c)
             (let ((report (uiop:symbol-call :parachute :test :nami-ugens-workshop/tests)))
               (unless (eq (uiop:symbol-call :parachute :status report) :passed)
                 (error "nami-ugens-workshop tests failed")))))
