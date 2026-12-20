;;;; Nami syntax: a named readtable with [ ], { }, #{ }, _ and #f( ) for nami-patterns.
;;;; It depends on nothing but named-readtables; it finds nami-patterns symbols
;;;; at read time, by package name, and nothing depends on it.

(defsystem "nami-syntax"
  :description "Nami syntax: the NAMI-SYNTAX:SYNTAX readtable, with [ ], { }, #{ }, _ and #f( ) for nami-patterns."
  :version "0.1.0"
  :license "GPL-3.0-or-later"
  :depends-on ("named-readtables")
  :pathname "syntax/"
  :serial t
  :components ((:file "package")
               (:file "syntax"))
  :in-order-to ((test-op (test-op "nami-syntax/tests"))))

(defsystem "nami-syntax/tests"
  :description "Parachute tests for nami-syntax."
  :license "GPL-3.0-or-later"
  :depends-on ("nami-syntax" "nami-patterns" "nami-patterns/doc-tools" "parachute")
  :pathname "syntax/tests/"
  :serial t
  :components ((:file "syntax-tests"))
  :perform (test-op (o c)
             (let ((report (uiop:symbol-call :parachute :test :nami-syntax/tests)))
               (unless (eq (uiop:symbol-call :parachute :status report) :passed)
                 (error "nami-syntax/tests failed")))))
