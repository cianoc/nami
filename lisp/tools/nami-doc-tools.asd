;;;; Documentation tooling shared by the Nami systems (the engine client and
;;;; the pattern track): docstring and guide examples run as tests, and
;;;; Markdown reference pages generated from docstrings.

(defsystem "nami-doc-tools"
  :description "Documentation tooling for Nami: examples as tests, generated reference."
  :license "GPL-3.0-or-later"
  :depends-on ("named-readtables" "uiop")
  :serial t
  :components ((:file "doc-tools")
               (:file "reference")))
