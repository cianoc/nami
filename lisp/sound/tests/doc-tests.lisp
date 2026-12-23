;;;; Docstring examples and documentation completeness for nami-sound.

(in-package #:nami-sound/tests)

(define-test all-exports-documented
  :parent nami-sound/tests
  (is equal '()
      (uiop:symbol-call :nami-doc-tools :undocumented-exports "NAMI-SOUND")))

(define-test doc-examples
  :parent nami-sound/tests
  (is equal '()
      (uiop:symbol-call :nami-doc-tools :run-doc-examples "nami-sound")))
