;;;; The docstring examples of nami-patterns' exports run as tests.

(in-package #:nami-patterns/tests)

(define-test doc-examples
  :parent nami-patterns/tests
  (is equal '()
      (uiop:symbol-call :nami-patterns/doc-tools :run-doc-examples
                        "nami-patterns")))

(define-test all-exports-documented
  :parent nami-patterns/tests
  (is equal '()
      (uiop:symbol-call :nami-patterns/doc-tools :undocumented-exports
                        "NAMI-PATTERNS")))

;;; The README's lisp blocks need no engine, so they run here.
(define-test readme-examples
  :parent nami-patterns/tests
  ;; the README's syntax section reads under the nami-syntax readtable; the
  ;; system is not a dependency of anything, so load it here
  (asdf:load-system :nami-syntax)
  (is equal '()
      (uiop:symbol-call :nami-patterns/doc-tools :run-guide-examples
                        (asdf:system-relative-pathname :nami-patterns "README.md"))))

;;; The scales-and-pitch guide needs no engine either.
(define-test scales-guide-examples
  :parent nami-patterns/tests
  (is equal '()
      (uiop:symbol-call :nami-patterns/doc-tools :run-guide-examples
                        (merge-pathnames "docs/guides/scales-and-pitch.md"
                                         (asdf:system-relative-pathname :nami-patterns "../../")))))

;;; The timelines guide needs no engine either.
;;; (docs/guides/getting-started.md uses nami-play and the :null engine, so its
;;; examples run in nami-play/engine-tests:guide-examples with nami-syntax.)
(define-test timelines-guide-examples
  :parent nami-patterns/tests
  (is equal '()
      (uiop:symbol-call :nami-patterns/doc-tools :run-guide-examples
                        (merge-pathnames "docs/guides/timelines.md"
                                         (asdf:system-relative-pathname :nami-patterns "../../")))))
