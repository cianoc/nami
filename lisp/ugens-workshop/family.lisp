;;;; DEFINE-UGEN-FAMILY: one DEFUGEN per mode, sharing an input list and
;;;; options. Modes that differ only in their bodies need no family: one DEFUGEN
;;;; with a literal input, (mode :one-of (:plain :x4)), and a CASE on it costs a
;;;; synth no more than the mode it calls.

(in-package #:nami-ugens-workshop)

(defun split-options (body)
  "BODY's leading keyword options, as a plist, and the forms after them."
  (loop while (and (keywordp (first body)) (rest body))
        collect (pop body) into options
        collect (pop body) into options
        finally (return (values options body))))

(defun family-member-name (name mode)
  (intern (format nil "~A-~A" (symbol-name name) (symbol-name mode))
          (symbol-package name)))

(defmacro define-ugen-family (name (&rest inputs) (&rest shared-options) &body modes)
  "Defines one ugen per mode, NAME-MODE, each with INPUTS and the options
SHARED-OPTIONS (a plist of DEFUGEN options, such as :CHARACTERISTIC), then
returns the list of their names. Each mode is (MODE option ... form ...):
MODE a symbol, then DEFUGEN options, which replace a shared option of the
same key, then the mode's body. A mode may also give :DOCUMENTATION, a
longer text that takes the place of any :DESCRIPTION as the member's
documentation, (DOCUMENTATION 'NAME-MODE 'UGEN). Each member is an
ordinary DEFUGEN: share code between them through a helper ugen, which
costs nothing (it is inlined).

A family is for modes that differ in what one ugen has only once: their
inputs, :REFERENCE, :LATENCY or :CHARACTERISTIC. When only the body differs,
use one DEFUGEN with a literal input, declared :ONE-OF: a call then compiles
only the mode it gives.

Examples:
(define-ugen-family family-example (x) (:description \"A gain.\")
  (double (* 2 x))
  (half :documentation \"Ugen: X halved.\" (* 1/2 x)))
=> (FAMILY-EXAMPLE-DOUBLE FAMILY-EXAMPLE-HALF)
(list (getf (ugen-metadata 'family-example-double) :description)
      (getf (ugen-metadata 'family-example-half) :description))
=> (\"A gain.\" \"Ugen: X halved.\")
(documentation 'family-example-half 'ugen)
=> \"Ugen: X halved.\"
(measure:ugen-output '(family-example-half) 2 :inputs (list (measure:dc 2 3)))
=> #(1.5d0 1.5d0)"
  (let ((names '()) (forms '()))
    (dolist (mode modes)
      (destructuring-bind (mode-name &rest body) mode
        (multiple-value-bind (options forms-of-mode) (split-options body)
          (let* ((member (family-member-name name mode-name))
                 (documentation (getf options :documentation))
                 (options (append (and documentation (list :description documentation))
                                  (loop for (k v) on options by #'cddr
                                        unless (or (eq k :documentation)
                                                   (and documentation (eq k :description)))
                                          append (list k v)))))
            (push member names)
            (push `(defugen ,member ,inputs
                     ,@options
                     ,@(loop for (k v) on shared-options by #'cddr
                             unless (member k options) append (list k v))
                     ,@forms-of-mode)
                  forms)))))
    `(progn ,@(nreverse forms) ',(nreverse names))))
