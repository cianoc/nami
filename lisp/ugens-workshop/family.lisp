;;;; DEFINE-UGEN-FAMILY: one DEFUGEN per mode, sharing an input list and
;;;; options. Each mode is a ugen of its own, so a synth pays only for the
;;;; mode it calls; a single ugen with a mode input would compute every mode
;;;; on every sample, since SELECT computes both its values.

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
string set as the ugen's documentation as a function. Each member is an
ordinary DEFUGEN: share code between them through a helper ugen, which
costs nothing (it is inlined).

Examples:
(define-ugen-family family-example (x) (:description \"A gain.\")
  (double (* 2 x))
  (half :description \"Half X.\" :documentation \"Ugen: X halved.\" (* 1/2 x)))
=> (FAMILY-EXAMPLE-DOUBLE FAMILY-EXAMPLE-HALF)
(list (getf (ugen-metadata 'family-example-double) :description)
      (getf (ugen-metadata 'family-example-half) :description))
=> (\"A gain.\" \"Half X.\")
(documentation 'family-example-half 'function)
=> \"Ugen: X halved.\"
(measure:ugen-output '(family-example-half) 2 :inputs (list (measure:dc 2 3)))
=> #(1.5d0 1.5d0)"
  (let ((names '()) (forms '()))
    (dolist (mode modes)
      (destructuring-bind (mode-name &rest body) mode
        (multiple-value-bind (options forms-of-mode) (split-options body)
          (let ((member (family-member-name name mode-name))
                (documentation (getf options :documentation))
                (options (loop for (k v) on options by #'cddr
                               unless (eq k :documentation) append (list k v))))
            (push member names)
            (push `(defugen ,member ,inputs
                     ,@options
                     ,@(loop for (k v) on shared-options by #'cddr
                             unless (member k options) append (list k v))
                     ,@forms-of-mode)
                  forms)
            (when documentation
              (push `(setf (documentation ',member 'function) ,documentation) forms))))))
    `(progn ,@(nreverse forms) ',(nreverse names))))
