;;;; Tests for the documentation tooling, against a fixture package.

(defpackage #:nami-patterns/doc-tests
  (:use #:cl #:parachute #:nami-patterns/doc-tools))

(defpackage #:nami-doc-tools-fixture
  (:use #:cl)
  (:export #:twice #:wrong #:boom #:no-doc #:no-examples #:parsed #:engine-only
           #:with-thing #:describe-it #:*level* #:the-level #:fixture-error
           #:thing #:bare-class #:bare-condition #:*bare-var* #:bare-sm #:plain-var
           #:plain-class #:plain-condition #:dual #:reader-bomb #:unused-var
           #:bare-setf #:ok-setf #:restart-only #:sacc-a))

(defpackage #:nami-doc-tools-rt-fixture
  (:use #:cl)
  (:export #:rt #:bracketed))

(in-package #:nami-doc-tools-rt-fixture)

(defun read-bracket (stream char)
  (declare (ignore char))
  (cons 'list (read-delimited-list #\] stream t)))

(named-readtables:defreadtable rt
  (:merge :standard)
  (:macro-char #\[ 'read-bracket)
  (:macro-char #\] (get-macro-character #\))))

(defun bracketed ()
  "Example that needs the readtable.
Examples:
(first [4 5])
=> 4"
  nil)

(in-package #:nami-doc-tools-fixture)

(defvar *level* 0
  "A level.
Examples:
*level*
=> 0")

(define-symbol-macro the-level *level*)
(setf (documentation 'the-level 'variable)
      "The level, as a symbol macro.
Examples:
the-level
=> 0")

(defun twice (x)
  "Double X.
Examples:
(twice 4)
=> 8"
  (* 2 x))

(defun unused-var ()
  "Example whose lambda has an unused variable.
Examples:
(funcall (lambda (x) 1) 2)
=> 1"
  nil)

(defun wrong (x)
  "Wrong example.
Examples:
(twice 2)
=> 5"
  x)

(defun boom ()
  "Signals.
Examples:
(boom)
=> 1"
  (error "boom"))

(defun no-doc ())

(defun no-examples ()
  "Has a docstring but no examples section."
  nil)

(defun parsed (x)
  "Two examples.
Examples:
(defparameter *level* 7)
(twice
  3)
=> 6
Examples (engine):
(twice 1)
=> 2"
  x)

(defun engine-only ()
  "Engine example that fails.
Examples (engine):
(twice 1)
=> 99"
  nil)

(defmacro with-thing ((var) &body body)
  "Bind VAR to 2 around BODY.
Examples:
(with-thing (x) (twice x))
=> 4"
  `(let ((,var 2)) ,@body))

(defgeneric describe-it (x)
  (:documentation "Describe X.
Examples:
(describe-it 1)
=> :ONE"))

(defmethod describe-it ((x integer)) (declare (ignore x)) :one)

(define-condition fixture-error (error) ()
  (:documentation "A condition.
Examples:
(typep (make-condition 'fixture-error) 'error)
=> T"))

(defclass thing () ()
  (:documentation "A class.
Examples:
(typep (make-instance 'thing) 'thing)
=> T"))

(defclass bare-class () ())
(define-condition bare-condition (error) ())
(defvar *bare-var* 0)
(define-symbol-macro bare-sm *level*)

(defvar plain-var 0 "Documented, but no examples section.")
(defclass plain-class () () (:documentation "Documented, but no examples section."))
(define-condition plain-condition (error) ()
  (:documentation "Documented, but no examples section."))

;;; A documented function that is also an undocumented special variable.
(defun dual ()
  "Documented function.
Examples:
(dual)
=> NIL"
  nil)
(defvar dual 0)

(defun reader-bomb ()
  "Example that must not be evaluated at read time.
Examples:
#.(error \"x\")"
  nil)

(defun bare-setf ()
  "Documented function whose setf function is not documented.
Examples:
(bare-setf)
=> NIL"
  nil)
(defun (setf bare-setf) (v) v)

(defvar *ok-cell* 0)
(defun ok-setf ()
  "Read the cell.
Examples:
(ok-setf)
=> 0"
  *ok-cell*)
(defun (setf ok-setf) (v)
  "Set the cell to V.
Examples:
(setf (ok-setf) 5)
=> 5"
  (setf *ok-cell* v))

;;; A structure accessor: its implicit setf function needs no docstring.
(defstruct sacc a)
(setf (documentation 'sacc-a 'function)
      "Read slot A.
Examples:
(sacc-a (make-sacc :a 3))
=> 3")

(in-package #:nami-patterns/doc-tests)

(define-test nami-patterns/doc-tests)

(defparameter *fixture* "nami-doc-tools-fixture")

(defun fixture-sym (name) (find-symbol name :nami-doc-tools-fixture))

(defun read-octets (path)
  (with-open-file (s path :element-type '(unsigned-byte 8))
    (let ((v (make-array (file-length s) :element-type '(unsigned-byte 8))))
      (read-sequence v s)
      v)))

(defun octets-string (v) (sb-ext:octets-to-string v :external-format :utf-8))

(defmacro with-temp-file ((var type) &body body)
  `(uiop:with-temporary-file (:pathname ,var :type ,type)
     ,@body))

(define-test parse-examples
  :parent nami-patterns/doc-tests
  (let ((user (ensure-user-package *fixture*)))
    (is equal "NAMI-DOC-TOOLS-FIXTURE-USER" (package-name user))
    (is equal '(("(defparameter *level* 7)" nil nil)
                ("(twice
  3)" "6" nil)
                ("(twice 1)" "2" t))
        (doc-examples 'nami-doc-tools-fixture::parsed *fixture*))
    (is equal '(("(twice 4)" "8" nil))
        (doc-examples "twice" *fixture*))
    (is equal '(("(a)" "1" nil) ("(b)" nil nil))
        (parse-example-text (format nil "Prose.~%Examples:~%(a)~%=> 1~%(b)")
                            user))
    (is equal nil (parse-example-text "No examples (a) here" user))))

(define-test run-examples-pass-fail
  :parent nami-patterns/doc-tests
  (let ((sym (lambda (n) (fixture-sym n))))
    (is equal nil (run-doc-examples *fixture* :symbols (list (funcall sym "TWICE")
                                                           (funcall sym "PARSED")
                                                           (funcall sym "*LEVEL*")
                                                           "with-thing")))
    (let ((failures (run-doc-examples *fixture* :symbols '("wrong"))))
      (is = 1 (length failures))
      (destructuring-bind (symbol form expected actual) (first failures)
        (is eq (funcall sym "WRONG") symbol)
        (is equal "(twice 2)" form)
        (is equal "5" expected)
        (is equal "4" actual)))
    (let ((failures (run-doc-examples *fixture* :symbols '("boom"))))
      (is = 1 (length failures))
      (true (typep (fourth (first failures)) 'error)))
    (let ((failures (run-doc-examples *fixture* :symbols '("unused-var"))))
      (is = 1 (length failures))
      (true (typep (fourth (first failures)) 'style-warning)))
    (is equal nil (run-doc-examples *fixture* :symbols '("engine-only")))
    (is = 1 (length (run-doc-examples *fixture* :symbols '("engine-only") :engine t)))
    (setf (symbol-value (funcall sym "*LEVEL*")) 0)
    (is equal nil (run-doc-examples *fixture*
                                    :symbols '("describe-it" "fixture-error" "thing"
                                               "the-level")))))

(define-test undocumented
  :parent nami-patterns/doc-tests
  ;; every kind: undocumented class, condition, special variable, symbol macro;
  ;; documented non-functions without Examples; and a documented function with
  ;; an undocumented variable of the same name.
  ;; also a function with an undocumented setf function, and an exported symbol
  ;; naming nothing (as a restart name does), which nothing can document.
  (is equal '("*BARE-VAR*" "BARE-CLASS" "BARE-CONDITION" "BARE-SETF" "BARE-SM" "DUAL"
              "NO-DOC" "NO-EXAMPLES" "PLAIN-CLASS" "PLAIN-CONDITION" "PLAIN-VAR"
              "RESTART-ONLY")
      (mapcar #'symbol-name (undocumented-exports *fixture*))))

(define-test reference-deterministic
  :parent nami-patterns/doc-tests
  (with-temp-file (a "md")
    (with-temp-file (b "md")
      (write-reference *fixture* a)
      (write-reference *fixture* b)
      (is equalp (read-octets a) (read-octets b))
      (let ((text (octets-string (read-octets a))))
        (dolist (heading '("## Functions" "## Macros" "## Generic functions"
                           "## Variables and symbol macros" "## Conditions"
                           "## Classes and types" "### twice"))
          (true (search heading text) heading))
        (true (search (format nil "### twice~%~%`(x)`~%~%Double X.~%~%Examples:~%~%```lisp~%(twice 4)~%=> 8~%```")
                      text))
        (true (search (format nil "~%Generated by lisp/tools/reference.lisp; do not edit.~%")
                      text))
        ;; sorted: boom before twice before wrong
        (true (< (search "### boom" text) (search "### twice" text) (search "### wrong" text)))))))

(define-test guide-runner
  :parent nami-patterns/doc-tests
  (ensure-user-package *fixture*)
  (setf (symbol-value (fixture-sym "*LEVEL*")) 0)
  (with-temp-file (path "md")
    (with-open-file (s path :direction :output :if-exists :supersede)
      (format s "# Guide~%~%Prose.~%~%```lisp~%(in-package :nami-doc-tools-fixture-user)~%(setf *level* 42)~%(twice 5)~%=> 10~%```~%~%")
      (format s "```lisp no-run~%(setf *level* 99)~%(error \"must not run\")~%```~%~%")
      (format s "```text~%(setf *level* 98)~%```~%~%```~%(setf *level* 97)~%```~%"))
    (is equal nil (run-guide-examples path))
    (is = 42 (symbol-value (fixture-sym "*LEVEL*"))))
  (with-temp-file (path "md")
    (with-open-file (s path :direction :output :if-exists :supersede)
      (format s "```lisp~%(in-package :nami-doc-tools-fixture-user)~%(twice 5)~%=> 11~%```~%~%```lisp~%(twice 1)~%=> 2~%```~%"))
    (let ((failures (run-guide-examples path)))
      (is = 1 (length failures))
      (is equal "10" (fourth (first failures))))))

(define-test nami-patterns-examples
  :parent nami-patterns/doc-tests
  (is equal nil (run-doc-examples "nami-patterns")))

(define-test reader-safety
  :parent nami-patterns/doc-tests
  (let ((failures (run-doc-examples *fixture* :symbols '("reader-bomb"))))
    (is = 1 (length failures))
    (true (typep (fourth (first failures)) 'reader-error)))
  (ensure-user-package *fixture*)
  (with-temp-file (path "md")
    (with-open-file (s path :direction :output :if-exists :supersede)
      (format s "```lisp~%#.(error \"x\")~%```~%"))
    (let ((failures (run-guide-examples path)))
      (is = 1 (length failures))
      (true (typep (fourth (first failures)) 'reader-error))))
  (with-temp-file (path "md")
    (with-open-file (s path :direction :output :if-exists :supersede)
      (format s "```lisp~%(in-package :nami-doc-tools-fixture-user)~%(twice 1)~%#.(error \"x\")~%```~%"))
    (let ((failures (run-guide-examples path)))
      (is = 1 (length failures))
      (true (typep (fourth (first failures)) 'reader-error)))))

(define-test bad-guide-tags
  :parent nami-patterns/doc-tests
  (dolist (tag '("Lisp" "lisp {x}" "lisp no-run extra"))
    (with-temp-file (path "md")
      (with-open-file (s path :direction :output :if-exists :supersede)
        (format s "```~A~%(+ 1 1)~%```~%" tag))
      (let ((failures (run-guide-examples path)))
        (is = 1 (length failures) tag)
        (true (typep (fourth (first failures)) 'error) tag)))))

(define-test serious-conditions
  :parent nami-patterns/doc-tests
  (with-temp-file (path "md")
    (with-open-file (s path :direction :output :if-exists :supersede)
      (format s "```lisp~%(labels ((f (n) (+ 1 (f n)))) (f 1))~%```~%"))
    (let ((failures (run-guide-examples path)))
      (is = 1 (length failures))
      (true (typep (fourth (first failures)) 'serious-condition)))))

(define-test reference-hides-sbcl-internals
  :parent nami-patterns/doc-tests
  (with-temp-file (path "md")
    (write-reference "nami-patterns" path)
    (false (search "sb-kernel" (octets-string (read-octets path))))))

;;; Examples read through the system package's local nicknames.

(defpackage #:nami-doc-tools-nick
  (:use #:cl)
  (:local-nicknames (#:fx #:nami-doc-tools-fixture))
  (:export #:via-nickname))

(defun nami-doc-tools-nick:via-nickname ()
  "Calls a fixture function through the package-local nickname.
Examples:
(fx:twice 4)
=> 8"
  nil)

(define-test local-nicknames-copied
  :parent nami-patterns/doc-tests
  (let ((user (ensure-user-package "NAMI-DOC-TOOLS-NICK")))
    (is eq (find-package "NAMI-DOC-TOOLS-FIXTURE")
        (cdr (assoc "FX" (sb-ext:package-local-nicknames user) :test #'string=)))
    ;; Idempotent, also for a user package that already exists.
    (is eq user (ensure-user-package "NAMI-DOC-TOOLS-NICK")))
  (is equal nil (run-doc-examples "NAMI-DOC-TOOLS-NICK")))

(define-test setf-functions
  :parent nami-patterns/doc-tests
  ;; the setf function's examples run with the symbol's, and it has an entry
  (is = 2 (length (doc-examples "ok-setf" *fixture*)))
  (is equal nil (run-doc-examples *fixture* :symbols '("ok-setf")))
  (with-temp-file (path "md")
    (write-reference *fixture* path)
    (let ((text (octets-string (read-octets path))))
      (true (search "## Setf functions" text))
      (true (search (format nil "### (setf ok-setf)~%~%`(v)`~%~%Set the cell to V.") text)))))

(in-package #:nami-patterns/doc-tests)

(setf (documentation 'nami-doc-tools-rt-fixture:rt 'cl:readtable)
      "A fixture readtable.
Examples:
(second [7 8])
=> 8")

(define-test readtable-examples
  :parent nami-patterns/doc-tests
  ;; without the readtable, [4 5] is not valid Lisp to evaluate
  (is = 1 (length (run-doc-examples "nami-doc-tools-rt-fixture" :symbols '("bracketed"))))
  (is equal nil (run-doc-examples "nami-doc-tools-rt-fixture" :symbols '("bracketed")
                                  :readtable 'nami-doc-tools-rt-fixture:rt))
  ;; a readtable object works too
  (is equal nil (run-doc-examples "nami-doc-tools-rt-fixture" :symbols '("bracketed")
                                  :readtable (named-readtables:find-readtable
                                              'nami-doc-tools-rt-fixture:rt)))
  ;; a readtable is documented by its own docstring, run under itself
  (is = 1 (length (doc-examples 'nami-doc-tools-rt-fixture:rt "nami-doc-tools-rt-fixture"
                                :readtable 'nami-doc-tools-rt-fixture:rt)))
  (is equal nil (run-doc-examples "nami-doc-tools-rt-fixture" :symbols '("rt")
                                  :readtable 'nami-doc-tools-rt-fixture:rt))
  (is equal nil (undocumented-exports "nami-doc-tools-rt-fixture"))
  (with-temp-file (path "md")
    (write-reference "nami-doc-tools-rt-fixture" path)
    (let ((text (octets-string (read-octets path))))
      (true (search "## Readtables" text))
      (true (search "(second [7 8])" text)))))

(define-test guide-in-readtable
  :parent nami-patterns/doc-tests
  (ensure-user-package "nami-doc-tools-rt-fixture")
  ;; a leading in-readtable holds for its block and for later blocks
  (with-temp-file (path "md")
    (with-open-file (s path :direction :output :if-exists :supersede)
      (format s "```lisp~%(named-readtables:in-readtable nami-doc-tools-rt-fixture:rt)~%(first [1 2])~%=> 1~%```~%~%")
      (format s "```lisp~%(second [1 2])~%=> 2~%```~%"))
    (is equal nil (run-guide-examples path :system "nami-doc-tools-rt-fixture")))
  ;; in-package and in-readtable in either order
  (with-temp-file (path "md")
    (with-open-file (s path :direction :output :if-exists :supersede)
      (format s "```lisp~%(in-package :nami-doc-tools-rt-fixture-user)~%(named-readtables:in-readtable nami-doc-tools-rt-fixture:rt)~%(first [1 2])~%=> 1~%```~%"))
    (is equal nil (run-guide-examples path :system "nami-doc-tools-rt-fixture")))
  ;; without it the bracket form fails; a wrong result is reported
  (with-temp-file (path "md")
    (with-open-file (s path :direction :output :if-exists :supersede)
      (format s "```lisp~%(first [1 2])~%=> 1~%```~%"))
    (is = 1 (length (run-guide-examples path :system "nami-doc-tools-rt-fixture"))))
  (with-temp-file (path "md")
    (with-open-file (s path :direction :output :if-exists :supersede)
      (format s "```lisp~%(named-readtables:in-readtable nami-doc-tools-rt-fixture:rt)~%(first [1 2])~%=> 2~%```~%"))
    (is = 1 (length (run-guide-examples path :system "nami-doc-tools-rt-fixture")))))
