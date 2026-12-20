;;;; Documentation tooling shared by the Nami systems: docstring and guide
;;;; examples run as tests, and reference pages generated from docstrings.
;;;; The package was NAMI-PATTERNS/DOC-TOOLS, which stays as a nickname.
;;;;
;;;; An example section follows a line that is exactly `Examples:` or
;;;; `Examples (engine):`. Each example is a form, optionally followed by a
;;;; line starting with `=>` whose rest is the expected printed result (one
;;;; line, compared with PRIN1-TO-STRING of the primary value).

(eval-when (:compile-toplevel :load-toplevel :execute)
  (require :sb-introspect))

(defpackage #:nami-doc-tools
  (:use #:cl)
  (:nicknames #:nami-patterns/doc-tools)
  (:export #:ensure-user-package #:parse-example-text #:doc-examples
           #:run-doc-examples #:undocumented-exports #:run-guide-examples
           #:write-reference #:symbol-docstrings))

(in-package #:nami-doc-tools)

;;; Packages

(defun system-package (system-name)
  "The package named like SYSTEM-NAME (upcased); SYSTEM-NAME may be a package."
  (if (packagep system-name)
      system-name
      (or (find-package (string-upcase (string system-name)))
          (error "No package for system ~A." system-name))))

(defun ensure-user-package (system-name)
  "The reader package S-USER for system S, defined when missing, using CL, S's
package and the packages S's package uses (so an example in nami-play can say
FIELDS). It has the same package-local nicknames as S's package, added
also when it already exists, so examples can read through them."
  (let* ((pkg (system-package system-name))
         (name (concatenate 'string (package-name pkg) "-USER"))
         (user (or (find-package name)
                   (make-package name :use (remove-duplicates
                                            (list* (find-package "COMMON-LISP") pkg
                                                   (package-use-list pkg)))))))
    (loop for (nick . target) in (sb-ext:package-local-nicknames pkg)
          unless (eq (cdr (assoc nick (sb-ext:package-local-nicknames user)
                                 :test #'string=))
                     target)
            do (sb-ext:add-package-local-nickname nick target user))
    user))

;;; Parsing examples

(defparameter *blank* (list #\Space #\Tab #\Return))

(defun blank-char-p (c) (member c *blank*))

(defun trim (s) (string-trim *blank* s))

(defun header-kind (line)
  (let ((s (trim line)))
    (cond ((string= s "Examples:") :plain)
          ((string= s "Examples (engine):") :engine))))

(defun arrow-at-p (text pos end)
  (and (<= (+ pos 2) end) (string= "=>" text :start2 pos :end2 (+ pos 2))))

(defun resolve-readtable (readtable)
  "The readtable READTABLE names: a readtable, a named-readtables name, or NIL
for the current *READTABLE*."
  (cond ((null readtable) *readtable*)
        ((readtablep readtable) readtable)
        (t (or (named-readtables:find-readtable readtable)
               (error "No readtable named ~S." readtable)))))

(defun parse-example-text (text package &key in-examples readtable)
  "Parse the examples in TEXT, reading in PACKAGE with *READ-EVAL* nil and
under READTABLE (a readtable or a named-readtables name; default the current
one). Return a list of (form-string expected-or-nil engine-p). Without
IN-EXAMPLES, forms count only after an Examples header line."
  (let ((pos 0) (end (length text)) (engine nil) (result '())
        (*package* package) (*read-eval* nil)
        (*readtable* (resolve-readtable readtable)))
    (labels ((line-end (p) (or (position #\Newline text :start p) end))
             (skip-hblank (p) (or (position-if-not #'blank-char-p text :start p) end))
             (skip-blank (p)
               (or (position-if-not (lambda (c) (or (blank-char-p c) (char= c #\Newline)))
                                    text :start p)
                   end))
             (expected-at (p)
               (trim (subseq text (+ p 2) (line-end p)))))
      (loop
        (setf pos (skip-blank pos))
        (when (>= pos end) (return))
        (let* ((eol (line-end pos))
               (line (subseq text pos eol))
               (header (header-kind line)))
          (cond
            (header (setf in-examples t engine (eq header :engine) pos eol))
            ((not in-examples) (setf pos eol))
            ((arrow-at-p text pos end) (setf pos eol))
            (t
             (let* ((next (let ((n (nth-value 1 (read-from-string text t nil :start pos))))
                            ;; the reader consumes one terminating whitespace
                            (loop while (and (> n (1+ pos))
                                             (let ((c (char text (1- n))))
                                               (or (blank-char-p c) (char= c #\Newline))))
                                  do (decf n))
                            n))
                    (form-string (trim (subseq text pos next)))
                    (expected nil)
                    (p (skip-hblank next)))
               (cond
                 ((and (< p end) (arrow-at-p text p end))
                  (setf expected (expected-at p) next (line-end p)))
                 ((and (< p end) (char/= (char text p) #\Newline)
                       (char/= (char text p) #\;))
                  ;; another form on the same line
                  nil)
                 (t
                  (let* ((q (min end (1+ (line-end p))))
                         (q2 (skip-hblank q)))
                    (setf next (line-end p))
                    (when (and (< q2 end) (arrow-at-p text q2 end))
                      (setf expected (expected-at q2) next (line-end q2))))))
               (push (list form-string expected engine) result)
               (setf pos next)))))))
    (nreverse result)))

(defun readtable-name-p (symbol)
  "True when SYMBOL names a named readtable."
  (and (symbolp symbol) (named-readtables:find-readtable symbol) t))

(defun symbol-docstrings (symbol)
  "The distinct docstrings of SYMBOL as function, variable, type or structure,
then of the setf function (setf SYMBOL) when there is one, then as a named
readtable (the documentation of type CL:READTABLE)."
  (let ((docs '()))
    (dolist (type '(function variable type structure))
      (let ((d (ignore-errors (documentation symbol type))))
        (when (and d (not (member d docs :test #'string=)))
          (push d docs))))
    (when (and (fboundp (list 'setf symbol)) (not (structure-accessor-p symbol)))
      (let ((d (documentation (list 'setf symbol) 'function)))
        (when (and d (not (member d docs :test #'string=)))
          (push d docs))))
    (when (readtable-name-p symbol)
      (let ((d (documentation symbol 'cl:readtable)))
        (when (and d (not (member d docs :test #'string=)))
          (push d docs))))
    (nreverse docs)))

(defun doc-examples (symbol package-name &key readtable)
  "The examples of all of SYMBOL's docstrings, as (form-string expected
engine-p) in order. They are read in the user package of PACKAGE-NAME's system,
under READTABLE. SYMBOL may be a name, looked up in that package."
  (let* ((pkg (system-package package-name))
         (user (ensure-user-package pkg))
         (sym (if (symbolp symbol)
                  symbol
                  (or (find-symbol (string-upcase symbol) pkg)
                      (error "No symbol ~A in ~A." symbol (package-name pkg))))))
    (loop for doc in (symbol-docstrings sym)
          append (parse-example-text doc user :readtable readtable))))

;;; Running examples

(defun printed (value package)
  (let ((*print-pretty* nil) (*print-readably* nil) (*print-case* :upcase)
        (*print-escape* t) (*print-circle* nil) (*print-length* nil)
        (*print-level* nil) (*print-base* 10) (*print-radix* nil)
        (*print-array* t) (*package* package))
    (prin1-to-string value)))

(defun run-example (form-string expected package &optional readtable)
  "Run one example, read under READTABLE (default the current one). Return NIL
when it passes, else (list actual-or-condition)."
  (handler-case
      (let* ((warned nil)
             (*readtable* (resolve-readtable readtable))
             (form (let ((*package* package) (*read-eval* nil))
                     (read-from-string form-string)))
             (value (let ((*package* package)
                          (*standard-output* (make-broadcast-stream))
                          (*error-output* (make-broadcast-stream)))
                      ;; Any warning, style-warnings included, fails the
                      ;; example. Record the first and muffle it, so the
                      ;; compiler finishes and the caller's compilation
                      ;; unit does not count it.
                      (handler-bind ((warning (lambda (w)
                                                (unless warned (setf warned w))
                                                (muffle-warning w))))
                        (eval form)))))
        (when warned
          (return-from run-example (list warned)))
        (when expected
          (let ((actual (printed value package)))
            (unless (string= actual expected)
              (list actual)))))
    (serious-condition (c) (list c))))

(defun external-symbols (package)
  (let ((r '()))
    (do-external-symbols (s package) (push s r))
    (sort r #'string< :key #'symbol-name)))

(defun symbol-selected-p (symbol symbols)
  (or (null symbols)
      (some (lambda (s) (if (symbolp s)
                            (eq s symbol)
                            (string-equal s (symbol-name symbol))))
            symbols)))

(defun run-examples-list (label examples package engine &optional readtable)
  "Run EXAMPLES under READTABLE, returning failures (label form expected
actual) in order."
  (let ((failures '()))
    (loop for (form-string expected engine-p) in examples
          unless (and engine-p (not engine))
            do (let ((f (run-example form-string expected package readtable)))
                 (when f
                   (push (list label form-string expected (first f)) failures))))
    (nreverse failures)))

(defun run-doc-examples (system-name &key engine symbols readtable)
  "Run every example of every external symbol of SYSTEM-NAME's package, in
alphabetical order. Return a list of failures (symbol form expected
actual-or-condition). Examples (engine): run only with ENGINE. SYMBOLS, when
given, restricts the run to those symbols (or names). READTABLE, a readtable or
a named-readtables name, is the one the examples are read under (default the
current one). Examples share global state and run in order: alphabetically by
symbol, then in the symbol's function, variable and type docstrings, in that
order."
  (let* ((pkg (system-package system-name))
         (user (ensure-user-package pkg))
         (failures '()))
    (dolist (sym (external-symbols pkg))
      (when (symbol-selected-p sym symbols)
        (let ((examples (handler-case (doc-examples sym pkg :readtable readtable)
                          (error (c)
                            (push (list sym nil nil c) failures)
                            nil))))
          (dolist (f (run-examples-list sym examples user engine readtable))
            (push f failures)))))
    (nreverse failures)))

;;; Undocumented exports

(defun special-variable-p (symbol)
  (or (boundp symbol)
      (member (sb-int:info :variable :kind symbol) '(:special :macro :constant))))

(defun structure-accessor-p (sym)
  "True when SYM is a structure slot accessor. DEFSTRUCT defines its setf
function itself, so there is nothing separate to document."
  (let ((transform (sb-int:info :function :source-transform sym)))
    (and (consp transform)
         (typep (car transform) 'sb-kernel:defstruct-description))))

(defun symbol-kinds (sym)
  "The kinds SYM names: :function, :macro, :generic, :setf (a setf function),
:variable, :condition, :class. A symbol that names none of them (for example
only a restart) has the kind :other, which can never be documented."
  (let ((kinds '()))
    (when (and (fboundp (list 'setf sym)) (not (structure-accessor-p sym)))
      (push :setf kinds))
    (when (fboundp sym)
      (push (cond ((macro-function sym) :macro)
                  ((typep (fdefinition sym) 'generic-function) :generic)
                  (t :function))
            kinds))
    (when (special-variable-p sym) (push :variable kinds))
    (when (readtable-name-p sym) (push :readtable kinds))
    (let ((class (find-class sym nil)))
      (cond ((and class (subtypep class (find-class 'condition)))
             (push :condition kinds))
            ((or class (eq (sb-int:info :type :kind sym) :defined))
             (push :class kinds))))
    (or kinds (list :other))))

(defun kind-docstring (sym kind)
  (case kind
    ((:function :macro :generic) (documentation sym 'function))
    (:setf (documentation (list 'setf sym) 'function))
    (:other nil)
    (:readtable (documentation sym 'cl:readtable))
    (:variable (documentation sym 'variable))
    (t (or (documentation sym 'type)
           (ignore-errors (documentation sym 'structure))))))

(defun has-examples-header-p (doc)
  (with-input-from-string (s doc)
    (loop for line = (read-line s nil nil)
          while line
          thereis (header-kind line))))

(defun undocumented-exports (package-name)
  "External symbols of PACKAGE-NAME that are fbound, classes, condition types,
special variables or symbol macros, or have a setf function, and lack a docstring
or an Examples section. Each kind a symbol has is checked separately. A symbol
that names none of these (such as a restart name that is not also a function)
is reported, because nothing can carry its documentation."
  (loop for sym in (external-symbols (system-package package-name))
        when (some (lambda (kind)
                     (let ((doc (kind-docstring sym kind)))
                       (or (null doc) (not (has-examples-header-p doc)))))
                   (symbol-kinds sym))
          collect sym))

;;; Guides

(defun guide-blocks (path)
  "Fenced blocks of the Markdown file PATH as (info start-line text)."
  (let ((blocks '()) (current nil) (open nil) (info nil) (start 0) (n 0))
    (dolist (line (uiop:read-file-lines path))
      (incf n)
      (let ((trimmed (string-left-trim *blank* line)))
        (cond
          ((and (not open) (>= (length trimmed) 3) (string= "```" trimmed :end2 3))
           (setf open t current '() info (trim (subseq trimmed 3)) start n))
          ((and open (string= (trim line) "```"))
           (push (list info start (format nil "~{~A~^~%~}" (reverse current)))
                 blocks)
           (setf open nil))
          (open (push line current)))))
    (when open
      (error "Unterminated code block starting at line ~D of ~A." start path))
    (nreverse blocks)))

(defun block-tags (info)
  (let ((tags '()) (start 0))
    (loop
      (let ((s (position-if-not #'blank-char-p info :start start)))
        (unless s (return))
        (let ((e (or (position-if #'blank-char-p info :start s) (length info))))
          (push (subseq info s e) tags)
          (setf start e))))
    (nreverse tags)))

(defun leading-directives (text package readtable)
  "The package and readtable TEXT's leading forms select: each leading
(in-package ...) or (named-readtables:in-readtable ...) form, in order, changes
the package or readtable that the next form is read with. Return them as two
values, PACKAGE and READTABLE when there are none."
  (let ((pos 0))
    (loop
      (multiple-value-bind (form next)
          (let ((*package* package) (*read-eval* nil)
                (*readtable* (resolve-readtable readtable)))
            (read-from-string text nil nil :start pos))
        (cond ((and (consp form) (eq (first form) 'in-package))
               (let ((name (second form)))
                 (setf package (or (find-package (string name))
                                   (error "No package ~A named by in-package." name)))))
              ((and (consp form)
                    (eq (first form) (find-symbol "IN-READTABLE" "NAMED-READTABLES")))
               (setf readtable
                     (or (named-readtables:find-readtable (second form))
                         (error "No readtable ~S named by in-readtable." (second form)))))
              (t (return)))
        (setf pos next)))
    (values package readtable)))

(defun run-guide-examples (path &key engine (system "nami-patterns") package readtable)
  "Run the examples in each ```lisp block of the Markdown file PATH, in order.
Blocks tagged `lisp no-run`, other tags or no tag are skipped. A block's first
form may be (in-package ...) or (named-readtables:in-readtable ...), which set
the package or readtable for it and later blocks (so may a second leading form
of the other kind). The default package is the user package (see
ENSURE-USER-PACKAGE) of PACKAGE, a package designator, when given, else of
SYSTEM's package, the one named like SYSTEM; give PACKAGE for a system whose
package is named otherwise. The default readtable is READTABLE, else the
current one. Return failures (\"file:line\" form expected actual-or-condition).
A guide with no block tagged exactly `lisp` fails with one such failure (form
and expected NIL) when nothing else failed, so a guide whose blocks are all
`lisp no-run` cannot pass with nothing run.
For example (run-guide-examples \"docs/guides/engine-getting-started.md\"
:engine t :system \"nami-engine\" :package \"NAMI\") reads the guide in
NAMI-USER."
  (let ((package (ensure-user-package
                  (if package
                      (or (find-package package) (error "No package ~A." package))
                      system)))
        (readtable readtable)
        (runnable 0)
        (failures '()))
    (dolist (blk (guide-blocks path))
      (destructuring-bind (info line text) blk
        (let ((tags (block-tags info))
              (label (format nil "~A:~D" (file-namestring path) line)))
          (when (and tags (>= (length (first tags)) 4)
                     (string-equal "lisp" (first tags) :end2 4)
                     (not (equal tags '("lisp")))
                     (not (equal tags '("lisp" "no-run"))))
            (push (list label nil nil
                        (make-condition 'simple-error
                                        :format-control "Bad code block tag ~S: use `lisp` or `lisp no-run`."
                                        :format-arguments (list info)))
                  failures)
            (setf tags nil))
          (when (equal tags '("lisp"))
            (incf runnable)
            (handler-case
                (progn
                  (multiple-value-setq (package readtable)
                    (leading-directives text package readtable))
                  (dolist (f (run-examples-list
                              label (parse-example-text text package :in-examples t
                                                                     :readtable readtable)
                              package engine readtable))
                    (push f failures)))
              (error (c) (push (list label nil nil c) failures)))))))
    (when (and (zerop runnable) (null failures))
      (push (list (file-namestring path) nil nil
                  (make-condition 'simple-error
                                  :format-control "No runnable code block (tagged `lisp`) in ~A."
                                  :format-arguments (list path)))
            failures))
    (nreverse failures)))
