(in-package #:nami)

;;;; Propagation: redefining a ugen rebuilds everything that uses it (spec,
;;;; "Updating ugens and synthdefs while running").
;;;;
;;;; A ugen's dependents are the ugens whose bodies call it, directly or
;;;; through other ugens (their templates hold it inlined), and the
;;;; registered synthdefs that inline it (SYNTHDEF-DEPENDENCIES). A change is
;;;; staged in a copy of the ugen registry, bound to *UGENS* on the caller's
;;;; thread, holding the new ugen, a fresh copy (with an empty template
;;;; cache) of each dependent ugen and a copy of every other one (with its
;;;; templates; a synthdef may newly need another): every dependent ugen is compiled again
;;;; there, every dependent synthdef compiled again from its stored source,
;;;; and the synthdefs built with BUILD-SYNTHDEFS (the uncached ones in one
;;;; batch) for the block size of each server where any of them is loaded,
;;;; else the default block size. Only if all of that succeeds are the ugens
;;;; and synthdefs replaced in their registries, and then each server where
;;;; any of the synthdefs is loaded gets one LOAD_SYNTHDEF with an entry for
;;;; each of those (ENSURE-SYNTHDEFS-LOADED). Otherwise nothing changes, and
;;;; UGEN-PROPAGATION-ERROR lists every failure. The engine keeps libraries
;;;; by hash, so running nodes keep their code and new nodes get the new one.
;;;;
;;;; The LOADs come after the switch, so they cannot be all or nothing with
;;;; it: every server is tried, and if any LOAD fails (rejected, timed out,
;;;; unreachable) the warning PROPAGATION-LOAD-FAILED names those servers
;;;; (the change stays installed; such a server's next PLAY loads again).
;;;;
;;;; Generated test wrappers (UGEN-TEST-SYNTHDEF) are not dependents: they
;;;; are made afresh at each use, from the ugen's current inputs, so a
;;;; change drops the ones that use the changed ugen instead.
;;;;
;;;; Everything runs on the caller's thread, under *DEFINITION-LOCK*, so
;;;; definitions (DEFUGEN, DEFSYNTH, PROPAGATE-UGEN) are serialised: one
;;;; waits while another's builds run.

(declaim (ftype function propagation-block-sizes reload-propagated-synthdefs)) ; nodes.lisp

(defun print-propagation-failures (failures stream)
  "Each of FAILURES (see PROPAGATION-ERROR), after a blank line: its kind,
name, forms and error."
  (dolist (f failures)
    (let ((*package* (or (symbol-package (getf f :name)) *package*))
          (*print-pretty* nil))         ; each form on one line
      (format stream "~%~%~(~A~) ~S, at ~{~S~^, ~}:~%~A"
              (getf f :kind) (getf f :name) (getf f :forms) (getf f :error)))))

(define-condition propagation-error (error)
  ((failures :initarg :failures :initform '() :reader propagation-error-failures
             :documentation "A plist per failure: :KIND (:UGEN or :SYNTHDEF),
:NAME (a symbol), :FORMS (the forms naming the changed definition) and
:ERROR (the SYNTH-COMPILE-ERROR or SYNTH-BUILD-ERROR)."))
  (:documentation "The parent of the errors a failed propagation signals:
UGEN-PROPAGATION-ERROR, when a ugen's change (DEFUGEN under :PROPAGATE
:AUTO, or PROPAGATE-UGEN) breaks a ugen or synthdef that uses it, and
PARAM-TYPE-PROPAGATION-ERROR, when a parameter type's change (DEFPARAM-TYPE
under :PROPAGATE :AUTO) breaks a synthdef that uses it. Nothing was changed:
the old definitions stay. PROPAGATION-ERROR-FAILURES lists each failure.
A failed LOAD after a change was installed is the warning
PROPAGATION-LOAD-FAILED instead.

Examples:
(defparam-type doc-level :range (0 1))
(defsynth doc-ranged ((level :type doc-level :range (0 4))) (out 0 level))
(handler-case (defparam-type doc-level :base :bool)
  (propagation-error (c)
    (mapcar (lambda (f) (getf f :name)) (propagation-error-failures c))))
=> (DOC-RANGED)")
  (:report (lambda (c s)
             (let ((failures (propagation-error-failures c)))
               (format s "A changed definition breaks ~D dependent~:P, so nothing was changed (the ~
old definitions stay):" (length failures))
               (print-propagation-failures failures s)))))

(define-condition ugen-propagation-error (propagation-error)
  ((ugen :initarg :ugen :reader ugen-propagation-error-ugen
         :documentation "The name (a symbol) of the ugen whose change failed.")
   (failures :initarg :failures :reader ugen-propagation-error-failures
             :documentation "A plist per failure: :KIND (:UGEN or :SYNTHDEF),
:NAME (a symbol), :FORMS (the forms of its body that call the changed ugen or
a ugen that calls it, in order) and :ERROR (the SYNTH-COMPILE-ERROR or
SYNTH-BUILD-ERROR). Ugens first, then synthdefs, each sorted by name."))
  (:documentation "Signalled when a ugen's change (DEFUGEN under :PROPAGATE
:AUTO, or PROPAGATE-UGEN) breaks a ugen or synthdef that uses it; a
PROPAGATION-ERROR. Nothing was changed. UGEN-PROPAGATION-ERROR-UGEN is the changed ugen and
UGEN-PROPAGATION-ERROR-FAILURES lists each failure.

Examples:
(defugen doc-twice (x) (* 2 x))
(defsynth doc-twice-tone ((freq 100)) (out 0 (doc-twice (sin-osc freq))))
(handler-case (defugen doc-twice (x y) (* x y))
  (ugen-propagation-error (c) (ugen-propagation-error-ugen c)))
=> DOC-TWICE
(getf (ugen-metadata 'doc-twice) :inputs)
=> ((X :RANGE NIL :DEFAULT NIL :UNITS NIL :EXPAND T))")
  (:report (lambda (c s)
             (let ((failures (ugen-propagation-error-failures c)))
               (format s "Changing ugen ~S breaks ~D dependent~:P, so nothing was changed (the ~
old definitions stay):" (ugen-propagation-error-ugen c) (length failures))
               (print-propagation-failures failures s)))))

(define-condition param-type-propagation-error (propagation-error)
  ((param-type :initarg :param-type :reader param-type-propagation-error-type
               :documentation "The name (a symbol) of the parameter type whose change failed."))
  (:documentation "Signalled when a parameter type's change (DEFPARAM-TYPE
under :PROPAGATE :AUTO) breaks a synthdef that uses it, when the synthdef
is compiled again or built; a PROPAGATION-ERROR. Nothing was changed: the
old type and synthdefs stay. PARAM-TYPE-PROPAGATION-ERROR-TYPE is the type,
and PROPAGATION-ERROR-FAILURES lists each failure, a plist: :KIND :SYNTHDEF,
:NAME (a symbol), :FORMS (its parameter specs of that type, as written) and
:ERROR (the SYNTH-COMPILE-ERROR or SYNTH-BUILD-ERROR), sorted by name.

Examples:
(defparam-type doc-level :range (0 1))
(defsynth doc-ranged ((level :type doc-level :range (0 4))) (out 0 level))
(handler-case (defparam-type doc-level :base :bool)
  (param-type-propagation-error (c)
    (list (param-type-propagation-error-type c)
          (getf (first (propagation-error-failures c)) :forms))))
=> (DOC-LEVEL ((LEVEL :TYPE DOC-LEVEL :RANGE (0 4))))")
  (:report (lambda (c s)
             (let ((failures (propagation-error-failures c))
                   (*print-pretty* nil))  ; each form on one line
               (format s "defparam-type ~S: the change breaks ~D synthdef~:P that use~:[s~;~] it, so ~
nothing was changed (the old definition stays):"
                       (param-type-propagation-error-type c) (length failures) (rest failures))
               (print-propagation-failures failures s)))))

(define-condition propagation-load-failed (warning)
  ((ugen :initarg :ugen :reader propagation-load-failed-ugen
         :documentation "The name (a symbol) of the ugen or parameter type whose
change was installed.")
   (kind :initarg :kind :initform :ugen :reader propagation-load-failed-kind
         :documentation ":UGEN or :PARAM-TYPE, what PROPAGATION-LOAD-FAILED-UGEN names.")
   (failures :initarg :failures :reader propagation-load-failed-failures
             :documentation "(server . error) for each server whose LOAD failed
(rejected, timed out or unreachable), in the order they were tried."))
  (:documentation "Signalled (with WARN) by DEFUGEN, PROPAGATE-UGEN or
DEFPARAM-TYPE when a ugen's or parameter type's change was installed (the
definitions and synthdefs switched) but one or
more servers' LOAD of the new synthdefs failed (rejected, timed out or
unreachable). The other servers were loaded. Such a server forgot the names' bindings, so its next PLAY of
any of them tries the LOAD again, and if that fails too signals an error
(SYNTHDEF-LOAD-REFUSED for a rejection, else the timeout or connection
error) and starts no node: never the old version.
PROPAGATION-LOAD-FAILED-UGEN, PROPAGATION-LOAD-FAILED-KIND and
PROPAGATION-LOAD-FAILED-FAILURES read the changed definition's name, its
kind (:UGEN or :PARAM-TYPE) and the failures.

Examples:
(typep (make-condition 'propagation-load-failed :ugen 'doc-twice :failures '())
       'warning)
=> T")
  (:report (lambda (c s)
             (format s "The change to ~A ~S is installed, but the LOAD of its dependents failed on ~
~D server~:P (rejected, timed out or unreachable):~{~%~%~A~}"
                     (if (eq (propagation-load-failed-kind c) :param-type) "parameter type" "ugen")
                     (propagation-load-failed-ugen c)
                     (length (propagation-load-failed-failures c))
                     (mapcar (lambda (f) (format nil "~A: ~A" (car f) (cdr f)))
                             (propagation-load-failed-failures c))))))

(setf (documentation 'ugen-propagation-error-ugen 'function)
      "Returns the name (a symbol) of the ugen whose change failed, from the
UGEN-PROPAGATION-ERROR C.

Examples:
(ugen-propagation-error-ugen
 (make-condition 'ugen-propagation-error :ugen 'doc-twice :failures '()))
=> DOC-TWICE"
      (documentation 'ugen-propagation-error-failures 'function)
      "Returns the failures of the UGEN-PROPAGATION-ERROR C: a plist per
failure with :KIND (:UGEN or :SYNTHDEF), :NAME (a symbol), :FORMS (the
forms of its body that call the changed ugen or a ugen that calls it) and
:ERROR (the SYNTH-COMPILE-ERROR or SYNTH-BUILD-ERROR); ugens first, then
synthdefs, each sorted by name.

Examples:
(defugen doc-twice (x) (* 2 x))
(defsynth doc-twice-tone ((freq 100)) (out 0 (doc-twice (sin-osc freq))))
(handler-case (defugen doc-twice (x y) (* x y))
  (ugen-propagation-error (c)
    (mapcar (lambda (f) (list (getf f :kind) (getf f :name) (getf f :forms)))
            (ugen-propagation-error-failures c))))
=> ((:SYNTHDEF DOC-TWICE-TONE ((DOC-TWICE (SIN-OSC FREQ)))))"
      (documentation 'propagation-load-failed-ugen 'function)
      "Returns the name (a symbol) of the ugen or parameter type whose
change was installed (see PROPAGATION-LOAD-FAILED-KIND), from the
PROPAGATION-LOAD-FAILED C.

Examples:
(propagation-load-failed-ugen
 (make-condition 'propagation-load-failed :ugen 'doc-twice :failures '()))
=> DOC-TWICE"
      (documentation 'propagation-load-failed-kind 'function)
      "Returns :UGEN or :PARAM-TYPE, the kind of definition whose change
was installed, from the PROPAGATION-LOAD-FAILED C (:UGEN unless given).

Examples:
(propagation-load-failed-kind
 (make-condition 'propagation-load-failed :ugen 'doc-level :kind :param-type
                                          :failures '()))
=> :PARAM-TYPE"
      (documentation 'propagation-error-failures 'function)
      "Returns the failures of the PROPAGATION-ERROR C: a plist per failure
with :KIND (:UGEN or :SYNTHDEF), :NAME (a symbol), :FORMS (the forms
naming the changed definition: call sites for a ugen, parameter specs for
a parameter type) and :ERROR (the SYNTH-COMPILE-ERROR or
SYNTH-BUILD-ERROR); ugens first, then synthdefs, each sorted by name.

Examples:
(propagation-error-failures
 (make-condition 'param-type-propagation-error :param-type 'doc-level :failures '()))
=> NIL"
      (documentation 'param-type-propagation-error-type 'function)
      "Returns the name (a symbol) of the parameter type whose change
failed, from the PARAM-TYPE-PROPAGATION-ERROR C.

Examples:
(param-type-propagation-error-type
 (make-condition 'param-type-propagation-error :param-type 'doc-level :failures '()))
=> DOC-LEVEL"
      (documentation 'propagation-load-failed-failures 'function)
      "Returns (server . error) for each server whose LOAD failed, in the
order they were tried, from the PROPAGATION-LOAD-FAILED C.

Examples:
(propagation-load-failed-failures
 (make-condition 'propagation-load-failed :ugen 'doc-twice :failures '()))
=> NIL")

(defun call-sites (forms names)
  "The subforms of FORMS (conses, in order, outer before inner) whose car is
a symbol named by one of NAMES (strings)."
  (let ((sites '()))
    (labels ((walk (x)
               (when (consp x)
                 (when (and (symbolp (car x)) (car x)
                            (member (symbol-name (car x)) names :test #'string=))
                   (push x sites))
                 (loop for tail = x then (cdr tail)
                       while (consp tail)
                       do (walk (car tail))))))
      (walk forms))
    (nreverse sites)))

(defun fresh-ugen (ugen)
  "A copy of UGEN with an empty template cache of its own, and so no calls
(UGEN-CALLS) yet."
  (let ((copy (copy-ugen ugen)))
    (setf (ugen-templates copy) (make-hash-table :test 'equal)
          (ugen-calls copy) '())
    copy))

(defun staged-ugen (ugen)
  "A copy of UGEN with a template cache of its own that holds UGEN's
templates: what is compiled for the copy doesn't reach UGEN."
  (let ((copy (copy-ugen ugen))
        (templates (make-hash-table :test 'equal)))
    (loop for widths being the hash-keys of (ugen-templates ugen) using (hash-value template)
          do (setf (gethash widths templates) template))
    (setf (ugen-templates copy) templates)
    copy))

(defun by-name (items key)
  (sort (copy-list items) #'string< :key (lambda (x) (symbol-name (funcall key x)))))

(defun compile-staged-synthdefs (dependents forms-of fail)
  "Each of DEPENDENTS (synthdefs) compiled again from its stored source with
the registries bound now, single-float warnings muffled (they warned at
their definitions). FAIL is called with (kind name forms error) for each
that fails, FORMS-OF giving the forms of a dependent to name. Returns the
new synthdefs, in the order of DEPENDENTS, and whether any failed."
  (let ((compiled '())
        (failed nil))
    (handler-bind ((single-float-literal #'muffle-warning))
      (dolist (d dependents)
        (destructuring-bind (params body &key param-ranges internal) (%synthdef-source d)
          (handler-case
              (push (compile-synthdef (%synthdef-name d) params body
                                      :param-ranges param-ranges :internal internal)
                    compiled)
            (synth-compile-error (e)
              (setf failed t)
              (funcall fail :synthdef (%synthdef-name d) (funcall forms-of d) e))))))
    (values (nreverse compiled) failed)))

(defun build-staged-synthdefs (compiled dependents forms-of fail)
  "Builds (and caches) the synthdefs COMPILED, compiled again from
DEPENDENTS, for each of PROPAGATION-BLOCK-SIZES, with the registries as
they are (the old definitions: nothing has switched yet). FAIL and
FORMS-OF as for COMPILE-STAGED-SYNTHDEFS, once per failing synthdef.
Returns true when any failed."
  (let ((build-failed '()))
    (dolist (block-size (propagation-block-sizes compiled))
      (handler-case (build-synthdefs compiled :block-size block-size)
        (synth-build-errors (e)
          (dolist (f (synth-build-errors-failures e))
            (let ((name (synth-build-error-name f)))
              (unless (member name build-failed)
                (push name build-failed)
                (let ((d (find name dependents :key #'%synthdef-name)))
                  (funcall fail :synthdef name (and d (funcall forms-of d)) f))))))))
    (and build-failed t)))

(defun install-staged-synthdefs (compiled wrappers)
  "Puts the synthdefs COMPILED (by STAGE-SYNTHDEFS) in the registry, drops
the test wrappers WRAPPERS, and loads COMPILED on each server where any of
them is loaded. Returns the LOAD failures, (server . error) each."
  (dolist (d compiled)
    (setf (gethash (%synthdef-name d) *synthdefs*) d))
  (dolist (w wrappers)
    (remhash (%synthdef-name w) *synthdefs*))
  (and compiled (reload-propagated-synthdefs compiled)))

(defun propagate-change (ugen)
  "Makes UGEN (compiled, see COMPILE-UGEN-CHECKED) the definition of its
name, with every ugen and synthdef that uses it compiled again and every
such synthdef built and loaded where it is loaded, all or nothing (see the
file comment). Signals UGEN-PROPAGATION-ERROR, changing nothing, if any
fails. The caller holds *DEFINITION-LOCK*."
  (let* ((name (symbol-name (ugen-name ugen)))
         (dependent-ugens
           (by-name (loop for u being the hash-values of *ugens*
                          when (and (string/= (symbol-name (ugen-name u)) name)
                                    (member name (ugen-uses u) :test #'string=))
                            collect (fresh-ugen u))
                    #'ugen-name))
         (changed (cons name (mapcar (lambda (u) (symbol-name (ugen-name u))) dependent-ugens)))
         (users (loop for d being the hash-values of *synthdefs*
                      when (member name (%synthdef-ugens d) :key #'symbol-name :test #'string=)
                        collect d))
         (dependents (by-name (remove-if #'%synthdef-test-wrapper users) #'%synthdef-name))
         (wrappers (remove-if-not #'%synthdef-test-wrapper users))
         (ugen (bt2:with-lock-held (*ugens-lock*) (staged-ugen ugen))) ; PROPAGATE-UGEN's is live
         ;; Every ugen as it will be. A synthdef may now call one that does
         ;; not use UGEN at a width where it does, so all are copies: a
         ;; refused change leaves no template and no call behind.
         (staged (make-hash-table :test 'equal))
         (failures '()))
    (flet ((fail (kind symbol forms error)
             (push (list :kind kind :name symbol :forms forms :error error) failures))
           (forms-of (d)
             (call-sites (second (%synthdef-source d)) changed)))
      (bt2:with-lock-held (*ugens-lock*)
        (loop for k being the hash-keys of *ugens* using (hash-value v)
              do (setf (gethash k staged) (staged-ugen v))))
      (dolist (u (cons ugen dependent-ugens))
        (setf (gethash (symbol-name (ugen-name u)) staged) u))
      ;; Compiled again with the new ugen. Single-float literals warned at
      ;; their definitions.
      (multiple-value-bind (compiled failed)
          (let ((*ugens* staged))
            (handler-bind ((single-float-literal #'muffle-warning))
              (dolist (u dependent-ugens)
                (handler-case (compile-ugen-checked u)
                  (synth-compile-error (e)
                    (fail :ugen (ugen-name u) (call-sites (ugen-body u) changed) e)))))
            (compile-staged-synthdefs dependents #'forms-of #'fail))
        ;; Built (and cached) before anything changes.
        (when (and compiled (not failed) (null failures))
          (setf failed (build-staged-synthdefs compiled dependents #'forms-of #'fail)))
        (when (or failed failures)
          (error 'ugen-propagation-error
                 :ugen (ugen-name ugen)
                 :failures (append (by-name (remove :synthdef failures :key #'second)
                                            (lambda (f) (getf f :name)))
                                   (by-name (remove :ugen failures :key #'second)
                                            (lambda (f) (getf f :name))))))
        ;; Every one compiled and built: switch them all.
        (install-ugens (cons ugen dependent-ugens))
        ;; The others stay, without templates; what they were found to call
        ;; is kept, for UGEN-USES.
        (loop for k being the hash-keys of staged using (hash-value u)
              for live = (gethash k *ugens*)
              unless (eq live u)
                do (note-calls live (ugen-calls u)))
        (let ((load-failures (install-staged-synthdefs compiled wrappers)))
          (when load-failures
            (warn 'propagation-load-failed :ugen (ugen-name ugen) :failures load-failures)))
        (ugen-name ugen)))))

;;; Parameter types (DEFPARAM-TYPE, params.lisp) propagate the same way: a
;;; synthdef that declares a parameter of the type is compiled again from
;;; its source with the new type staged in a copy of *PARAM-TYPES*, built,
;;; and switched only if every one succeeds; test wrappers that use it are
;;; dropped. A failure is a PARAM-TYPE-PROPAGATION-ERROR naming each failing
;;; synthdef, and a failed LOAD the warning PROPAGATION-LOAD-FAILED (of kind
;;; :PARAM-TYPE) naming the servers.

(defun param-type-forms (synthdef name)
  "The parameter specs of SYNTHDEF's source whose :type is the parameter
type named NAME (a string)."
  (loop for p in (first (%synthdef-source synthdef))
        when (and (consp p) (proper-list-p p) (evenp (length (rest p)))
                  (let ((type (getf (rest p) :type)))
                    (and type (symbolp type) (string= (symbol-name type) name))))
          collect p))

(defun propagate-param-type-change (type)
  "Makes TYPE (a PARAM-TYPE, checked) the definition of its name, with every
synthdef that uses it compiled again, built and loaded where it is loaded,
all or nothing (see above). Signals PARAM-TYPE-PROPAGATION-ERROR, changing
nothing, if any fails. The caller holds *DEFINITION-LOCK*."
  (let* ((name (symbol-name (param-type-name type)))
         (users (loop for d being the hash-values of *synthdefs*
                      when (find-if (lambda (p)
                                      (let ((type (getf (third p) :type)))
                                        (and type (string= (symbol-name type) name))))
                                    (%synthdef-params d))
                        collect d))
         (dependents (by-name (remove-if #'%synthdef-test-wrapper users) #'%synthdef-name))
         (wrappers (remove-if-not #'%synthdef-test-wrapper users))
         (staged (make-hash-table :test 'equal))
         (failures '()))
    (loop for k being the hash-keys of *param-types* using (hash-value v)
          do (setf (gethash k staged) v))
    (setf (gethash name staged) type)
    (flet ((fail (kind symbol forms error)
             (push (list :kind kind :name symbol :forms forms :error error) failures))
           (forms-of (d)
             (param-type-forms d name)))
      (multiple-value-bind (compiled failed)
          (let ((*param-types* staged))
            (compile-staged-synthdefs dependents #'forms-of #'fail))
        ;; Built (and cached) before anything changes.
        (when (and compiled (not failed))
          (setf failed (build-staged-synthdefs compiled dependents #'forms-of #'fail)))
        (when failed
          (error 'param-type-propagation-error
                 :param-type (param-type-name type)
                 :failures (by-name failures (lambda (f) (getf f :name)))))
        (setf (gethash name *param-types*) type)
        (let ((load-failures (install-staged-synthdefs compiled wrappers)))
          (when load-failures
            (warn 'propagation-load-failed :ugen (param-type-name type) :kind :param-type
                                           :failures load-failures)))
        (param-type-name type)))))

(defun propagate-ugen (name)
  "Compiles again every ugen and synthdef that uses ugen NAME (a symbol,
matched by name), directly or through other ugens, builds the synthdefs and,
only if every one succeeds, replaces them all in their registries at once
and sends each server where any of them is loaded one LOAD_SYNTHDEF with an
entry for each of those. If any fails nothing changes, and it signals
UGEN-PROPAGATION-ERROR listing every failure with its error and call sites.
Nodes already running keep their code; new nodes use the new one. The LOADs
follow the switch: every server is tried, and if any LOAD fails (rejected,
timed out or unreachable), the change stays installed and the warning
PROPAGATION-LOAD-FAILED names those servers with their errors. On such a
server the next PLAY of one of them retries the LOAD, and if it fails again
signals an error (SYNTHDEF-LOAD-REFUSED for a rejection, else the timeout or
connection error) without starting a node. Generated
test wrappers (UGEN-TEST-SYNTHDEF) that use NAME are dropped, not compiled
again; the next one is made from the new ugen. What
DEFUGEN does by itself under the profile setting :PROPAGATE :AUTO; under
:EXPLICIT (the :INSTALLATION profile), call it after redefining NAME.
The :PROPAGATE setting used is that of *SERVER*'s profile (PROFILE-SETTING,
or *DEFAULT-PROFILE* with no server); a propagation loads the new synthdefs
on every live server where any of them is loaded, whatever that server's
profile.
Returns NAME's symbol; signals an error when no ugen NAME is defined.

Examples:
(defugen doc-double (x) (* 2 x))
(defsynth doc-doubled ((freq 100)) (out 0 (doc-double (sin-osc freq))))
(let ((*server* nil) (*default-profile* :installation))
  (defugen doc-double (x) (+ x x))
  (propagate-ugen 'doc-double))
=> DOC-DOUBLE"
  (bt2:with-recursive-lock-held (*definition-lock*)
    (let ((ugen (or (find-ugen name) (error "No ugen named ~S is defined." name))))
      (propagate-change ugen))))
