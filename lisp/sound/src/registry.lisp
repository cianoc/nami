(in-package #:nami-sound)

;;;; Named sounds registry (bdef-style): loads each file once keyed by path
;;;; and modification time, and is re-evaluable without reloading.

(defstruct named-sound-entry
  (name nil :read-only t)
  (path nil :read-only t)
  (mtime nil :read-only t)
  (format :f32 :read-only t)
  (sound nil :read-only t))

(defvar *named-sounds* (make-hash-table :test 'equal)
  "Registry mapping sound names (symbols or strings) to NAMED-SOUND-ENTRY.")

(defvar *named-sounds-lock* (bt2:make-lock :name "nami-sound registry"))

;;; Default file loader hook; set to READ-SOUND in Task 4 (io.lisp).
(defvar *%default-file-loader* nil)

(defun %normalize-sound-name (name)
  (unless (or (symbolp name) (stringp name))
    (error 'sound-error :message (format nil "Sound name must be a symbol or string, got ~S." name)))
  name)

(defun %file-mtime (path)
  (and path (probe-file path) (file-write-date path)))

(defun register-sound (name source &key (format :f32) loader)
  "Registers a named sound under NAME (symbol or string) and returns the SOUND.
SOURCE may be an existing SOUND, or a pathname/namestring. When SOURCE is a
file path, the file is loaded once and cached by path, modification time, and
FORMAT; calling REGISTER-SOUND again with an unchanged file returns the cached
SOUND without reloading. LOADER, if supplied, is called as (LOADER PATH :FORMAT FORMAT).

Examples:
(let ((s (make-sound-from-arrays #(0.0 1.0))))
  (prog1 (eq (register-sound :doc-ex-sound s) s)
    (remove-sound :doc-ex-sound)))
=> T"
  (%normalize-sound-name name)
  (cond
    ((soundp source)
     (let ((entry (make-named-sound-entry :name name :path nil :mtime nil
                                          :format (sound-format source)
                                          :sound source)))
       (bt2:with-lock-held (*named-sounds-lock*)
         (setf (gethash name *named-sounds*) entry))
       (notify-change :registered source :detail name)
       source))
    ((or (pathnamep source) (stringp source))
     (let* ((path (uiop:native-namestring (merge-pathnames source)))
            (mtime (%file-mtime path)))
       (bt2:with-lock-held (*named-sounds-lock*)
         (let ((existing (gethash name *named-sounds*)))
           (when (and existing
                      (equal (named-sound-entry-path existing) path)
                      (eql (named-sound-entry-mtime existing) mtime)
                      (eq (named-sound-entry-format existing) format))
             (return-from register-sound (named-sound-entry-sound existing)))))
       (let ((fn (or loader *%default-file-loader*)))
         (unless fn
           (error 'sound-io-error :path path
                                  :message "No file loader available (pass :LOADER or load io.lisp)."))
         (let* ((loaded (funcall fn path :format format))
                (entry (make-named-sound-entry :name name :path path
                                               :mtime (%file-mtime path)
                                               :format format :sound loaded)))
           (bt2:with-lock-held (*named-sounds-lock*)
             (setf (gethash name *named-sounds*) entry))
           (notify-change :registered loaded :detail name)
           loaded))))
    (t
     (error 'sound-error
            :message (format nil "Expected a SOUND or file path, got ~S." source)))))

(defmacro defsound (name source &key (format :f32) loader)
  "Defines or refreshes a named sound NAME from SOURCE (a SOUND or file path).
Re-evaluating DEFSOUND with an unchanged file returns the cached SOUND without
reloading.

Examples:
(prog1 (soundp (defsound :doc-macro-sound (make-sound-from-arrays #(0 1))))
  (remove-sound :doc-macro-sound))
=> T"
  `(register-sound ',name ,source :format ,format :loader ,loader))

(defun find-sound (name)
  "Returns the SOUND registered under NAME, or NIL if not registered.

Examples:
(progn
  (defsound :doc-find-ex (make-sound-from-arrays #(0 1)))
  (prog1 (soundp (find-sound :doc-find-ex))
    (remove-sound :doc-find-ex)))
=> T"
  (bt2:with-lock-held (*named-sounds-lock*)
    (let ((entry (gethash name *named-sounds*)))
      (and entry (named-sound-entry-sound entry)))))

(defun list-sounds ()
  "Returns a list of all currently registered named sound keys.

Examples:
(listp (list-sounds))
=> T"
  (bt2:with-lock-held (*named-sounds-lock*)
    (loop for k being the hash-keys of *named-sounds* collect k)))

(defun remove-sound (name)
  "Removes NAME from the named-sound registry. Returns T if it was present, else NIL.

Examples:
(progn
  (defsound :doc-rm-ex (make-sound-from-arrays #(0 1)))
  (remove-sound :doc-rm-ex))
=> T"
  (bt2:with-lock-held (*named-sounds-lock*)
    (remhash name *named-sounds*)))
