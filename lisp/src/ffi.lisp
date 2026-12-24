(in-package #:nami)

;;;; Paths and the C-ABI client library (client/client.odin).
;;;;
;;;; Nothing here touches the file system or the dynamic loader at compile or
;;;; load time: path defaults are resolved when used, and the library is
;;;; loaded by LOAD-CLIENT-LIBRARY, which BOOT calls. It is loaded with
;;;; :DONT-SAVE and unloaded by a save hook, so a saved Lisp image works,
;;;; and so does setting the variables after loading.
;;;;
;;;; The foreign functions are called through pointers looked up by
;;;; LOAD-CLIENT-LIBRARY (not DEFCFUN, which would make SBCL warn about an
;;;; undefined alien when the library is not loaded yet).

(defvar *odin-path* nil
  "The Odin executable. NIL means the environment variable ODIN_PATH, else \"odin\".
Part of the build environment (see REFRESH-BUILD-ENVIRONMENT): a snapshot
read while it is bound with LET serves that binding only.

Examples:
(let ((*odin-path* \"/nonexistent/odin\"))
  (handler-case (refresh-build-environment)
    (error (c) (and (search \"/nonexistent/odin\" (princ-to-string c)) :no-odin))))
=> :NO-ODIN")

(defvar *engine-path* nil
  "The engine executable that BOOT launches, a pathname or namestring. NIL
means build/nami-engine under the repository (REPOSITORY-ROOT).

Examples:
(let ((*engine-path* \"/nonexistent/nami-engine\"))
  (handler-case (boot :driver :null)
    (engine-start-failed (c) (engine-start-failed-message c))))
=> \"/nonexistent/nami-engine not found (run `make engine`, or set *ENGINE-PATH*)\"")

(defvar *client-library-path* nil
  "The client library that LOAD-CLIENT-LIBRARY loads, a pathname or
namestring. NIL means build/libnami_client.<ext> under the repository, where
<ext> is SHARED-LIBRARY-EXTENSION.

Examples:
(let ((*client-library-path* \"/nonexistent/libnami_client.so\"))
  (handler-case (load-client-library)
    (error (c) (princ-to-string c))))
=> \"Nami client library /nonexistent/libnami_client.so not found (run `make client`, or set *CLIENT-LIBRARY-PATH*).\"")

(defun shared-library-extension ()
  "Returns the file extension of shared libraries on this platform:
\"dylib\" on macOS, else \"so\".

Examples:
(if (member (shared-library-extension) '(\"dylib\" \"so\") :test #'string=) t nil)
=> T"
  #+darwin "dylib"
  #-darwin "so")

(defvar *repository-root* nil
  "REPOSITORY-ROOT's value once looked up, else NIL.")

(defun forget-repository-root ()
  "On SB-EXT:*INIT-HOOKS*, run when a saved image starts: the image may have
been moved to another checkout, or another machine, since it was saved."
  (setf *repository-root* nil))

(pushnew 'forget-repository-root sb-ext:*init-hooks*)

;; Loading this file again, maybe from another checkout, forgets it too.
(forget-repository-root)

(defun repository-root ()
  "Returns the repository directory, a pathname: the parent of the directory
holding nami-engine.asd. The default engine, library and build paths are
relative to it. It is looked up once per process, through ASDF (which reads
the file system), and again when a saved image starts or the system is
loaded again.

Examples:
(uiop:directory-pathname-p (repository-root))
=> T
(and (probe-file (merge-pathnames \"lisp/nami-engine.asd\" (repository-root))) t)
=> T"
  (or *repository-root*
      (setf *repository-root*
            (uiop:pathname-parent-directory-pathname
             (asdf:system-source-directory "nami-engine")))))

(defun odin-path ()
  (or *odin-path*
      (let ((env (uiop:getenv "ODIN_PATH")))
        (and env (plusp (length env)) env))
      "odin"))

(defun engine-path ()
  (or *engine-path* (merge-pathnames "build/nami-engine" (repository-root))))

(defun client-library-path ()
  (or *client-library-path*
      (merge-pathnames (format nil "build/libnami_client.~A" (shared-library-extension))
                       (repository-root))))

;;; State set by LOAD-CLIENT-LIBRARY and cleared by CLIENT-LIBRARY-SAVE-HOOK.
(defvar *client-library* nil
  "The native namestring of the loaded client library, or NIL.")
(defvar *ac-attach* nil)
(defvar *ac-detach* nil)
(defvar *ac-send* nil)
(defvar *ac-recv* nil)
(defvar *ac-timing* nil)
(defvar *ac-host-now-ns* nil)

(defun clear-client-library ()
  (setf *client-library* nil
        *ac-attach* nil *ac-detach* nil *ac-send* nil
        *ac-recv* nil *ac-timing* nil *ac-host-now-ns* nil))

(defun load-client-library ()
  "Loads the client library from *CLIENT-LIBRARY-PATH* and looks up its
exports; returns the library's namestring. Called by BOOT; safe to call any
number of times. If *CLIENT-LIBRARY-PATH* now names another file, the old
library is unloaded and the new one loaded.

The library is loaded with :DONT-SAVE, so a saved image never records the
build machine's path (SBCL would try to reopen it at startup), and
CLIENT-LIBRARY-SAVE-HOOK clears the state before saving: the restarted image
loads the library afresh, from the then current path, at the next BOOT.

Signals an error when the library file is missing (run `make client`) or
lacks one of the client's symbols.

Examples:
(stringp (load-client-library))
=> T"
  (let ((path (uiop:native-namestring (client-library-path))))
    (unless (equal path *client-library*)
      (unless (probe-file path)
        (error "Nami client library ~A not found (run `make client`, or set ~S)."
               path '*client-library-path*))
      (unload-client-library)
      (sb-alien:load-shared-object path :dont-save t)
      (setf *client-library* path))
    (flet ((sym (name)
             (let ((p (cffi:foreign-symbol-pointer name)))
               (when (or (null p) (cffi:null-pointer-p p))
                 (error "Nami client library ~A has no symbol ~A." path name))
               p)))
      (setf *ac-attach* (sym "ac_attach")
            *ac-detach* (sym "ac_detach")
            *ac-send* (sym "ac_send")
            *ac-recv* (sym "ac_recv")
            *ac-timing* (sym "ac_timing")
            *ac-host-now-ns* (sym "ac_host_now_ns")))
    path))

(defun unload-client-library ()
  "Unloads the client library, if loaded, and forgets its exports."
  (when *client-library*
    (sb-alien:unload-shared-object *client-library*))
  (clear-client-library))

(defvar *server*)                       ; defined in server.lisp

(defun client-library-save-hook ()
  "On SB-EXT:*SAVE-HOOKS* (run by SAVE-LISP-AND-DIE, and so by UIOP:DUMP-IMAGE):
refuses to save while an engine is connected, then unloads the client library
so the saved image holds no foreign state."
  (when (and (boundp '*server*) *server* (funcall 'server-alive-p *server*))
    (error "Nami: call ~S before saving the image (an engine is running)." 'quit))
  (unload-client-library))

(pushnew 'client-library-save-hook sb-ext:*save-hooks*)

;;; Thin wrappers. See client/client.odin for the contract of each.
;;;
;;; The ones on PLAY's path (ac_send, ac_recv, ac_timing, ac_host_now_ns)
;;; call through SB-ALIEN with the function type known at compile time:
;;; CFFI:FOREIGN-FUNCALL-POINTER on a pointer held in a variable makes SBCL
;;; build the alien function value at run time, which costs about 2.6 us and
;;; 4.4 KB per call. A CFFI pointer is a SAP on SBCL.

(defmacro alien-call (pointer return-type &rest types-and-args)
  "Calls the C function at POINTER (a SAP) with the alien TYPES-AND-ARGS
(alternating type and argument), returning RETURN-TYPE."
  (let ((types (loop for (type) on types-and-args by #'cddr collect type))
        (args (loop for (nil arg) on types-and-args by #'cddr collect arg)))
    `(sb-alien:alien-funcall
      (sb-alien:sap-alien ,pointer (function ,return-type ,@types))
      ,@args)))

(defconstant +recv-invalid+ (- (expt 2 31))
  "ac_recv's result for invalid arguments (I32_MIN).")

(defun %ac-attach (shm-name socket-path)
  "A handle (foreign pointer), or NIL on failure."
  (let ((h (cffi:foreign-funcall-pointer *ac-attach* () :string shm-name :string socket-path :pointer)))
    (if (cffi:null-pointer-p h) nil h)))

(defun %ac-detach (handle)
  (cffi:foreign-funcall-pointer *ac-detach* () :pointer handle :void))

(defun %ac-send (handle octets)
  "1 sent, 0 ring full, -1 error. OCTETS is a simple (unsigned-byte 8) vector."
  (declare (type (simple-array (unsigned-byte 8) (*)) octets))
  (sb-sys:with-pinned-objects (octets)
    (alien-call *ac-send* (sb-alien:signed 32)
                sb-sys:system-area-pointer handle
                sb-sys:system-area-pointer (sb-sys:vector-sap octets)
                (sb-alien:signed 32) (length octets))))

(defun %ac-recv (handle buffer capacity timeout-ms)
  "Bytes received into the foreign BUFFER, 0 on timeout, -needed if CAPACITY is
too small, +RECV-INVALID+ for invalid arguments."
  (alien-call *ac-recv* (sb-alien:signed 32)
              sb-sys:system-area-pointer handle
              sb-sys:system-area-pointer buffer
              (sb-alien:signed 32) capacity
              (sb-alien:signed 32) timeout-ms))

(defun %ac-timing (handle)
  "The engine's timing record as a plist, or NIL on error."
  (cffi:with-foreign-object (out :uint64 4)
    (when (= 1 (alien-call *ac-timing* (sb-alien:signed 32)
                           sb-sys:system-area-pointer handle
                           sb-sys:system-area-pointer out))
      (list :seq (cffi:mem-aref out :uint64 0)
            :sample-time (cffi:mem-aref out :int64 1)
            :host-ns (cffi:mem-aref out :uint64 2)
            :output-latency (cffi:mem-aref out :int64 3)))))

(defun %ac-host-now-ns ()
  "The client library's monotonic clock, in nanoseconds."
  (alien-call *ac-host-now-ns* (sb-alien:unsigned 64)))

;;; libc

(defun %getpid ()
  (cffi:foreign-funcall "getpid" :int))

(defun %shm-unlink (name)
  "Removes the shared memory object NAME; true if it existed."
  (zerop (cffi:foreign-funcall "shm_unlink" :string name :int)))
