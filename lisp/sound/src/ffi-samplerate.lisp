(in-package #:nami-sound)

;;;; Lazy CFFI bindings to libsamplerate (Secret Rabbit Code).
;;;;
;;;; Mirrors ffi-sndfile.lisp: nothing touches the file system or dynamic loader
;;;; at compile or load time. LOAD-SAMPLERATE-LIBRARY runs on first use with
;;;; :DONT-SAVE and UNLOAD-SAMPLERATE-LIBRARY runs on SB-EXT:*SAVE-HOOKS*.

(defvar *libsamplerate-path* nil
  "Explicit path or soname for libsamplerate loaded by LOAD-SAMPLERATE-LIBRARY.
When NIL, standard platform locations are searched (/opt/homebrew/lib and
/usr/local/lib on macOS; libsamplerate.so.0 on Linux).

Examples:
(let ((*libsamplerate-path* \"/nonexistent/libsamplerate.dylib\"))
  (handler-case (load-samplerate-library)
    (native-library-not-found (c) (native-library-name c))))
=> \"libsamplerate\"")

(defvar *samplerate-library* nil
  "The loaded libsamplerate native namestring or soname, or NIL.")

(defvar *samplerate-load-lock* (bt2:make-lock :name "nami-sound samplerate-load")
  "Serialises lazy loading and unloading of libsamplerate across threads.")

(defvar *samplerate-symbols* (make-hash-table :test 'equal)
  "Map from C export name to foreign pointer for the loaded libsamplerate.")

(defparameter +samplerate-exports+
  '("src_new"
    "src_delete"
    "src_process"
    "src_get_version"
    "src_get_name"
    "src_strerror")
  "C symbols looked up in libsamplerate.")

;;; Converter type constants (from samplerate.h)
(defconstant +src-sinc-best-quality+   0)
(defconstant +src-sinc-medium-quality+ 1)
(defconstant +src-sinc-fastest+        2)
(defconstant +src-zero-order-hold+     3)
(defconstant +src-linear+              4)

(cffi:defcstruct src-data
  (data-in :pointer)
  (data-out :pointer)
  (input-frames :long)
  (output-frames :long)
  (input-frames-used :long)
  (output-frames-gen :long)
  (end-of-input :int)
  (src-ratio :double))

(defun samplerate-candidates ()
  "Returns the ordered list of candidate paths/sonames to try for libsamplerate."
  (if *libsamplerate-path*
      (list (if (pathnamep *libsamplerate-path*)
                (uiop:native-namestring *libsamplerate-path*)
                (string *libsamplerate-path*)))
      #+darwin
      '("/opt/homebrew/lib/libsamplerate.dylib"
        "/usr/local/lib/libsamplerate.dylib"
        "libsamplerate.dylib")
      #-darwin
      '("libsamplerate.so.0"
        "libsamplerate.so")))

(defun samplerate-install-hint ()
  #+darwin "Install via Homebrew: `brew install libsamplerate`, or set *LIBSAMPLERATE-PATH*."
  #-darwin "Install runtime package: `sudo apt-get install libsamplerate0`, or set *LIBSAMPLERATE-PATH*.")

(defun clear-samplerate-state ()
  (setf *samplerate-library* nil)
  (clrhash *samplerate-symbols*))

(defun unload-samplerate-library ()
  "Unloads libsamplerate if currently loaded and clears cached foreign pointers.
Safe to call when not loaded. Returns NIL.

Examples:
(progn (unload-samplerate-library) (stringp (load-samplerate-library)))
=> T"
  (bt2:with-lock-held (*samplerate-load-lock*)
    (when *samplerate-library*
      (ignore-errors (sb-alien:unload-shared-object *samplerate-library*)))
    (clear-samplerate-state))
  nil)

(defun samplerate-save-hook ()
  "Unloads libsamplerate before SAVE-LISP-AND-DIE so saved images stay portable."
  (unload-samplerate-library))

(pushnew 'samplerate-save-hook sb-ext:*save-hooks*)

(defun %try-load-samplerate (candidate)
  (handler-case
      (progn
        (sb-alien:load-shared-object candidate :dont-save t)
        candidate)
    (error () nil)))

(defun %resolve-samplerate-symbols (loaded-path)
  (clrhash *samplerate-symbols*)
  (dolist (name +samplerate-exports+)
    (let ((ptr (cffi:foreign-symbol-pointer name)))
      (when (or (null ptr) (cffi:null-pointer-p ptr))
        (ignore-errors (sb-alien:unload-shared-object loaded-path))
        (clear-samplerate-state)
        (error 'sound-error
               :message (format nil "Loaded libsamplerate (~A) is missing required symbol ~A."
                                loaded-path name)))
      (setf (gethash name *samplerate-symbols*) ptr))))

(defun load-samplerate-library ()
  "Loads libsamplerate lazily and resolves its C symbols, returning the loaded
path or soname string. Thread-safe. Respects *LIBSAMPLERATE-PATH* when non-NIL;
otherwise searches standard platform paths. Signals NATIVE-LIBRARY-NOT-FOUND
with a USE-LIBRARY-PATH restart if libsamplerate cannot be loaded.

Examples:
(stringp (load-samplerate-library))
=> T"
  (let* ((candidates (samplerate-candidates))
         (override (and *libsamplerate-path* (first candidates))))
    (loop
      (let ((loaded
              (bt2:with-lock-held (*samplerate-load-lock*)
                (when (and *samplerate-library*
                           (or (null override) (equal override *samplerate-library*))
                           (plusp (hash-table-count *samplerate-symbols*)))
                  (return-from load-samplerate-library *samplerate-library*))
                (when *samplerate-library*
                  (ignore-errors (sb-alien:unload-shared-object *samplerate-library*)))
                (clear-samplerate-state)
                (let ((found (some #'%try-load-samplerate candidates)))
                  (when found
                    (setf *samplerate-library* found)
                    (%resolve-samplerate-symbols found)
                    found)))))
        (when loaded
          (return loaded)))
      (restart-case
          (error 'native-library-not-found
                 :library-name "libsamplerate"
                 :searched candidates
                 :install-hint (samplerate-install-hint))
        (use-library-path (new-path)
          :report "Supply an alternative path or soname for libsamplerate."
          :interactive (lambda ()
                         (format *query-io* "Path to libsamplerate: ")
                         (list (read-line *query-io*)))
          (setf candidates
                (list (if (pathnamep new-path)
                          (uiop:native-namestring new-path)
                          (string new-path)))))))))

(defun src-sym (name)
  (unless (and *samplerate-library* (plusp (hash-table-count *samplerate-symbols*)))
    (load-samplerate-library))
  (or (gethash name *samplerate-symbols*)
      (error 'sound-error :message (format nil "Unknown libsamplerate symbol ~A." name))))

(defun samplerate-version ()
  "Returns the version string reported by the loaded libsamplerate library
(e.g. \"libsamplerate-0.2.2 ...\").

Examples:
(stringp (samplerate-version))
=> T"
  (cffi:foreign-funcall-pointer (src-sym "src_get_version") () :string))

(defun %src-strerror (code)
  (cffi:foreign-funcall-pointer (src-sym "src_strerror") () :int code :string))

(defun %src-resample-channels (in-channels ratio out-frames converter-type &optional cancel-check)
  "Resamples vector IN-CHANNELS of f64 arrays using libsamplerate CONVERTER-TYPE
at RATIO, returning a vector of f64 arrays of exact length OUT-FRAMES."
  (let* ((nch (length in-channels))
         (in-frames (if (plusp nch) (length (aref in-channels 0)) 0)))
    (when (or (zerop nch) (zerop in-frames) (zerop out-frames))
      (return-from %src-resample-channels (allocate-f64-channels nch out-frames)))
    (load-samplerate-library)
    (let* ((ratio-d (float ratio 1.0d0))
           (out-cap (+ out-frames 512))
           (state nil)
           (in-buf nil)
           (out-buf nil)
           (out-channels (allocate-f64-channels nch out-frames)))
      (unwind-protect
           (cffi:with-foreign-objects ((err-ptr :int)
                                       (data '(:struct src-data)))
             (setf (cffi:mem-ref err-ptr :int) 0)
             (setf state (cffi:foreign-funcall-pointer
                          (src-sym "src_new") ()
                          :int converter-type :int nch :pointer err-ptr :pointer))
             (when (cffi:null-pointer-p state)
               (let ((code (cffi:mem-ref err-ptr :int)))
                 (error 'sound-error
                        :message (format nil "libsamplerate src_new failed: ~A"
                                         (%src-strerror code)))))
             (setf in-buf (cffi:foreign-alloc :float :count (* in-frames nch))
                   out-buf (cffi:foreign-alloc :float :count (* out-cap nch)))
             ;; Interleave f64 channels -> f32 foreign buffer
             (dotimes (i in-frames)
               (let ((base (* i nch)))
                 (dotimes (c nch)
                   (setf (cffi:mem-aref in-buf :float (+ base c))
                         (float (aref (the (simple-array double-float (*)) (aref in-channels c)) i)
                                1.0f0)))))
             ;; Process in chunks so cancellation is checked and output fills cleanly
             (let ((in-pos 0)
                   (out-pos 0)
                   (chunk-out 16384))
               (loop while (< out-pos out-cap)
                     do (%check-cancel cancel-check)
                        (let* ((rem-in (- in-frames in-pos))
                               (rem-out (min chunk-out (- out-cap out-pos))))
                          (setf (cffi:foreign-slot-value data '(:struct src-data) 'data-in)
                                (cffi:inc-pointer in-buf (* in-pos nch (cffi:foreign-type-size :float)))
                                (cffi:foreign-slot-value data '(:struct src-data) 'data-out)
                                (cffi:inc-pointer out-buf (* out-pos nch (cffi:foreign-type-size :float)))
                                (cffi:foreign-slot-value data '(:struct src-data) 'input-frames) rem-in
                                (cffi:foreign-slot-value data '(:struct src-data) 'output-frames) rem-out
                                (cffi:foreign-slot-value data '(:struct src-data) 'end-of-input) 1
                                (cffi:foreign-slot-value data '(:struct src-data) 'src-ratio) ratio-d)
                          (let ((rc (cffi:foreign-funcall-pointer
                                     (src-sym "src_process") ()
                                     :pointer state :pointer data :int)))
                            (unless (zerop rc)
                              (error 'sound-error
                                     :message (format nil "libsamplerate src_process failed: ~A"
                                                      (%src-strerror rc)))))
                          (let ((used (cffi:foreign-slot-value data '(:struct src-data) 'input-frames-used))
                                (gen (cffi:foreign-slot-value data '(:struct src-data) 'output-frames-gen)))
                            (incf in-pos used)
                            (incf out-pos gen)
                            (%report-progress (/ (float (min out-pos out-frames) 1.0d0)
                                                 (float (max 1 out-frames) 1.0d0)))
                            (when (and (>= in-pos in-frames) (zerop gen))
                              (return)))))
               ;; Deinterleave into f64 output channels (up to out-frames)
               (let ((copy-n (min out-frames out-pos)))
                 (dotimes (i copy-n)
                   (let ((base (* i nch)))
                     (dotimes (c nch)
                       (setf (aref (the (simple-array double-float (*)) (aref out-channels c)) i)
                             (float (cffi:mem-aref out-buf :float (+ base c)) 1.0d0)))))))
             out-channels)
        (when (and state (not (cffi:null-pointer-p state)))
          (ignore-errors
            (cffi:foreign-funcall-pointer (src-sym "src_delete") () :pointer state :pointer)))
        (when in-buf (cffi:foreign-free in-buf))
        (when out-buf (cffi:foreign-free out-buf))))))
