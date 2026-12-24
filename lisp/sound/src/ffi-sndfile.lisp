(in-package #:nami-sound)

;;;; Lazy CFFI bindings to libsndfile.
;;;;
;;;; Nothing touches the file system or the dynamic loader at compile or load
;;;; time: LOAD-SNDFILE-LIBRARY is called on first use, loads with :DONT-SAVE,
;;;; and UNLOAD-SNDFILE-LIBRARY runs on SB-EXT:*SAVE-HOOKS* so saved SBCL images
;;;; stay portable. All foreign calls go through looked-up function pointers so
;;;; SBCL never warns about undefined aliens before loading.

(defvar *libsndfile-path* nil
  "Explicit path or soname for libsndfile loaded by LOAD-SNDFILE-LIBRARY.
When NIL, standard platform locations are searched (/opt/homebrew/lib and
/usr/local/lib on macOS; libsndfile.so.1 on Linux).

Examples:
(let ((*libsndfile-path* \"/nonexistent/libsndfile.dylib\"))
  (handler-case (load-sndfile-library)
    (native-library-not-found (c) (native-library-name c))))
=> \"libsndfile\"")

(defvar *sndfile-library* nil
  "The loaded libsndfile native namestring or soname, or NIL.")

(defvar *sndfile-load-lock* (bt2:make-lock :name "nami-sound sndfile-load")
  "Serialises lazy loading and unloading of libsndfile across threads.")

(defvar *sndfile-symbols* (make-hash-table :test 'equal)
  "Map from C export name to foreign pointer for the loaded libsndfile.")

(defparameter +sndfile-exports+
  '("sf_open"
    "sf_close"
    "sf_error"
    "sf_strerror"
    "sf_version_string"
    "sf_seek"
    "sf_readf_double"
    "sf_readf_float"
    "sf_writef_double"
    "sf_writef_float"
    "sf_command"
    "sf_get_string"
    "sf_set_string"
    "sf_set_chunk"
    "sf_get_chunk_iterator"
    "sf_next_chunk_iterator"
    "sf_get_chunk_size"
    "sf_get_chunk_data"
    "sf_format_check")
  "C symbols looked up in libsndfile.")

;;; libsndfile format constants (from sndfile.h)
(defconstant +sf-format-wav+     #x010000)
(defconstant +sf-format-aiff+    #x020000)
(defconstant +sf-format-flac+    #x170000)
(defconstant +sf-format-ogg+     #x200000)
(defconstant +sf-format-rf64+    #x220000)
(defconstant +sf-format-mpeg+    #x230000)

(defconstant +sf-format-pcm-s8+  #x0001)
(defconstant +sf-format-pcm-16+  #x0002)
(defconstant +sf-format-pcm-24+  #x0003)
(defconstant +sf-format-pcm-32+  #x0004)
(defconstant +sf-format-pcm-u8+  #x0005)
(defconstant +sf-format-float+   #x0006)
(defconstant +sf-format-double+  #x0007)
(defconstant +sf-format-vorbis+  #x0060)
(defconstant +sf-format-mpeg-layer-iii+ #x0082)

(defconstant +sf-format-submask+  #x0000FFFF)
(defconstant +sf-format-typemask+ #x0FFF0000)

(defconstant +sfm-read+  #x10)
(defconstant +sfm-write+ #x20)
(defconstant +sfm-rdwr+  #x30)

(cffi:defcstruct sf-info
  (frames :int64)
  (samplerate :int)
  (channels :int)
  (format :int)
  (sections :int)
  (seekable :int))

(defun sndfile-candidates ()
  "Returns the ordered list of candidate paths/sonames to try for libsndfile."
  (if *libsndfile-path*
      (list (if (pathnamep *libsndfile-path*)
                (uiop:native-namestring *libsndfile-path*)
                (string *libsndfile-path*)))
      #+darwin
      '("/opt/homebrew/lib/libsndfile.dylib"
        "/usr/local/lib/libsndfile.dylib"
        "libsndfile.dylib")
      #-darwin
      '("libsndfile.so.1"
        "libsndfile.so")))

(defun sndfile-install-hint ()
  #+darwin "Install via Homebrew: `brew install libsndfile`, or set *LIBSNDFILE-PATH*."
  #-darwin "Install runtime package: `sudo apt-get install libsndfile1`, or set *LIBSNDFILE-PATH*.")

(defun clear-sndfile-state ()
  (setf *sndfile-library* nil)
  (clrhash *sndfile-symbols*))

(defun unload-sndfile-library ()
  "Unloads libsndfile if currently loaded and clears cached foreign pointers.
Safe to call when not loaded. Returns NIL.

Examples:
(progn (unload-sndfile-library) (stringp (load-sndfile-library)))
=> T"
  (bt2:with-lock-held (*sndfile-load-lock*)
    (when *sndfile-library*
      (ignore-errors (sb-alien:unload-shared-object *sndfile-library*)))
    (clear-sndfile-state))
  nil)

(defun sndfile-save-hook ()
  "Unloads libsndfile before SAVE-LISP-AND-DIE so saved images remain portable."
  (unload-sndfile-library))

(pushnew 'sndfile-save-hook sb-ext:*save-hooks*)

(defun %try-load-sndfile (candidate)
  "Attempts to load CANDIDATE with :DONT-SAVE. Returns CANDIDATE on success, NIL on failure."
  (handler-case
      (progn
        (sb-alien:load-shared-object candidate :dont-save t)
        candidate)
    (error () nil)))

(defun %resolve-sndfile-symbols (loaded-path)
  (clrhash *sndfile-symbols*)
  (dolist (name +sndfile-exports+)
    (let ((ptr (cffi:foreign-symbol-pointer name)))
      (when (or (null ptr) (cffi:null-pointer-p ptr))
        (ignore-errors (sb-alien:unload-shared-object loaded-path))
        (clear-sndfile-state)
        (error 'sound-error
               :message (format nil "Loaded libsndfile (~A) is missing required symbol ~A."
                                loaded-path name)))
      (setf (gethash name *sndfile-symbols*) ptr))))

(defun load-sndfile-library ()
  "Loads libsndfile lazily and resolves its C symbols, returning the loaded
path or soname string. Thread-safe. Respects *LIBSNDFILE-PATH* when non-NIL;
otherwise searches standard platform paths. Signals NATIVE-LIBRARY-NOT-FOUND
with a USE-LIBRARY-PATH restart if libsndfile cannot be loaded.

Examples:
(stringp (load-sndfile-library))
=> T"
  (let* ((candidates (sndfile-candidates))
         (override (and *libsndfile-path* (first candidates))))
    (loop
      (let ((loaded
              (bt2:with-lock-held (*sndfile-load-lock*)
                (when (and *sndfile-library*
                           (or (null override) (equal override *sndfile-library*))
                           (plusp (hash-table-count *sndfile-symbols*)))
                  (return-from load-sndfile-library *sndfile-library*))
                (when *sndfile-library*
                  (ignore-errors (sb-alien:unload-shared-object *sndfile-library*)))
                (clear-sndfile-state)
                (let ((found (some #'%try-load-sndfile candidates)))
                  (when found
                    (setf *sndfile-library* found)
                    (%resolve-sndfile-symbols found)
                    found)))))
        (when loaded
          (return loaded)))
      (restart-case
          (error 'native-library-not-found
                 :library-name "libsndfile"
                 :searched candidates
                 :install-hint (sndfile-install-hint))
        (use-library-path (new-path)
          :report "Supply an alternative path or soname for libsndfile."
          :interactive (lambda ()
                         (format *query-io* "Path to libsndfile: ")
                         (list (read-line *query-io*)))
          (setf candidates
                (list (if (pathnamep new-path)
                          (uiop:native-namestring new-path)
                          (string new-path)))))))))

(defun sf-sym (name)
  "Returns the foreign pointer for libsndfile export NAME, loading the library if needed."
  (unless (and *sndfile-library* (plusp (hash-table-count *sndfile-symbols*)))
    (load-sndfile-library))
  (or (gethash name *sndfile-symbols*)
      (error 'sound-error :message (format nil "Unknown libsndfile symbol ~A." name))))

(defun sndfile-version ()
  "Returns the version string reported by the loaded libsndfile library
(e.g. \"libsndfile-1.2.2\").

Examples:
(and (search \"libsndfile\" (sndfile-version)) t)
=> T"
  (cffi:foreign-funcall-pointer (sf-sym "sf_version_string") () :string))

(defun %sf-format-check-p (format-code &key (samplerate 48000) (channels 1))
  (cffi:with-foreign-object (info '(:struct sf-info))
    (setf (cffi:foreign-slot-value info '(:struct sf-info) 'frames) 0
          (cffi:foreign-slot-value info '(:struct sf-info) 'samplerate) samplerate
          (cffi:foreign-slot-value info '(:struct sf-info) 'channels) channels
          (cffi:foreign-slot-value info '(:struct sf-info) 'format) format-code
          (cffi:foreign-slot-value info '(:struct sf-info) 'sections) 0
          (cffi:foreign-slot-value info '(:struct sf-info) 'seekable) 0)
    (not (zerop (cffi:foreign-funcall-pointer (sf-sym "sf_format_check") ()
                                              :pointer info :int)))))

(defun sndfile-supported-formats ()
  "Returns a list of format keywords supported by the loaded libsndfile build
among :WAV, :BWF, :RF64, :AIFF, :FLAC, :OGG, and :MP3.

Examples:
(and (member :wav (sndfile-supported-formats)) t)
=> T"
  (let ((checks (list (cons :wav  (logior +sf-format-wav+  +sf-format-pcm-16+))
                      (cons :bwf  (logior +sf-format-wav+  +sf-format-pcm-24+))
                      (cons :rf64 (logior +sf-format-rf64+ +sf-format-float+))
                      (cons :aiff (logior +sf-format-aiff+ +sf-format-pcm-16+))
                      (cons :flac (logior +sf-format-flac+ +sf-format-pcm-16+))
                      (cons :ogg  (logior +sf-format-ogg+  +sf-format-vorbis+))
                      (cons :mp3  (logior +sf-format-mpeg+ +sf-format-mpeg-layer-iii+)))))
    (loop for (kw . code) in checks
          when (%sf-format-check-p code)
            collect kw)))
