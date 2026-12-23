(in-package #:nami-sound)

;;;; Condition hierarchy and restarts for nami-sound.
;;;; Offline work signals typed conditions with restarts and stops.

(define-condition sound-error (error)
  ((message :initarg :message :initform "" :reader sound-error-message))
  (:report (lambda (c s) (write-string (sound-error-message c) s)))
  (:documentation "Base condition for all errors signalled by NAMI-SOUND.
SOUND-ERROR-MESSAGE returns the human-readable description.

Examples:
(handler-case (error 'sound-error :message \"bad audio\")
  (sound-error (c) (sound-error-message c)))
=> \"bad audio\""))

(setf (documentation 'sound-error-message 'function)
      "Returns the error message string from SOUND-ERROR condition C.

Examples:
(sound-error-message (make-condition 'sound-error :message \"oops\"))
=> \"oops\"")

(define-condition native-library-not-found (sound-error)
  ((library-name :initarg :library-name :reader native-library-name)
   (searched :initarg :searched :initform nil :reader native-library-searched)
   (install-hint :initarg :install-hint :initform "" :reader native-library-install-hint))
  (:report (lambda (c s)
             (format s "Native library ~A not found (tried: ~{~A~^, ~}).~@[ ~A~]"
                     (native-library-name c)
                     (native-library-searched c)
                     (let ((hint (native-library-install-hint c)))
                       (and (plusp (length hint)) hint)))))
  (:documentation "Signalled when a required native shared library (such as libsndfile)
cannot be loaded. Readers: NATIVE-LIBRARY-NAME, NATIVE-LIBRARY-SEARCHED,
and NATIVE-LIBRARY-INSTALL-HINT. Loaders establish a USE-LIBRARY-PATH restart.

Examples:
(let ((c (make-condition 'native-library-not-found
                         :library-name \"libsndfile\"
                         :searched '(\"/no/such.dylib\")
                         :install-hint \"Install libsndfile.\")))
  (native-library-name c))
=> \"libsndfile\""))

(setf (documentation 'native-library-name 'function)
      "Returns the logical name of the missing native library in C.

Examples:
(native-library-name (make-condition 'native-library-not-found :library-name \"libsndfile\"))
=> \"libsndfile\""
      (documentation 'native-library-searched 'function)
      "Returns the list of paths or sonames tried when loading the library in C.

Examples:
(native-library-searched (make-condition 'native-library-not-found :library-name \"x\" :searched '(\"a\" \"b\")))
=> (\"a\" \"b\")"
      (documentation 'native-library-install-hint 'function)
      "Returns the platform-specific installation hint string for the missing library in C.

Examples:
(native-library-install-hint (make-condition 'native-library-not-found :library-name \"x\" :install-hint \"brew install x\"))
=> \"brew install x\"")

(define-condition unsupported-format (sound-error)
  ((format-name :initarg :format-name :reader unsupported-format-name))
  (:report (lambda (c s)
             (format s "Unsupported audio format ~S~@[: ~A~]."
                     (unsupported-format-name c)
                     (let ((m (sound-error-message c)))
                       (and (plusp (length m)) m)))))
  (:documentation "Signalled when an audio format or codec is not supported by the
loaded libsndfile build or by the requested operation.

Examples:
(unsupported-format-name (make-condition 'unsupported-format :format-name :wma))
=> :WMA"))

(setf (documentation 'unsupported-format-name 'function)
      "Returns the unsupported format designator from UNSUPPORTED-FORMAT condition C.

Examples:
(unsupported-format-name (make-condition 'unsupported-format :format-name :wma))
=> :WMA")

(define-condition invalid-region (sound-error)
  ((region-spec :initarg :region-spec :reader invalid-region-spec))
  (:report (lambda (c s)
             (format s "Invalid region ~S~@[: ~A~]."
                     (invalid-region-spec c)
                     (let ((m (sound-error-message c)))
                       (and (plusp (length m)) m)))))
  (:documentation "Signalled when a region, span, or selection is malformed or out of bounds.

Examples:
(invalid-region-spec (make-condition 'invalid-region :region-spec '(5 2) :message \"start > end\"))
=> (5 2)"))

(setf (documentation 'invalid-region-spec 'function)
      "Returns the offending region specification from INVALID-REGION condition C.

Examples:
(invalid-region-spec (make-condition 'invalid-region :region-spec :missing))
=> :MISSING")

(define-condition sound-io-error (sound-error)
  ((path :initarg :path :initform nil :reader sound-io-path))
  (:report (lambda (c s)
             (format s "Sound I/O error~@[ for ~A~]: ~A"
                     (sound-io-path c)
                     (sound-error-message c))))
  (:documentation "Signalled when reading or writing an audio file fails.

Examples:
(sound-io-path (make-condition 'sound-io-error :path \"foo.wav\" :message \"not found\"))
=> \"foo.wav\""))

(setf (documentation 'sound-io-path 'function)
      "Returns the file path associated with SOUND-IO-ERROR condition C, or NIL.

Examples:
(sound-io-path (make-condition 'sound-io-error :path \"a.wav\" :message \"failed\"))
=> \"a.wav\"")

(define-condition sound-cancelled (sound-error)
  ()
  (:default-initargs :message "Sound operation was cancelled.")
  (:documentation "Signalled by AWAIT-SOUND when a background SOUND-FUTURE was cancelled
via CANCEL-FUTURE before completion.

Examples:
(sound-error-message (make-condition 'sound-cancelled))
=> \"Sound operation was cancelled.\""))

(define-condition clipping-warning (warning)
  ((count :initarg :count :initform 0 :reader clipping-warning-count)
   (peak :initarg :peak :initform 0d0 :reader clipping-warning-peak))
  (:report (lambda (c s)
             (format s "Audio clipped: ~D sample~:P exceeded full scale (peak ~,4F)."
                     (clipping-warning-count c)
                     (clipping-warning-peak c))))
  (:documentation "Signalled when samples exceed [-1.0, 1.0] during write or conversion,
so precision loss or clipping is never silent.

Examples:
(clipping-warning-count (make-condition 'clipping-warning :count 3 :peak 1.25d0))
=> 3"))

(setf (documentation 'clipping-warning-count 'function)
      "Returns the number of clipped samples reported by CLIPPING-WARNING C.

Examples:
(clipping-warning-count (make-condition 'clipping-warning :count 12 :peak 1.5d0))
=> 12"
      (documentation 'clipping-warning-peak 'function)
      "Returns the peak absolute sample amplitude reported by CLIPPING-WARNING C.

Examples:
(clipping-warning-peak (make-condition 'clipping-warning :count 1 :peak 1.25d0))
=> 1.25d0")

(defun use-library-path (path &optional condition)
  "Invokes the active USE-LIBRARY-PATH restart with PATH (a pathname or
namestring), typically from a handler for NATIVE-LIBRARY-NOT-FOUND.

Examples:
(handler-bind ((sound-error (lambda (c) (use-library-path \"/opt/lib/libsndfile.dylib\" c))))
  (restart-case (error 'sound-error :message \"missing\")
    (use-library-path (p) p)))
=> \"/opt/lib/libsndfile.dylib\""
  (let ((r (find-restart 'use-library-path condition)))
    (when r
      (invoke-restart r path))))

(defun write-wav (path &optional condition)
  "Invokes the active WRITE-WAV restart with PATH (a pathname or namestring),
used by AUDITION on non-macOS platforms to write a WAV file instead of playing
audio.

Examples:
(handler-bind ((sound-error (lambda (c) (write-wav \"/tmp/out.wav\" c))))
  (restart-case (error 'sound-error :message \"no player\")
    (write-wav (p) p)))
=> \"/tmp/out.wav\""
  (let ((r (find-restart 'write-wav condition)))
    (when r
      (invoke-restart r path))))

(defun use-first (&optional condition)
  "Invokes the active USE-FIRST restart, used when FIND-REGION or RESOLVE-REGION
signals INVALID-REGION because a region name matches more than one region.

Examples:
(handler-bind ((invalid-region (lambda (c) (use-first c))))
  (restart-case (error 'invalid-region :region-spec :verse :message \"ambiguous\")
    (use-first () :first-match)))
=> :FIRST-MATCH"
  (let ((r (find-restart 'use-first condition)))
    (when r
      (invoke-restart r))))
