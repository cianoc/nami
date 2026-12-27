(in-package #:nami-engine/measure)

;;;; Bindings to the offline synthdef harness (harness/harness.odin,
;;;; build/libnami_harness.<ext>): it loads a synthdef library and runs it
;;;; directly, block by block, as the engine would, with no engine process
;;;; and no audio device.
;;;;
;;;; As with the client library (lisp/src/ffi.lisp), nothing touches the
;;;; file system or the dynamic loader at load time: the harness library is
;;;; loaded at first use from *HARNESS-LIBRARY-PATH*, with :DONT-SAVE, and
;;;; unloaded by HARNESS-LIBRARY-SAVE-HOOK, so a saved image works. The
;;;; foreign functions are called through pointers looked up at load.

(defvar *harness-library-path* nil
  "The harness library LOAD-HARNESS-LIBRARY loads, a pathname or namestring.
NIL means build/libnami_harness.<ext> under the repository.

Examples:
(let ((*harness-library-path* \"/nonexistent/libnami_harness.so\"))
  (handler-case (load-harness-library)
    (harness-error (c) (harness-error-message c))))
=> \"Nami harness library /nonexistent/libnami_harness.so not found (run `make harness`, or set *HARNESS-LIBRARY-PATH*).\"")

(defun harness-library-path ()
  (or *harness-library-path*
      (merge-pathnames (format nil "build/libnami_harness.~A" (nami:shared-library-extension))
                       (nami:repository-root))))

(define-condition harness-error (error)
  ((message :initarg :message :reader harness-error-message))
  (:report (lambda (c s) (write-string (harness-error-message c) s)))
  (:documentation "A harness call failed, or was refused before any foreign call.
HARNESS-ERROR-MESSAGE says why; the report is the message.

Examples:
(handler-case (window '(:tukey 2) 4)
  (harness-error (c) (harness-error-message c)))
=> \"window (:TUKEY 2): ah_window_fill: parameter 2 out of range\""))

(setf (documentation 'harness-error-message 'function)
      "Returns why the harness call failed, a string, from the HARNESS-ERROR C.

Examples:
(harness-error-message (make-condition 'harness-error :message \"refused\"))
=> \"refused\"")

(defun harness-error (control &rest args)
  "Signals a HARNESS-ERROR whose message is CONTROL formatted with ARGS.

Examples:
(handler-case (harness-error \"~D frames\" 3)
  (harness-error (c) (princ-to-string c)))
=> \"3 frames\""
  (error 'harness-error :message (apply #'format nil control args)))

;;; State set by LOAD-HARNESS-LIBRARY and cleared by HARNESS-LIBRARY-SAVE-HOOK.
(defvar *harness-library* nil
  "The native namestring of the loaded harness library, or NIL.")
(defvar *harness-symbols* (make-hash-table :test 'equal)
  "Export name -> foreign pointer, for the loaded harness library.")

(defparameter +harness-exports+
  '("ah_open" "ah_block_size" "ah_close" "ah_num_defs" "ah_def_info" "ah_new" "ah_start" "ah_run" "ah_ifft_real"
    "ah_set_ftz" "ah_ftz_enabled" "ah_free" "ah_last_error" "ah_now_ns" "ah_fft_real" "ah_window_fill"
    "ah_set_time" "ah_reset" "ah_state_equals_image" "ah_run_timed" "ah_run_grouped"))

(defun load-harness-library ()
  "Loads the harness library from *HARNESS-LIBRARY-PATH* (once; again if the
path now names another file) and looks up its exports; returns its namestring.
Every function here calls it, so calling it directly is never required.
Signals HARNESS-ERROR when the library is missing (run `make harness`) or
lacks one of the harness's symbols.

Examples:
(stringp (load-harness-library))
=> T"
  (let ((path (uiop:native-namestring (harness-library-path))))
    (unless (equal path *harness-library*)
      (unless (probe-file path)
        (harness-error "Nami harness library ~A not found (run `make harness`, or set ~S)."
                       path '*harness-library-path*))
      (unload-harness-library)
      (sb-alien:load-shared-object path :dont-save t)
      (setf *harness-library* path)
      (dolist (name +harness-exports+)
        (let ((p (cffi:foreign-symbol-pointer name)))
          (when (or (null p) (cffi:null-pointer-p p))
            (unload-harness-library)
            (harness-error "Nami harness library ~A has no symbol ~A." path name))
          (setf (gethash name *harness-symbols*) p))))
    path))

(defun unload-harness-library ()
  "Unloads the harness library, if loaded, and forgets its exports."
  (when *harness-library*
    (sb-alien:unload-shared-object *harness-library*))
  (setf *harness-library* nil)
  (clrhash *harness-symbols*))

(defun harness-library-save-hook ()
  "On SB-EXT:*SAVE-HOOKS*: unloads the harness library so a saved image holds no
foreign state. Open HARNESS-LIBRARY objects do not survive saving."
  (unload-harness-library))

(pushnew 'harness-library-save-hook sb-ext:*save-hooks*)

(defmacro ah-call (name &rest args-and-result)
  "Calls harness export NAME (a string), loading the library if needed."
  `(progn
     (load-harness-library)
     (cffi:foreign-funcall-pointer (gethash ,name *harness-symbols*) () ,@args-and-result)))

(defun last-error ()
  (ah-call "ah_last_error" :string))

(defun check-status (status what)
  "Signals HARNESS-ERROR with the harness's message when STATUS is negative."
  (when (minusp status)
    (harness-error "~A: ~A" what (last-error)))
  status)

(defun now-ns ()
  "Returns CLOCK_MONOTONIC in nanoseconds, an integer, from the harness (for
timing runs).

Examples:
(let ((a (now-ns))) (<= a (now-ns)))
=> T"
  (ah-call "ah_now_ns" :uint64))

;;; Foreign layouts (harness.odin Def_Info, engine/abi Param_Desc).

(cffi:defcstruct param-desc            ; synth ABI v3: 48 bytes
  (name :pointer)
  (default-value :double)
  (min :double)
  (max :double)
  (kind :uint32)
  (max-length :int64))

(defparameter *param-kinds* #(:f64 :int :bool :enum :array)
  "Param_Desc.kind (abi.PARAM_*) as keywords, by value.")

(cffi:defcstruct def-info
  (name :pointer)
  (num-params :int32)
  (num-in :int32)
  (num-out :int32)
  (latency :int64)
  (params :pointer))

;;; Libraries

(defstruct (synthdef-info (:constructor make-synthdef-info (name params num-in num-out latency)))
  "One synthdef of a harness library, an element of LIBRARY-DEFS. NAME is the
descriptor name (for compiler-built libraries the hex content hash); PARAMS
is a list of (name default min max kind max-length) (see
SYNTHDEF-INFO-PARAMS); NUM-IN and NUM-OUT are its audio input and output
channels and LATENCY its latency in samples. Read
them with SYNTHDEF-INFO-NAME, -PARAMS, -NUM-IN, -NUM-OUT and -LATENCY.

Examples:
(nami:defsynth doc-tone ((freq 440) (amp 1/4)) (out 0 (* amp (sin-osc freq))))
(let ((lib (open-synthdef-library (nami:build-synthdef 'doc-tone :block-size 64)
                                  :block-size 64)))
  (unwind-protect (typep (aref (library-defs lib) 0) 'synthdef-info)
    (close-synthdef-library lib)))
=> T"
  (name "" :type string :read-only t)
  (params '() :type list :read-only t)
  (num-in 0 :type fixnum :read-only t)
  (num-out 0 :type fixnum :read-only t)
  (latency 0 :type integer :read-only t))

(setf (documentation 'synthdef-info-name 'function)
      "Returns the descriptor name of the SYNTHDEF-INFO INFO, a string: for a
compiler-built library, the synthdef's hash.

Examples:
(nami:defsynth doc-tone ((freq 440) (amp 1/4)) (out 0 (* amp (sin-osc freq))))
(let ((lib (open-synthdef-library (nami:build-synthdef 'doc-tone :block-size 64)
                                  :block-size 64)))
  (unwind-protect (string= (synthdef-info-name (aref (library-defs lib) 0))
                     (nami:synthdef-hash 'doc-tone 64))
    (close-synthdef-library lib)))
=> T"
      (documentation 'synthdef-info-params 'function)
      "Returns the parameters of the SYNTHDEF-INFO INFO, a list of (name
default min max kind max-length), from the library's Param_Desc entries:
NAME a string, DEFAULT, MIN and MAX double-floats (MIN and MAX infinite for
a parameter without a range), KIND :f64, :int, :bool, :enum or :array (an
integer for a kind this harness does not know) and MAX-LENGTH an integer, 0
but for an array.

Examples:
(nami:defsynth doc-tone ((freq 440) (amp 1/4)) (out 0 (* amp (sin-osc freq))))
(let ((lib (open-synthdef-library (nami:build-synthdef 'doc-tone :block-size 64)
                                  :block-size 64)))
  (unwind-protect (mapcar (lambda (p) (subseq p 0 2))
                     (synthdef-info-params (aref (library-defs lib) 0)))
    (close-synthdef-library lib)))
=> ((\"freq\" 440.0d0) (\"amp\" 0.25d0))"
      (documentation 'synthdef-info-num-in 'function)
      "Returns the number of audio input channels of the SYNTHDEF-INFO INFO.

Examples:
(nami:defsynth doc-tone ((freq 440) (amp 1/4)) (out 0 (* amp (sin-osc freq))))
(let ((lib (open-synthdef-library (nami:build-synthdef 'doc-tone :block-size 64)
                                  :block-size 64)))
  (unwind-protect (synthdef-info-num-in (aref (library-defs lib) 0))
    (close-synthdef-library lib)))
=> 0"
      (documentation 'synthdef-info-num-out 'function)
      "Returns the number of output channels of the SYNTHDEF-INFO INFO.

Examples:
(nami:defsynth doc-tone ((freq 440) (amp 1/4)) (out 0 (* amp (sin-osc freq))))
(let ((lib (open-synthdef-library (nami:build-synthdef 'doc-tone :block-size 64)
                                  :block-size 64)))
  (unwind-protect (synthdef-info-num-out (aref (library-defs lib) 0))
    (close-synthdef-library lib)))
=> 1"
      (documentation 'synthdef-info-latency 'function)
      "Returns the latency of the SYNTHDEF-INFO INFO, in samples.

Examples:
(nami:defsynth doc-tone ((freq 440) (amp 1/4)) (out 0 (* amp (sin-osc freq))))
(let ((lib (open-synthdef-library (nami:build-synthdef 'doc-tone :block-size 64)
                                  :block-size 64)))
  (unwind-protect (synthdef-info-latency (aref (library-defs lib) 0))
    (close-synthdef-library lib)))
=> 0")

(defclass harness-library ()
  ((pointer :initarg :pointer :accessor library-pointer)
   (path :initarg :path :reader library-path)
   (sample-rate :initarg :sample-rate :reader library-sample-rate)
   (block-size :initarg :block-size :reader library-block-size
               :documentation "The block size the library was built for, as given to OPEN-SYNTHDEF-LIBRARY.")
   (defs :initarg :defs :reader library-defs
         :documentation "A vector of SYNTHDEF-INFO, in descriptor order.")
   (default-def :initarg :default-def :reader library-default-def
                :documentation "The index of the synthdef run when no :DEF is given, or NIL: none is."))
  (:documentation "A synthdef library opened in the harness by OPEN-SYNTHDEF-LIBRARY.
LIBRARY-SAMPLE-RATE, LIBRARY-BLOCK-SIZE and LIBRARY-DEFS read how it was
opened and its synthdefs. Close it with CLOSE-SYNTHDEF-LIBRARY.

Examples:
(nami:defsynth doc-tone ((freq 440) (amp 1/4)) (out 0 (* amp (sin-osc freq))))
(let ((lib (open-synthdef-library (nami:build-synthdef 'doc-tone :block-size 64)
                                  :block-size 64)))
  (unwind-protect (typep lib 'harness-library)
    (close-synthdef-library lib)))
=> T"))

(setf (documentation 'library-sample-rate 'function)
      "Returns the sample rate LIB was opened at, as given to
OPEN-SYNTHDEF-LIBRARY.

Examples:
(nami:defsynth doc-tone ((freq 440) (amp 1/4)) (out 0 (* amp (sin-osc freq))))
(let ((lib (open-synthdef-library (nami:build-synthdef 'doc-tone :block-size 64)
                                  :block-size 64)))
  (unwind-protect (library-sample-rate lib)
    (close-synthdef-library lib)))
=> 48000"
      (documentation 'library-block-size 'function)
      "Returns the block size LIB was built for, as given to
OPEN-SYNTHDEF-LIBRARY.

Examples:
(nami:defsynth doc-tone ((freq 440) (amp 1/4)) (out 0 (* amp (sin-osc freq))))
(let ((lib (open-synthdef-library (nami:build-synthdef 'doc-tone :block-size 64)
                                  :block-size 64)))
  (unwind-protect (library-block-size lib)
    (close-synthdef-library lib)))
=> 64"
      (documentation 'library-defs 'function)
      "Returns the synthdefs of LIB, a vector of SYNTHDEF-INFO in descriptor
order; DEF arguments index it.

Examples:
(nami:defsynth doc-tone ((freq 440) (amp 1/4)) (out 0 (* amp (sin-osc freq))))
(let ((lib (open-synthdef-library (nami:build-synthdef 'doc-tone :block-size 64)
                                  :block-size 64)))
  (unwind-protect (length (library-defs lib))
    (close-synthdef-library lib)))
=> 1")

(defmethod print-object ((lib harness-library) stream)
  (print-unreadable-object (lib stream :type t)
    (format stream "~A ~D Hz, block ~D~:[ (closed)~;~]"
            (file-namestring (library-path lib)) (library-sample-rate lib)
            (library-block-size lib) (library-pointer lib))))

(defun read-def-info (pointer i)
  (cffi:with-foreign-object (info '(:struct def-info))
    (check-status (ah-call "ah_def_info" :pointer pointer :int32 i :pointer info :int32) "ah_def_info")
    (cffi:with-foreign-slots ((name num-params num-in num-out latency params) info (:struct def-info))
      (make-synthdef-info
       (cffi:foreign-string-to-lisp name)
       (loop for k below num-params
             collect (let ((p (cffi:mem-aptr params '(:struct param-desc) k)))
                       (cffi:with-foreign-slots ((name default-value min max kind max-length)
                                                 p (:struct param-desc))
                         (list (cffi:foreign-string-to-lisp name) default-value min max
                               (if (< kind (length *param-kinds*)) (aref *param-kinds* kind) kind)
                               max-length))))
       num-in num-out latency))))

(defun choose-default-def (defs hash path)
  "The index in DEFS (a vector of SYNTHDEF-INFO) of the synthdef named HASH;
without HASH, 0 for a library of one, else NIL. PATH names it in errors."
  (cond (hash (or (position hash defs :key #'synthdef-info-name :test #'string=)
                  (harness-error "open-synthdef-library: ~A holds no synthdef of hash ~A." path hash)))
        ((= 1 (length defs)) 0)))

(defun open-synthdef-library (path &key (sample-rate 48000) block-size hash name)
  "Opens the synthdef library at PATH in the harness: every synthdef's
shared data is built and `load` called at SAMPLE-RATE. BLOCK-SIZE, required,
is the block size the library was built for (BUILD-SYNTHDEF's :BLOCK-SIZE), a
power of two: `load` is given it in Load_Env.block_size, it is recorded, and
RUN-SYNTHDEF refuses any other. HASH, a synthdef's content hash
(BUILD-SYNTHDEF's second value), chooses the synthdef that runs when no :DEF
is given: a library built in a batch (BUILD-SYNTHDEFS) holds several, and
without HASH running it needs :DEF. Once the library is open, warns
(NAMI:DEFAULT-CLAMPED), for that synthdef or without HASH for each, of a declared
default that SAMPLE-RATE clamps, if the synthdef was built or hashed in this Lisp.
Synthdefs with the same body share a hash: NAME, a symbol, says which one is meant.
Without it, or with a name that has no synthdef under the hash (which is no error),
the hash alone tells: the warning names the one synthdef that was hashed as it, or,
when several were, names none and is only of defaults that all of them declare.
Returns a HARNESS-LIBRARY. Signals HARNESS-ERROR for a missing or invalid
BLOCK-SIZE or SAMPLE-RATE, a library the harness cannot open, one without a
synthdef of HASH, or one holding a synthdef, chosen or not, with a stability check
(LOAD-CHECK, see NAMI:DEFSYNTH) that fails at SAMPLE-RATE: the error then has that
synthdef's hash and the check's message.

Examples:
(nami:defsynth doc-tone ((freq 440) (amp 1/4)) (out 0 (* amp (sin-osc freq))))
(let ((lib (open-synthdef-library (nami:build-synthdef 'doc-tone :block-size 64)
                                  :block-size 64)))
  (unwind-protect (library-sample-rate lib)
    (close-synthdef-library lib)))
=> 48000
(nami:defsynth doc-quiet () (out 0 1/8))
(destructuring-bind (tone (library hash))
    (nami:build-synthdefs '(doc-tone doc-quiet) :block-size 64)
  (declare (ignore tone))
  (let ((lib (open-synthdef-library library :block-size 64 :hash hash)))
    (unwind-protect (run-synthdef lib :frames 2)
      (close-synthdef-library lib))))
=> (#(0.125d0 0.125d0))"
  (unless (and (typep block-size '(integer 1 #.(1- (expt 2 31))))
               (zerop (logand block-size (1- block-size))))
    (harness-error "open-synthdef-library: :block-size is required, a power of two (the block size ~A was built for), got ~S."
                   path block-size))
  (unless (and (realp sample-rate) (plusp sample-rate))
    (harness-error "open-synthdef-library: sample rate ~S is not a positive number." sample-rate))
  (let* ((native (uiop:native-namestring (merge-pathnames path)))
         ;; ah_open runs `load` with floating-point traps masked (as every
         ;; harness call that runs synthdef code does, restoring Lisp's traps
         ;; on return), as in the engine: an init value such as 1 / 0 is +inf.
         (pointer (ah-call "ah_open" :string native :double (coerce sample-rate 'double-float)
                                     :int32 block-size :pointer)))
    (when (cffi:null-pointer-p pointer)
      (harness-error "open-synthdef-library: ~A" (last-error)))
    (let ((opened nil))
      (unwind-protect
           (let* ((defs (coerce (loop for i below (ah-call "ah_num_defs" :pointer pointer :int32)
                                      collect (read-def-info pointer i))
                                'vector))
                  (library (make-instance 'harness-library
                                          :pointer pointer :path native
                                          :sample-rate sample-rate :block-size block-size
                                          :defs defs :default-def (choose-default-def defs hash native))))
             ;; Last: only the warnings' handlers can still leave.
             (dolist (def-hash (if hash (list hash) (map 'list #'synthdef-info-name defs)))
               (multiple-value-bind (synthdef checks) (nami::default-checks-of def-hash name)
                 (nami::warn-clamped-defaults synthdef checks sample-rate)))
             (setf opened t)
             library)
        (unless opened
          (ah-call "ah_close" :pointer pointer :void))))))

(defun close-synthdef-library (lib)
  "Closes LIB and returns NIL. Safe to call more than once; LIB cannot be
run after.

Examples:
(nami:defsynth doc-tone ((freq 440) (amp 1/4)) (out 0 (* amp (sin-osc freq))))
(let ((lib (open-synthdef-library (nami:build-synthdef 'doc-tone :block-size 64)
                                  :block-size 64)))
  (list (close-synthdef-library lib) (close-synthdef-library lib)))
=> (NIL NIL)"
  (let ((p (library-pointer lib)))
    (when p
      (setf (library-pointer lib) nil)
      (ah-call "ah_close" :pointer p :void)))
  nil)

(defun library-load-block-size (lib)
  "Returns the Load_Env.block_size LIB's synthdefs were loaded with, read
back from the harness.

Examples:
(nami:defsynth doc-tone ((freq 440) (amp 1/4)) (out 0 (* amp (sin-osc freq))))
(let ((lib (open-synthdef-library (nami:build-synthdef 'doc-tone :block-size 64)
                                  :block-size 64)))
  (unwind-protect (library-load-block-size lib)
    (close-synthdef-library lib)))
=> 64"
  (ah-call "ah_block_size" :pointer (live-pointer lib) :int32))

;;; Running

(defun live-pointer (lib)
  (or (library-pointer lib)
      (harness-error "~A is closed." lib)))

(defun param-index (info param)
  "The index of PARAM (a keyword or symbol matched by name case-insensitively,
a string, or an index) in the synthdef INFO."
  (let ((params (synthdef-info-params info)))
    (or (etypecase param
          ((integer 0) (and (< param (length params)) param))
          ((or symbol string)
           (position (string param) params :key #'first :test #'string-equal)))
        (harness-error "Unknown parameter ~S; the synthdef has ~:[none~;~:*~{~(~A~)~^, ~}~]."
                       param (mapcar #'first params)))))

(defun reals->double-vector (x)
  "X, a vector or list of reals, as a (simple-array double-float (*)): X
itself when it already is one, otherwise a fresh vector of each element
converted to double-float. Signals an error when X is not a sequence of
reals or an element does not fit in a double-float."
  (if (typep x '(simple-array double-float (*)))
      x
      (map '(simple-array double-float (*))
           (lambda (e)
             (if (realp e) (float e 1d0) (error "~S is not a real." e)))
           x)))

(defun double-vector (x what)
  (handler-case (reals->double-vector x)
    (error () (harness-error "~A: ~S is not a vector of reals." what x))))

(defun call-with-pinned (vectors fn)
  (if vectors
      (sb-sys:with-pinned-objects ((car vectors))
        (call-with-pinned (cdr vectors) fn))
      (funcall fn)))

(defun fill-pointer-array (array vectors)
  "Stores the data address of each (pinned) vector of VECTORS into the
foreign pointer ARRAY."
  (loop for v in vectors
        for i from 0
        do (setf (cffi:mem-aref array :pointer i) (sb-sys:vector-sap v))))

(defun arg-double (value param)
  "VALUE, a parameter value, as a double by the path PLAY uses
(NAMI::REAL-TO-DOUBLE): a single float becomes the double of its printed
decimal, so 0.707 gives 0.707d0."
  (unless (realp value)
    (harness-error "run-synthdef: ~S ~S is not a real." param value))
  (handler-case (nami::real-to-double value)
    (arithmetic-error ()
      (harness-error "run-synthdef: ~S ~S does not fit in a double-float." param value))))

(defun arg-doubles (value param)
  "VALUE, a parameter value, as a vector of doubles (see ARG-DOUBLE): a real
is one, a vector (an array parameter's elements) its elements."
  (if (and (vectorp value) (not (stringp value)))
      (map 'simple-vector (lambda (x) (arg-double x param)) value)
      (vector (arg-double value param))))

(defconstant +largest-single-below-one+ (- 1f0 single-float-negative-epsilon)
  "0.99999994f0: event fracs that round to 1.0 as single floats are clamped to it.")

(defun ftz-enabled-p ()
  "True if the calling thread flushes subnormal numbers to zero now (from the
harness). SBCL itself does not: RUN-SYNTHDEF sets the mode only inside its
harness calls.

Examples:
(ftz-enabled-p)
=> NIL"
  (eql 1 (ah-call "ah_ftz_enabled" :int32)))

(defun library-def-info (lib def what)
  (let ((defs (library-defs lib)))
    (cond ((and (integerp def) (< -1 def (length defs)))
           (aref defs def))
          ((null def)
           (harness-error "~A: the library holds ~D synthdefs: give :def, or open it with :hash."
                          what (length defs)))
          (t (harness-error "~A: no synthdef ~S (the library has ~D)." what def (length defs))))))

(defun library-default-info (lib)
  "The SYNTHDEF-INFO of the synthdef LIB runs when no :DEF is given."
  (library-def-info lib (library-default-def lib) "library-default-info"))

(defun parse-start-args (info args start-offset what)
  "ARGS (a plist) as a list of (index . doubles), DOUBLES a vector (one value,
or an array parameter's elements), and START-OFFSET as (values arg-list
offset frac)."
  (let ((arg-list (loop for (k v) on args by #'cddr
                        collect (cons (param-index info k) (arg-doubles v k)))))
    (multiple-value-bind (offset frac) (floor start-offset)
      (unless (typep offset '(integer 0 #.(1- (expt 2 31))))
        (harness-error "~A: start offset ~S out of range." what start-offset))
      (values arg-list offset frac))))

(defun parse-run (lib info frames inputs events block-size what)
  "Checks a run of FRAMES frames; returns (values in-vectors event-list),
event-list sorted, each (pos index doubles single-frac), DOUBLES a vector
(one value, or an array parameter's elements). WHAT names the caller in
errors."
  (unless (eql block-size (library-block-size lib))
    (harness-error "~A: ~A was built for block size ~D, not ~D." what
                   (file-namestring (library-path lib)) (library-block-size lib) block-size))
  (unless (typep frames '(integer 0 #.(1- (expt 2 31))))
    (harness-error "~A: :frames must be a non-negative integer below 2^31, got ~S." what frames))
  (let ((num-in (synthdef-info-num-in info)))
    (values
     (when inputs
       (unless (= (length inputs) num-in)
         (harness-error "~A: ~D inputs given, the synthdef has ~D." what
                        (length inputs) num-in))
       (loop for x in inputs
             for v = (double-vector x (format nil "~A input" what))
             do (when (< (length v) frames)
                  (harness-error "~A: an input has ~D frames, need ~D." what
                                 (length v) frames))
             collect v))
     (stable-sort
      (mapcar (lambda (e)
                (destructuring-bind (pos param value &optional (frac 0)) e
                  (unless (typep pos '(integer 0))
                    (harness-error "~A: event ~S: position must be a non-negative integer." what e))
                  (unless (< pos frames)
                    (harness-error "~A: event ~S: position ~D is not below :frames ~D." what
                                   e pos frames))
                  (unless (and (realp frac) (<= 0 frac) (< frac 1))
                    (harness-error "~A: event ~S: frac must be a real in [0, 1)." what e))
                  (list pos (param-index info param)
                        (arg-doubles value param)
                        (min (coerce frac 'single-float) +largest-single-below-one+))))
              events)
      #'< :key #'first))))

;;; Instances. RUN-SYNTHDEF makes one per call; these give the steps one by
;;; one, for tests of the three init phases and of reuse.

(defstruct (synthdef-instance (:constructor %make-synthdef-instance (pointer lib info)))
  "An instance in the harness (ah_new), made by NEW-SYNTHDEF-INSTANCE:
prepared, not yet started. Start it with START-SYNTHDEF-INSTANCE, run it
with RENDER-SYNTHDEF-INSTANCE and free it with FREE-SYNTHDEF-INSTANCE (or
use WITH-SYNTHDEF-INSTANCE).

Examples:
(nami:defsynth doc-tone ((freq 440) (amp 1/4)) (out 0 (* amp (sin-osc freq))))
(let ((lib (open-synthdef-library (nami:build-synthdef 'doc-tone :block-size 64)
                                  :block-size 64)))
  (unwind-protect (with-synthdef-instance (inst lib)
                    (typep inst 'synthdef-instance))
    (close-synthdef-library lib)))
=> T"
  pointer lib info)

(defun live-instance-pointer (inst)
  (or (synthdef-instance-pointer inst)
      (harness-error "~A is freed." inst)))

(defun new-synthdef-instance (lib &key (def (library-default-def lib)) (ftz t))
  "A new instance of synthdef DEF of LIB (an index; default: the one
OPEN-SYNTHDEF-LIBRARY's :HASH chose, or the only one): zeroed state, then
`prepare`.
FTZ is RUN-SYNTHDEF's, for its later START- and RENDER-SYNTHDEF-INSTANCE.
Returns a SYNTHDEF-INSTANCE; free it with FREE-SYNTHDEF-INSTANCE.

Examples:
(nami:defsynth doc-tone ((freq 440) (amp 1/4)) (out 0 (* amp (sin-osc freq))))
(let ((lib (open-synthdef-library (nami:build-synthdef 'doc-tone :block-size 64)
                                  :block-size 64)))
  (unwind-protect (let ((inst (new-synthdef-instance lib)))
                    (prog1 (state-equals-image-p inst)
                      (free-synthdef-instance inst)))
    (close-synthdef-library lib)))
=> T"
  (let* ((info (library-def-info lib def "new-synthdef-instance"))
         (pointer (ah-call "ah_new" :pointer (live-pointer lib) :int32 def :pointer)))
    (when (cffi:null-pointer-p pointer)
      (harness-error "ah_new: ~A" (last-error)))
    (let ((inst (%make-synthdef-instance pointer lib info)))
      (handler-bind ((error (lambda (e) (declare (ignore e)) (free-synthdef-instance inst))))
        (check-status (ah-call "ah_set_ftz" :pointer pointer :int32 (if ftz 1 0) :int32) "ah_set_ftz"))
      inst)))

(defun free-synthdef-instance (inst)
  "Frees INST and returns NIL. Safe to call more than once.

Examples:
(nami:defsynth doc-tone ((freq 440) (amp 1/4)) (out 0 (* amp (sin-osc freq))))
(let ((lib (open-synthdef-library (nami:build-synthdef 'doc-tone :block-size 64)
                                  :block-size 64)))
  (unwind-protect (let ((inst (new-synthdef-instance lib)))
                    (list (free-synthdef-instance inst) (free-synthdef-instance inst)))
    (close-synthdef-library lib)))
=> (NIL NIL)"
  (let ((p (synthdef-instance-pointer inst)))
    (when p
      (setf (synthdef-instance-pointer inst) nil)
      (ah-call "ah_free" :pointer p :void)))
  nil)

(defmacro with-synthdef-instance ((var lib &rest keys) &body body)
  "Runs BODY with VAR a NEW-SYNTHDEF-INSTANCE of LIB (KEYS are its keys),
freed after, and returns BODY's values.

Examples:
(nami:defsynth doc-tone ((freq 440) (amp 1/4)) (out 0 (* amp (sin-osc freq))))
(let ((lib (open-synthdef-library (nami:build-synthdef 'doc-tone :block-size 64)
                                  :block-size 64)))
  (unwind-protect (with-synthdef-instance (inst lib)
                    (start-synthdef-instance inst :args '(:freq 12000))
                    (render-synthdef-instance inst :frames 2))
    (close-synthdef-library lib)))
=> (#(0.0d0 0.25d0))"
  `(let ((,var (new-synthdef-instance ,lib ,@keys)))
     (unwind-protect (progn ,@body)
       (free-synthdef-instance ,var))))

(defun %start-instance (inst arg-list offset frac &optional (seed 0) (sample-time 0))
  (check-status (ah-call "ah_set_time" :pointer (live-instance-pointer inst) :int64 sample-time :int32)
                "run-synthdef: ah_set_time")
  (let ((nargs (length arg-list))
        (nvals (reduce #'+ arg-list :key (lambda (a) (length (cdr a))))))
    (cffi:with-foreign-objects ((idx :uint16 (max nargs 1)) (counts :uint16 (max nargs 1))
                                (vals :double (max nvals 1)))
      ;; Argument k has counts[k] values, back to back in vals.
      (loop with at = 0
            for (i . vs) in arg-list
            for k from 0
            do (setf (cffi:mem-aref idx :uint16 k) i
                     (cffi:mem-aref counts :uint16 k) (length vs))
               (loop for v across vs
                     do (setf (cffi:mem-aref vals :double at) v)
                        (incf at)))
      ;; As in the engine, the synthdef's code runs with floating-point
      ;; traps masked: NaN or infinity in its inputs propagates as values
      ;; instead of trapping. SBCL enables the :invalid, :overflow and
      ;; :divide-by-zero traps, and they apply to foreign code too, so
      ;; ah_start masks them itself and restores Lisp's on return.
      (check-status (ah-call "ah_start" :pointer (live-instance-pointer inst)
                             :int32 offset :double (coerce frac 'double-float)
                             :int32 nargs :pointer idx :pointer counts :pointer vals
                             :uint64 seed :int32)
                    "run-synthdef: ah_start"))))

(defun %render-instance (inst frames block-size in-vectors event-list &optional block-ns)
  "Runs INST (started) for FRAMES frames; (values out-vectors elapsed-ns).
With BLOCK-NS, a (simple-array (unsigned-byte 64) (*)) of at least
ceiling(FRAMES / BLOCK-SIZE) elements, runs by ah_run_timed, which stores the
wall time of each block's `process` call in it."
  (let* ((num-in (synthdef-info-num-in (synthdef-instance-info inst)))
         (num-out (synthdef-info-num-out (synthdef-instance-info inst)))
         (pointer (live-instance-pointer inst))
         (out-vectors (loop repeat num-out
                            collect (make-array frames :element-type 'double-float :initial-element 0d0)))
         (nevents (length event-list))
         (nvals (reduce #'+ event-list :key (lambda (e) (length (third e)))))
         (elapsed nil))
    (when block-ns
      (unless (and (typep block-ns '(simple-array (unsigned-byte 64) (*)))
                   (>= (length block-ns) (ceiling frames block-size)))
        (harness-error "run-synthdef: block-ns must be a (simple-array (unsigned-byte 64) (*)) of at least ~D elements."
                       (ceiling frames block-size))))
    (cffi:with-foreign-objects ((ev-pos :int64 (max nevents 1)) (ev-param :uint16 (max nevents 1))
                                (ev-count :uint16 (max nevents 1))
                                (ev-val :double (max nvals 1)) (ev-frac :float (max nevents 1))
                                (in-ptrs :pointer (max num-in 1)) (out-ptrs :pointer (max num-out 1)))
      ;; Event k has ev-count[k] values, back to back in ev-val.
      (loop with at = 0
            for (pos param values fr) in event-list
            for k from 0
            do (setf (cffi:mem-aref ev-pos :int64 k) pos
                     (cffi:mem-aref ev-param :uint16 k) param
                     (cffi:mem-aref ev-count :uint16 k) (length values)
                     (cffi:mem-aref ev-frac :float k) fr)
               (loop for v across values
                     do (setf (cffi:mem-aref ev-val :double at) v)
                        (incf at)))
      (call-with-pinned
       (append in-vectors out-vectors)
       (lambda ()
         (fill-pointer-array in-ptrs in-vectors)
         (fill-pointer-array out-ptrs out-vectors)
         (let* ((clock (gethash "ah_now_ns" *harness-symbols*))
                (inputs (if in-vectors in-ptrs (cffi:null-pointer)))
                (t0 (cffi:foreign-funcall-pointer clock () :uint64))
                (status (if block-ns
                            (sb-sys:with-pinned-objects (block-ns)
                              (cffi:foreign-funcall-pointer
                               (gethash "ah_run_timed" *harness-symbols*) ()
                               :pointer pointer :int64 frames :int32 block-size
                               :pointer inputs :pointer out-ptrs
                               :int32 nevents :pointer ev-pos :pointer ev-param
                               :pointer ev-count :pointer ev-val :pointer ev-frac
                               :pointer (sb-sys:vector-sap block-ns) :int32))
                            (cffi:foreign-funcall-pointer
                             (gethash "ah_run" *harness-symbols*) ()
                             :pointer pointer :int64 frames :int32 block-size
                             :pointer inputs :pointer out-ptrs
                             :int32 nevents :pointer ev-pos :pointer ev-param
                             :pointer ev-count :pointer ev-val :pointer ev-frac :int32)))
                (t1 (cffi:foreign-funcall-pointer clock () :uint64)))
           (setf elapsed (- t1 t0))
           (check-status status "run-synthdef: ah_run")))))
    (values out-vectors elapsed)))

(defun %render-instance-grouped (inst frames block-size group-blocks in-vectors in-offset)
  "Runs INST (started and running: its start offset reached) for FRAMES more
frames, a whole number of groups of GROUP-BLOCKS blocks, with no events, by
ah_run_grouped; input channel C reads IN-VECTORS's Cth from frame IN-OFFSET.
Returns (values out-vectors group-ns elapsed-ns): the outputs, each group's
time (one clock read before its first `process` call and one after its last)
and the wall time of the call."
  (let* ((num-in (synthdef-info-num-in (synthdef-instance-info inst)))
         (num-out (synthdef-info-num-out (synthdef-instance-info inst)))
         (pointer (live-instance-pointer inst))
         (group-frames (* group-blocks block-size))
         (out-vectors (loop repeat num-out
                            collect (make-array frames :element-type 'double-float :initial-element 0d0)))
         (group-ns (make-array (floor frames (max group-frames 1)) :element-type '(unsigned-byte 64)
                                                                   :initial-element 0))
         (elapsed nil))
    (unless (and (typep group-blocks '(integer 1)) (zerop (mod frames group-frames)))
      (harness-error "run grouped: ~D frames is not a whole number of ~D-block groups." frames group-blocks))
    (when in-vectors
      (unless (= (length in-vectors) num-in)
        (harness-error "run grouped: ~D inputs given, the synthdef has ~D." (length in-vectors) num-in))
      (dolist (v in-vectors)
        (unless (and (typep v '(simple-array double-float (*))) (<= (+ in-offset frames) (length v)))
          (harness-error "run grouped: an input is shorter than ~D frames." (+ in-offset frames)))))
    (cffi:with-foreign-objects ((in-ptrs :pointer (max num-in 1)) (out-ptrs :pointer (max num-out 1)))
      (call-with-pinned
       (append in-vectors out-vectors (list group-ns))
       (lambda ()
         (loop for v in in-vectors
               for i from 0
               do (setf (cffi:mem-aref in-ptrs :pointer i)
                        (sb-sys:sap+ (sb-sys:vector-sap v) (* 8 in-offset))))
         (fill-pointer-array out-ptrs out-vectors)
         (let* ((clock (gethash "ah_now_ns" *harness-symbols*))
                (t0 (cffi:foreign-funcall-pointer clock () :uint64))
                (status (cffi:foreign-funcall-pointer
                         (gethash "ah_run_grouped" *harness-symbols*) ()
                         :pointer pointer :int64 frames :int32 block-size :int32 group-blocks
                         :pointer (if in-vectors in-ptrs (cffi:null-pointer))
                         :pointer out-ptrs :pointer (sb-sys:vector-sap group-ns) :int32))
                (t1 (cffi:foreign-funcall-pointer clock () :uint64)))
           (setf elapsed (- t1 t0))
           (check-status status "run grouped: ah_run_grouped")))))
    (values out-vectors group-ns elapsed)))

(defun check-sample-time (sample-time)
  "Signals a TYPE-ERROR unless SAMPLE-TIME is one ah_set_time takes: up to 2^62,
so that no render reaches 2^63, where the engine's counter would wrap."
  (check-type sample-time (integer 0 #.(expt 2 62)) "an integer from 0 to 2^62"))

(defun start-synthdef-instance (inst &key args (start-offset 0) (seed 0) (sample-time 0))
  "Runs `start` on INST with ARGS, START-OFFSET, SEED and SAMPLE-TIME, as
RUN-SYNTHDEF's, and returns INST. SAMPLE-TIME is the engine's sample counter at
the first frame INST renders, an integer from 0 to 2^62 (default 0; anything else
is a TYPE-ERROR); later calls of RENDER-SYNTHDEF-INSTANCE count on from there.

Examples:
(nami:defsynth doc-tone ((freq 440) (amp 1/4)) (out 0 (* amp (sin-osc freq))))
(let ((lib (open-synthdef-library (nami:build-synthdef 'doc-tone :block-size 64)
                                  :block-size 64)))
  (unwind-protect (with-synthdef-instance (inst lib)
                    (eq inst (start-synthdef-instance inst :args '(:amp 1))))
    (close-synthdef-library lib)))
=> T
(nami:defsynth doc-clock () (out 0 (sample-time)))
(let ((lib (open-synthdef-library (nami:build-synthdef 'doc-clock :block-size 64)
                                  :block-size 64)))
  (unwind-protect (with-synthdef-instance (inst lib)
                    (start-synthdef-instance inst :sample-time 1000)
                    (list (render-synthdef-instance inst :frames 2)
                          (render-synthdef-instance inst :frames 2)))
    (close-synthdef-library lib)))
=> ((#(1000.0d0 1001.0d0)) (#(1002.0d0 1003.0d0)))"
  (check-type seed (unsigned-byte 64))
  (check-sample-time sample-time)
  (multiple-value-bind (arg-list offset frac)
      (parse-start-args (synthdef-instance-info inst) args start-offset "start-synthdef-instance")
    (%start-instance inst arg-list offset frac seed sample-time))
  inst)

(defun render-synthdef-instance (inst &key frames inputs events
                                        (block-size (library-block-size (synthdef-instance-lib inst))))
  "Runs the started INST for FRAMES more frames, with INPUTS and EVENTS as
RUN-SYNTHDEF's (event positions from the start of this call); returns the
outputs and the wall time as RUN-SYNTHDEF does. Successive calls continue
where the last stopped.

Examples:
(nami:defsynth doc-tone ((freq 440) (amp 1/4)) (out 0 (* amp (sin-osc freq))))
(let ((lib (open-synthdef-library (nami:build-synthdef 'doc-tone :block-size 64)
                                  :block-size 64)))
  (unwind-protect (with-synthdef-instance (inst lib)
                    (start-synthdef-instance inst :args '(:freq 12000))
                    (list (render-synthdef-instance inst :frames 2)
                          (render-synthdef-instance inst :frames 2)))
    (close-synthdef-library lib)))
=> ((#(0.0d0 0.25d0)) (#(3.061616997868383d-17 -0.25d0)))"
  (multiple-value-bind (in-vectors event-list)
      (parse-run (synthdef-instance-lib inst) (synthdef-instance-info inst)
                 frames inputs events block-size "render-synthdef-instance")
    (%render-instance inst frames block-size in-vectors event-list)))

(defun reset-synthdef-instance (inst)
  "Test-only: runs `reset` on INST (restoring its initial state image; with
flush-to-zero, as `prepare`) and
returns it to its state after NEW-SYNTHDEF-INSTANCE, ready to be started
again. Returns INST.

Examples:
(nami:defsynth doc-tone ((freq 440) (amp 1/4)) (out 0 (* amp (sin-osc freq))))
(let ((lib (open-synthdef-library (nami:build-synthdef 'doc-tone :block-size 64)
                                  :block-size 64)))
  (unwind-protect (with-synthdef-instance (inst lib)
                    (start-synthdef-instance inst)
                    (render-synthdef-instance inst :frames 8)
                    (reset-synthdef-instance inst)
                    (state-equals-image-p inst))
    (close-synthdef-library lib)))
=> T"
  (check-status (ah-call "ah_reset" :pointer (live-instance-pointer inst) :int32) "ah_reset")
  inst)

(defun state-equals-image-p (inst)
  "Test-only: true when INST's state is its synthdef's initial state: its
bytes equal the initial state image (compiler-built synthdefs keep it at the
start of Shared), and every sample of its delay lines, which follow the state
and are not in the image, is 0.

Examples:
(nami:defsynth doc-tone ((freq 440) (amp 1/4)) (out 0 (* amp (sin-osc freq))))
(let ((lib (open-synthdef-library (nami:build-synthdef 'doc-tone :block-size 64)
                                  :block-size 64)))
  (unwind-protect (with-synthdef-instance (inst lib)
                    (start-synthdef-instance inst)
                    (render-synthdef-instance inst :frames 8)
                    (state-equals-image-p inst))
    (close-synthdef-library lib)))
=> NIL"
  (= 1 (check-status (ah-call "ah_state_equals_image" :pointer (live-instance-pointer inst) :int32)
                     "ah_state_equals_image")))

(defvar *sample-rate* 48000
  "The sample rate measurements of ugens run at unless given :SAMPLE-RATE,
and RUN-SYNTHDEF opens a synthdef given by name at. DEFTEST-UGEN binds it
to 48000.

Examples:
(let ((*sample-rate* 96000))
  (response-sample-rate (measure-response '(onepole :freq 1000) :n 64)))
=> 96000.0d0")

(defvar *block-size* 64
  "The block size test wrappers of ugens are built and run at by
measurements, and RUN-SYNTHDEF builds a synthdef given by name for.
DEFTEST-UGEN binds it to 64.

Examples:
(let ((*block-size* 128))
  (getf (measure-cost '(onepole :freq 1000)) :blocks))
=> 3734")

(defun run-synthdef (lib &rest keys &key def frames inputs args events (start-offset 0)
                                        (block-size nil block-size-p) (ftz t) (seed 0)
                                        (sample-time 0)
                                        (simd t simd-p) (sample-rate *sample-rate* sample-rate-p))
  "Runs synthdef DEF of LIB (an index; default: the one
OPEN-SYNTHDEF-LIBRARY's :HASH chose, or the only one) for FRAMES frames and returns its
outputs: a list of (simple-array double-float (FRAMES)), one per output
channel; the second value is the wall time of `ah_run` in nanoseconds (by
`ah_now_ns`). A new instance is made, prepared and started for each call.

LIB is a HARNESS-LIBRARY, or the name of a synthdef (a symbol): that one is
built with BUILD-SYNTHDEF's :SIMD SIMD (default T: SIMD code; NIL: every
channel scalar code) for BLOCK-SIZE (default *BLOCK-SIZE*, 64), opened at
SAMPLE-RATE (default *SAMPLE-RATE*, 48000), run and closed, so SIMD or scalar code is chosen per run.
With a library they are the library's: SIMD and SAMPLE-RATE are then
refused (HARNESS-ERROR), as they were chosen when it was built and opened.

INPUTS is a list of vectors, one per input channel, at least FRAMES long
(NIL: silence). ARGS is a plist of parameter names (keywords) and values,
passed to `start` (a single float as the double of its decimal, as PLAY
converts it: :q 0.707 gives 0.707d0; a vector for an array parameter, its
elements). EVENTS is a list of (position param value [frac]), VALUE as in
ARGS, position
in samples from the start of the run, below FRAMES (an event at or after
FRAMES signals HARNESS-ERROR), param a keyword, frac a real in [0, 1) (one that
rounds up to 1.0 as a single float is taken as the largest single below 1). START-OFFSET (a real;
its fractional part becomes the start frac) is when the instance starts: its
output is zero before. BLOCK-SIZE must be the one the library was built for;
any other signals HARNESS-ERROR before any foreign call.

SEED, an (unsigned-byte 64) (default 0; anything else is a TYPE-ERROR), is
the node's random seed, as PLAY's :SEED: random call K of the synthdef
draws the numbers of (WHITE-NOISE n :SEED (+ SEED K)).

SAMPLE-TIME, an integer from 0 to 2^62 (default 0; anything else is a
TYPE-ERROR), is the engine's sample counter at the first frame, what
(SAMPLE-TIME) reads there; START-OFFSET counts from it, so :SAMPLE-TIME 1000
:START-OFFSET 1/4 starts the node at sample 1000.25.

FTZ (default T) runs the synthdef with flush-to-zero, as the engine does
(arm64 FPCR.FZ; x86-64 FTZ and DAZ): subnormal results and inputs are zero. The
harness sets the mode for the duration of ah_start and ah_run and restores the
caller's, so SBCL's own mode never changes. With FTZ NIL the harness forces
flush-to-zero off for those calls, whatever the caller's mode, so subnormal
values appear. (The synthdef's `load` and `prepare` always run flushing, as
the engine's do, so with FTZ NIL the block values no start argument changes
are still the ones `load` computed, flushing, into the initial state image.)

Examples:
(nami:defsynth doc-tone ((freq 440) (amp 1/4)) (out 0 (* amp (sin-osc freq))))
(run-synthdef 'doc-tone :frames 4 :args '(:freq 12000 :amp 1))
=> (#(0.0d0 1.0d0 1.2246467991473532d-16 -1.0d0))
(run-synthdef 'doc-tone :frames 4 :args '(:freq 12000) :start-offset 2)
=> (#(0.0d0 0.0d0 0.0d0 0.25d0))
(nami:defsynth doc-noise () (out 0 (white-noise)))
(equalp (run-synthdef 'doc-noise :frames 100 :seed 7) (list (white-noise 100 :seed 7)))
=> T
(nami:defsynth doc-since () (out 0 (list (sample-time) (node-elapsed :samples))))
(run-synthdef 'doc-since :frames 3 :sample-time 1000 :start-offset 1/4)
=> (#(1000.0d0 1001.0d0 1002.0d0) #(0.0d0 0.75d0 1.75d0))"
  (declare (ignore def frames inputs args events start-offset ftz))
  (check-type seed (unsigned-byte 64))
  (check-sample-time sample-time)
  (if (typep lib 'harness-library)
      (progn
        (when simd-p
          (harness-error "run-synthdef: :simd is chosen when a library is built; give a synthdef name to build it with :simd ~S."
                         simd))
        (when sample-rate-p
          (harness-error "run-synthdef: :sample-rate is chosen when a library is opened (~A)." lib))
        (apply #'%run-synthdef lib (remove-keys keys '(:simd :sample-rate))))
      (let* ((block-size (if block-size-p block-size *block-size*))
             (opened (progn
                       (unless (and lib (symbolp lib))
                         (harness-error "run-synthdef: ~S is not a harness library or a synthdef name." lib))
                       (multiple-value-bind (path hash)
                           (nami:build-synthdef lib :block-size block-size :simd simd)
                         (open-synthdef-library path :sample-rate sample-rate :block-size block-size
                                                     :hash hash :name lib)))))
        (unwind-protect
             (apply #'%run-synthdef opened (remove-keys keys '(:simd :sample-rate)))
          (close-synthdef-library opened)))))

(defun remove-keys (plist keys)
  "PLIST without the properties KEYS."
  (loop for (k v) on plist by #'cddr
        unless (member k keys) append (list k v)))

(defun %run-synthdef (lib &key (def (library-default-def lib)) frames inputs args events (start-offset 0)
                            (block-size (library-block-size lib)) (ftz t) (seed 0) (sample-time 0))
  "RUN-SYNTHDEF on the harness library LIB."
  (let ((info (library-def-info lib def "run-synthdef")))
    ;; Every check before any foreign call.
    (multiple-value-bind (in-vectors event-list)
        (parse-run lib info frames inputs events block-size "run-synthdef")
      (multiple-value-bind (arg-list offset frac) (parse-start-args info args start-offset "run-synthdef")
        (with-synthdef-instance (inst lib :def def :ftz ftz)
          (%start-instance inst arg-list offset frac seed sample-time)
          (%render-instance inst frames block-size in-vectors event-list))))))

;;; Analysis

(defun output-array (array n who name)
  "ARRAY, when it is a (simple-array double-float (N)), or a new one when it is
NIL. Anything else signals HARNESS-ERROR: the foreign code writes N doubles to it."
  (cond ((null array) (make-array n :element-type 'double-float :initial-element 0d0))
        ((not (typep array '(simple-array double-float (*))))
         (harness-error "~A: the output array ~A is a ~S, not a (simple-array double-float (~D))."
                        who name (type-of array) n))
        ((/= (length array) n)
         (harness-error "~A: the output array ~A has length ~D, not ~D." who name (length array) n))
        (t array)))

(defun fft-real (vector &optional re im)
  "The unnormalised forward FFT of the real VECTOR (length n a power of two,
2 to 2^24), by the engine's own FFT: (values re im), each a
(simple-array double-float (n/2+1)). VECTOR may hold any reals, which are
converted to double-float.

RE and IM, given together, are the arrays to write the result to and return,
two different (simple-array double-float (n/2+1)), so that many frames can be
transformed without new arrays; without them the arrays are new. Any other type
or length signals HARNESS-ERROR. A VECTOR that is not itself a (simple-array
double-float (*)) is still converted to a new one. IFFT-REAL is the inverse.

Examples:
(fft-real (coerce '(1d0 0d0 0d0 0d0) '(simple-array double-float (*))))
=> #(1.0d0 1.0d0 1.0d0)
(fft-real #(1 0 0 0))
=> #(1.0d0 1.0d0 1.0d0)
(nth-value 1 (fft-real (bin-sine 4 1)))
=> #(0.0d0 -2.0d0 0.0d0)
(let ((re (make-array 3 :element-type 'double-float))
      (im (make-array 3 :element-type 'double-float)))
  (fft-real #(1 0 0 0) re im)
  re)
=> #(1.0d0 1.0d0 1.0d0)"
  (let* ((x (double-vector vector "fft-real"))
         (n (length x))
         (bins (1+ (floor n 2))))
    (unless (and (>= n 2) (zerop (logand n (1- n))))
      (harness-error "fft-real: length ~D is not a power of two of at least 2." n))
    (when (if re (or (null im) (eq re im)) im)
      (harness-error "fft-real: give two different output arrays, RE and IM, or neither."))
    (let ((re (output-array re bins "fft-real" "RE"))
          (im (output-array im bins "fft-real" "IM")))
      (cffi:with-pointer-to-vector-data (px x)
        (cffi:with-pointer-to-vector-data (pre re)
          (cffi:with-pointer-to-vector-data (pim im)
            (check-status (ah-call "ah_fft_real" :int64 n :pointer px :pointer pre :pointer pim :int32)
                          "fft-real"))))
      (values re im))))

(defun ifft-real (re im &optional x)
  "The inverse of FFT-REAL, scaled by 1/n, by the engine's own FFT: the n real
samples, a (simple-array double-float (n)), whose spectrum is RE + j IM. RE and
IM hold bins 0 to n/2, so each has length n/2+1, where n is a power of two, 2 to
2^24. They may hold any reals, which are converted to double-float, and are not
changed. What IM holds at bins 0 and n/2 is ignored, as a real signal's spectrum
is real there.

X, when given, is the array to write the samples to and return, a (simple-array
double-float (n)), so that many frames can be transformed without new arrays;
without it the array is new. Any other type or length signals HARNESS-ERROR. An
RE or IM that is not itself a (simple-array double-float (*)) is still converted
to a new one.

Examples:
(ifft-real #(1 1 1) #(0 0 0))
=> #(1.0d0 0.0d0 0.0d0 0.0d0)
(ifft-real #(4 0 0) #(0 0 0))
=> #(1.0d0 1.0d0 1.0d0 1.0d0)
(let ((x (make-array 4 :element-type 'double-float)))
  (ifft-real #(0 0 4) #(0 0 0) x)
  x)
=> #(1.0d0 -1.0d0 1.0d0 -1.0d0)"
  (let* ((re (double-vector re "ifft-real"))
         (im (double-vector im "ifft-real"))
         (bins (length re))
         (n (* 2 (1- bins))))
    (unless (= bins (length im))
      (harness-error "ifft-real: RE has ~D bins and IM ~D." bins (length im)))
    (unless (and (>= n 2) (zerop (logand n (1- n))))
      (harness-error "ifft-real: ~D bins are not n/2+1 for n a power of two of at least 2." bins))
    (let ((x (output-array x n "ifft-real" "X")))
      (cffi:with-pointer-to-vector-data (pre re)
        (cffi:with-pointer-to-vector-data (pim im)
          (cffi:with-pointer-to-vector-data (px x)
            (check-status (ah-call "ah_ifft_real" :int64 n :pointer pre :pointer pim :pointer px :int32)
                          "ifft-real"))))
      x)))

(defparameter +window-kinds+
  `((:rect 0) (:hann 1) (:blackman-harris 2) (:bartlett 3) (:hamming 4)
    (:blackman 5) (:blackman-nuttall 6) (:sine 7) (:gaussian 8 2d0)
    (:kaiser 9 ,(* 3 pi)) (:sinc 10 1d0) (:tukey 11 1/4))
  "Window keyword, engine/dsp Window value and, for a window that takes a
parameter, its default.")

(defun parse-window-kind (kind)
  "(values code parameter) for KIND, a WINDOW keyword or (keyword parameter)."
  (destructuring-bind (name &optional (parameter nil given) &rest more)
      (if (and (consp kind) (listp (cdr kind)) (null (cdr (last kind)))) kind (list kind))
    (let ((entry (assoc name +window-kinds+)))
      (unless entry
        (harness-error "window: unknown kind ~S; known: ~{~S~^, ~}." name (mapcar #'first +window-kinds+)))
      (destructuring-bind (code &optional default) (rest entry)
        (when (and (consp kind) (or (not given) more))
          (harness-error "window: ~S is not a keyword or (keyword parameter)." kind))
        (when (and given (not default))
          (harness-error "window: ~S takes no parameter, given ~S." name parameter))
        (when (and given (not (realp parameter)))
          (harness-error "window: the parameter of ~S must be a real number, not ~S." name parameter))
        (values code (coerce (if given parameter (or default 0)) 'double-float))))))

(defun window (kind n)
  "Returns a periodic analysis window of length N, a (simple-array
double-float (N)), by the engine's own code. KIND is a keyword or, for a
window with a parameter, a list (keyword parameter); the keyword alone takes
the default. At sample t, with x = t/N:

- :RECT is 1.
- :SINE is sin(pi x).
- :HANN is 0.5 - 0.5 cos(2 pi x).
- :HAMMING is 0.54 - 0.46 cos(2 pi x). (SuperCollider's ExtraWindows quark has
  0.53836 and 0.46164.)
- :BARTLETT, the triangle, is 1 - |2x - 1|.
- :BLACKMAN is 0.42 - 0.5 cos(2 pi x) + 0.08 cos(4 pi x).
- :BLACKMAN-HARRIS (4-term) is
  0.35875 - 0.48829 cos(2 pi x) + 0.14128 cos(4 pi x) - 0.01168 cos(6 pi x).
- :BLACKMAN-NUTTALL is
  0.3635819 - 0.4891775 cos(2 pi x) + 0.1365995 cos(4 pi x) - 0.0106411 cos(6 pi x).
- (:GAUSSIAN s), s above 0 and 2 by default, is exp(-z^2 / (2 s^2)) with
  z = 12 (x - 1/2): s is the standard deviation when half the window is 6, as in
  Csound's GEN20. The quark's parameter a is 6/s, so its default, 3, is s = 2.
- (:KAISER b), b from 0 to 700 and 3 pi by default, is
  I0(b sqrt(1 - (2x - 1)^2)) / I0(b), with I0 the modified Bessel function; b is
  beta, as in GEN20, and 0 is :RECT. The quark's parameter a is b/pi, so its
  default, 3, is b = 3 pi.
- (:SINC w), w above 0 and 1 by default, is sin(z)/z with z = pi w (2x - 1): the
  sinc function out to its w-th zero on each side, as in GEN20, negative in
  places when w is above 1. :SINC is the Lanczos window (the quark's lanczos).
- (:TUKEY a), a from 0 to 1 and 1/4 by default, is 1 with a raised-cosine taper
  of a/2 of the window at each end: 0 is :RECT and 1 is :HANN. The quark's
  parameter is the same a, 0.5 by default (its help has 0 and 1 the wrong way
  round).

Signals a HARNESS-ERROR for an unknown KIND, a parameter out of range or one
given to a window that takes none.

Examples:
(window :rect 3)
=> #(1.0d0 1.0d0 1.0d0)
(window :hann 4)
=> #(0.0d0 0.49999999999999994d0 1.0d0 0.5000000000000001d0)
(window :bartlett 4)
=> #(0.0d0 0.5d0 1.0d0 0.5d0)
(window '(:tukey 0) 4)
=> #(1.0d0 1.0d0 1.0d0 1.0d0)
(equalp (window :kaiser 64) (window (list :kaiser (* 3 pi)) 64))
=> T
(let ((n 8)) (map 'list (lambda (kind) (aref (window kind n) (/ n 2)))
                  '((:gaussian 2) (:kaiser 6) (:sinc 3) (:tukey 1/2))))
=> (1.0d0 1.0d0 1.0d0 1.0d0)"
  (multiple-value-bind (code parameter) (parse-window-kind kind)
    (check-type n (integer 0))
    (let ((out (make-array n :element-type 'double-float :initial-element 0d0)))
      (cffi:with-pointer-to-vector-data (p out)
        (check-status (ah-call "ah_window_fill" :int32 code :double parameter :int64 n :pointer p :int32)
                      (format nil "window ~S" kind)))
      out)))
