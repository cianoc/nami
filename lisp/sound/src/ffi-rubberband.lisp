(in-package #:nami-sound)

;;;; Lazy CFFI bindings to librubberband (Rubber Band Library).
;;;;
;;;; Uses offline two-pass processing (rubberband_study then rubberband_process)
;;;; with the R3 (Finer) engine when supported by the loaded library and R2
;;;; (Faster) fallback on older librubberband2 builds.

(defvar *librubberband-path* nil
  "Explicit path or soname for librubberband loaded by LOAD-RUBBERBAND-LIBRARY.
When NIL, standard platform locations are searched (/opt/homebrew/lib and
/usr/local/lib on macOS; librubberband.so.2 on Linux).

Examples:
(let ((*librubberband-path* \"/nonexistent/librubberband.dylib\"))
  (handler-case (load-rubberband-library)
    (native-library-not-found (c) (native-library-name c))))
=> \"librubberband\"")

(defvar *rubberband-library* nil
  "The loaded librubberband native namestring or soname, or NIL.")

(defvar *rubberband-load-lock* (bt2:make-lock :name "nami-sound rubberband-load")
  "Serialises lazy loading and unloading of librubberband across threads.")

(defvar *rubberband-symbols* (make-hash-table :test 'equal)
  "Map from C export name to foreign pointer for the loaded librubberband.")

(defparameter +rubberband-required-exports+
  '("rubberband_new"
    "rubberband_delete"
    "rubberband_set_expected_input_duration"
    "rubberband_set_max_process_size"
    "rubberband_study"
    "rubberband_process"
    "rubberband_available"
    "rubberband_retrieve")
  "C symbols required in every supported librubberband version (R2, R3, R4).")

(defparameter +rubberband-optional-exports+
  '("rubberband_get_engine_version")
  "C symbols present in Rubber Band 3+ (absent in older librubberband 2.x).")

;;; Option bitflags (from rubberband/rubberband-c.h)
(defconstant +rb-option-process-offline+    #x00000000)
(defconstant +rb-option-formant-shifted+    #x00000000)
(defconstant +rb-option-formant-preserved+  #x01000000)
(defconstant +rb-option-channels-together+  #x10000000)
(defconstant +rb-option-engine-faster+      #x00000000)
(defconstant +rb-option-engine-finer+       #x20000000)

(defun rubberband-candidates ()
  "Returns the ordered list of candidate paths/sonames to try for librubberband."
  (if *librubberband-path*
      (list (if (pathnamep *librubberband-path*)
                (uiop:native-namestring *librubberband-path*)
                (string *librubberband-path*)))
      #+darwin
      '("/opt/homebrew/lib/librubberband.dylib"
        "/usr/local/lib/librubberband.dylib"
        "librubberband.dylib")
      #-darwin
      '("librubberband.so.3"
        "librubberband.so.2"
        "librubberband.so")))

(defun rubberband-install-hint ()
  #+darwin "Install via Homebrew: `brew install rubberband`, or set *LIBRUBBERBAND-PATH*."
  #-darwin "Install runtime package: `sudo apt-get install librubberband3` (or `librubberband2` on Ubuntu 24.04), or set *LIBRUBBERBAND-PATH*.")

(defun clear-rubberband-state ()
  (setf *rubberband-library* nil)
  (clrhash *rubberband-symbols*))

(defun unload-rubberband-library ()
  "Unloads librubberband if currently loaded and clears cached foreign pointers.
Safe to call when not loaded. Returns NIL.

Examples:
(progn (unload-rubberband-library) (stringp (load-rubberband-library)))
=> T"
  (bt2:with-lock-held (*rubberband-load-lock*)
    (when *rubberband-library*
      (ignore-errors (sb-alien:unload-shared-object *rubberband-library*)))
    (clear-rubberband-state))
  nil)

(defun rubberband-save-hook ()
  "Unloads librubberband before SAVE-LISP-AND-DIE so saved images stay portable."
  (unload-rubberband-library))

(pushnew 'rubberband-save-hook sb-ext:*save-hooks*)

(defun %try-load-rubberband (candidate)
  (handler-case
      (progn
        (sb-alien:load-shared-object candidate :dont-save t)
        candidate)
    (error () nil)))

(defun %resolve-rubberband-symbols (loaded-path)
  (clrhash *rubberband-symbols*)
  (dolist (name +rubberband-required-exports+)
    (let ((ptr (cffi:foreign-symbol-pointer name)))
      (when (or (null ptr) (cffi:null-pointer-p ptr))
        (ignore-errors (sb-alien:unload-shared-object loaded-path))
        (clear-rubberband-state)
        (error 'sound-error
               :message (format nil "Loaded librubberband (~A) is missing required symbol ~A."
                                loaded-path name)))
      (setf (gethash name *rubberband-symbols*) ptr)))
  (dolist (name +rubberband-optional-exports+)
    (let ((ptr (cffi:foreign-symbol-pointer name)))
      (when (and ptr (not (cffi:null-pointer-p ptr)))
        (setf (gethash name *rubberband-symbols*) ptr)))))

(defun load-rubberband-library ()
  "Loads librubberband lazily and resolves its C symbols, returning the loaded
path or soname string. Thread-safe. Respects *LIBRUBBERBAND-PATH* when non-NIL;
otherwise searches standard platform paths. Signals NATIVE-LIBRARY-NOT-FOUND
with a USE-LIBRARY-PATH restart if librubberband cannot be loaded.

Examples:
(stringp (load-rubberband-library))
=> T"
  (let* ((candidates (rubberband-candidates))
         (override (and *librubberband-path* (first candidates))))
    (loop
      (let ((loaded
              (bt2:with-lock-held (*rubberband-load-lock*)
                (when (and *rubberband-library*
                           (or (null override) (equal override *rubberband-library*))
                           (plusp (hash-table-count *rubberband-symbols*)))
                  (return-from load-rubberband-library *rubberband-library*))
                (when *rubberband-library*
                  (ignore-errors (sb-alien:unload-shared-object *rubberband-library*)))
                (clear-rubberband-state)
                (let ((found (some #'%try-load-rubberband candidates)))
                  (when found
                    (setf *rubberband-library* found)
                    (%resolve-rubberband-symbols found)
                    found)))))
        (when loaded
          (return loaded)))
      (restart-case
          (error 'native-library-not-found
                 :library-name "librubberband"
                 :searched candidates
                 :install-hint (rubberband-install-hint))
        (use-library-path (new-path)
          :report "Supply an alternative path or soname for librubberband."
          :interactive (lambda ()
                         (format *query-io* "Path to librubberband: ")
                         (list (read-line *query-io*)))
          (setf candidates
                (list (if (pathnamep new-path)
                          (uiop:native-namestring new-path)
                          (string new-path)))))))))

(defun rb-sym (name)
  (unless (and *rubberband-library* (plusp (hash-table-count *rubberband-symbols*)))
    (load-rubberband-library))
  (or (gethash name *rubberband-symbols*)
      (error 'sound-error :message (format nil "Unknown librubberband symbol ~A." name))))

(defvar *force-rubberband-engine* nil
  "When bound to :R2 (for testing the R2 fallback on R3+ systems), forces the
R2 (Faster) engine instead of R3 (Finer).")

(defun %rb-supports-r3-p ()
  (unless (and *rubberband-library* (plusp (hash-table-count *rubberband-symbols*)))
    (load-rubberband-library))
  (and (not (eq *force-rubberband-engine* :r2))
       (not (null (gethash "rubberband_get_engine_version" *rubberband-symbols*)))))

(defun rubberband-engine-version ()
  "Returns the Rubber Band engine keyword used by the loaded librubberband:
:R3 (Finer) when supported (Rubber Band 3.0+), or :R2 (Faster) fallback.
Note: on macOS, R2's first stretch in a process can differ slightly from later
ones; R3 repeats exactly.

Examples:
(member (rubberband-engine-version) '(:r3 :r2))
=> (:R3 :R2)"
  (if (%rb-supports-r3-p) :r3 :r2))

(defvar *last-rubberband-retrieved-frames* nil
  "Number of frames retrieved from librubberband on the most recent call to
%RUBBERBAND-PROCESS-CHANNELS (for test verification of actual library output).")

(defun %rubberband-process-channels (in-channels sample-rate time-ratio pitch-scale
                                     out-frames &key (formants :shift) engine cancel-check)
  "Processes vector IN-CHANNELS of f64 arrays offline through Rubber Band
(two-pass study + process), returning a vector of f64 arrays of exact length
OUT-FRAMES."
  (let* ((nch (length in-channels))
         (in-frames (if (plusp nch) (length (aref in-channels 0)) 0)))
    (when (or (zerop nch) (zerop in-frames) (zerop out-frames))
      (setf *last-rubberband-retrieved-frames* 0)
      (return-from %rubberband-process-channels (allocate-f64-channels nch out-frames)))
    (load-rubberband-library)
    (let* ((r3-p (if engine (eq engine :r3) (%rb-supports-r3-p)))
           (options (logior +rb-option-process-offline+
                            +rb-option-channels-together+
                            (if (eq formants :keep)
                                +rb-option-formant-preserved+
                                +rb-option-formant-shifted+)
                            (if r3-p
                                +rb-option-engine-finer+
                                +rb-option-engine-faster+)))
           (block-size 4096)
           (state nil)
           (in-ptrs nil)
           (out-ptrs nil)
           (in-ch-bufs (make-array nch :initial-element nil))
           (out-ch-bufs (make-array nch :initial-element nil))
           (out-channels (allocate-f64-channels nch out-frames))
           (out-pos 0))
      (sb-int:with-float-traps-masked (:invalid :divide-by-zero :overflow)
        (unwind-protect
             (progn
             (setf state (cffi:foreign-funcall-pointer
                          (rb-sym "rubberband_new") ()
                          :uint sample-rate :uint nch :int options
                          :double (float time-ratio 1.0d0)
                          :double (float pitch-scale 1.0d0)
                          :pointer))
             (when (cffi:null-pointer-p state)
               (error 'sound-error :message "librubberband rubberband_new returned NULL."))
             (cffi:foreign-funcall-pointer
              (rb-sym "rubberband_set_expected_input_duration") ()
              :pointer state :uint in-frames :void)
             (cffi:foreign-funcall-pointer
              (rb-sym "rubberband_set_max_process_size") ()
              :pointer state :uint block-size :void)
             ;; Allocate per-channel foreign float buffers and pointer arrays
             (setf in-ptrs (cffi:foreign-alloc :pointer :count nch)
                   out-ptrs (cffi:foreign-alloc :pointer :count nch))
             (dotimes (c nch)
               (let ((ib (cffi:foreign-alloc :float :count block-size))
                     (ob (cffi:foreign-alloc :float :count block-size)))
                 (setf (aref in-ch-bufs c) ib
                       (aref out-ch-bufs c) ob
                       (cffi:mem-aref in-ptrs :pointer c) ib
                       (cffi:mem-aref out-ptrs :pointer c) ob)))
             (flet ((load-in-block (start len)
                      (dotimes (c nch)
                        (let ((src (aref in-channels c))
                              (dst (aref in-ch-bufs c)))
                          (declare (type (simple-array double-float (*)) src))
                          (dotimes (i len)
                            (setf (cffi:mem-aref dst :float i)
                                  (float (aref src (+ start i)) 1.0f0))))))
                    (drain-available ()
                      (loop
                        (let ((avail (cffi:foreign-funcall-pointer
                                      (rb-sym "rubberband_available") ()
                                      :pointer state :int)))
                          (when (<= avail 0) (return))
                          (let* ((to-get (min avail block-size))
                                 (got (cffi:foreign-funcall-pointer
                                       (rb-sym "rubberband_retrieve") ()
                                       :pointer state :pointer out-ptrs :uint to-get :uint))
                                 (copy-n (min got (max 0 (- out-frames out-pos)))))
                            (when (plusp copy-n)
                              (dotimes (c nch)
                                (let ((src (aref out-ch-bufs c))
                                      (dst (aref out-channels c)))
                                  (declare (type (simple-array double-float (*)) dst))
                                  (dotimes (i copy-n)
                                    (setf (aref dst (+ out-pos i))
                                          (float (cffi:mem-aref src :float i) 1.0d0))))))
                            (incf out-pos got)
                            (when (zerop got) (return)))))))
               ;; Pass 1: study the whole input
               (loop for start from 0 below in-frames by block-size
                     do (%check-cancel cancel-check)
                        (let* ((len (min block-size (- in-frames start)))
                               (final-p (if (>= (+ start len) in-frames) 1 0)))
                          (load-in-block start len)
                          (cffi:foreign-funcall-pointer
                           (rb-sym "rubberband_study") ()
                           :pointer state :pointer in-ptrs :uint len :int final-p :void)
                          (%report-progress (* 0.5d0 (/ (float (+ start len) 1.0d0)
                                                        (float (max 1 in-frames) 1.0d0))))))
               ;; Pass 2: process and drain output
               (loop for start from 0 below in-frames by block-size
                     do (%check-cancel cancel-check)
                        (let* ((len (min block-size (- in-frames start)))
                               (final-p (if (>= (+ start len) in-frames) 1 0)))
                          (load-in-block start len)
                          (cffi:foreign-funcall-pointer
                           (rb-sym "rubberband_process") ()
                           :pointer state :pointer in-ptrs :uint len :int final-p :void)
                          (drain-available)
                          (%report-progress (+ 0.5d0 (* 0.5d0 (/ (float (+ start len) 1.0d0)
                                                                 (float (max 1 in-frames) 1.0d0)))))))
               (drain-available))
             (setf *last-rubberband-retrieved-frames* out-pos)
             out-channels)
        (when (and state (not (cffi:null-pointer-p state)))
          (ignore-errors
            (cffi:foreign-funcall-pointer (rb-sym "rubberband_delete") () :pointer state :void)))
        (dotimes (c nch)
          (when (aref in-ch-bufs c) (cffi:foreign-free (aref in-ch-bufs c)))
          (when (aref out-ch-bufs c) (cffi:foreign-free (aref out-ch-bufs c))))
        (when in-ptrs (cffi:foreign-free in-ptrs))
        (when out-ptrs (cffi:foreign-free out-ptrs)))))))
