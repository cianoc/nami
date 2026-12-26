(in-package #:nami)

;;;; Content hash, Odin build and the library cache.
;;;;
;;;; The build environment (the Odin flags file, the Odin path and version,
;;;; and the default cache directory) is read into a snapshot, a
;;;; BUILD-ENVIRONMENT, at load time (if Odin can be run then), when a
;;;; synthdef is defined or built (a PLAY that has to build included), when
;;;; a server boots, and by REFRESH-BUILD-ENVIRONMENT (spec, compiler step
;;;; 8). The Odin version is asked again only when the executable changed
;;;; (ODIN-IDENTITY). Hashing and building
;;;; use the snapshot, never the files. PLAY remembers each synthdef
;;;; version's hash for each block size (MEMOIZED-SYNTHDEF-HASH), valid while
;;;; the snapshot it was computed under is the current one, so a play that
;;;; needs no build does no file-system, hashing or ASDF work. The snapshot
;;;; is forgotten before saving an image.

(defconstant +synth-abi-version+ 6
  "SYNTH_ABI_VERSION of engine/abi/abi.odin, which emitted code is built against.")

(defvar *synthdef-cache-directory* nil
  "Where built synthdef libraries are cached, one subdirectory per hash, a
directory pathname. NIL means (uiop:xdg-cache-home \"nami\" \"synthdefs\").

Examples:
(let ((*synthdef-cache-directory* #p\"/tmp/nami-synthdefs/\"))
  (getf (refresh-build-environment) :cache-directory))
=> #P\"/tmp/nami-synthdefs/\"")

(defvar *extra-odin-flags* '()
  "Flags appended to the odin build command line; not part of the hash (for tests).")

(defvar *build-flags-hook* nil
  "Test only: NIL, or a function of the synthdef's name (a symbol) returning
extra odin flags for that build; not part of the hash.")

(defvar *synthdef-source-hook* nil
  "Test only: NIL, or a function of the synthdef's name (a symbol) returning
NIL or Odin text appended to the synthdef's source, in its own build and in
a batch; not part of the hash. (A way to make one synthdef's build fail.)")

(defun synthdef-source-extra (synthdef)
  (or (and *synthdef-source-hook* (funcall *synthdef-source-hook* (%synthdef-name synthdef)))
      ""))

(defvar *build-qos* :utility
  "macOS only: the QoS clamp builds run under, :UTILITY or :BACKGROUND
(taskpolicy -c). :BACKGROUND also throttles disk and network I/O, and is
slower; this exists for the benchmark.")

(define-condition synth-build-error (error)
  ((name :initarg :name :reader synth-build-error-name)
   (command :initarg :command :reader synth-build-error-command)
   (exit-code :initarg :exit-code :initform nil :reader synth-build-error-exit-code)
   (output :initarg :output :reader synth-build-error-output)
   (source :initarg :source :initform nil :reader synth-build-error-source))
  (:documentation "Signalled when `odin build` fails on a synthdef's generated
source. SYNTH-BUILD-ERROR-NAME is the synthdef, SYNTH-BUILD-ERROR-COMMAND
the command (a list of strings), SYNTH-BUILD-ERROR-EXIT-CODE its exit code,
SYNTH-BUILD-ERROR-OUTPUT Odin's output and SYNTH-BUILD-ERROR-SOURCE the
generated source file (or NIL). A failure is a compiler bug or a broken
toolchain, never a fault of the synthdef's body.

Examples:
(search \"Building synthdef TONE failed (exit code 1).\"
        (princ-to-string (make-condition 'synth-build-error :name 'tone
                                                             :command '(\"odin\" \"build\")
                                                             :exit-code 1 :output \"error\")))
=> 0")
  (:report (lambda (c s)
             (format s "Building synthdef ~S failed~@[ (exit code ~D)~].~@[~%Source: ~A~]~%Command: ~{~A~^ ~}~%~A"
                     (synth-build-error-name c)
                     (synth-build-error-exit-code c)
                     (synth-build-error-source c)
                     (synth-build-error-command c)
                     (synth-build-error-output c)))))

;;; SHA-256 (FIPS 180-4)

(declaim (type (simple-array (unsigned-byte 32) (64)) +sha-256-k+))
(sb-ext:defglobal +sha-256-k+
  (make-array 64 :element-type '(unsigned-byte 32)
                 :initial-contents
                 '(#x428a2f98 #x71374491 #xb5c0fbcf #xe9b5dba5 #x3956c25b #x59f111f1 #x923f82a4 #xab1c5ed5
                   #xd807aa98 #x12835b01 #x243185be #x550c7dc3 #x72be5d74 #x80deb1fe #x9bdc06a7 #xc19bf174
                   #xe49b69c1 #xefbe4786 #x0fc19dc6 #x240ca1cc #x2de92c6f #x4a7484aa #x5cb0a9dc #x76f988da
                   #x983e5152 #xa831c66d #xb00327c8 #xbf597fc7 #xc6e00bf3 #xd5a79147 #x06ca6351 #x14292967
                   #x27b70a85 #x2e1b2138 #x4d2c6dfc #x53380d13 #x650a7354 #x766a0abb #x81c2c92e #x92722c85
                   #xa2bfe8a1 #xa81a664b #xc24b8b70 #xc76c51a3 #xd192e819 #xd6990624 #xf40e3585 #x106aa070
                   #x19a4c116 #x1e376c08 #x2748774c #x34b0bcb5 #x391c0cb3 #x4ed8aa4a #x5b9cca4f #x682e6ff3
                   #x748f82ee #x78a5636f #x84c87814 #x8cc70208 #x90befffa #xa4506ceb #xbef9a3f7 #xc67178f2)))

(setf (documentation 'synth-build-error-name 'function)
      "Returns the name (a symbol) of the synthdef whose build failed, from
the SYNTH-BUILD-ERROR C.

Examples:
(synth-build-error-name (make-condition 'synth-build-error :name 'tone :command '()
                                                           :output \"\"))
=> TONE"
      (documentation 'synth-build-error-command 'function)
      "Returns the build command that failed, a list of strings, from the
SYNTH-BUILD-ERROR C.

Examples:
(synth-build-error-command (make-condition 'synth-build-error :name 'tone :output \"\"
                                                              :command '(\"odin\" \"build\")))
=> (\"odin\" \"build\")"
      (documentation 'synth-build-error-exit-code 'function)
      "Returns the exit code of the failed build, or NIL, from the
SYNTH-BUILD-ERROR C.

Examples:
(synth-build-error-exit-code (make-condition 'synth-build-error :name 'tone :command '()
                                                                :output \"\" :exit-code 1))
=> 1"
      (documentation 'synth-build-error-output 'function)
      "Returns the build's output (Odin's messages), a string, from the
SYNTH-BUILD-ERROR C.

Examples:
(synth-build-error-output (make-condition 'synth-build-error :name 'tone :command '()
                                                             :output \"error\"))
=> \"error\""
      (documentation 'synth-build-error-source 'function)
      "Returns the generated source file of the failed build, or NIL, from
the SYNTH-BUILD-ERROR C.

Examples:
(synth-build-error-source (make-condition 'synth-build-error :name 'tone :command '()
                                                             :output \"\"))
=> NIL")

(defun sha-256 (octets)
  "The SHA-256 digest of the (unsigned-byte 8) vector OCTETS, as 32 octets."
  (let* ((len (length octets))
         (padded-len (* 64 (ceiling (+ len 9) 64)))
         (msg (make-array padded-len :element-type '(unsigned-byte 8) :initial-element 0))
         (h (make-array 8 :element-type '(unsigned-byte 32)
                          :initial-contents '(#x6a09e667 #xbb67ae85 #x3c6ef372 #xa54ff53a
                                              #x510e527f #x9b05688c #x1f83d9ab #x5be0cd19)))
         (w (make-array 64 :element-type '(unsigned-byte 32))))
    (replace msg octets)
    (setf (aref msg len) #x80)
    (let ((bits (* 8 len)))
      (dotimes (i 8)
        (setf (aref msg (- padded-len 1 i)) (ldb (byte 8 (* 8 i)) bits))))
    (flet ((rotr (x n) (logior (ash x (- n)) (ldb (byte 32 0) (ash x (- 32 n)))))
           (add (&rest xs) (ldb (byte 32 0) (apply #'+ xs))))
      (loop for chunk from 0 below padded-len by 64
            do (dotimes (i 16)
                 (setf (aref w i)
                       (logior (ash (aref msg (+ chunk (* 4 i))) 24)
                               (ash (aref msg (+ chunk (* 4 i) 1)) 16)
                               (ash (aref msg (+ chunk (* 4 i) 2)) 8)
                               (aref msg (+ chunk (* 4 i) 3)))))
               (loop for i from 16 below 64
                     do (let* ((w15 (aref w (- i 15)))
                               (w2 (aref w (- i 2)))
                               (s0 (logxor (rotr w15 7) (rotr w15 18) (ash w15 -3)))
                               (s1 (logxor (rotr w2 17) (rotr w2 19) (ash w2 -10))))
                          (setf (aref w i) (add (aref w (- i 16)) s0 (aref w (- i 7)) s1))))
               (let ((a (aref h 0)) (b (aref h 1)) (c (aref h 2)) (d (aref h 3))
                     (e (aref h 4)) (f (aref h 5)) (g (aref h 6)) (hh (aref h 7)))
                 (dotimes (i 64)
                   (let* ((s1 (logxor (rotr e 6) (rotr e 11) (rotr e 25)))
                          (ch (logxor (logand e f) (logand (logxor e #xffffffff) g)))
                          (t1 (add hh s1 ch (aref +sha-256-k+ i) (aref w i)))
                          (s0 (logxor (rotr a 2) (rotr a 13) (rotr a 22)))
                          (maj (logxor (logand a b) (logand a c) (logand b c)))
                          (t2 (add s0 maj)))
                     (setf hh g g f f e e (add d t1) d c c b b a a (add t1 t2))))
                 (setf (aref h 0) (add (aref h 0) a) (aref h 1) (add (aref h 1) b)
                       (aref h 2) (add (aref h 2) c) (aref h 3) (add (aref h 3) d)
                       (aref h 4) (add (aref h 4) e) (aref h 5) (add (aref h 5) f)
                       (aref h 6) (add (aref h 6) g) (aref h 7) (add (aref h 7) hh)))))
    (let ((out (make-array 32 :element-type '(unsigned-byte 8))))
      (dotimes (i 8 out)
        (dotimes (j 4)
          (setf (aref out (+ (* 4 i) j)) (ldb (byte 8 (- 24 (* 8 j))) (aref h i))))))))

(defun sha-256-hex (string)
  "The lowercase hex SHA-256 of STRING's UTF-8 encoding."
  (format nil "~(~{~2,'0X~}~)"
          (coerce (sha-256 (sb-ext:string-to-octets string :external-format :utf-8)) 'list)))

;;; Inputs to the hash

(defvar *odin-version* nil
  "(identity . version string), cached by ODIN-VERSION; IDENTITY is the
ODIN-IDENTITY of the executable it was asked of.")

(defvar *odin-version-runs* (list 0)
  "Its CAR counts the `odin version` runs of ODIN-VERSION in this process.")

(defvar *resolved-executable* nil
  "(name PATH-value . file) of the last RESOLVE-EXECUTABLE lookup through PATH.")

(defun resolve-executable (name)
  "The file NAME (a string or pathname) runs: NAME itself if it contains a
slash, else the first PATH directory's file of that name, or NIL. The PATH
lookup is cached while PATH is unchanged and the file is still there."
  (let ((name (if (pathnamep name) (uiop:native-namestring name) name)))
    (if (find #\/ name)
        name
        (let ((path-env (or (uiop:getenv "PATH") ""))
              (cached *resolved-executable*))
          (if (and cached
                   (equal (first cached) name)
                   (equal (second cached) path-env)
                   (cddr cached)
                   (sb-unix:unix-stat (cddr cached)))
              (cddr cached)
              (let ((file (loop for dir in (uiop:split-string path-env :separator ":")
                                for file = (and (plusp (length dir))
                                                (concatenate 'string (string-right-trim "/" dir)
                                                             "/" name))
                                when (and file (sb-unix:unix-stat file))
                                  return file)))
                (setf *resolved-executable* (list* name path-env file))
                file))))))

(defun odin-identity (path)
  "What identifies the Odin executable PATH runs, for caching its version:
(file device inode size mtime ctime) of the file it resolves to, following
links (one stat), or NIL if there is no such file. An upgrade in place
changes it."
  (let ((file (resolve-executable path)))
    (when file
      (multiple-value-bind (ok dev ino mode nlink uid gid rdev size atime mtime ctime)
          (sb-unix:unix-stat file)
        (declare (ignore mode nlink uid gid rdev atime))
        (and ok (list file dev ino size mtime ctime))))))

(defun odin-version (&key (path (odin-path)) recheck)
  "The version reported by `odin version` (e.g. \"dev-2026-12:709b1cf51\"),
without the executable path Odin prints before it, for the Odin executable
PATH (default: ODIN-PATH). Cached under the executable's ODIN-IDENTITY
(its resolved path, size and times): `odin version` runs again only when
that changes, so an Odin upgraded in place is asked again. RECHECK true
runs `odin version` whatever the identity says."
  (let ((identity (odin-identity path)))
    (if (and (not recheck) identity (equal identity (car *odin-version*)))
        (cdr *odin-version*)
        (multiple-value-bind (output error-output code)
            (handler-case
                (progn
                  (sb-ext:atomic-incf (car *odin-version-runs*))
                  (uiop:run-program (list (uiop:native-namestring path) "version")
                                    :output :string :error-output :string :ignore-error-status t))
              (error (e)
                (error "Cannot run Odin (~A) to get its version: ~A~%Set ~S or ODIN_PATH."
                       path e '*odin-path*)))
          (unless (eql code 0)
            (error "`~A version` failed (exit code ~D): ~A~A" path code output error-output))
          (let* ((text (string-trim '(#\Space #\Tab #\Newline #\Return) output))
                 (at (search " version " text))
                 (version (if at (subseq text (+ at (length " version "))) text)))
            (when identity
              (setf *odin-version* (cons identity version)))
            version)))))

(defun odin-version-save-hook ()
  "Forgets the cached Odin version before saving an image (the image may run
with another Odin)."
  (setf *odin-version* nil))

(pushnew 'odin-version-save-hook sb-ext:*save-hooks*)

(defun target-os () #+darwin "darwin" #+linux "linux" #-(or darwin linux) (error "Unsupported OS."))

(defun target-string ()
  "The build target: \"<os>-<arch>\", e.g. \"darwin-arm64\"."
  (format nil "~A-~A" (target-os)
          #+arm64 "arm64" #+x86-64 "amd64" #-(or arm64 x86-64) (error "Unsupported architecture.")))

(defvar *odin-flags-file* nil
  "The Odin flags file builds use (one flag per line, see PARSE-ODIN-FLAGS).
NIL means tools/odin-flags-<os> under the repository. Read with the rest of
the build environment (see REFRESH-BUILD-ENVIRONMENT); for tests. A snapshot
read while it is bound with LET serves that binding only.")

(defun odin-flags-file ()
  "The Odin flags file: *ODIN-FLAGS-FILE*, else this platform's
tools/odin-flags-<os> under the repository."
  (or *odin-flags-file*
      (merge-pathnames (format nil "tools/odin-flags-~A" (target-os)) (repository-root))))

(defun odin-flags-text ()
  "The raw text of the Odin flags file (ODIN-FLAGS-FILE), read now."
  (uiop:read-file-string (odin-flags-file) :external-format :utf-8))

;;; The build environment snapshot

(defstruct (build-environment (:constructor %make-build-environment)
                              (:copier nil))
  "What builds read from outside Lisp, read at once (READ-BUILD-ENVIRONMENT)."
  (odin-path-setting nil :read-only t)  ; *ODIN-PATH* when read
  (flags-file-setting nil :read-only t) ; *ODIN-FLAGS-FILE* when read
  (flags-file nil :read-only t)         ; the flags file's path
  (flags-text "" :read-only t)          ; its raw text, part of the hash
  (odin-path nil :read-only t)          ; the Odin executable builds run
  (odin-version "" :read-only t)        ; its version, part of the hash
  (cache-home nil :read-only t))        ; the cache directory when
                                        ; *SYNTHDEF-CACHE-DIRECTORY* is NIL

(defconstant +max-build-environments+ 8)

(defvar *build-environments* '()
  "The current build environment snapshots, newest first: at most one for
each pair of values of *ODIN-PATH* and *ODIN-FLAGS-FILE* (compared with
EQUAL), so a snapshot read while one of them is bound with LET serves that
binding only and the global values' snapshot is untouched. At most
+MAX-BUILD-ENVIRONMENTS+. Replaced as a whole, under
*BUILD-ENVIRONMENTS-LOCK*, by READ-BUILD-ENVIRONMENT, and an entry only when
something in it changed, so a memoized hash computed under it stays valid.")

(defvar *build-environments-lock* (bt2:make-lock :name "nami build environments"))

(defvar *build-environment-read-hook* nil
  "Test only: NIL, or a function of no arguments called at the start of every
read of the build environment (READ-BUILD-ENVIRONMENT), so tests can count
the reads.")

(defun find-build-environment ()
  "The current snapshot for the values *ODIN-PATH* and *ODIN-FLAGS-FILE* have
in this thread, or NIL. Conses nothing."
  (let ((odin-path *odin-path*)
        (flags-file *odin-flags-file*))
    (dolist (env *build-environments*)
      (when (and (equal (build-environment-odin-path-setting env) odin-path)
                 (equal (build-environment-flags-file-setting env) flags-file))
        (return env)))))

(defun same-build-environment-p (a b)
  (and a b
       (equal (build-environment-flags-file a) (build-environment-flags-file b))
       (string= (build-environment-flags-text a) (build-environment-flags-text b))
       (equal (build-environment-odin-path a) (build-environment-odin-path b))
       (string= (build-environment-odin-version a) (build-environment-odin-version b))
       (equal (build-environment-cache-home a) (build-environment-cache-home b))))

(defvar *build-environment-warned* '()
  "The failure messages READ-BUILD-ENVIRONMENT-IF-POSSIBLE has already warned
about since the last successful read, so a session without Odin gets one
warning per distinct message, not one per DEFSYNTH. Guarded by
*BUILD-ENVIRONMENTS-LOCK*.")

(defun read-build-environment (&key recheck-odin)
  "Reads the build environment now: the flags file (ODIN-FLAGS-FILE), the
Odin path (ODIN-PATH) and its version (ODIN-VERSION: one stat, and `odin
version` only if the executable changed, or always with RECHECK-ODIN), and
the default cache directory.
Makes it the current snapshot for this thread's values of *ODIN-PATH* and
*ODIN-FLAGS-FILE*, unless it equals the current one, which is kept (so
memoized hashes stay valid). Returns the current snapshot. A successful
read clears *BUILD-ENVIRONMENT-WARNED*, so a failure after it warns again.
If the read fails it signals, and the current snapshot is kept. Called at
load time, by DEFINE-SYNTHDEF, by every build entry point, by a PLAY that
builds, by BOOT and by REFRESH-BUILD-ENVIRONMENT."
  (when *build-environment-read-hook*
    (funcall *build-environment-read-hook*))
  (let* ((flags-file (odin-flags-file))
         (path (odin-path))
         (new (%make-build-environment
               :odin-path-setting *odin-path*
               :flags-file-setting *odin-flags-file*
               :flags-file flags-file
               :flags-text (uiop:read-file-string flags-file :external-format :utf-8)
               :odin-path path
               :odin-version (odin-version :path path :recheck recheck-odin)
               :cache-home (uiop:xdg-cache-home "nami" "synthdefs"))))
    (bt2:with-lock-held (*build-environments-lock*)
      (setf *build-environment-warned* '())
      (let ((old (find-build-environment)))
        (if (same-build-environment-p old new)
            old
            (let ((others (remove old *build-environments*)))
              (setf *build-environments*
                    (cons new (subseq others 0 (min (length others)
                                                    (1- +max-build-environments+)))))
              new))))))

(defun read-build-environment-if-possible (&key (warn t))
  "READ-BUILD-ENVIRONMENT, for DEFINE-SYNTHDEF, BOOT and loading, none of
which needs Odin: if the read fails (Odin cannot be run, the flags file is
missing...), the current snapshot is kept, and a warning says why (unless
WARN is NIL; a message already warned about since the last successful read
is not repeated); a build signals the error. Returns the current snapshot,
or NIL.

Example, with no Odin on the PATH, two definitions warn once:
  (defsynth a () (out 0 0d0))   ; WARNING: Nami could not read ...
  (defsynth b () (out 0 0d0))   ; no further warning"
  (handler-case (read-build-environment)
    (error (e)
      (when warn
        (let ((message (princ-to-string e)))
          (when (bt2:with-lock-held (*build-environments-lock*)
                  (unless (member message *build-environment-warned* :test #'string=)
                    (push message *build-environment-warned*)))
            (warn "Nami could not read the build environment, so it keeps the one read before ~
(builds will signal if it is still unreadable then): ~A" message))))
      (find-build-environment))))

(defun current-build-environment ()
  "The current build environment snapshot (FIND-BUILD-ENVIRONMENT), read now
if there is none."
  (or (find-build-environment) (read-build-environment)))

(defun build-environment-plist (env)
  (list :flags-file (build-environment-flags-file env)
        :flags (build-environment-flags-text env)
        :odin-path (build-environment-odin-path env)
        :odin-version (build-environment-odin-version env)
        :cache-directory (synthdef-cache-directory env)))

(defun refresh-build-environment ()
  "Reads the build environment again now: the Odin flags file, the Odin path
and version, and the cache directory. It always runs `odin version` again,
even when the executable looks unchanged (the automatic reads ask it again
only when the executable's path, inode, size or times change). Returns it as
a plist (:FLAGS-FILE :FLAGS :ODIN-PATH :ODIN-VERSION :CACHE-DIRECTORY).

It is otherwise read only when a synthdef is defined or built (by
BUILD-SYNTHDEF, BUILD-SYNTHDEFS, or a PLAY that has to build) and when a
server boots: a PLAY that needs no build uses the snapshot taken then, so a
change made in between (an edited flags file, another Odin) takes effect at
the next of those or at this call; until then plays keep the version
already loaded. A synthdef whose hash changes is built and loaded again at
its next PLAY.

A snapshot read while *ODIN-PATH* or *ODIN-FLAGS-FILE* is bound with LET
serves that binding only.

After editing tools/odin-flags-<os>, (refresh-build-environment) makes the
next PLAY of a synthdef build it with the new flags.

Examples:
(loop for (key) on (refresh-build-environment) by #'cddr collect key)
=> (:FLAGS-FILE :FLAGS :ODIN-PATH :ODIN-VERSION :CACHE-DIRECTORY)
(stringp (getf (refresh-build-environment) :odin-version))
=> T"
  (build-environment-plist (read-build-environment :recheck-odin t)))

(defun build-environment-save-hook ()
  "Forgets the build environment before saving an image (the image may run
elsewhere); the first use there reads it again."
  (setf *build-environments* '()
        *resolved-executable* nil))

(pushnew 'build-environment-save-hook sb-ext:*save-hooks*)

(defun parse-odin-flags (text)
  "The flags in the flags-file TEXT: one per line, skipping blank lines and
lines whose first non-blank character is #."
  (loop for line in (uiop:split-string text :separator '(#\Newline))
        for flag = (string-trim '(#\Space #\Tab #\Return) line)
        unless (or (zerop (length flag)) (char= (char flag 0) #\#))
          collect flag))

(defun synthdef-hash-input (name block-size env)
  "What the content hash covers, with the Odin version and flags of the build
environment ENV. Not the synthdef's name: identical bodies
under different names share one library. Printed with standard syntax but
not readably, so a base-string (as FORMAT makes) and a character string with
the same characters print alike, and a NaN or infinity in the IR prints
instead of signalling PRINT-NOT-READABLE."
  (let ((synthdef (find-synthdef name)))
    (with-standard-io-syntax
      (let ((*print-readably* nil))
        (prin1-to-string
         (list :ir (%synthdef-ir synthdef)
               :ugens (%synthdef-ugen-fingerprints synthdef)
               :compiler *compiler-version*
               ;; With :simd nil nothing is vectorised, whatever *VECTORIZE-ACROSS-TIME*.
               :vectorize (and *simd* *vectorize-across-time* t)
               :simd (and *simd* t)
               :abi +synth-abi-version+
               :odin (build-environment-odin-version env)
               :flags (build-environment-flags-text env)
               :block-size block-size
               :target (target-string)))))))

(defvar *default-checks* (make-hash-table :test 'equal :synchronized t)
  "By hash, the synthdefs hashed in this Lisp, ((name . DEFAULT-CHECKs) ...): what
the harness, which opens a library by its path, warns with. Several names can have
one hash, and not the same checks: it doesn't tell a declared default from the same
one undeclared.")

(defun note-default-checks (hash name checks)
  (sb-ext:with-locked-hash-table (*default-checks*)
    (setf (gethash hash *default-checks*)
          (acons name checks (remove name (gethash hash *default-checks*) :key #'car)))))

(defun default-checks-of (hash name)
  "The synthdef of HASH and the DEFAULT-CHECKs to warn of: (values name checks), those
of NAME if it was hashed as HASH. Else those of the one synthdef that was, or, when
there are several, NIL and the checks that all of them have. NIL and NIL for a HASH
that this Lisp never computed, as in a library built by another process."
  (let* ((entries (gethash hash *default-checks*))
         (entry (or (assoc name entries) (and (null (rest entries)) (first entries)))))
    (if entry
        (values (car entry) (cdr entry))
        (values nil (and entries
                         (reduce (lambda (a b) (intersection a b :test #'same-default-p))
                                 entries :key #'cdr))))))

(defun compute-synthdef-hash (synthdef block-size env)
  "The content hash of SYNTHDEF for BLOCK-SIZE under the build environment snapshot
ENV; notes its DEFAULT-CHECKs under it (*DEFAULT-CHECKS*)."
  (let* ((synthdef (find-synthdef synthdef))
         (hash (sha-256-hex (synthdef-hash-input synthdef block-size env))))
    (note-default-checks hash (%synthdef-name synthdef) (%synthdef-default-checks synthdef))
    hash))

(defun synthdef-hash (name block-size)
  "The content hash of synthdef NAME built for BLOCK-SIZE: lowercase hex
SHA-256 of its graph IR, the fingerprint (version, inputs and body) of every
ugen it inlines, *COMPILER-VERSION*,
*VECTORIZE-ACROSS-TIME*, *SIMD* (the :simd build option), the ABI version, the Odin
version, the flags file, the block size and the target. The name is not
part of it, so identical bodies under different names have one hash. The
Odin version and flags file are those of the current build environment
(see REFRESH-BUILD-ENVIRONMENT).

Examples:
(defsynth doc-gain ((amp 1/2)) (out 0 (* amp 3)))
(length (synthdef-hash 'doc-gain 64))
=> 64
(defsynth doc-gain-2 ((amp 1/2)) (out 0 (* amp 3)))
(string= (synthdef-hash 'doc-gain 64) (synthdef-hash 'doc-gain-2 64))
=> T
(string= (synthdef-hash 'doc-gain 64) (synthdef-hash 'doc-gain 128))
=> NIL"
  (check-type block-size (integer 1))
  (compute-synthdef-hash name block-size (current-build-environment)))

;;; PLAY's memo: each synthdef version's hash for each block size.

(defstruct (hash-memo (:constructor make-hash-memo
                          (block-size hash environment simd vectorize compiler-version))
                      (:copier nil) (:predicate nil))
  "SYNTHDEF-HASH of one synthdef object for BLOCK-SIZE, as computed under the
build ENVIRONMENT snapshot and the hash inputs bound in Lisp."
  (block-size 0 :type fixnum :read-only t)
  (hash "" :type simple-string :read-only t)
  (environment nil :read-only t)
  (simd nil :read-only t)
  (vectorize nil :read-only t)
  (compiler-version nil :read-only t))

(defvar *hash-memo* (make-hash-table :test 'eq :weakness :key :synchronized t)
  "Synthdef object (weak, EQ) -> list of HASH-MEMO, at most one per block
size. A redefinition or a propagation installs a new synthdef object, so
an older version's entry is never found for it.")

(declaim (inline hash-memo-valid-p))
(defun hash-memo-valid-p (memo)
  "True if MEMO was computed under the current build environment snapshot
and the current values of the hash inputs bound in Lisp."
  (let ((env (hash-memo-environment memo)))
    (and env
         (eq env (find-build-environment))
         (eq (hash-memo-simd memo) (and *simd* t))
         (eq (hash-memo-vectorize memo) (and *simd* *vectorize-across-time* t))
         (eq (hash-memo-compiler-version memo) *compiler-version*))))

(defun memoized-synthdef-hash (synthdef block-size)
  "SYNTHDEF-HASH of SYNTHDEF (a synthdef object) for BLOCK-SIZE, remembered
for that object and block size while the build environment snapshot and the
hash inputs bound in Lisp (*SIMD*, *VECTORIZE-ACROSS-TIME*,
*COMPILER-VERSION*) are unchanged. A valid entry costs no file-system,
hashing or ASDF work and conses nothing. Otherwise the hash is computed from
the current snapshot (read only if there is none) and remembered. Returns
the hash and the snapshot it was computed under."
  (declare (type fixnum block-size))
  (let ((memo (find block-size (the list (gethash synthdef *hash-memo*))
                    :key #'hash-memo-block-size :test #'eql)))
    (if (and memo (hash-memo-valid-p memo))
        (values (hash-memo-hash memo) (hash-memo-environment memo))
        (let* ((env (current-build-environment))
               (hash (coerce (compute-synthdef-hash synthdef block-size env) 'simple-string))
               (memo (make-hash-memo block-size hash env (and *simd* t)
                                     (and *simd* *vectorize-across-time* t)
                                     *compiler-version*)))
          (sb-ext:with-locked-hash-table (*hash-memo*)
            (setf (gethash synthdef *hash-memo*)
                  (cons memo (remove block-size (gethash synthdef *hash-memo*)
                                     :key #'hash-memo-block-size))))
          (values hash env)))))

;;; Building

(defun synthdef-cache-directory (&optional (env (current-build-environment)))
  "The cache directory: *SYNTHDEF-CACHE-DIRECTORY*, else the default one of the
build environment ENV (the XDG cache home's nami/synthdefs/)."
  (uiop:ensure-directory-pathname
   (or *synthdef-cache-directory* (build-environment-cache-home env))))

(defun default-block-size ()
  "The block size of the running server, else 64 (the engine's default)."
  (if (and (boundp '*server*) *server* (server-alive-p *server*))
      (server-block-size *server*)
      64))

(defun priority-command ()
  "argv prefix running a build at low priority: on macOS taskpolicy at the
clamp *BUILD-QOS* (a QoS cap, so builds yield to the audio engine and the
user's session without being starved); on Linux nice -n 10. NIL if the tool
is missing."
  #+darwin
  (let ((tool "/usr/sbin/taskpolicy"))
    (check-type *build-qos* (member :utility :background))
    (and (probe-file tool)
         (list tool "-c" (string-downcase (symbol-name *build-qos*)))))
  #+linux
  (let ((nice (find-if #'probe-file '("/usr/bin/nice" "/bin/nice"))))
    (and nice (list nice "-n" "10")))
  #-(or darwin linux) nil)

(defvar *scratch-counter* (list 0)
  "Its CAR numbers scratch files, so two threads of one process never share one.")

(defun scratch-suffix ()
  "<pid>-<n>, fresh on every call: unique among this process's threads, and
the pid keeps it apart from other processes sharing the cache."
  (format nil "~D-~D" (%getpid) (sb-ext:atomic-incf (car *scratch-counter*))))

(defun write-file-atomically (path string)
  "Writes STRING to PATH through a temporary file renamed into place."
  (let ((tmp (make-pathname :type (format nil "~A.tmp-~A" (pathname-type path) (scratch-suffix))
                            :defaults path)))
    (with-open-file (s tmp :direction :output :if-exists :supersede :external-format :utf-8)
      (write-string string s))
    (rename-file tmp path)))

(defvar *odin-builds* (list 0)
  "Its CAR counts the `odin build` runs of BUILD-SYNTHDEF in this process.")

(defun odin-build-count ()
  "How many times BUILD-SYNTHDEF has run `odin build` in this process."
  (car *odin-builds*))

;;; Concurrency statistics: how many `odin build` runs are in flight.

(defvar *build-running-lock* (bt2:make-lock :name "nami build statistics"))
(defvar *build-running* 0)
(defvar *build-max-running* 0)

(defvar *build-running-cv* (bt2:make-condition-variable :name "nami build slots"))

(defun note-build-started (limit)
  "Waits until fewer than LIMIT `odin build` runs are in flight in this
process, then counts this one. This is the process-wide cap on builds: every
build, from any thread and any caller, passes through it."
  (bt2:with-lock-held (*build-running-lock*)
    (loop while (>= *build-running* limit)
          do (bt2:condition-wait *build-running-cv* *build-running-lock*))
    (setf *build-max-running* (max *build-max-running* (incf *build-running*)))))

(defun note-build-finished ()
  (bt2:with-lock-held (*build-running-lock*)
    (decf *build-running*)
    (bt2:condition-broadcast *build-running-cv*)))

(defun build-statistics ()
  "Returns a plist: :BUILDS, the `odin build` runs in this process (as
ODIN-BUILD-COUNT), and :MAX-CONCURRENT, the most running at once since the
last RESET-BUILD-STATISTICS.

Examples:
(loop for (key) on (build-statistics) by #'cddr collect key)
=> (:BUILDS :MAX-CONCURRENT)"
  (list :builds (odin-build-count)
        :max-concurrent (bt2:with-lock-held (*build-running-lock*) *build-max-running*)))

(defun reset-build-statistics ()
  "Resets the :MAX-CONCURRENT of BUILD-STATISTICS to the number of builds
running now. Returns NIL.

Examples:
(progn (reset-build-statistics) (getf (build-statistics) :max-concurrent))
=> 0"
  (bt2:with-lock-held (*build-running-lock*)
    (setf *build-max-running* *build-running*))
  nil)

(defun run-odin-build (&key dir source library name flags-text odin-path extra-flags limit)
  "Runs `odin build` on the package directory DIR, whose source is the file
SOURCE (named in errors), at low priority on one thread with at most LIMIT
builds running in the process, and renames the result to LIBRARY (a path in
DIR) once complete, with the Odin executable ODIN-PATH. NAME is what a
SYNTH-BUILD-ERROR names; EXTRA-FLAGS follow the flags of FLAGS-TEXT. Returns
LIBRARY."
  (let* ((scratch (merge-pathnames (format nil "build-~A.~A" (scratch-suffix) (shared-library-extension))
                                   dir))
         (flags (parse-odin-flags flags-text))
         (command (append (priority-command)
                          (list (uiop:native-namestring odin-path)
                                "build" (uiop:native-namestring dir))
                          (unless (member "-build-mode:dll" flags :test #'string=)
                            (list "-build-mode:dll"))
                          (list "-thread-count:1"
                                (format nil "-collection:engine=~A"
                                        (uiop:native-namestring
                                         (merge-pathnames "engine/" (repository-root))))
                                (format nil "-out:~A" (uiop:native-namestring scratch)))
                          flags
                          *extra-odin-flags*
                          extra-flags)))
    (sb-ext:atomic-incf (car *odin-builds*))
    (multiple-value-bind (output error-output code)
        (handler-case
            (progn
              (note-build-started limit)
              (unwind-protect
                   (uiop:run-program command :output :string :error-output :string
                                             :ignore-error-status t)
                (note-build-finished)))
          (error (e)
            (error 'synth-build-error :name name :command command
                                      :output (princ-to-string e)
                                      :source (uiop:native-namestring source))))
      (unless (and (eql code 0) (probe-file scratch))
        (uiop:delete-file-if-exists scratch)
        (error 'synth-build-error :name name :command command
                                  :exit-code code
                                  :output (concatenate 'string output error-output)
                                  :source (uiop:native-namestring source)))
      (rename-file scratch library)
      library)))

(defun hash-directory (hash)
  "<cache>/<hash>/, where the library of HASH is built, or its batch recorded."
  (merge-pathnames (make-pathname :directory (list :relative hash))
                   (synthdef-cache-directory)))

(defun batch-record-file (hash)
  "<cache>/<hash>/batch.path: present when HASH was built in a batch, it
holds the batch library's path relative to the cache directory."
  (merge-pathnames "batch.path" (hash-directory hash)))

(defun cached-library (hash)
  "The complete library holding the descriptor HASH, or NIL: <cache>/<hash>/synth.<ext>
if it exists, else the batch library <cache>/<hash>/batch.path names, if
that exists. Both are written only once their library is complete."
  (let ((own (merge-pathnames (format nil "synth.~A" (shared-library-extension))
                              (hash-directory hash)))
        (record (batch-record-file hash)))
    (or (probe-file own)
        (let ((relative (and (probe-file record)
                             (string-trim '(#\Space #\Newline #\Return)
                                          (uiop:read-file-string record :external-format :utf-8)))))
          (and relative
               (plusp (length relative))
               (probe-file (merge-pathnames relative (synthdef-cache-directory))))))))

(defun build-synthdef-1 (name block-size limit &key (env (current-build-environment)) hash)
  "The build behind BUILD-SYNTHDEF, BUILD-SYNTHDEFS and PLAY. Builds synthdef
NAME for BLOCK-SIZE under the build environment snapshot ENV (default: the
current one; nothing is read from files to hash), with at most LIMIT builds
running in the process, and returns the library's path:
<cache>/<hash>/synth.<ext>, and the hash as a second value. When the hash
is cached (see CACHED-LIBRARY: its own library, or a batch library holding
it) that library is returned without building, so identical bodies under
different names share one build. Otherwise writes <cache>/<hash>/synth.odin
and runs `odin build` (at low priority, one thread); a failure signals
SYNTH-BUILD-ERROR with Odin's output. The library appears under its final
name only once complete. Its descriptor's name is the hash, so the library
holds no user-chosen name. HASH, if given, is the synthdef's hash under ENV
(as MEMOIZED-SYNTHDEF-HASH gives it), so it is not computed again."
  (let* ((synthdef (find-synthdef name))
         (flags-text (build-environment-flags-text env))
         (hash (or hash (compute-synthdef-hash synthdef block-size env)))
         (dir (hash-directory hash))
         (library (merge-pathnames (format nil "synth.~A" (shared-library-extension)) dir)))
    (let ((cached (cached-library hash)))
      (when cached
        (return-from build-synthdef-1 (values cached hash))))
    (ensure-directories-exist dir)
    (let ((source (merge-pathnames "synth.odin" dir)))
      (write-file-atomically
       source
       (with-output-to-string (s)
         (with-standard-io-syntax
           (emit-synthdef s :name hash
                            :loop-ir (lower-to-loop-ir (%synthdef-ir synthdef))
                            :num-outputs (%synthdef-num-outputs synthdef)
                            :hash hash
                            :block-size block-size)
         (write-string (synthdef-source-extra synthdef) s))))
      (values (run-odin-build :dir dir :source source :library library
                              :name (%synthdef-name synthdef) :flags-text flags-text
                              :odin-path (build-environment-odin-path env)
                              :extra-flags (and *build-flags-hook*
                                                (funcall *build-flags-hook* (%synthdef-name synthdef)))
                              :limit limit)
              hash))))

;;; Batches

(defun %build-batch (names &key (block-size (default-block-size)) path
                             (limit (resolve-compile-jobs (profile-setting :compile-jobs)))
                             (env (current-build-environment)))
  "Builds one library holding every synthdef in NAMES (distinct hashes) and
returns its path. Each descriptor's name and hash are that synthdef's own
hash, as BUILD-SYNTHDEF gives it, and its package-level identifiers are
prefixed s<k>_ (k the position in NAMES), so the output is that of a single
build. PATH, the library to write, defaults to <cache>/<hash of the
hashes>/synth.<ext>; its directory is the Odin package, so it should hold
nothing else. Always builds, with at most LIMIT builds running in the
process. In the cache (PATH NIL), once the library is complete, records it
for each hash (see CACHED-LIBRARY), so a later build of any of them is a
cache hit. A failure signals SYNTH-BUILD-ERROR naming the batch. Called by
BUILD-SYNTHDEFS; *BUILD-FLAGS-HOOK*'s flags for every name apply to the batch.
ENV is the build environment snapshot to hash and build with."
  (check-type block-size (integer 1))
  (let* ((synthdefs (mapcar #'find-synthdef names))
         (flags-text (build-environment-flags-text env))
         (loop-irs (mapcar (lambda (d) (lower-to-loop-ir (%synthdef-ir d))) synthdefs))
         (hashes (mapcar (lambda (d) (compute-synthdef-hash d block-size env)) synthdefs))
         (key (sha-256-hex (format nil "~{~A~}" hashes)))
         (library (if path
                      (merge-pathnames path)
                      (merge-pathnames (format nil "~A/synth.~A" key (shared-library-extension))
                                       (synthdef-cache-directory env))))
         (dir (make-pathname :name nil :type nil :version nil :defaults library))
         (source (merge-pathnames "synth.odin" dir)))
    (ensure-directories-exist dir)
    (write-file-atomically
     source
     (with-output-to-string (s)
       (with-standard-io-syntax
         ;; The bodies first: the header holds the integer helpers they call.
         (let* ((*integer-helpers* '())
                (descriptors '())
                (bodies (with-output-to-string (b)
                          (loop for d in synthdefs
                                for lir in loop-irs
                                for hash in hashes
                                for k from 0
                                do (push (emit-synthdef-body b :name hash :loop-ir lir
                                                               :num-outputs (%synthdef-num-outputs d)
                                                               :hash hash :block-size block-size
                                                               :prefix (format nil "s~D_" k))
                                         descriptors)
                                   (write-string (synthdef-source-extra d) b)))))
           (emit-header s (sort (remove-duplicates
                                 (loop for d in synthdefs append (libm-functions-used (%synthdef-ir d)))
                                 :test #'string=)
                                #'string<)
                        (merge-vector-libm-functions (mapcar #'vector-libm-functions loop-irs))
                        (merge-integer-elements (mapcar #'loop-ir-integer-elements loop-irs))
                        *integer-helpers*)
           (write-string bodies s)
           (emit-descriptor-table s (nreverse descriptors))))))
    (run-odin-build :dir dir :source source :library library
                    :name (format nil "batch of ~{~S~^ ~}" (mapcar #'%synthdef-name synthdefs))
                    :flags-text flags-text
                    :odin-path (build-environment-odin-path env)
                    :extra-flags (and *build-flags-hook*
                                      (remove-duplicates
                                       (loop for d in synthdefs
                                             append (funcall *build-flags-hook* (%synthdef-name d)))
                                       :test #'string= :from-end t))
                    :limit limit)
    (unless path
      (let ((relative (format nil "~A/synth.~A" key (shared-library-extension))))
        (dolist (hash hashes)
          (ensure-directories-exist (hash-directory hash))
          (write-file-atomically (batch-record-file hash) relative))))
    library))

;;; Read once at load time, if Odin can be run (else at first use).
(read-build-environment-if-possible :warn nil)
