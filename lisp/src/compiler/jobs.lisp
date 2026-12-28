(in-package #:nami)

;;;; Parallel synthdef builds. Each `odin build` is single-threaded and runs
;;;; at low priority (see PRIORITY-COMMAND); BUILD-SYNTHDEFS runs several at
;;;; once on a pool of threads, as many as the :COMPILE-JOBS profile setting
;;;; allows.

(define-condition synth-build-errors (error)
  ((failures :initarg :failures :reader synth-build-errors-failures))
  (:documentation "Signalled by BUILD-SYNTHDEFS (and BUILD-SYNTHDEFS-SEPARATELY) once every
build has finished, when one or more synthdefs failed to build;
SYNTH-BUILD-ERRORS-FAILURES lists each one's SYNTH-BUILD-ERROR in the order
of the names. The synthdefs that built are cached.

Examples:
(let ((failure (make-condition 'synth-build-error :name 'tone :command '() :output \"\")))
  (search \"1 synthdef build failed: TONE.\"
          (princ-to-string (make-condition 'synth-build-errors :failures (list failure)))))
=> 0")
  (:report (lambda (c s)
             (let ((failures (synth-build-errors-failures c)))
               (format s "~D synthdef build~:P failed: ~{~S~^, ~}."
                       (length failures) (mapcar #'synth-build-error-name failures))
               (dolist (f failures)
                 (format s "~%~%~A" f))))))

(define-condition batched-build-fallback (warning)
  ((names :initarg :names :reader batched-build-fallback-names
          :documentation "The batch's synthdef names, in order.")
   (error :initarg :error :reader batched-build-fallback-error
          :documentation "The batch's SYNTH-BUILD-ERROR."))
  (:documentation "Signalled (with WARN) by BUILD-SYNTHDEFS when a batched
build failed but each of its synthdefs then built on its own, so they are
kept, each in its own library. BATCHED-BUILD-FALLBACK-NAMES and
BATCHED-BUILD-FALLBACK-ERROR read the batch's names and its error. It points
to a compiler bug: the test suites fail on it.

Examples:
(typep (make-condition 'batched-build-fallback :names '(kick snare) :error nil)
       'warning)
=> T")
  (:report (lambda (c s)
             (let ((names (batched-build-fallback-names c)))
               (format s "A batched build of ~D synthdefs (~{~S~^, ~}) failed, but each built ~
on its own; they are now in separate libraries. The batch's error:~%~A"
                       (length names) names (batched-build-fallback-error c))))))

(setf (documentation 'synth-build-errors-failures 'function)
      "Returns the SYNTH-BUILD-ERROR of each synthdef that failed, in the
order of the names given to BUILD-SYNTHDEFS, from the SYNTH-BUILD-ERRORS C.

Examples:
(let ((failure (make-condition 'synth-build-error :name 'tone :command '() :output \"\")))
  (mapcar #'synth-build-error-name
          (synth-build-errors-failures
           (make-condition 'synth-build-errors :failures (list failure)))))
=> (TONE)"
      (documentation 'batched-build-fallback-names 'function)
      "Returns the batch's synthdef names, in order, from the
BATCHED-BUILD-FALLBACK C.

Examples:
(batched-build-fallback-names
 (make-condition 'batched-build-fallback :names '(kick snare) :error nil))
=> (KICK SNARE)"
      (documentation 'batched-build-fallback-error 'function)
      "Returns the batch's SYNTH-BUILD-ERROR from the BATCHED-BUILD-FALLBACK C.

Examples:
(let ((e (make-condition 'synth-build-error :name 'kick :command '() :output \"\")))
  (eq e (batched-build-fallback-error
         (make-condition 'batched-build-fallback :names '(kick) :error e))))
=> T")

;;; How many jobs

(defvar *cpu-count* nil "Cached by AVAILABLE-CPU-COUNT.")

(defun cpu-count-save-hook () (setf *cpu-count* nil))
(pushnew 'cpu-count-save-hook sb-ext:*save-hooks*)

(defun cpu-count-tool ()
  "argv of the command printing the usable CPU count, or NIL. Looked up by
absolute path, not through PATH."
  #+darwin (and (probe-file "/usr/sbin/sysctl") (list "/usr/sbin/sysctl" "-n" "hw.activecpu"))
  #-darwin (let ((nproc (find-if #'probe-file '("/usr/bin/nproc" "/bin/nproc"))))
             (and nproc (list nproc))))

(defun available-cpu-count ()
  "The number of CPUs this process may use: `sysctl -n hw.activecpu` on macOS,
`nproc` (which honours the affinity mask) on Linux. At least 1; if the
count cannot be found, warns once and answers 1."
  (or *cpu-count*
      (setf *cpu-count*
            (let* ((tool (cpu-count-tool))
                   (n (and tool
                           (ignore-errors
                            (parse-integer (uiop:run-program tool :output :string)
                                           :junk-allowed t)))))
              (cond ((and n (>= n 1)) n)
                    (t (warn "Cannot find the CPU count (~:[no tool found~;~:*~A failed~]); ~
assuming 1, so synthdef builds run one at a time. Set :compile-jobs to an integer."
                             (car (cpu-count-tool)))
                       1))))))

(defun resolve-compile-jobs (setting &key (cores (available-cpu-count)) (audio-threads 1))
  "The number of concurrent builds for the :COMPILE-JOBS SETTING. :AUTO is 1
when CORES is at most 4, else (max 1 (min 8 (- cores audio-threads 2))): a
machine with few cores keeps them for audio. An integer is used as given
(at least 1); anything else is an error.

Examples:
(resolve-compile-jobs :auto :cores 4)
=> 1
(resolve-compile-jobs :auto :cores 12)
=> 8
(resolve-compile-jobs 3)
=> 3"
  (cond ((eq setting :auto)
         (if (<= cores 4)
             1
             (max 1 (min 8 (- cores audio-threads 2)))))
        ((typep setting '(integer 1)) setting)
        (t (error "~S is not :AUTO or a positive integer (:compile-jobs)." setting))))

;;; The pool

(defmacro with-captured-specials ((&rest vars) &body body)
  "Returns a function running BODY with VARS bound, in another thread, to
their values in this one."
  (let ((temps (mapcar (lambda (v) (gensym (symbol-name v))) vars)))
    `(let ,(mapcar #'list temps vars)
       (lambda ()
         (let ,(mapcar #'list vars temps)
           ,@body)))))

(defmacro with-build-thread-specials (&body body)
  "WITH-CAPTURED-SPECIALS for a build thread: returns a function running BODY
with every special a synthdef build reads bound to its value in this thread.
The one list of them: each input to the content hash above all (*SIMD*,
*VECTORIZE-ACROSS-TIME*, and *ODIN-PATH* and *ODIN-FLAGS-FILE*, though the
build environment snapshot the caller passes is what the hash uses), since
a build thread that computed another hash would fail its hash check; then
the cache directory, the build's flags, source hook and QoS."
  `(with-captured-specials (*synthdef-cache-directory* *extra-odin-flags* *build-flags-hook*
                            *synthdef-source-hook* *build-qos* *odin-path*
                            *odin-flags-file* *vectorize-across-time* *simd*)
     ,@body))

(defun deal-into-batches (items count)
  "ITEMS split into COUNT contiguous runs, in order, whose lengths differ by
at most one (the longer ones first)."
  (multiple-value-bind (size extra) (floor (length items) count)
    (loop for k below count
          for n = (+ size (if (< k extra) 1 0))
          collect (subseq items 0 n)
          do (setf items (nthcdr n items)))))

(defun hash-under (env name block-size)
  "SYNTHDEF-HASH of NAME for BLOCK-SIZE under the build environment snapshot ENV."
  (compute-synthdef-hash name block-size env))

(defun build-synthdefs (names &key (block-size (default-block-size))
                                (jobs (resolve-compile-jobs (profile-setting :compile-jobs)))
                                split)
  "Builds the synthdefs NAMES for BLOCK-SIZE and returns a list of (library
hash) in the order of NAMES. Names with one hash share one build. By
default, when two or more hashes are not cached they are built together, in
one batched library (%BUILD-BATCH), each under its own hash, so they share
its path. With SPLIT true, the uncached ones are instead dealt into (min
JOBS <their count>) batches, contiguous runs in the order of NAMES whose
sizes differ by at most one, built in parallel; a batch of one is a normal
single build. If a batch fails, its synthdefs are built one by one in
parallel instead (see BUILD-SYNTHDEFS-SEPARATELY): the ones that build are
cached and the failures are signalled together as SYNTH-BUILD-ERRORS, each
with its own error. A failed batch whose synthdefs all build on their own
is reported with the warning BATCHED-BUILD-FALLBACK. JOBS (default: the
:COMPILE-JOBS setting) is the limit on `odin build` runs in the whole
process, the number of batches SPLIT makes at most, and the size of the
fallback's thread pool. An error other than a build failure (a file error,
an error in lowering or emission) is not retried one by one. When the build
runs in the caller's thread (one batch), it propagates as it is. From split
batches built in threads, the first such error is signalled as an ERROR
naming its batch. Reads the build environment first (see
REFRESH-BUILD-ENVIRONMENT).

Examples:
(defsynth doc-gain ((amp 1/2)) (out 0 (* amp 3)))
(defsynth doc-pair ((freq 220)) (out 0 (list (saw freq) (z1 (saw freq)))))
(let ((built (build-synthdefs '(doc-gain doc-pair) :block-size 64)))
  (list (length built)
        (every #'pathnamep (mapcar #'first built))
        (equal (mapcar #'second built)
               (list (synthdef-hash 'doc-gain 64) (synthdef-hash 'doc-pair 64)))))
=> (2 T T)"
  (check-type block-size (integer 1))
  (check-type jobs (integer 1))
  (let ((pending '())                   ; (hash . name) of each uncached hash
        (env (read-build-environment)))
    (dolist (name names)
      (let ((hash (hash-under env name block-size)))
        (unless (or (find hash pending :key #'car :test #'string=)
                    (cached-library hash))
          (push (cons hash name) pending))))
    (setf pending (nreverse pending))
    (let* ((batches (cond ((and split pending) (deal-into-batches pending (min jobs (length pending))))
                          ((>= (length pending) 2) (list pending))))
           (failed-batches '())         ; (names . synth-build-error), each batch of two or more
           (single-failures '())        ; SYNTH-BUILD-ERROR of each failed batch of one
           (other-error nil)            ; (names . condition), a build thread's first other error
           (lock (bt2:make-lock :name "nami batch builds")))
      (flet ((build (batch)
               (let ((batch-names (mapcar #'cdr batch)))
                 (handler-case
                     (if (rest batch)
                         (%build-batch batch-names :block-size block-size :limit jobs :env env)
                         (let ((hash (nth-value 1 (build-synthdef-1 (first batch-names)
                                                                    block-size jobs :env env))))
                           (unless (string= hash (car (first batch)))
                             (error "the build thread's hash ~A differs from the caller's ~A; ~
something affecting the hash is bound differently in build threads"
                                    hash (car (first batch))))))
                   (synth-build-error (e)
                     (bt2:with-lock-held (lock)
                       (if (rest batch)
                           ;; Rebuilt one by one below, which names the failing synthdefs.
                           (push (cons batch-names e) failed-batches)
                           (push e single-failures))))))))
        (if (rest batches)
            ;; In threads, any other error is kept and signalled below; in
            ;; the caller's thread (one batch) it propagates as it is.
            (let ((threads '()))
              (unwind-protect
                   (dolist (batch batches)
                     (push (bt2:make-thread
                            (with-build-thread-specials
                              (handler-case (build batch)
                                (error (e)
                                  (bt2:with-lock-held (lock)
                                    (setf other-error
                                          (or other-error (cons (mapcar #'cdr batch) e)))))))
                            :name "nami synthdef batch build")
                           threads))
                ;; Joined even if starting a later thread failed.
                (mapc #'bt2:join-thread threads)))
            (mapc #'build batches)))
      (when other-error
        (error "Building ~:[synthdef~;the batch of~] ~{~S~^, ~} failed: ~A"
               (rest (car other-error)) (car other-error) (cdr other-error)))
      ;; After the batches every other hash is cached, so this builds only
      ;; the synthdefs of failed batches. A failed batch of one is not rebuilt.
      (flet ((name-of (name) (%synthdef-name (find-synthdef name))))
        (let* ((failed-hashes (loop for batch in batches
                                    when (and (null (rest batch))
                                              (member (name-of (cdr (first batch))) single-failures
                                                      :key #'synth-build-error-name))
                                      collect (car (first batch))))
               (rest-names (remove-if (lambda (name)
                                        (member (hash-under env name block-size) failed-hashes
                                                :test #'string=))
                                      names))
               (failures single-failures)
               (results (handler-case
                            (build-synthdefs-separately rest-names :block-size block-size :jobs jobs
                                                                   :env env)
                          (synth-build-errors (e)
                            (setf failures (append (synth-build-errors-failures e) failures))
                            nil)))
               (symbols (mapcar #'name-of names)))
          (dolist (batch (sort failed-batches #'<
                               :key (lambda (b) (position (first (car b)) names))))
            (unless (some (lambda (f)
                            (member (synth-build-error-name f) (mapcar #'name-of (car batch))))
                          failures)
              (warn 'batched-build-fallback
                    :names (mapcar #'name-of (car batch)) :error (cdr batch))))
          (when failures
            (error 'synth-build-errors
                   :failures (sort failures #'<
                                   :key (lambda (f)
                                          (or (position (synth-build-error-name f) symbols) 0)))))
          results)))))

(defun build-synthdefs-separately (names &key (block-size (default-block-size))
                                           (jobs (resolve-compile-jobs (profile-setting :compile-jobs)))
                                           (env (read-build-environment)))
  "Builds each of the synthdefs NAMES for BLOCK-SIZE in its own library and
returns a list of (library hash) in the order of NAMES; a cached hash
(CACHED-LIBRARY) is not rebuilt. Names with one hash share one build. Waits
for every build; if any failed, then signals SYNTH-BUILD-ERRORS listing the
failures, once the libraries that did build are in the cache. JOBS is both
the size of this call's thread pool and the limit on `odin build` runs in
the whole process: builds from other threads, and BUILD-SYNTHDEF, count
towards it. BUILD-SYNTHDEFS's fallback when a batch fails. ENV is the build
environment snapshot (default: read now)."
  (check-type block-size (integer 1))
  (check-type jobs (integer 1))
  (let* ((hashes (mapcar (lambda (name) (hash-under env name block-size)) names))
         (unique '())
         (results (make-hash-table :test 'equal)) ; hash -> library
         (failures '())
         (other-error nil)             ; (name . condition), the first non-build error
         (lock (bt2:make-lock :name "nami build queue")))
    (loop for name in names for hash in hashes
          do (pushnew (cons hash name) unique :key #'car :test #'string=))
    (setf unique (nreverse unique))
    (flet ((work ()
             (loop
               (let ((job (bt2:with-lock-held (lock) (pop unique))))
                 (unless job (return))
                 (handler-case
                     (multiple-value-bind (library hash) (build-synthdef-1 (cdr job) block-size jobs
                                                                           :env env)
                       ;; The worker computes its own hash; a mismatch would file the
                       ;; wrong library under the caller's hash.
                       (unless (string= hash (car job))
                         (error "the build thread's hash ~A differs from the caller's ~A; ~
something affecting the hash is bound differently in build threads" hash (car job)))
                       (bt2:with-lock-held (lock) (setf (gethash (car job) results) library)))
                   (synth-build-error (e)
                     (bt2:with-lock-held (lock) (push e failures)))
                   (error (e)
                     (bt2:with-lock-held (lock)
                       (setf other-error (or other-error (cons (cdr job) e))))))))))
      (let ((count (min jobs (length unique))))
        (if (<= count 1)
            (work)
            (let ((threads '()))
              (unwind-protect
                   (loop repeat count
                         do (push (bt2:make-thread
                                   (with-build-thread-specials
                                     (work))
                                   :name "nami synthdef build")
                                  threads))
                ;; Joined even if starting a later thread failed.
                (mapc #'bt2:join-thread threads))))))
    (when other-error
      (error "Building synthdef ~S failed: ~A" (car other-error) (cdr other-error)))
    (when failures
      (error 'synth-build-errors
             :failures (sort failures #'<
                             :key (lambda (f) (or (position (synth-build-error-name f) names) 0)))))
    (mapcar (lambda (hash) (list (gethash hash results) hash)) hashes)))

(defun build-synthdef (name &key (block-size (default-block-size)) (simd *simd*))
  "Builds synthdef NAME for BLOCK-SIZE and returns the library's path,
<cache>/<hash>/synth.<ext> (or, if the hash was built in a batch, that
batch's library), and the hash as a second value. A cache hit
returns without building, so identical bodies under different names share
one build. It is one job of the build queue (see BUILD-SYNTHDEFS) and runs in
the calling thread, at low priority and on one thread; a failure signals
SYNTH-BUILD-ERROR with Odin's output. SIMD (default *SIMD*, which is T)
true emits SIMD code: a per-sample region of N >= 2 channels computes them
in #simd[W]f64 lanes (one with a delay line, a runtime loop or a local-feedback
only for a vector at least 32 wide inside one channel, see SYNTHDEF-REGIONS), and
stateless regions are vectorised across time (when *VECTORIZE-ACROSS-TIME*); NIL emits
every channel as scalar code. It is part of the hash, so the two builds are
cached apart; the output is the same, bit for bit. Reads the build environment
first (see REFRESH-BUILD-ENVIRONMENT).

Examples:
(defsynth doc-gain ((amp 1/2)) (out 0 (* amp 3)))
(multiple-value-bind (library hash) (build-synthdef 'doc-gain :block-size 64)
  (list (and (probe-file library) t) (string= hash (synthdef-hash 'doc-gain 64))))
=> (T T)"
  (check-type block-size (integer 1))
  (let ((*simd* (and simd t)))
    (build-synthdef-1 name block-size (resolve-compile-jobs (profile-setting :compile-jobs))
                      :env (read-build-environment))))
