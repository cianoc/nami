(in-package #:nami)

;;;; Server lifecycle: launch the engine process, attach to its shared region
;;;; through the client library, send commands, and resolve their futures
;;;; from a receiver thread.
;;;;
;;;; Threads and locks (the client library allows one sender and one receiver
;;;; at a time, concurrently):
;;;; - Senders (any Lisp thread) are serialised by SEND-LOCK, which also
;;;;   guards the handle: it is detached only while SEND-LOCK is held.
;;;; - The receiver thread is the only caller of ac_recv. It drains replies
;;;;   independently of sending, as the engine stops draining commands while
;;;;   its reply ring is full.
;;;; - STATE-LOCK guards the pending-future table and the alive/released
;;;;   flags. It is never held while taking SEND-LOCK.
;;;; - The engine's stderr is copied line by line to the *ERROR-OUTPUT* of the
;;;;   thread that called BOOT by a drain thread, so the pipe never fills.

(define-condition engine-error (error)
  ((kind :initarg :kind :reader engine-error-kind)
   (node-id :initarg :node-id :initform 0 :reader engine-error-node-id)
   (message :initarg :message :initform "" :reader engine-error-message))
  (:documentation "An ERROR reply from the engine, signalled by AWAIT on the
command's future. ENGINE-ERROR-KIND is the error kind (a keyword, see
DECODE-REPLY), ENGINE-ERROR-NODE-ID the node it concerns (0 for none; for
:LOAD-CHECK-FAILED no node, but the index of a LOAD's entry) and
ENGINE-ERROR-MESSAGE the engine's text.

Examples (engine):
(boot :driver :null)
(handler-case (await (send-command *server* :free-node 999999 -1 0))
  (engine-error (c) (princ-to-string c)))
=> \"Nami engine error :UNKNOWN-NODE (node 999999): unknown node 999999\"
(quit)")
  (:report (lambda (c s)
             (let ((kind (engine-error-kind c))
                   (n (engine-error-node-id c)))
               (format s "Nami engine error ~S~@[ (~A)~]: ~A" kind
                       (cond ((null n) nil)
                             ((eq kind :load-check-failed) (format nil "LOAD entry ~D" n))
                             ((plusp n) (format nil "node ~D" n)))
                       (engine-error-message c))))))

(define-condition engine-gone (error)
  ((pid :initarg :pid :initform nil :reader engine-gone-pid))
  (:documentation "Signalled when a command is sent to a server whose engine is not
running: it exited, was killed, or QUIT was called. The report names the
engine's process ID.

Examples (engine):
(let ((server (boot :driver :null)))
  (quit)
  (handler-case (send-command server :status)
    (engine-gone () :gone)))
=> :GONE")
  (:report (lambda (c s)
             (format s "The Nami engine~@[ (pid ~D)~] is gone." (engine-gone-pid c)))))

(define-condition command-ring-full (error)
  ((seconds :initarg :seconds :reader command-ring-full-seconds))
  (:documentation "Signalled by SEND-COMMAND when the command ring to the engine
stayed full for the retry time (2 s): the engine is not draining commands.
The report names the time.

Examples:
(princ-to-string (make-condition 'command-ring-full :seconds 2))
=> \"The Nami command ring stayed full for 2 s.\"")
  (:report (lambda (c s)
             (format s "The Nami command ring stayed full for ~A s." (command-ring-full-seconds c)))))

(define-condition engine-start-failed (error)
  ((message :initarg :message :reader engine-start-failed-message)
   (exit-code :initarg :exit-code :initform nil :reader engine-start-failed-exit-code)
   (stderr :initarg :stderr :initform nil :reader engine-start-failed-stderr))
  (:documentation "Signalled by BOOT when the engine does not start.
ENGINE-START-FAILED-MESSAGE says why, ENGINE-START-FAILED-EXIT-CODE is the
engine's exit code and ENGINE-START-FAILED-STDERR the end of its standard
error output, a string; both are NIL when no engine process ran.

Examples:
(let ((*engine-path* \"/nonexistent/nami-engine\"))
  (handler-case (boot :driver :null)
    (engine-start-failed (c) (engine-start-failed-exit-code c))))
=> NIL
Examples (engine):
(handler-case (boot :driver :null :block-size 0)
  (engine-start-failed (c) (engine-start-failed-message c)))
=> \"the engine exited before READY\"")
  (:report (lambda (c s)
             (format s "The Nami engine did not start: ~A~@[ (exit code ~D)~]~@[~%engine stderr:~%~A~]"
                     (engine-start-failed-message c)
                     (engine-start-failed-exit-code c)
                     (engine-start-failed-stderr c)))))

(setf (documentation 'engine-error-kind 'function)
      "Returns the kind of the ENGINE-ERROR C, a keyword: :BAD-MESSAGE,
:PROTOCOL-VERSION, :LOAD-FAILED, :UNKNOWN-SYNTHDEF, :UNKNOWN-NODE,
:BAD-PARAM, :NOT-OFFLINE, :IO-ERROR, :INVALID-ARGUMENT, :ARRAY-POOL-FULL
(a SET-PARAM whose array values do not fit in the engine's array pool; see
BOOT's :ARRAY-POOL) or :LOAD-CHECK-FAILED (a synthdef's stability check failed
when it was loaded; ENGINE-ERROR-NODE-ID is then the index of its LOAD entry).

Examples:
(engine-error-kind (make-condition 'engine-error :kind :bad-param))
=> :BAD-PARAM"
      (documentation 'engine-error-node-id 'function)
      "Returns the node ID the ENGINE-ERROR C concerns, or 0 when it concerns
no node. For the kind :LOAD-CHECK-FAILED it is no node ID but the index, from 0,
of the LOAD entry whose synthdef's stability check failed.

Examples (engine):
(boot :driver :null)
(handler-case (await (send-command *server* :free-node 999999 -1 0))
  (engine-error (c) (engine-error-node-id c)))
=> 999999
(quit)"
      (documentation 'engine-error-message 'function)
      "Returns the engine's message for the ENGINE-ERROR C, a string.

Examples (engine):
(boot :driver :null)
(handler-case (await (send-command *server* :new-node 5 \"nope\" -1 0 '()))
  (engine-error (c) (engine-error-message c)))
=> \"unknown synthdef 'nope'\"
(quit)"
      (documentation 'engine-start-failed-message 'function)
      "Returns why the engine did not start, a string, from the
ENGINE-START-FAILED condition C.

Examples:
(let ((*engine-path* \"/nonexistent/nami-engine\"))
  (handler-case (boot :driver :null)
    (engine-start-failed (c) (engine-start-failed-message c))))
=> \"/nonexistent/nami-engine not found (run `make engine`, or set *ENGINE-PATH*)\""
      (documentation 'engine-start-failed-exit-code 'function)
      "Returns the engine's exit code from the ENGINE-START-FAILED condition C,
or NIL when no engine process ran.

Examples (engine):
(handler-case (boot :driver :null :block-size 0)
  (engine-start-failed (c) (engine-start-failed-exit-code c)))
=> 1"
      (documentation 'engine-start-failed-stderr 'function)
      "Returns the end of the engine's standard error output (up to its last
50 lines, as one string) from the ENGINE-START-FAILED condition C, or NIL
when no engine process ran.

Examples (engine):
(handler-case (boot :driver :null :block-size 0)
  (engine-start-failed (c) (engine-start-failed-stderr c)))
=> \"nami-engine: bad --block-size \\\"0\\\": must be a power of two from 1 to 65536\"")

(defvar *server* nil
  "The server BOOT started last, the default server of the functions that
take one; NIL before the first BOOT and after QUIT.

Examples (engine):
(eq (boot :driver :null) *server*)
=> T
(progn (quit) *server*)
=> NIL")

(defvar *servers* '()
  "Every server BOOT started that has not shut down, newest first; guarded by
*SERVERS-LOCK*. Propagation (propagate.lisp) loads changed synthdefs on each.")

(defvar *servers-lock* (bt2:make-lock :name "nami servers"))

(defun live-servers ()
  "The servers of *SERVERS* that are alive."
  (remove-if-not #'server-alive-p (bt2:with-lock-held (*servers-lock*) (copy-list *servers*))))

(defvar *late-print-stream* nil
  "The stream the default notification hook prints :late lines to (the first
line, and the summaries); NIL means the global value of *ERROR-OUTPUT*. Other
notifications always go to *ERROR-OUTPUT*. The hook runs on the receiver
thread, so a test that captures the output sets the global value rather than
binding it.")

(defvar *late-clock*
  (lambda () (/ (%ac-host-now-ns) 1d9))
  "A function of no arguments that returns the time in seconds as a double
float, monotonic. The late printer reads it; tests replace it.")

(defconstant +late-window-seconds+ 1)

(defstruct (late-printer (:constructor make-late-printer ()))
  "The default hook's rate limiter for :late lines. Guarded by LOCK, which
nothing else takes and which is never held while writing."
  (lock (bt2:make-lock :name "nami late printer"))
  (window-start nil)                    ; when the current one-second window opened
  (pending 0 :type fixnum)              ; late events since the last printed line
  (worst-ms 0d0 :type double-float))

(defvar *late-printer* (make-late-printer)
  "The late printer shared by every server in the process. Lines from different
servers' receivers can be printed out of order.")

(defun write-late-line (line)
  "Writes LINE, a string, as an nami line to the late print stream. Call
without the printer's lock held."
  (let ((stream (or *late-print-stream* *error-output*)))
    (format stream "~&nami: ~A~%" line)
    (force-output stream)))

(defun take-late-summary (printer now)
  "The pending summary as a string, after resetting the printer's pending
state and opening a new window at NOW. The state is reset before anything is
written, so a failed write drops the summary instead of retrying it. Call with
the printer's lock held."
  (prog1 (format nil "~D late event~:P in the last ~,1F s, worst ~,2F ms late"
                 (late-printer-pending printer)
                 (- now (late-printer-window-start printer))
                 (late-printer-worst-ms printer))
    (setf (late-printer-window-start printer) now
          (late-printer-pending printer) 0
          (late-printer-worst-ms printer) 0d0)))

(defun note-late-event (ms node-id &optional (printer *late-printer*))
  "Records one late event of MS milliseconds on NODE-ID. The first event after
a quiet second prints at once and opens a one-second window; later events in
the window are only counted. An event that arrives after the window has passed
with events pending first prints their summary line, and is then counted in
the new window. The lines are written after the printer's lock is released."
  (let ((lines '()))
    (bt2:with-lock-held ((late-printer-lock printer))
      (let* ((now (funcall *late-clock*))
             (start (late-printer-window-start printer))
             (expired (and start (>= now (+ start +late-window-seconds+)))))
        (when (and expired (plusp (late-printer-pending printer)))
          (push (take-late-summary printer now) lines)
          (setf expired nil))
        (if (or (null start) expired)
            (progn (push (format nil "late by ~,2F ms (node ~D)" ms node-id) lines)
                   (setf (late-printer-window-start printer) now))
            (progn (incf (late-printer-pending printer))
                   (setf (late-printer-worst-ms printer)
                         (max (late-printer-worst-ms printer) (coerce ms 'double-float)))))))
    (mapc #'write-late-line (nreverse lines))
    nil))

(defun flush-late-summary (&optional force (printer *late-printer*))
  "Prints the pending summary if its window has passed (or at once when FORCE
is true). The receiver calls it on each wake-up, and QUIT with FORCE, so no
count is lost. Returns true if it printed. A failed write signals the error
after the pending state has been reset."
  (when (plusp (late-printer-pending printer)) ; unlocked peek; rechecked below
    (let ((line (bt2:with-lock-held ((late-printer-lock printer))
                  (let ((now (funcall *late-clock*)))
                    (when (and (plusp (late-printer-pending printer))
                               (or force (>= now (+ (late-printer-window-start printer)
                                                    +late-window-seconds+))))
                      (take-late-summary printer now))))))
      (when line
        (write-late-line line)
        t))))

(defun flush-late-summary-safely (server &optional force)
  "FLUSH-LATE-SUMMARY, with a failure logged on SERVER as NOTIFY logs a hook
failure instead of signalled. For the receiver thread and QUIT."
  (handler-case (flush-late-summary force)
    (error (e) (log-message server "printing the late summary failed: ~A" e))))

(defun default-notification-hook (notification)
  "The default value of *NOTIFICATION-HOOK*. A :late notification prints the
first line at once, \"nami: late by X ms (node N)\", then at most one line
per second: \"nami: K late events in the last T s, worst X ms late\". The
receiver prints a pending summary when its second has passed, and QUIT prints
it too. (ENGINE-STATUS) gives the exact count. The limit, the summary and
QUIT's flush apply across all servers in the process, not to each server.
Anything else is printed as is.

After BOOT, when no late line was printed in the last second,
(funcall #'default-notification-hook '(:late :node-id 3 :late-ms 2.5))
prints nami: late by 2.50 ms (node 3)."
  (if (eq (first notification) :late)
      (note-late-event (getf (rest notification) :late-ms 0) (getf (rest notification) :node-id))
      (progn
        (format *error-output* "~&nami: ~S~%" notification)
        (force-output *error-output*))))

(defvar *notification-hook* #'default-notification-hook
  "A function of one plist, called on the receiver thread for each
notification: (:late :node-id n :late-by k :late-ms m) (K in frames, M in
milliseconds), or (:error :kind k :node-id n
:message m) for an ERROR that answers no request. It must not define ugens
or synthdefs (DEFUGEN, DEFSYNTH, PROPAGATE-UGEN): a propagation awaits its
LOAD replies on this thread while holding the lock definitions take (see
*DEFINITION-LOCK*). An error it signals is logged and the notification is
dropped.

It must not wait for an engine reply, because only the receiver thread
delivers replies: not ENGINE-STATUS (which signals an error at once when called
here), and not a PLAY that has to load a synthdef.

The hook runs on the receiver thread, so it sees the global value: set it
with SETF, not LET. For example, (setf *notification-hook* (lambda (n) (when
(eq (first n) :late) (push n my-late-events)))) sees every late
notification, with no rate limit. Its default is DEFAULT-NOTIFICATION-HOOK.

Examples:
(functionp *notification-hook*)
=> T")

(defconstant +recv-timeout-ms+ 50)
(defconstant +send-retry-seconds+ 2)
(defconstant +ready-timeout-seconds+ 5)
(defconstant +exit-wait-seconds+ 2)
(defconstant +stderr-tail-lines+ 50)

(defstruct (server (:constructor %make-server))
  "A running (or finished) engine process and the client's connection to it,
made by BOOT. Its readers give what the engine reported at HELLO:
SERVER-SAMPLE-RATE, SERVER-BLOCK-SIZE, SERVER-NUM-OUTPUTS,
SERVER-OUTPUT-LATENCY, SERVER-DEVICE-LATENCY, SERVER-CALLBACK-PERIOD and
SERVER-CLIENT-ID; and how it was started: SERVER-PROCESS, SERVER-SHM-NAME and
SERVER-SOCKET-PATH.

Examples (engine):
(typep (boot :driver :null) 'server)
=> T
(quit)"
  process
  shm-name
  socket-path
  (handle nil)
  (log *error-output*)
  (send-lock (bt2:make-lock :name "nami send"))
  ;; Guards the handle for NOW's timing reads, so NOW never waits behind a
  ;; sender. Lock order: send-lock, then timing-lock.
  (timing-lock (bt2:make-lock :name "nami timing"))
  (last-now nil)                        ; the last value NOW returned (under timing-lock)
  (last-client-time nil)                ; the last value CLIENT-TIME returned (under timing-lock)
  (state-lock (bt2:make-lock :name "nami state"))
  (pending (make-hash-table))
  (next-id 0 :type (unsigned-byte 64))
  (alive t)
  (released nil)
  (closed nil)
  (stop nil)
  (receiver nil)
  (stderr-thread nil)
  (stderr-tail '())
  (unmatched-replies 0)                 ; replies with no pending future (tests check 0)
  (ring-full-retries 0)                 ; ac_send calls that found the command ring full
  (profile :live)                       ; see profile.lisp
  (profile-overrides '())
  sample-rate
  block-size
  num-outputs
  output-latency
  (device-latency 0)                    ; D, frames (HELLO_OK)
  (callback-period 0)                   ; frames (HELLO_OK)
  ;; The global random seed, as this client last set it (BOOT's :SEED,
  ;; SET-RANDOM-SEED); the engine's too, unless a SET-RANDOM-SEED timed out.
  (global-seed 0 :type (unsigned-byte 64))
  ;; :LATE notifications the receiver has received (it alone increments it).
  (late-notifications-received 0 :type sb-ext:word)
  client-id
  ;; Nodes and synthdefs (nodes.lisp): NODES-LOCK guards the counter, the
  ;; node table, the free times and their heap; LOAD-LOCK the name bindings.
  (nodes-lock (bt2:make-lock :name "nami nodes"))
  (node-counter 0 :type (unsigned-byte 48))
  ;; Node id -> synthdef, for the nodes PLAY started that are not yet past
  ;; their free time.
  (node-synthdefs (make-hash-table))
  ;; Node id -> its free time (seconds, a real), for those of them a FREE
  ;; was sent for.
  (node-free-times (make-hash-table))
  ;; A binary min-heap of (free time, node id) pairs ordered by free time, in
  ;; two parallel vectors (grown by doubling, never shrunk: the capacity
  ;; stays at the peak after a burst): one pair per FREE sent whose time has
  ;; not passed. A pair whose time is no longer its node's free time (an
  ;; earlier FREE replaced it) is stale, skipped when popped; FREE compacts
  ;; the heap when over half its pairs are stale (nodes.lisp).
  (free-heap-times (make-array 64) :type simple-vector)
  (free-heap-nodes (make-array 64) :type simple-vector)
  (free-heap-size 0 :type fixnum)
  (load-lock (bt2:make-lock :name "nami synthdef loads"))
  ;; Display name -> the hash last sent in a LOAD_SYNTHDEF for it.
  (def-hashes (make-hash-table :test 'equal)))

(defmethod print-object ((s server) stream)
  (print-unreadable-object (s stream :type t :identity t)
    (format stream "~A ~:[dead~;alive~]" (server-shm-name s) (server-alive s))))

(setf (documentation 'server-process 'function)
      "Returns the engine process of SERVER, a UIOP process-info object.

Examples (engine):
(uiop:process-alive-p (server-process (boot :driver :null)))
=> T
(quit)"
      (documentation 'server-shm-name 'function)
      "Returns the name of SERVER's shared-memory region, a string starting
with \"/nmi-\", which BOOT passed to the engine.

Examples (engine):
(subseq (server-shm-name (boot :driver :null)) 0 5)
=> \"/nmi-\"
(quit)"
      (documentation 'server-socket-path 'function)
      "Returns the path of the socket SERVER's engine reported in its READY
line, a string; the client library attaches through it.

Examples (engine):
(stringp (server-socket-path (boot :driver :null)))
=> T
(quit)"
      (documentation 'server-sample-rate 'function)
      "Returns the sample rate of SERVER's engine in Hz, a double-float, as
reported at HELLO.

Examples (engine):
(server-sample-rate (boot :driver :null :sample-rate 44100))
=> 44100.0d0
(quit)"
      (documentation 'server-block-size 'function)
      "Returns the block size of SERVER's engine in frames, as reported at
HELLO.

Examples (engine):
(server-block-size (boot :driver :null :block-size 128))
=> 128
(quit)"
      (documentation 'server-num-outputs 'function)
      "Returns the number of output channels of SERVER's engine, as reported
at HELLO.

Examples (engine):
(server-num-outputs (boot :driver :null :outputs 4))
=> 4
(quit)"
      (documentation 'server-output-latency 'function)
      "Returns the output latency L of SERVER's engine in frames, as reported
at HELLO: the engine renders an event scheduled for speaker time t at render
time t - L. (SAMPLES n) times are render positions, so the client adds L to
them. The null driver reports 0.

Examples (engine):
(server-output-latency (boot :driver :null))
=> 0
(quit)"
      (documentation 'server-client-id 'function)
      "Returns the ID the engine gave SERVER's client at HELLO, an integer.

Examples (engine):
(integerp (server-client-id (boot :driver :null)))
=> T
(quit)")

(setf (documentation 'server-device-latency 'function)
      "The device latency D of SERVER's engine, in frames at the engine's
sample rate, as reported at HELLO: from the callback's entry until its first
frame is heard. The null driver reports 0 unless SERVER was booted with
:REPORT-LATENCY.

Examples (engine):
(server-device-latency (boot :driver :null :report-latency 512))
=> 512
(quit)")

(setf (documentation 'server-callback-period 'function)
      "The callback period of SERVER's audio device, in frames at the engine's
sample rate, as reported at HELLO. The null driver reports 0 unless SERVER
was booted with :REPORT-PERIOD. When the device reports no period, the block
size is reported instead (the engine warns at boot); :REPORT-PERIOD :NONE
makes the null driver take that path.

Examples (engine):
(server-callback-period (boot :driver :null :report-period 256))
=> 256
(quit)
(server-callback-period (boot :driver :null :report-period :none))
=> 64
(quit)")

(defun server-required-lead (&optional (server *server*))
  "The lead an event needs, in frames: SERVER's device latency D plus one
callback period (SERVER-DEVICE-LATENCY plus SERVER-CALLBACK-PERIOD, both from
HELLO). An event sent later than its onset minus this lead is late. Unlike
this function, SERVER-DEVICE-LATENCY and SERVER-CALLBACK-PERIOD take the
server explicitly (they are accessors of SERVER).

Examples (engine):
(boot :driver :null :report-latency 512 :report-period 256)
(server-required-lead)
=> 768
(quit)"
  (check-type server server)
  (+ (server-device-latency server) (server-callback-period server)))

(defun server-alive-p (server)
  "Returns true while SERVER's engine is running and attached, else NIL.

Examples (engine):
(let ((server (boot :driver :null)))
  (list (server-alive-p server) (progn (quit) (server-alive-p server))))
=> (T NIL)"
  (and (server-alive server) t))

(defun log-message (server format-control &rest args)
  (ignore-errors
   (let ((s (server-log server)))
     (format s "~&nami: ~?~%" format-control args)
     (force-output s))))

(defun server-pid (server)
  (ignore-errors (uiop:process-info-pid (server-process server))))

;;; Shm names

(defvar *shm-counter* 0)
(defvar *shm-counter-lock* (bt2:make-lock :name "nami shm counter"))

(defun next-shm-name ()
  "A fresh name /nmi-<lisp pid>-<counter> (at most 31 characters)."
  (format nil "/nmi-~D-~D" (%getpid)
          (bt2:with-lock-held (*shm-counter-lock*) (incf *shm-counter*))))

;;; Releasing the engine's resources

(defun release-engine (server)
  "Called once the engine has exited (or been killed): marks the server dead,
removes the shm name and socket file the engine may have left behind, fails
every pending future with ENGINE-GONE and detaches. Idempotent."
  (let ((pending '()))
    (bt2:with-lock-held ((server-state-lock server))
      (when (server-released server)
        (return-from release-engine nil))
      (setf (server-alive server) nil
            (server-released server) t)
      (maphash (lambda (id f) (declare (ignore id)) (push f pending)) (server-pending server))
      (clrhash (server-pending server)))
    ;; Ruling 15: a killed engine cannot unlink its names; nobody else will.
    (ignore-errors (%shm-unlink (server-shm-name server)))
    (when (server-socket-path server)
      (ignore-errors (uiop:delete-file-if-exists (server-socket-path server))))
    (let ((pid (server-pid server)))
      (dolist (f pending)
        (fail f (make-condition 'engine-gone :pid pid))))
    (bt2:with-lock-held ((server-send-lock server))
      (bt2:with-lock-held ((server-timing-lock server))
        (when (server-handle server)
          (%ac-detach (server-handle server))
          (setf (server-handle server) nil))))
    t))

;;; Sending

(defun unregister (server id)
  (bt2:with-lock-held ((server-state-lock server))
    (remhash id (server-pending server))))

(defun send-command (server type &rest fields)
  "Encodes and sends a command (see ENCODE-COMMAND for TYPE and FIELDS) and
returns its future. While the command ring is full, retries every 1 ms for up
to 2 s, then signals COMMAND-RING-FULL. Signals ENGINE-GONE if the engine is
not running.

The low-level protocol layer: a NEW_NODE or LOAD_SYNTHDEF sent with it
bypasses PLAY's rule (a node never starts on a version the client has not
successfully loaded on that server) and does not update the client's record
of loaded versions (nodes.lisp).

Examples (engine):
(boot :driver :null)
(getf (await (send-command *server* :status)) :late-events)
=> 0
(quit)"
  (declare (dynamic-extent fields))
  (bt2:with-lock-held ((server-send-lock server))
    (let* ((id (incf (server-next-id server)))
           (octets (apply #'encode-command type id fields))
           (future (make-future id))
           (deadline (+ (get-internal-real-time)
                        (* +send-retry-seconds+ internal-time-units-per-second))))
      ;; Registered before sending: the reply may arrive before ac_send returns.
      (bt2:with-lock-held ((server-state-lock server))
        (unless (server-alive server)
          (error 'engine-gone :pid (server-pid server)))
        (setf (gethash id (server-pending server)) future))
      (loop
        (let ((handle (server-handle server)))
          (unless (and handle (server-alive server))
            (unregister server id)
            (error 'engine-gone :pid (server-pid server)))
          (case (%ac-send handle octets)
            (1 (return future))
            (0 (incf (server-ring-full-retries server))
               (when (> (get-internal-real-time) deadline)
                 (unregister server id)
                 (error 'command-ring-full :seconds +send-retry-seconds+))
               (sleep 0.001))
            (t (unregister server id)
             (error "ac_send failed for request ~D (~D bytes)." id (length octets)))))))))

;;; Receiving

(defun notify (server notification)
  (handler-case (funcall *notification-hook* notification)
    (error (e) (log-message server "notification hook failed on ~S: ~A" notification e))))

(defun handle-reply (server reply)
  (let ((type (getf reply :type))
        (id (getf reply :request-id)))
    (if (eq type :late)
        (progn
          (sb-ext:atomic-incf (server-late-notifications-received server))
          (let ((late-by (getf reply :late-by)))
            (notify server (list :late :node-id (getf reply :node-id) :late-by late-by
                                       :late-ms (/ (* 1000d0 late-by) (server-sample-rate server))))))
        (let ((future (bt2:with-lock-held ((server-state-lock server))
                        (let ((f (gethash id (server-pending server))))
                          (when f (remhash id (server-pending server)))
                          f))))
          (cond
            ((and (null future) (eq type :error) (zerop id))
             (notify server (list :error :kind (getf reply :kind) :node-id (getf reply :node-id)
                                         :message (getf reply :message))))
            ((null future)
             (bt2:with-lock-held ((server-state-lock server))
               (incf (server-unmatched-replies server)))
             (log-message server "reply for no pending request: ~S" reply))
            ((eq type :ok) (fulfil future t))
            ((member type '(:hello-ok :status-ok)) (fulfil future (cddddr reply)))
            ((eq type :error)
             (fail future (make-condition 'engine-error :kind (getf reply :kind)
                                                        :node-id (getf reply :node-id)
                                                        :message (getf reply :message)))))))))

(defun copy-foreign-octets (buffer n)
  (let ((v (make-array n :element-type '(unsigned-byte 8))))
    (dotimes (i n v)
      (setf (aref v i) (cffi:mem-aref buffer :uint8 i)))))

(defun receiver-loop (server)
  "Receives and dispatches replies until SHUTDOWN sets STOP. If it stops for
any other reason (the engine exited, ac_recv rejected its arguments, or an
error), it releases the engine, so every pending future fails with
ENGINE-GONE instead of waiting forever."
  (let* ((capacity (* 128 1024))
         (buffer (cffi:foreign-alloc :uint8 :count capacity)))
    (unwind-protect
         (handler-case
             (loop
               (when (server-stop server) (return))
               (flush-late-summary-safely server)
               (let ((n (%ac-recv (server-handle server) buffer capacity +recv-timeout-ms+)))
                 (cond
                   ((plusp n)
                    (handler-case (handle-reply server (decode-reply (copy-foreign-octets buffer n)))
                      (error (e) (log-message server "dropped a reply: ~A" e))))
                   ((zerop n)
                    (unless (uiop:process-alive-p (server-process server))
                      (return)))
                   ((= n +recv-invalid+)
                    (log-message server "ac_recv rejected its arguments; receiver stopping")
                    (return))
                   (t                   ; -needed: grow; the message stays in the ring
                    (cffi:foreign-free buffer)
                    (setf buffer nil
                          capacity (- n)
                          buffer (cffi:foreign-alloc :uint8 :count capacity))))))
           (serious-condition (e)
             (log-message server "receiver failed: ~A" e)))
      (when buffer (cffi:foreign-free buffer))
      ;; SHUTDOWN joins this thread and then releases; otherwise nobody else
      ;; would. RELEASE-ENGINE is idempotent, and this thread is no longer in
      ;; ac_recv, so detaching here cannot race it.
      (unless (server-stop server)
        (flush-late-summary-safely server t)
        (ignore-errors (release-engine server))))))

;;; Boot

(defun start-stderr-drain (server stream)
  (setf (server-stderr-thread server)
        (bt2:make-thread
         (lambda ()
           (ignore-errors
            (loop for line = (read-line stream nil nil)
                  while line
                  do (bt2:with-lock-held ((server-state-lock server))
                       (push line (server-stderr-tail server))
                       (when (> (length (server-stderr-tail server)) +stderr-tail-lines+)
                         (setf (server-stderr-tail server)
                               (subseq (server-stderr-tail server) 0 +stderr-tail-lines+))))
                     (ignore-errors
                      (write-line line (server-log server))
                      (force-output (server-log server))))))
         :name "nami engine stderr")))

(defun stderr-text (server)
  (let ((lines (bt2:with-lock-held ((server-state-lock server))
                 (reverse (server-stderr-tail server)))))
    (and lines (format nil "~{~A~^~%~}" lines))))

(defun read-ready-line (server)
  "The engine's READY line, or signals ENGINE-START-FAILED after
+READY-TIMEOUT-SECONDS+ or if stdout closes first."
  (let ((f (make-future))
        (out (uiop:process-info-output (server-process server))))
    (bt2:make-thread
     (lambda ()
       (handler-case
           (let ((line (read-line out nil nil)))
             (if line
                 (fulfil f line)
                 (fail f (make-condition 'engine-start-failed :message "the engine exited before READY"))))
         (error (e) (fail f e))))
     :name "nami READY reader")
    (handler-case (await f :timeout +ready-timeout-seconds+)
      (future-timeout ()
        (error 'engine-start-failed
               :message (format nil "no READY line within ~D s" +ready-timeout-seconds+))))))

(defun format-number-arg (x)
  (if (integerp x) (princ-to-string x) (format nil "~F" (float x 1d0))))

(defun plusp-length (string)
  (plusp (length string)))

(declaim (ftype function read-build-environment-if-possible)) ; compiler/build.lisp

(defun boot (&key (driver :miniaudio) (sample-rate 48000) (block-size 64) (outputs 2) device
                  (profile :live) (overrides '()) report-latency report-period array-pool (seed 0))
  "Starts an engine process, connects to it and says HELLO. Returns the
server and sets *SERVER*. DRIVER is :MINIAUDIO or :NULL. DEVICE (a string,
:MINIAUDIO only) picks the playback device by a case-insensitive match on its
name: a name equal to DEVICE, else the one name containing it; NIL is the
default device. Signals ENGINE-START-FAILED if the engine does not start
(the engine's message lists the device names when DEVICE matches none, or
several). PROFILE is a key of *SERVER-PROFILES* and OVERRIDES a plist of
that profile's settings (see PROFILE-SETTING); an unknown one is an error
naming the valid ones. Reads the build environment (see
REFRESH-BUILD-ENVIRONMENT).

ARRAY-POOL (values, from 64 to 2^26; default NIL, which is 262144, 2 MiB)
sizes the engine's array pool, where the values of an array parameter's
SET-PARAM wait until the sample they apply at. It is rounded up to a
multiple of 64. A SET-PARAM whose values do not fit in what is free is
refused: its future fails with an ENGINE-ERROR of kind :ARRAY-POOL-FULL
whose message names the array pool.

REPORT-LATENCY and REPORT-PERIOD (frames, from 0 to 2^32 - 1; default NIL,
which is 0) are for the :NULL driver only, for tests: they set the device
latency and callback period the engine reports at HELLO (see
SERVER-DEVICE-LATENCY, SERVER-CALLBACK-PERIOD and SERVER-REQUIRED-LEAD) and
change nothing else. REPORT-PERIOD :NONE acts like a device that reports no
period: the engine reports the block size as the period and warns at boot
that the required lead may be understated. Given with :MINIAUDIO, either is
an error.

SEED, an (unsigned-byte 64) (default 0), is the global random seed, from
which every node's random ugens are seeded (see SET-RANDOM-SEED); anything
else is a TYPE-ERROR, before the engine starts.

For example, (boot) starts a real-time engine on the default device and
(boot :device \"BlackHole\") one on the device whose name contains
\"BlackHole\". The :NULL driver renders offline, with no audio device.

Examples (engine):
(server-sample-rate (boot :driver :null))
=> 48000.0d0
(quit)
(boot :driver :null :report-latency 512 :report-period 256)
(server-required-lead)
=> 768
(quit)
(boot :driver :null :seed 42)
(server-seed)
=> 42
(quit)"
  (check-type driver (member :miniaudio :null))
  (check-type seed (unsigned-byte 64))
  (check-profile-overrides profile overrides)
  (check-type device (or null (and string (satisfies plusp-length))))
  (check-type report-latency (or null (unsigned-byte 32)))
  (check-type report-period (or null (unsigned-byte 32) (eql :none)))
  (check-type array-pool (or null (integer 64 #.(expt 2 26))))
  (when (and device (not (eq driver :miniaudio)))
    (error "~S ~S needs ~S ~S." :device device :driver :miniaudio))
  (loop for (option value) on (list :report-latency report-latency :report-period report-period) by #'cddr
        when (and value (not (eq driver :null)))
          do (error "~S is for the null driver only (~S ~S); ~S ~S reports the device's own latency and period."
                    option :driver :null :driver driver))
  (load-client-library)
  ;; The build environment (see REFRESH-BUILD-ENVIRONMENT); the engine does
  ;; not need Odin, so a failed read only warns here.
  (read-build-environment-if-possible)
  (let ((engine (uiop:native-namestring (engine-path)))
        (name (next-shm-name)))
    (unless (probe-file engine)
      (error 'engine-start-failed
             :message (format nil "~A not found (run `make engine`, or set ~S)" engine '*engine-path*)))
    (let* ((process (uiop:launch-program
                     (list* engine "--shm" name
                            "--sample-rate" (format-number-arg sample-rate)
                            "--block-size" (format-number-arg block-size)
                            "--outputs" (format-number-arg outputs)
                            "--driver" (string-downcase (symbol-name driver))
                            (append
                             (when device (list "--device" device))
                             (when report-latency (list "--report-latency" (format-number-arg report-latency)))
                             (when array-pool (list "--array-pool" (format-number-arg array-pool)))
                             (when report-period
                               (list "--report-period" (if (eq report-period :none)
                                                           "none"
                                                           (format-number-arg report-period))))))
                     :input :stream :output :stream :error-output :stream))
           (server (%make-server :process process :shm-name name :log *error-output*
                                  :profile profile :profile-overrides (copy-list overrides)))
           (ok nil))
      (start-stderr-drain server (uiop:process-info-error-output process))
      (unwind-protect
           (handler-bind
               ((engine-start-failed
                  (lambda (c)
                    ;; Add the exit code and stderr, once the engine is gone.
                    (unless (engine-start-failed-stderr c)
                      (shutdown server)
                      (error 'engine-start-failed
                             :message (engine-start-failed-message c)
                             :exit-code (ignore-errors (uiop:wait-process process))
                             :stderr (or (stderr-text server) "(empty)"))))))
             (let* ((line (read-ready-line server))
                    (words (uiop:split-string line :separator " ")))
               (unless (and (= (length words) 3)
                            (string= (first words) "READY")
                            (string= (second words) name))
                 (error 'engine-start-failed :message (format nil "unexpected first line ~S" line)))
               (setf (server-socket-path server) (third words))
               (let ((handle (%ac-attach name (third words))))
                 (unless handle
                   (error 'engine-start-failed
                          :message (format nil "ac_attach failed for ~A ~A" name (third words))))
                 (setf (server-handle server) handle))
               (setf (server-receiver server)
                     (bt2:make-thread (lambda () (receiver-loop server)) :name "nami receiver"))
               (let ((hello (await (send-command server :hello +protocol-version+) :timeout 5)))
                 (setf (server-client-id server) (getf hello :client-id)
                       (server-sample-rate server) (getf hello :sample-rate)
                       (server-block-size server) (getf hello :block-size)
                       (server-num-outputs server) (getf hello :num-outputs)
                       (server-output-latency server) (getf hello :output-latency)
                       (server-device-latency server) (getf hello :device-latency)
                       (server-callback-period server) (getf hello :callback-period)))
               ;; The engine starts with the global seed 0.
               (unless (zerop seed)
                 (await (send-command server :set-seed seed) :timeout 5)
                 (setf (server-global-seed server) seed))
               (setf ok t)))
        (unless ok
          (shutdown server)))
      (bt2:with-lock-held (*servers-lock*) (push server *servers*))
      (setf *server* server))))

;;; Random seeds (docs/spec.md, "Random numbers")

(defun set-random-seed (n &key (server *server*))
  "Sets SERVER's global random seed to N, an (unsigned-byte 64), and
returns N. It applies to nodes whose PLAY the engine receives after it:
each seeds its random ugens from N and its node ID (or from the :SEED given
to PLAY), so a score renders the same numbers on every run until the seed
changes. Nodes already running, and one already scheduled for a later time,
keep the seed they were given. Waits up to 5 s for the engine's reply.
Signals a TYPE-ERROR naming N for anything but an (unsigned-byte 64), such
as -1, 2^64 or 1.5, before anything is sent: the seed stays as it was.
Signals an error when no server is running. If the reply doesn't come in time the wait's error is
signalled and the engine may or may not have taken N, while SERVER-SEED
still returns the old seed: call SET-RANDOM-SEED again.

Examples (engine):
(boot :driver :null)
(set-random-seed 1234)
=> 1234
(server-seed)
=> 1234
(quit)"
  (check-type n (unsigned-byte 64))
  (unless server
    (error "No server is running (*SERVER* is NIL); start one with BOOT."))
  (check-type server server)
  (await (send-command server :set-seed n) :timeout 5)
  (setf (server-global-seed server) n))

(defun server-seed (&key (server *server*))
  "SERVER's global random seed, an (unsigned-byte 64), as the client last
set it: 0 after a plain BOOT, BOOT's :SEED, or the last SET-RANDOM-SEED.
The pattern player takes it as its session seed, so patterns and synths
share one seed. Signals an error when no server is running.

Examples (engine):
(boot :driver :null)
(server-seed)
=> 0
(quit)"
  (unless server
    (error "No server is running (*SERVER* is NIL); start one with BOOT."))
  (check-type server server)
  (server-global-seed server))

;;; Status

(defun engine-status (&optional (server *server*))
  "Asks SERVER's engine for its status (a STATUS round trip) and returns a
plist of counts, all integers:

  :CALLBACKS            device callbacks with at least one frame
  :LATE-CALLBACKS       callbacks more than 1.5 periods after the previous one
  :LIKELY-UNDERRUNS     times the frames delivered fell behind wall-clock time
                        x the sample rate by more than the device buffer
  :WORST-GAP-NS         the longest time between two callbacks, nanoseconds
  :OVERSIZED-CALLBACKS  callbacks asking for more frames than the engine's
                        block adapter holds (the excess was played as silence)
  :LATE-EVENTS          every late event the engine's RT thread detected,
                        including those whose notification was dropped
  :LATE-NOTIFICATIONS-DROPPED
                        late notifications the engine dropped: those dropped
                        because the RT thread's list of pending late reports
                        was full (the engine's Engine.late_dropped), plus
                        those dropped because the ring from the RT thread to
                        the control thread was full
                        (Control_Rt.late_reports_dropped)
  :LATE-NOTIFICATIONS-RECEIVED
                        :LATE notifications this client has received from
                        SERVER (counted by the receiver, before
                        *NOTIFICATION-HOOK* runs)

The fields are separate relaxed reads of the engine's counters, not one
snapshot: under load they can differ by what happens between the reads.
The first five are the device health estimates (miniaudio reports no
xruns); the null driver has no device and reports 0 for them. Waits up to 5
s for the reply (FUTURE-TIMEOUT); signals ENGINE-GONE if the engine is not
running. Called on SERVER's receiver thread (for example from
*NOTIFICATION-HOOK*) it signals an error at once, since that thread is the one
that would deliver the reply.

Examples (engine):
(boot :driver :null)
(getf (engine-status) :late-events)
=> 0
(loop for (key) on (engine-status) by #'cddr collect key)
=> (:CALLBACKS :LATE-CALLBACKS :LIKELY-UNDERRUNS :WORST-GAP-NS :OVERSIZED-CALLBACKS :LATE-EVENTS :LATE-NOTIFICATIONS-DROPPED :LATE-NOTIFICATIONS-RECEIVED)
(quit)"
  (check-type server server)
  (when (eq (bt2:current-thread) (server-receiver server))
    (error "ENGINE-STATUS was called on the receiver thread (from ~
*NOTIFICATION-HOOK*?), which is the thread that delivers its reply; it would ~
only time out. Do not wait for engine replies in a notification hook."))
  (let ((status (await (send-command server :status) :timeout 5)))
    (append status
            (list :late-notifications-received (server-late-notifications-received server)))))

;;; Quit

(defun wait-for-exit (process seconds)
  "True if PROCESS exits within SECONDS."
  (loop with deadline = (+ (get-internal-real-time) (* seconds internal-time-units-per-second))
        do (unless (uiop:process-alive-p process) (return t))
           (when (> (get-internal-real-time) deadline) (return nil))
           (sleep 0.01)))

(defun shutdown (server)
  "Makes sure the engine has exited (closing its stdin, then killing it),
stops the receiver, releases everything and closes the streams. Idempotent."
  (let ((process (server-process server)))
    ;; EOF on stdin asks the engine to stop (and aborts a RENDER).
    (ignore-errors (close (uiop:process-info-input process)))
    (unless (wait-for-exit process +exit-wait-seconds+)
      (log-message server "engine (pid ~D) did not exit; killing it" (server-pid server))
      (ignore-errors (uiop:terminate-process process :urgent t)))
    (ignore-errors (uiop:wait-process process))
    (setf (server-stop server) t)
    (let ((receiver (server-receiver server)))
      (when (and receiver (not (eq receiver (bt2:current-thread))))
        ;; JOIN-THREAD signals if the thread exited abnormally.
        (handler-case (bt2:join-thread receiver)
          (error (e) (log-message server "receiver thread: ~A" e)))))
    (release-engine server)
    (let ((drain (server-stderr-thread server)))
      (when drain (ignore-errors (bt2:join-thread drain))))
    (ignore-errors (uiop:close-streams process))
    (bt2:with-lock-held (*servers-lock*) (setf *servers* (remove server *servers*)))
    nil))

(defun quit (&optional (server *server*))
  "Asks SERVER's engine to quit and waits for it to exit (killing it after
2 s), then detaches; sets *SERVER* to NIL when it was SERVER. Returns NIL.
Idempotent, and safe after the engine has died.

Examples (engine):
(let ((server (boot :driver :null)))
  (list (quit) (server-alive-p server) *server*))
=> (NIL NIL NIL)"
  (when server
    (let ((first nil))
      (bt2:with-lock-held ((server-state-lock server))
        (unless (server-closed server)
          (setf (server-closed server) t
                first t)))
      (when first
        (when (server-alive server)
          (handler-case (await (send-command server :quit) :timeout 2)
            (error (e) (log-message server "QUIT: ~A" e))))
        (unwind-protect (shutdown server)
          (flush-late-summary-safely server t))))
    (when (eq *server* server)
      (setf *server* nil)))
  nil)
