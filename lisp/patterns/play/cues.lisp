(in-package #:nami-play)

;;; Thread-safe live :cue handler registry and window dispatch helpers.
;;;
;;; Cue handlers run when their scheduler window is processed, which is ahead
;;; of time (by up to *LOOKAHEAD*). Handlers receive (CUE TIMELINE BEATS PASS)
;;; where BEATS is the cue's exact elapsed beat position on TIMELINE, and must
;;; schedule by BEATS (for example, starting a player with :AT BEATS or sending
;;; timestamped OSC) rather than acting at wall-clock time.

(defvar *cue-handlers* (make-hash-table :test 'equal)
  "Map from cue action (compared with EQUAL) to handler function.")

(defvar *cue-handlers-lock* (sb-thread:make-mutex :name "nami-play cue handlers")
  "Guards *CUE-HANDLERS* for thread-safe registration and lookup.")

(defvar *active-cue-context* nil
  "Dynamically bound while a live cue handler is running inside SCHEDULER-STEP:
a plist (:SCHEDULER s :TIMELINE tl :CUE-BEATS cb :WIN-FROM f :WIN-TO t
:DEF-BEATS db :TL-BEATS alist :CUE-SECONDS cs :TO-SECONDS ts). Allows PLAY-ON
with :AT (or :QUANT) on any timeline (active or idle) or the default transport
to schedule at the cue's sliced beat position rather than clamping up to the
already-claimed window end.")

(defun register-cue-handler (action fn)
  "Registers FN as the live handler for cues whose CUE-ACTION matches ACTION
(compared with EQUAL, typically a keyword or symbol). FN must be a function
taking four arguments (CUE TIMELINE BEATS PASS); passing a non-function signals
PLAY-ERROR. Returns FN.

Handlers run when their scheduler window is processed — ahead of time, by up to
*LOOKAHEAD* seconds — NOT at wall-clock time. BEATS is the cue's exact elapsed
beat position on TIMELINE (monotonic across loop passes), and PASS is the loop
pass number (0 when not looping). Always schedule actions by BEATS (for
example, starting or replacing a player with (PLAY-PATTERN name pat :TIMELINE
timeline :AT beats), or timestamping OSC with BEATS->SECONDS) rather than
relying on wall-clock or window time. Handlers never run during offline
RENDER-PATTERN, and errors they signal are contained and logged rate-limited
without stopping playback. A derived child timeline's own cues fire only when
something plays on that child (or one of its descendants).

Examples:
  (let ((fn (lambda (cue tl beats pass)
              (declare (ignore cue tl beats pass))
              nil)))
    (unwind-protect
         (eq fn (register-cue-handler :doc-example-cue fn))
      (unregister-cue-handler :doc-example-cue)))
  => T"
  (unless (functionp fn)
    (error 'play-error :value fn
                       :detail (format nil "cue handler must be a function, got ~S" fn)))
  (sb-thread:with-mutex (*cue-handlers-lock*)
    (setf (gethash action *cue-handlers*) fn))
  fn)

(defun unregister-cue-handler (action)
  "Removes the registered live cue handler for ACTION (compared with EQUAL).
Returns T if a handler was removed, or NIL if none was registered.

Examples:
  (progn
    (register-cue-handler :doc-unreg-cue (lambda (c tl b p) (declare (ignore c tl b p))))
    (list (unregister-cue-handler :doc-unreg-cue)
          (unregister-cue-handler :doc-unreg-cue)))
  => (T NIL)"
  (sb-thread:with-mutex (*cue-handlers-lock*)
    (remhash action *cue-handlers*)))

(defun cue-handler (action)
  "Returns the registered live cue handler function for ACTION (compared with
EQUAL), or NIL if none is registered.

Examples:
  (cue-handler :no-such-cue-action)
  => NIL"
  (sb-thread:with-mutex (*cue-handlers-lock*)
    (values (gethash action *cue-handlers*))))

(defun collect-window-cues (log tl-windows)
  "Collects all :CUE entries across active timelines in TL-WINDOWS.
Each returned item is (SECONDS TIMELINE ELAPSED-BEATS VALUE PASS SNAP WIN-FROM WIN-TO),
stably sorted by SECONDS. Errors from :COMPUTED cue functions are contained and
logged rate-limited on LOG under (:CUE :QUERY timeline-name condition-type)."
  (let ((out '()))
    (dolist (entry tl-windows)
      (destructuring-bind (tl tl-from tl-to snap tr err) entry
        (when (and (null err) snap (< tl-from tl-to))
          (dolist (seg (split-loop-segments snap tl-from tl-to))
            (destructuring-bind (e0 e1 p0 p1 pass) seg
              (declare (ignore e1))
              (let ((pairs (handler-case (cues-in snap p0 p1 :pass pass :local-only t)
                             (contained-error (c)
                               (safe-log log (list :cue :query (timeline-name snap) (type-of c))
                                         c :cue)
                               nil))))
                (dolist (pair pairs)
                  (let* ((pos (car pair))
                         (val (cdr pair))
                         (elapsed (+ e0 (- pos p0)))
                         (sec (beats->seconds tr elapsed)))
                    (push (list sec tl elapsed val pass snap tl-from tl-to) out)))))))))
    (when out
      (stable-sort (nreverse out) #'< :key #'first))))

(defun fire-cue (scheduler log val tl elapsed-beats pass snap win-from win-to
                 &key def-beats tl-beats cue-seconds to-seconds)
  "Dispatches a single live :CUE entry VAL at ELAPSED-BEATS (loop PASS) on TL.
Non-CUE values, unregistered actions, and CONTAINED-ERRORs from handlers are
logged rate-limited on LOG and never stop playback.
ENGINE:ENGINE-GONE is not contained and propagates."
  (cond
    ((not (cue-p val))
     (safe-log log (list :cue :invalid-value (timeline-name snap))
               (make-condition 'simple-warning
                               :format-control "invalid :cue lane value ~S on timeline ~S (expected a CUE)"
                               :format-arguments (list val (timeline-name snap)))
               :cue))
    (t
     (let* ((action (cue-action val))
            (handler (cue-handler action)))
       (if (null handler)
           (safe-log log (list :cue :unregistered action)
                     (make-condition 'simple-warning
                                     :format-control "no cue handler registered for action ~S (cue ~S)"
                                     :format-arguments (list action (cue-name val)))
                     :cue)
           (let ((*active-cue-context* (list :scheduler scheduler
                                             :timeline tl
                                             :cue-beats elapsed-beats
                                             :win-from win-from
                                             :win-to win-to
                                             :def-beats def-beats
                                             :tl-beats tl-beats
                                             :cue-seconds cue-seconds
                                             :to-seconds to-seconds)))
             (handler-case (funcall handler val tl elapsed-beats pass)
               (contained-error (c)
                 (safe-log log (list :cue (cue-name val) action (type-of c))
                           c :cue)))))))))
