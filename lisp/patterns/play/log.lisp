(in-package #:nami-play)

(defun wall-seconds ()
  (/ (get-internal-real-time) internal-time-units-per-second))

(defstruct (rate-limited-log (:constructor %make-rate-limited-log))
  stream interval clock
  (entries (make-hash-table :test 'equal)) ; key -> (total last-print suppressed)
  ;; Guards ENTRIES and the stream: the scheduler thread and callers' threads
  ;; both log, and a count update is a read-modify-write.
  (lock (sb-thread:make-mutex :name "nami-play log")))

(defun make-rate-limited-log (&key (stream *error-output*) (interval 10) clock)
  "Makes a log that prints the first occurrence of each error key and then
at most one line per INTERVAL seconds for it. CLOCK is a function of no
arguments returning seconds (default: wall time). Returns the log.

Examples:
  (log-counts (make-rate-limited-log :stream (make-broadcast-stream)))
  => NIL"
  (%make-rate-limited-log :stream stream :interval interval
                          :clock (or clock #'wall-seconds)))

;;; The rule for log keys: a key is built from the kind of error and the
;;; player, never from a value. Occurrences under one key share one rate
;;; limit, so a key that holds the offending value (a misspelled note, a bad
;;; field value, a window's span, a pattern function's message) gives every
;;; distinct value its own key and floods the log. Values go in the
;;; condition's report (OFFENDING-VALUE), which the first line prints. This
;;; has gone wrong three times: the bad-event key, the pattern-error key and
;;; the pitch key (a misspelled note name).
(defun log-error (log key condition &key player)
  "Logs CONDITION for PLAYER under KEY, any list (compared with EQUAL) that
names the kind of error: occurrences under one key share one rate limit, so a
key should not hold what changes from one occurrence to the next. The player
uses these shapes: (player condition-type report) for most errors; (player
BAD-EVENT reason field) for a bad event; (player PATTERN-FUNCTION-ERROR
cause-type), (player TIMELINE-ERROR timeline lane), and (player condition-type
detail) for an error in a player's query or timeline snapshot refresh; (player
condition-type) for an error
sending a note that is neither a PLAY-ERROR nor a build's; (player PLAY-ERROR
:IN-SCHEDULER-THREAD) for a PLAY-PATTERN in a stopping scheduler's thread;
(player :EMPTY-TRIAL) for a PLAY-PATTERN whose trial cycle has no notes;
(:SCHEDULER condition-type report), (:SCHEDULER ENGINE-GONE), (:SCHEDULER
:QOS), (:SCHEDULER :JOIN-TIMEOUT) and (:SCHEDULER :STALL) for the scheduler
thread; (:CUE :INVALID-VALUE timeline), (:CUE :UNREGISTERED action), (:CUE :QUERY
timeline condition-type) and (:CUE cue-name action condition-type) for live cues;
and (NIL ENGINE-LATE-NOTE) and (NIL ENGINE-NOTIFICATION-ERROR kind)
for the engine's notifications. The first occurrence prints a line with the
player, the condition's type and its report. Later ones within the log's
interval are only counted; the next one after it prints \"(repeated N
times)\" for the suppressed ones, then starts a new interval. It is safe to
call from several threads at once. Returns NIL.

Examples:
  (let ((log (make-rate-limited-log :stream (make-broadcast-stream))))
    (log-error log '(nil simple-error \"x\") (make-condition 'simple-error))
    (cdar (log-counts log)))
  => 1"
  (let ((now (funcall (rate-limited-log-clock log)))
        (report (handler-case (princ-to-string condition)
                  (error () "(unprintable condition)"))))
    (flet ((line (suffix)
             (format (rate-limited-log-stream log) "~&~A: ~S: ~A~A~%"
                     player (type-of condition) report suffix)))
      (sb-thread:with-mutex ((rate-limited-log-lock log))
        (let ((entry (gethash key (rate-limited-log-entries log))))
          (cond ((null entry)
                 (setf (gethash key (rate-limited-log-entries log)) (list 1 now 0))
                 (line ""))
                (t
                 (incf (first entry))
                 (cond ((< (- now (second entry)) (rate-limited-log-interval log))
                        (incf (third entry)))
                       (t (let ((n (third entry)))
                            (setf (second entry) now (third entry) 0)
                            (line (if (plusp n)
                                      (format nil " ... (repeated ~D times)" n)
                                      ""))))))))))
    nil))

(defun safe-log (log key condition player)
  "Logs CONDITION as LOG-ERROR does, never signalling: a failing log (a dead
stream, say) must not stop the scheduler's loop or abort a window."
  (handler-case (log-error log key condition :player player)
    (error () nil)))

(defun log-counts (log)
  "Returns an alist of key to the total number of occurrences logged under it.

Examples:
  (let ((log (make-rate-limited-log :stream (make-broadcast-stream))))
    (log-error log '(nil simple-error \"x\") (make-condition 'simple-error))
    (log-counts log))
  => (((NIL SIMPLE-ERROR \"x\") . 1))"
  (let (out)
    (sb-thread:with-mutex ((rate-limited-log-lock log))
      (maphash (lambda (k v) (push (cons k (first v)) out))
               (rate-limited-log-entries log)))
    out))

(defvar *log* (make-rate-limited-log)
  "The player's error log, a rate-limited log writing to the error output.

Examples:
  (listp (log-counts *log*))
  => T")
