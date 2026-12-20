(in-package #:nami-play)

;;; The live scheduler. Once per tick it renders the window from its horizon
;;; (the first beat not yet sent) to the beat at now + lookahead, then moves
;;; the horizon there.
;;;
;;; Locking. One mutex, the scheduler's LOCK, guards its players, horizon,
;;; transport, built set, counts and remembered notes. Nothing holds it while calling the
;;; backend or the engine. A step claims its window under the lock: it moves
;;; the horizon to the window's end and takes copies of the players and the
;;; current transport; it then renders outside the lock, and finally adds its
;;; counts and makes the swaps it passed permanent, under the lock again.
;;; Because the horizon is claimed before rendering, a replacement, a stop or
;;; a tempo change made while a window renders applies from the next window,
;;; never inside the one in flight. A tempo change replaces the transport
;;; with a modified copy, so the window in flight keeps a consistent one.

(defvar *lookahead* 1/5
  "How far ahead of the engine's clock the scheduler sends notes, in seconds
(an exact rational): 1/5 by default. A scheduler reads it when it starts.
A note whose onset is more than this far in the past when its window renders
is dropped.

Examples:
  *lookahead*
  => 1/5")

(defconstant +stall-lookaheads+ 4
  "How many lookaheads behind its clock the scheduler may fall before a step
is a stall: a step whose horizon is more than this many lookaheads (4/5 s at
the default 1/5) before its clock reading skips ahead (see SCHEDULER-STEP).")

(defvar *tick* 1/50
  "The time between the scheduler's steps, in seconds (an exact rational):
1/50 by default. A scheduler reads it when it starts.

Examples:
  *tick*
  => 1/50")

(defvar *tempo* 120
  "The tempo in bpm that a new scheduler starts at. (SETF PATTERN-TEMPO) sets
it as well as the running scheduler's.")

(defvar *scheduler* nil
  "The scheduler the public API uses, or NIL. A stopped one stays here, so
its late counts can still be read.")

(defvar *api-lock* (sb-thread:make-mutex :name "nami-play api")
  "Serialises starting and shutting down the global scheduler. It is taken
recursively, so a pattern function run by PLAY-PATTERN's trial may call the
public API.")

(defvar *in-scheduler-thread* nil
  "The scheduler whose thread is running, bound in that thread, or NIL. A
PLAY-PATTERN called there (by a pattern function) never starts a scheduler.")

(defvar *join-timeout* 5
  "How long SHUTDOWN-SCHEDULER waits for the scheduler's thread to finish, in
seconds. A thread still busy after that (a note or build that hangs) is left
to finish on its own: the scheduler is marked stopped and the hook restored.")

(defun clock-seconds (x)
  "An exact rational number of seconds from the clock reading X. A rational
is kept as it is; a float (the engine's clock) is rounded to the microsecond,
so beat times never hold a float or an enormous denominator."
  (if (rationalp x)
      x
      (/ (round (* x 1000000)) 1000000)))

(defun check-positive-seconds (x what)
  (check-time x)
  (unless (plusp x)
    (error 'play-error :value x
                       :detail (format nil "~A must be positive, got ~S" what x))))

(defstruct (timeline-clock (:constructor make-timeline-clock
                               (timeline origin horizon-beats horizon-seconds snapshot))
                           (:copier nil))
  timeline
  origin
  horizon-beats
  horizon-seconds
  snapshot
  (failed-seconds nil))

(defstruct (scheduler (:constructor %make-scheduler
                          (backend transport lookahead tick log))
                      (:copier nil))
  backend transport lookahead tick log
  (horizon 0)
  (players (make-player-table))
  (timeline-clocks (make-hash-table :test 'eq)) ; timeline/snap -> timeline-clock
  (built (make-hash-table :test 'eq))    ; instrument -> t, or :failed if its build failed
  (late 0) (dropped 0)
  (stalled-beats 0) (stalled-seconds 0)  ; the spans stalls skipped, summed
  (engine-late 0 :type sb-ext:word)      ; incremented atomically by the hook
  (min-margin nil)                       ; smallest send margin since the reset
  (sent-on-time (make-hash-table))       ; note id -> onset, for engine :LATE
  (lock (sb-thread:make-mutex :name "nami-play scheduler"))
  thread
  (stopping nil)
  hook previous-hook)

(defun make-scheduler (backend &key (lookahead *lookahead*) (tick *tick*) (log *log*)
                                    (bpm *tempo*))
  "A scheduler on BACKEND with no players. 0 beats is the backend's time now
plus LOOKAHEAD, and the horizon is 0 beats. It runs only when stepped, with
SCHEDULER-STEP, or by its thread, from START-SCHEDULER."
  (check-positive-seconds lookahead "the lookahead")
  (check-positive-seconds tick "the tick")
  (let ((now (clock-seconds (backend-now backend))))
    (%make-scheduler backend (make-transport :bpm bpm :origin (+ now lookahead))
                     lookahead tick log)))

(defmacro with-scheduler-lock ((scheduler) &body body)
  `(sb-thread:with-mutex ((scheduler-lock ,scheduler))
     ,@body))

(defun active-scheduler ()
  "The global scheduler if it has not been stopped and, when it has a thread,
the thread is alive; else NIL."
  (let ((s *scheduler*))
    (and s
         (not (scheduler-stopping s))
         (let ((thread (scheduler-thread s)))
           (or (null thread) (sb-thread:thread-alive-p thread)))
         s)))

;;; Building instruments

(defun ensure-built (scheduler instrument &key retry-failed)
  "Builds INSTRUMENT on the scheduler's backend unless it was built before,
and records the outcome in the scheduler's built set: T, or :FAILED when the
build signalled (or was left by any non-local exit). The build's error goes to
the caller. An instrument whose build failed is not built again: this
signals a PLAY-ERROR naming it instead, so a note that uses it is logged and
not sent, and the scheduler thread never repeats a failing build. With
RETRY-FAILED (PLAY-PATTERN's builds, in the caller's thread), a failed
instrument is built again, and a success clears the :FAILED mark."
  (let ((state (with-scheduler-lock (scheduler)
                 (gethash instrument (scheduler-built scheduler)))))
    (cond ((eq state t) nil)
          ((and (eq state :failed) (not retry-failed))
           (error 'play-error
                  :value instrument
                  :detail (format nil "instrument ~S is not played: its build failed ~
(PLAY-PATTERN a pattern that uses it to build it again)"
                                  instrument)))
          (t (let ((ok nil))
               (unwind-protect (progn (backend-build (scheduler-backend scheduler) instrument)
                                      (setf ok t))
                 (with-scheduler-lock (scheduler)
                   (setf (gethash instrument (scheduler-built scheduler))
                         (if ok t :failed)))))
             nil))))

;;; The backend a step renders through: it builds an instrument on first use
;;; (an instrument whose build failed is not tried again: its notes signal a
;;; PLAY-ERROR, logged, without reaching the backend), then judges each note late or dropped against the clock read for that
;;; note, so a build (or any delay) partway through a window counts. A note
;;; is late when it is sent less than the backend's lead before its onset:
;;; its margin, onset - lead - now, is negative. A note sent on time is
;;; remembered by its id, so that an engine :LATE for it counts it late.

(defclass checked-backend ()
  ((scheduler :initarg :scheduler :reader checked-scheduler)
   (late :initform 0 :accessor checked-late)
   (dropped :initform 0 :accessor checked-dropped)
   (min-margin :initform nil :accessor checked-min-margin)))

(defmethod backend-now ((b checked-backend))
  (clock-seconds (backend-now (scheduler-backend (checked-scheduler b)))))

(defmethod backend-note ((b checked-backend) instrument args onset end)
  (let ((s (checked-scheduler b)))
    (handler-bind ((error (lambda (c) (setf *note-build-error* c))))
      (ensure-built s instrument))
    (let ((now (backend-now b)))
      (if (> (- now onset) (scheduler-lookahead s))
          (progn (incf (checked-dropped b))
                 nil)
          (let* ((backend (scheduler-backend s))
                 (margin (- onset (backend-lead backend) now))
                 (id (backend-note backend instrument args onset end)))
            (let ((min (checked-min-margin b)))
              (when (or (null min) (< margin min))
                (setf (checked-min-margin b) margin)))
            (cond ((minusp margin)
                   (incf (checked-late b)))
                  (id
                   (with-scheduler-lock (s)
                     (setf (gethash id (scheduler-sent-on-time s)) onset))))
            id)))))

(defun forget-sent-before (scheduler time)
  "Forgets the remembered on-time notes whose onset is before TIME. The
caller holds SCHEDULER's lock."
  (let ((table (scheduler-sent-on-time scheduler)))
    (maphash (lambda (id onset)
               (when (< onset time)
                 (remhash id table)))
             table)))

(defun timeline-current-horizon (scheduler timeline snap)
  "The current elapsed-beat horizon of TIMELINE on SCHEDULER. Caller holds SCHEDULER's lock."
  (let ((clock (gethash timeline (scheduler-timeline-clocks scheduler))))
    (if clock
        (timeline-clock-horizon-beats clock)
        (let ((def-horizon (scheduler-horizon scheduler)))
          (if (zerop def-horizon)
              0
              (let* ((def-tr (scheduler-transport scheduler))
                     (origin (beats->seconds def-tr 0))
                     (h-sec (beats->seconds def-tr def-horizon))
                     (tr (make-timeline-transport snap :origin origin)))
                (exact-beats (seconds->beats tr h-sec))))))))

(defun add-timeline-with-ancestors (tl list)
  "Adds TL and every TIMELINE-PARENT ancestor of TL to LIST (deduplicated by EQ)."
  (loop for cur = tl then (timeline-parent cur)
        while cur
        do (pushnew cur list :test #'eq))
  list)

(defun ensure-timeline-clock (scheduler timeline snap)
  "Returns the TIMELINE-CLOCK for TIMELINE on SCHEDULER, creating and anchoring
it (and any parent timelines) to the scheduler's origin and current horizon if
not yet registered. Caller holds SCHEDULER's lock."
  (let ((table (scheduler-timeline-clocks scheduler)))
    (or (gethash timeline table)
        (let* ((def-tr (scheduler-transport scheduler))
               (def-horizon (scheduler-horizon scheduler))
               (origin (beats->seconds def-tr 0))
               (to-sec (and *active-cue-context*
                            (eq scheduler (getf *active-cue-context* :scheduler))
                            (getf *active-cue-context* :to-seconds)))
               (clock
                 (cond
                   (to-sec
                    (let* ((tr (make-timeline-transport snap :origin origin))
                           (hb (exact-beats (seconds->beats tr to-sec)))
                           (hs (beats->seconds tr hb)))
                      (make-timeline-clock timeline origin hb hs snap)))
                   ((zerop def-horizon)
                    (make-timeline-clock timeline origin 0 origin snap))
                   (t
                    (let* ((h-sec (beats->seconds def-tr def-horizon))
                           (tr (make-timeline-transport snap :origin origin))
                           (hb (exact-beats (seconds->beats tr h-sec)))
                           (hs (beats->seconds tr hb)))
                      (make-timeline-clock timeline origin hb hs snap))))))
          (setf (gethash timeline table) clock)
          (let ((parent (timeline-parent timeline)))
            (when (and parent (not (gethash parent table)))
              (ensure-timeline-clock scheduler parent (timeline-snapshot parent))))
          clock))))

(defun prune-timeline-clocks (scheduler)
  "Removes timeline clocks not referenced by any player in SCHEDULER or any of
their ancestor timelines (preserving any timeline currently dispatching a live
cue). Caller holds SCHEDULER's lock."
  (let ((clocks (scheduler-timeline-clocks scheduler)))
    (when (plusp (hash-table-count clocks))
      (let ((active '()))
        (when (and *active-cue-context*
                   (eq scheduler (getf *active-cue-context* :scheduler)))
          (setf active (add-timeline-with-ancestors (getf *active-cue-context* :timeline) active))
          (dolist (pair (getf *active-cue-context* :tl-beats))
            (setf active (add-timeline-with-ancestors (car pair) active))))
        (maphash (lambda (name p)
                   (declare (ignore name))
                   (when (player-timeline p)
                     (setf active (add-timeline-with-ancestors (player-timeline p) active)))
                   (when (player-pending-timeline p)
                     (setf active (add-timeline-with-ancestors (player-pending-timeline p) active))))
                 (scheduler-players scheduler))
        (let ((dead '()))
          (maphash (lambda (tl clock)
                     (declare (ignore clock))
                     (unless (member tl active :test #'eq)
                       (push tl dead)))
                   clocks)
          (dolist (tl dead)
            (remhash tl clocks)))))))

(defun advance-timeline-clocks (scheduler now to-seconds stall)
  "Advances every active timeline clock (and its ancestor timelines) on
SCHEDULER to TO-SECONDS (skipping to NOW first when STALL is non-nil),
re-anchoring smoothly if a live :tempo or :loop edit changed the clock's time
at its current horizon. A snapshot refresh that signals a CONTAINED-ERROR (for
example a derived child invalidated by a parent :meter edit) is contained per
timeline: that timeline's window records the error without affecting other
timelines, and its clock resumes cleanly on the next step after recovery.
Returns an alist of (timeline from-beats to-beats snap timeline-transport error).
Caller holds SCHEDULER's lock."
  (let ((active '()))
    (maphash (lambda (name p)
               (declare (ignore name))
               (when (player-timeline p)
                 (setf active (add-timeline-with-ancestors (player-timeline p) active)))
               (when (player-pending-timeline p)
                 (setf active (add-timeline-with-ancestors (player-pending-timeline p) active))))
             (scheduler-players scheduler))
    (let ((windows '()))
      (dolist (tl active windows)
        (handler-case
            (let* ((snap (timeline-snapshot tl))
                   (clock (ensure-timeline-clock scheduler tl snap))
                   (origin (timeline-clock-origin clock))
                   (hb (timeline-clock-horizon-beats clock))
                   (hs (timeline-clock-horizon-seconds clock))
                   (tr (make-timeline-transport snap :origin origin)))
              (unless (eq snap (timeline-clock-snapshot clock))
                (let ((expected-hs (beats->seconds tr hb)))
                  (when (/= expected-hs hs)
                    (let ((s-at-0 (beats->seconds (make-timeline-transport snap :origin 0) hb)))
                      (setf origin (- hs s-at-0)
                            tr (make-timeline-transport snap :origin origin)
                            (timeline-clock-origin clock) origin))))
                (setf (timeline-clock-snapshot clock) snap))
              (let ((failed-sec (timeline-clock-failed-seconds clock)))
                (when failed-sec
                  (setf (timeline-clock-failed-seconds clock) nil)
                  (setf hb (max hb (exact-beats (seconds->beats tr failed-sec)))
                        hs (beats->seconds tr hb))))
              (when stall
                (setf hb (max hb (exact-beats (seconds->beats tr now)))
                      hs (beats->seconds tr hb)))
              (let ((tl-to (max hb (exact-beats (seconds->beats tr to-seconds)))))
                (setf (timeline-clock-horizon-beats clock) tl-to
                      (timeline-clock-horizon-seconds clock) (beats->seconds tr tl-to))
                (push (list tl hb tl-to snap tr nil) windows)))
          (contained-error (c)
            (let ((clock (gethash tl (scheduler-timeline-clocks scheduler))))
              (when clock
                (setf (timeline-clock-failed-seconds clock) to-seconds)))
            (push (list tl nil nil nil nil c) windows)))))))

;;; Stepping

(defun log-stall (scheduler seconds from to)
  "Logs a stall that skipped SECONDS, the beats [FROM, TO), on SCHEDULER's
log under the key (:SCHEDULER :STALL). Never signals."
  (safe-log (scheduler-log scheduler) (list :scheduler :stall)
            (make-condition 'simple-warning
                            :format-control "stalled ~,1F s; skipped beats ~A–~A"
                            :format-arguments (list seconds from to))
            :scheduler))

(defun ensure-window-entries (slice-windows players)
  "Ensures every timeline referenced by PLAYERS has an entry in SLICE-WINDOWS,
adding an empty window (tl 0 0 nil nil nil) for any timeline newly introduced
mid-step by a cue handler so RENDER-WINDOW does not fall back to the default
transport."
  (let ((extra slice-windows))
    (dolist (p players extra)
      (dolist (tl (list (player-timeline p) (player-pending-timeline p)))
        (when (and tl (not (assoc tl extra :test #'eq)))
          (push (list tl 0 0 nil nil nil) extra))))))

(defun render-step-with-cues (scheduler players from to transport backend log tl-windows cues)
  "Renders a scheduler step that contains one or more live CUES, slicing the
window at each cue's exact beat position so cue handlers that start, replace,
or stop players take effect at the cue's beat rather than the window edge.
Returns (values count updated-tl-windows), where UPDATED-TL-WINDOWS includes
any idle timelines newly started by cue handlers during the step."
  (let* ((count 0)
         (cur-players players)
         (cur-def from)
         (to-seconds (beats->seconds transport to))
         (updated-tl-windows tl-windows)
         ;; Mutable cursor state per timeline in tl-windows:
         ;; (tl cur-beat to-beat snap tr err-remaining)
         (states (mapcar (lambda (entry)
                           (destructuring-bind (tl tl-from tl-to snap tr err) entry
                             (list tl tl-from tl-to snap tr err)))
                         tl-windows)))
    (flet ((render-slice (target-def target-tl-alist)
             (let ((any-work (< cur-def target-def))
                   (slice-windows '()))
               (dolist (st states)
                 (destructuring-bind (tl c-from c-to snap tr err) st
                   (declare (ignore c-to))
                   (cond
                     (err
                      (setf any-work t)
                      (push (list tl nil nil nil nil err) slice-windows)
                      ;; Report snapshot error at most once per step.
                      (setf (sixth st) nil))
                     ((null snap)
                      (push (list tl 0 0 nil nil nil) slice-windows))
                     (t
                      (let ((t-to (cdr (assoc tl target-tl-alist :test #'eq))))
                        (when (< c-from t-to)
                          (setf any-work t))
                        (push (list tl c-from t-to snap tr nil) slice-windows)
                        (setf (second st) t-to))))))
               (when any-work
                 (incf count
                       (render-window cur-players cur-def target-def transport backend log
                                      :live t
                                      :timeline-windows
                                      (ensure-window-entries (nreverse slice-windows) cur-players))))
               (setf cur-def target-def))))
      (dolist (cue-item cues)
        (destructuring-bind (sec cue-tl cb val pass snap win-from win-to) cue-item
          (let ((target-def (min to (max cur-def (exact-beats (seconds->beats transport sec)))))
                (target-alist
                  (loop for st in states
                        for tl = (first st)
                        for c-from = (second st)
                        for c-to = (third st)
                        for tr = (fifth st)
                        when tr
                          collect (cons tl
                                        (if (eq tl cue-tl)
                                            (min c-to (max c-from cb))
                                            (min c-to (max c-from
                                                           (exact-beats (seconds->beats tr sec)))))))))
            (render-slice target-def target-alist)
            (fire-cue scheduler log val cue-tl cb pass snap win-from win-to
                      :def-beats target-def :tl-beats target-alist
                      :cue-seconds sec :to-seconds to-seconds)
            (with-scheduler-lock (scheduler)
              (setf cur-players
                    (mapcar #'snapshot-player
                            (player-list (scheduler-players scheduler))))
              ;; Any idle timeline newly started by the cue handler gets a
              ;; window [beat-at-cue-sec, horizon-beats) for the rest of this step.
              (maphash (lambda (new-tl clock)
                         (unless (assoc new-tl states :test #'eq)
                           (let* ((new-snap (timeline-clock-snapshot clock))
                                  (new-origin (timeline-clock-origin clock))
                                  (new-tr (make-timeline-transport new-snap :origin new-origin))
                                  (new-from (exact-beats (seconds->beats new-tr sec)))
                                  (new-to (max new-from (timeline-clock-horizon-beats clock)))
                                  (entry (list new-tl new-from new-to new-snap new-tr nil)))
                             (push (copy-list entry) states)
                             (push entry updated-tl-windows))))
                       (scheduler-timeline-clocks scheduler))))))
      ;; Render remaining tail [cur-def, to) and [c-from, c-to) for every timeline.
      (let ((final-alist (loop for st in states
                               when (fifth st)
                                 collect (cons (first st) (third st)))))
        (render-slice to final-alist)))
    (values count updated-tl-windows)))

(defun scheduler-step (scheduler)
  "Renders SCHEDULER's next window live: from its horizon to the beat at the
backend's time now plus the lookahead, then moves the horizon there. A clock
that has not advanced past the horizon renders nothing. Each note is judged
against the clock read when it is sent: one sent less than the backend's
lead before its onset is sent and counted late; one more than the lookahead
in the past is not sent and is counted dropped (exactly one lookahead is
late). The smallest margin (onset - lead - now) of the notes sent is kept
for LATE-COUNT. Notes sent on time are remembered by id until their onset is
more than a second before a step's now, so that an engine :LATE for one
counts it late.

A step whose horizon is more than +STALL-LOOKAHEADS+ lookaheads (4/5 s at the
default 1/5) before its clock reading is a stall (the computer slept, or a
pattern function stopped in the debugger): it skips ahead. The horizon moves to
the beat at that reading, on the same transport, so every player stays on its
beat grid, and the window from there is rendered as usual; the skipped span is
never queried (every note in it would be dropped, or sent late, anyway), and
none of its notes counts as late or dropped. The span is added to the stall
totals that LATE-COUNT returns, in beats and in seconds, and one line,
\"stalled X s; skipped beats A–B\", is logged under the key (:SCHEDULER
:STALL); the line is rate-limited like other log lines, but the totals stay
exact. A replacement that swaps in during the span has taken
over after the step. Errors in patterns, events or the backend are logged;
ENGINE-GONE is signalled. Returns the number of notes sent, the window's start
and its end (the new horizon).

Examples:
  (let* ((backend (make-recording-backend))
         (s (make-scheduler backend :log (make-rate-limited-log
                                          :stream (make-broadcast-stream)))))
    (setf (backend-now backend) 10)
    (multiple-value-list (scheduler-step s)))
  => (0 98/5 20)"
  (let ((now (clock-seconds (backend-now (scheduler-backend scheduler)))))
    (multiple-value-bind (from to transport players stall tl-windows)
        (with-scheduler-lock (scheduler)
          (let* ((from (scheduler-horizon scheduler))
                 (transport (scheduler-transport scheduler))
                 (lookahead (scheduler-lookahead scheduler))
                 (stall nil))
            (let ((behind (- now (beats->seconds transport from))))
              (when (> behind (* +stall-lookaheads+ lookahead))
                ;; A stall: skip to the beat at now, on the same transport.
                (let ((beat (seconds->beats transport now)))
                  (setf stall (list behind from beat))
                  (incf (scheduler-stalled-beats scheduler) (- beat from))
                  (incf (scheduler-stalled-seconds scheduler) behind)
                  (setf from beat))))
            (let ((to (max from (seconds->beats transport (+ now lookahead)))))
              (setf (scheduler-horizon scheduler) to)
              (if (< from to)
                  (let ((tl-windows (advance-timeline-clocks
                                     scheduler now (beats->seconds transport to) stall)))
                    (values from to transport
                            (mapcar #'snapshot-player
                                    (player-list (scheduler-players scheduler)))
                            stall tl-windows))
                  (values from to transport nil stall nil)))))
      (when stall
        (apply #'log-stall scheduler stall))
      (if (= from to)
          (values 0 from to)
          (let* ((backend (make-instance 'checked-backend :scheduler scheduler))
                 (log (scheduler-log scheduler))
                 (cues (and tl-windows (collect-window-cues log tl-windows))))
            (multiple-value-bind (count final-tl-windows)
                (if cues
                    (render-step-with-cues scheduler players from to transport
                                           backend log tl-windows cues)
                    (values (render-window players from to transport backend log
                                           :live t
                                           :timeline-windows tl-windows)
                            tl-windows))
              (with-scheduler-lock (scheduler)
                (incf (scheduler-late scheduler) (checked-late backend))
                (incf (scheduler-dropped scheduler) (checked-dropped backend))
                (let ((margin (checked-min-margin backend))
                      (min (scheduler-min-margin scheduler)))
                  (when (and margin (or (null min) (< margin min)))
                    (setf (scheduler-min-margin scheduler) margin)))
                ;; An engine :LATE for a play arrives when the engine applies
                ;; it, at its onset: a second after that, none will come.
                (forget-sent-before scheduler (- now 1))
                ;; Swaps before target TO have happened. A replacement made since
                ;; the claim swaps at or after TO, so it is not touched.
                (let ((switched nil))
                  (loop for p being the hash-values of (scheduler-players scheduler)
                        when (player-pending p)
                          do (let* ((ptl (player-pending-timeline p))
                                    (target-to (if (null ptl)
                                                   to
                                                   (third (assoc ptl final-tl-windows :test #'eq)))))
                               (when (and target-to (< (player-swap-beats p) target-to))
                                 (unless (eq (player-timeline p) ptl)
                                   (setf switched t))
                                 (promote-player p))))
                  (when (or switched cues)
                    (prune-timeline-clocks scheduler))))
              (values (- count (checked-dropped backend)) from to)))))))

(defun set-scheduler-tempo (scheduler bpm)
  "Changes SCHEDULER's tempo to BPM from its horizon, the first beat not yet
sent, so notes already sent keep their times."
  (with-scheduler-lock (scheduler)
    (let ((transport (copy-transport (scheduler-transport scheduler))))
      (set-transport-bpm transport bpm (scheduler-horizon scheduler))
      (setf (scheduler-transport scheduler) transport)))
  bpm)

;;; The notification hook

(defun count-engine-late (scheduler notification)
  "Counts the :LATE NOTIFICATION in SCHEDULER's ENGINE-LATE and, when its node
is a remembered note sent on time, counts that note in LATE once and forgets
it (a later :LATE for the same node, its free's, counts in ENGINE-LATE only)."
  (sb-ext:atomic-incf (scheduler-engine-late scheduler))
  (let ((id (getf (rest notification) :node-id)))
    (when id
      (with-scheduler-lock (scheduler)
        (let ((table (scheduler-sent-on-time scheduler)))
          (when (nth-value 1 (gethash id table))
            (remhash id table)
            (incf (scheduler-late scheduler))))))))

(defvar *client-default-hook* engine:*notification-hook*
  "The engine client's notification hook as it was when nami-play loaded: its
default hook, which prints each notification. While the scheduler runs, :LATE
and :ERROR notifications go to the scheduler's log and are not passed on to
it (a previous hook that is any other function still gets them). It is
captured at load time, so a hook the user set before loading nami-play is
taken for the default: while the scheduler runs, it gets no :LATE or :ERROR
notifications.")

(defun handle-notification (scheduler notification chain)
  "Handles a :LATE or :ERROR NOTIFICATION for SCHEDULER's hook, on the
engine client's receiver thread. A :LATE is counted (see COUNT-ENGINE-LATE)
and logged as an ENGINE-LATE-NOTE under the one key (NIL ENGINE-LATE-NOTE),
so all of them share one rate limit; an :ERROR is logged as an
ENGINE-NOTIFICATION-ERROR under (NIL ENGINE-NOTIFICATION-ERROR kind). Logging
never signals. Then the notification goes to CHAIN, unless it is NIL. The
count takes the scheduler lock and the log takes its own, one after the
other, never both."
  (let ((type (and (consp notification) (first notification)))
        (log (scheduler-log scheduler)))
    (case type
      (:late
       (count-engine-late scheduler notification)
       (safe-log log '(nil engine-late-note)
                 (make-condition 'engine-late-note
                                 :node-id (getf (rest notification) :node-id)
                                 :late-by (getf (rest notification) :late-by))
                 :engine)
       (when chain (funcall chain notification)))
      (:error
       (let ((kind (getf (rest notification) :kind)))
         (safe-log log (list nil 'engine-notification-error kind)
                   (make-condition 'engine-notification-error
                                   :kind kind
                                   :node-id (getf (rest notification) :node-id)
                                   :message (getf (rest notification) :message))
                   :engine))
       (when chain (funcall chain notification))))))

(defun install-hook (scheduler)
  "Wraps the engine client's notification hook. A :LATE notification counts
in SCHEDULER's ENGINE-LATE (and in LATE for a note sent on time, once; see
COUNT-ENGINE-LATE) and goes to the scheduler's rate-limited log, as an
ENGINE-LATE-NOTE; an :ERROR goes to the log as an ENGINE-NOTIFICATION-ERROR.
Neither goes on to the previous hook when that is the client's default printer
(*CLIENT-DEFAULT-HOOK*), so the log's rate limit holds; any other previous hook
still gets them. Every other notification goes on to the previous hook, if
there is one."
  (let* ((previous engine:*notification-hook*)
         ;; Decided once here, not on the receiver thread for each notification.
         (chain (and previous (not (eq previous *client-default-hook*)) previous))
         (hook (lambda (notification)
                 (if (and (consp notification)
                          (member (first notification) '(:late :error)))
                     (handle-notification scheduler notification chain)
                     (when previous
                       (funcall previous notification))))))
    (with-scheduler-lock (scheduler)
      (setf (scheduler-previous-hook scheduler) previous
            (scheduler-hook scheduler) hook))
    (setf engine:*notification-hook* hook)))

(defun uninstall-hook (scheduler)
  "Restores the hook INSTALL-HOOK replaced, if ours is still installed. Safe
to call more than once."
  (let (hook previous)
    (with-scheduler-lock (scheduler)
      (setf hook (scheduler-hook scheduler)
            previous (scheduler-previous-hook scheduler)
            (scheduler-hook scheduler) nil))
    (when hook
      (sb-ext:compare-and-swap (symbol-value 'engine:*notification-hook*) hook previous))
    nil))

;;; The thread

(defun finish-scheduler (scheduler)
  "Restores the notification hook, then marks SCHEDULER stopped and drops its
players. Idempotent. The hook goes first: once the scheduler is marked
stopped, PLAY-PATTERN may start a new one, which must not capture this one's
hook as its previous hook."
  (uninstall-hook scheduler)
  (with-scheduler-lock (scheduler)
    (setf (scheduler-stopping scheduler) t)
    (clrhash (scheduler-players scheduler))
    (clrhash (scheduler-timeline-clocks scheduler))))

(defun condition-key (condition)
  "The scheduler's log key for CONDITION."
  (list :scheduler (type-of condition)
        (handler-case (princ-to-string condition)
          (error () "(unprintable condition)"))))

;;; On macOS the scheduler thread asks for the user-interactive quality of
;;; service, so that App Nap and timer coalescing (a Terminal in the
;;; background, say) do not stretch its sleeps or deschedule it: its notes
;;; must go out a lookahead ahead of their onsets. Elsewhere nothing is done.

(defconstant +qos-class-user-interactive+ #x21
  "macOS's QOS_CLASS_USER_INTERACTIVE, from <sys/qos.h>.")

(defun raise-thread-priority ()
  "On macOS, sets the calling thread's quality of service to user-interactive
(pthread_set_qos_class_self_np) and returns T, or NIL if the call failed.
Elsewhere returns NIL and does nothing."
  #+darwin (zerop (cffi:foreign-funcall "pthread_set_qos_class_self_np"
                                        :unsigned-int +qos-class-user-interactive+
                                        :int 0 :int))
  #-darwin nil)

(defun current-thread-qos-class ()
  "On macOS, the calling thread's quality-of-service class (an integer; #x21
is user-interactive); elsewhere NIL."
  #+darwin (cffi:with-foreign-objects ((class :unsigned-int) (relative :int))
             (and (zerop (cffi:foreign-funcall "pthread_get_qos_class_np"
                                               :pointer (cffi:foreign-funcall "pthread_self" :pointer)
                                               :pointer class :pointer relative :int))
                  (cffi:mem-ref class :unsigned-int)))
  #-darwin nil)

(defun scheduler-loop (scheduler)
  "Steps SCHEDULER once per tick until it is stopped. ENGINE-GONE stops it
with a log line; any other error is logged and the loop goes on; a serious
condition that is not an error (a STORAGE-CONDITION, an interactive
interrupt) is logged and stops it, rather than leaving the thread in the
debugger. However it ends, the notification hook is restored. It binds
*IN-SCHEDULER-THREAD* to SCHEDULER, so a pattern function's PLAY-PATTERN never
starts a scheduler from this thread. On macOS it
first raises its thread's quality of service (RAISE-THREAD-PRIORITY),
logging a warning if that fails."
  (let ((log (scheduler-log scheduler))
        (*in-scheduler-thread* scheduler))
    (unwind-protect
         (progn
           #+darwin
           (unless (ignore-errors (raise-thread-priority))
             (safe-log log (list :scheduler :qos)
                       (make-condition 'simple-warning
                                       :format-control "could not raise the scheduler thread's quality of service")
                       :scheduler))
           (loop until (with-scheduler-lock (scheduler) (scheduler-stopping scheduler))
                 do (handler-case (scheduler-step scheduler)
                      (engine:engine-gone (c)
                        (safe-log log (list :scheduler 'engine:engine-gone) c :scheduler)
                        (return))
                      (error (c)
                        (safe-log log (condition-key c) c :scheduler))
                      (serious-condition (c)
                        (safe-log log (condition-key c) c :scheduler)
                        (return)))
                    (sleep (scheduler-tick scheduler))))
      (finish-scheduler scheduler))))

(defun launch-scheduler (scheduler)
  "Starts SCHEDULER's thread, after installing its notification hook, and
makes it the global scheduler. If nothing has been sent yet (the horizon is
0 beats), 0 beats is first moved to the backend's time now plus the lookahead,
so time spent building instruments before the start does not make the first
notes late. Returns SCHEDULER."
  (let ((now (clock-seconds (backend-now (scheduler-backend scheduler)))))
    (with-scheduler-lock (scheduler)
      (when (zerop (scheduler-horizon scheduler))
        (let ((new-origin (+ now (scheduler-lookahead scheduler))))
          (setf (scheduler-transport scheduler)
                (make-transport :bpm (transport-bpm (scheduler-transport scheduler))
                                :origin new-origin))
          (maphash (lambda (tl clock)
                     (declare (ignore tl))
                     (when (zerop (timeline-clock-horizon-beats clock))
                       (setf (timeline-clock-origin clock) new-origin
                             (timeline-clock-horizon-seconds clock) new-origin)))
                   (scheduler-timeline-clocks scheduler))))))
  (install-hook scheduler)
  (handler-bind ((error (lambda (c) (declare (ignore c)) (finish-scheduler scheduler))))
    (setf (scheduler-thread scheduler)
          (sb-thread:make-thread #'scheduler-loop :name "nami-play scheduler"
                                                   :arguments (list scheduler))))
  (setf *scheduler* scheduler))

(defun start-scheduler (backend &rest args &key lookahead tick log bpm)
  "Makes a scheduler on BACKEND (see MAKE-SCHEDULER for ARGS) and launches it
(see LAUNCH-SCHEDULER). Returns it."
  (declare (ignore lookahead tick log bpm))
  (launch-scheduler (apply #'make-scheduler backend args)))

(defun mark-stopping (scheduler)
  "Restores the notification hook, then marks SCHEDULER stopped, without
waiting for its thread. Idempotent. The hook goes first, as in
FINISH-SCHEDULER: once the scheduler is marked stopped, PLAY-PATTERN may start
a new one."
  (uninstall-hook scheduler)
  (with-scheduler-lock (scheduler)
    (setf (scheduler-stopping scheduler) t)))

(defun stop-scheduler (scheduler)
  "Stops SCHEDULER, joins its thread (unless called from it) and restores the
notification hook. Idempotent. The join waits at most *JOIN-TIMEOUT* seconds;
on a timeout a warning is logged and the thread is left to finish its step,
after which it sees that it is stopped and exits. Hold no lock the thread may
wait for (the API lock: a pattern function may call PLAY-PATTERN) while
calling it."
  (mark-stopping scheduler)
  (let ((thread (scheduler-thread scheduler)))
    (when (and thread (not (eq thread sb-thread:*current-thread*)))
      (sb-thread:join-thread thread :default nil :timeout *join-timeout*)
      (when (sb-thread:thread-alive-p thread)
        (safe-log (scheduler-log scheduler) (list :scheduler :join-timeout)
                  (make-condition 'simple-warning
                                  :format-control "the scheduler thread did not finish within ~A s; it is left to finish its step"
                                  :format-arguments (list *join-timeout*))
                  :scheduler))))
  (finish-scheduler scheduler))
