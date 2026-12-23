(in-package #:nami-play)

;;; The public API, on the global scheduler (*SCHEDULER*).

(defun engine-scheduler ()
  "A new scheduler, not yet launched, on the engine client's current server.
Signals PLAY-ERROR when no engine is running."
  (let ((server engine:*server*))
    (unless server
      (error 'play-error
             :detail "no engine is running: boot it first (the engine client's *SERVER* is NIL)"))
    (make-scheduler (make-engine-backend server))))

(defun trial-instruments (events)
  "The distinct instruments named by EVENTS' fields maps."
  (let ((out '()))
    (dolist (e events out)
      (let ((v (event-value e)))
        (when (fields-p v)
          (let ((i (field v :instrument)))
            (when (and i (symbolp i))
              (pushnew i out))))))))

(defun build-instruments (scheduler instruments)
  "Builds each of INSTRUMENTS not yet built, in the caller's thread, and builds
again each one whose build failed before (a success clears the failure). A
failed build is logged, and the scheduler does not try it again: its notes are
logged and not sent until a later PLAY-PATTERN builds it."
  (dolist (i instruments)
    (handler-case (ensure-built scheduler i :retry-failed t)
      (contained-error (c)
        (log-error (scheduler-log scheduler)
                   (list nil (type-of c) (princ-to-string c)) c)))))

(defun warn-empty-trial (log name events start &optional (end (+ start *trial-beats*)))
  "Logs a warning on LOG under (NAME :EMPTY-TRIAL) when the trial EVENTS, from
START to END beats, hold no onset, so no note: most often a phrase played at
beats that have already gone by. Never signals."
  (unless (some #'event-onset-p events)
    (safe-log log (list name :empty-trial)
              (make-condition
               'simple-warning
               :format-control "the trial cycle, beats ~A–~A, has no notes; a phrase whose beats have gone by plays nothing: make PHRASE the outermost function, or play it with :FROM-START T"
               :format-arguments (list start end))
              name)))

(defun phrase-pattern-p (pattern)
  "True when PATTERN is a phrase: a pattern whose meta holds a :LENGTH."
  (and (pattern-p pattern) (getf (pattern-meta pattern) :length) t))

(defun land-on-sam-p (pattern)
  "True when PATTERN is or contains a (LAND-ON :SAM ...) pattern."
  (nami-patterns::pattern-has-land-on-sam-p pattern))

(defun check-from-start-land-on-sam (pattern from-start)
  (when (and (land-on-sam-p pattern)
             (not (eq from-start :default))
             from-start)
    (error 'play-error
           :value from-start
           :detail "land-on :sam cannot be combined with :from-start t: land-on :sam places the phrase at an absolute sam relative to the swap point")))

(defun check-timeline (timeline)
  (unless (or (null timeline) (timeline-p timeline) (timeline-snapshot-p timeline))
    (error 'play-error :value timeline
                       :detail ":timeline must be a TIMELINE, TIMELINE-SNAPSHOT, or NIL")))

(defvar *session-seed* 0
  "Fallback session random seed when no engine server is booted or the engine
client does not yet provide NAMI:SERVER-SEED (engine plan 3b2).")

(defvar *warned-missing-server-seed* nil
  "Non-nil once we have warned that the booted engine lacks NAMI:SERVER-SEED / NAMI:SET-RANDOM-SEED.")

(defun maybe-warn-missing-server-seed ()
  (unless *warned-missing-server-seed*
    (setf *warned-missing-server-seed* t)
    (warn "Engine server is booted, but NAMI:SERVER-SEED / NAMI:SET-RANDOM-SEED are unavailable (arriving in engine plan 3b2); falling back to Lisp *session-seed*.")))

(defun session-seed ()
  "Returns the current session random seed, an (unsigned-byte 64).
When an engine server is booted and NAMI:SERVER-SEED is available, reads the
server's global seed; otherwise returns the Lisp session seed (default 0).

Examples:
  (let ((engine:*server* nil) (nami-play::*session-seed* 0))
    (session-seed))
  => 0"
  (let ((server engine:*server*)
        (sym (find-symbol "SERVER-SEED" "NAMI")))
    (cond
      ((and server sym (fboundp sym))
       (funcall sym :server server))
      (server
       (maybe-warn-missing-server-seed)
       *session-seed*)
      (t *session-seed*))))

(defun new-session-seed ()
  "Draws a fresh 64-bit random seed from (MAKE-RANDOM-STATE T), sets it as the
session seed (and on the engine server via NAMI:SET-RANDOM-SEED when booted and
available), logs \"session seed: N\", and returns N.

Examples:
  (let ((engine:*server* nil) (nami-play::*session-seed* 0))
    (let ((n (with-output-to-string (*standard-output*) (new-session-seed))))
      (not (null (search \"session seed:\" n)))))
  => T"
  (let ((n (random (ash 1 64) (make-random-state t)))
        (server engine:*server*)
        (sym (find-symbol "SET-RANDOM-SEED" "NAMI")))
    (setf *session-seed* n)
    (cond
      ((and server sym (fboundp sym))
       (funcall sym n :server server))
      (server
       (maybe-warn-missing-server-seed)))
    (format t "~&session seed: ~D~%" n)
    n))

(defun resolve-at-beat (at snap)
  "Resolves :AT (an exact non-negative rational or a BAR-POS) against SNAP (a
TIMELINE-SNAPSHOT or NIL). A float signals TIME-NOT-RATIONAL; a BAR-POS without
a timeline, a negative rational, or any other invalid value signals PLAY-ERROR."
  (cond ((floatp at) (check-time at))
        ((rationalp at)
         (when (minusp at)
           (error 'play-error :value at
                              :detail (format nil ":at must be non-negative, got ~S" at)))
         at)
        ((bar-pos-p at)
         (if snap
             (bar->beats snap at)
             (error 'play-error :value at
                                :detail ":at as a (bar ...) position requires :timeline")))
        (t (error 'play-error :value at
                               :detail (format nil ":at must be an exact rational or bar position, got ~S" at)))))

(defun effective-horizon (scheduler timeline snap)
  "Returns the effective scheduling horizon in beats for TIMELINE on SCHEDULER.
When called from inside a live cue handler for the same SCHEDULER, returns the
current sliced beat position for TIMELINE (computing it at the cue's absolute
seconds for idle timelines, or using the default transport when TIMELINE is NIL)
rather than the already-claimed window end, so players started or replaced by
the cue take effect at the cue's exact time. Caller holds SCHEDULER's lock."
  (if (and *active-cue-context*
           (eq scheduler (getf *active-cue-context* :scheduler)))
      (cond ((null timeline)
             (or (getf *active-cue-context* :def-beats)
                 (scheduler-horizon scheduler)))
            ((eq timeline (getf *active-cue-context* :timeline))
             (getf *active-cue-context* :cue-beats))
            (t
             (let ((entry (assoc timeline (getf *active-cue-context* :tl-beats) :test #'eq)))
               (cond (entry (cdr entry))
                     ((getf *active-cue-context* :cue-seconds)
                      (let* ((clk (gethash timeline (scheduler-timeline-clocks scheduler)))
                             (origin (if clk
                                         (timeline-clock-origin clk)
                                         (beats->seconds (scheduler-transport scheduler) 0)))
                             (tr (make-timeline-transport snap :origin origin)))
                        (exact-beats (seconds->beats tr (getf *active-cue-context* :cue-seconds)))))
                     (t (timeline-current-horizon scheduler timeline snap))))))
      (if timeline
          (timeline-current-horizon scheduler timeline snap)
          (scheduler-horizon scheduler))))

(defun play-on (scheduler name pattern &key (seed (session-seed)) (salt 0)
                                            (from-start :default) (quant :bar quant-p)
                                            at launch timeline swing part)
  "PLAY-PATTERN's work on SCHEDULER, and the only way a player is added or
replaced live (the tests drive it on a manual scheduler). The trial runs
outside the scheduler's lock, so a slow trial never stalls the loop and a
pattern function may call the public API. The trial's instruments are built
before the player is published, so the scheduler thread does not build them
at the same time. The swap position is the boundary the trial assumed (chosen
by QUANT on TIMELINE's clock, or AT when given, or the default clock when
TIMELINE is NIL), or a later one if the horizon has passed it meanwhile. Passing
both :AT and an explicit :QUANT signals PLAY-ERROR. FROM-START (:DEFAULT means T
for a phrase) plays PATTERN shifted so that its start (0 beats) is at the
swap: the trial queries it shifted to the boundary it assumes, and the player
gets it shifted to the swap actually used, chosen under the scheduler's lock
at publication. Explicit :FROM-START T with a (LAND-ON :SAM ...) pattern
signals PLAY-ERROR. SWING and PART are passed into the query context for
4-level swing resolution. When LAUNCH, the scheduler's thread is started, but
only if the trial succeeded and no scheduler became active during the trial (a
pattern function may itself call PLAY-PATTERN, which starts one): then the
player goes to that scheduler instead, and SCHEDULER, never launched, is
dropped with no hook installed and no thread. Returns PLAY-PATTERN's values."
  (check-timeline timeline)
  (check-from-start-land-on-sam pattern from-start)
  (when (and at quant-p)
    (error 'play-error :value at
                       :detail "cannot pass both :at and :quant to PLAY-PATTERN"))
  (unless at
    (check-quant quant))
  (check-from-start-land-on-sam pattern from-start)
  (let* ((from-start (if (eq from-start :default)
                         (and (not (land-on-sam-p pattern))
                              (phrase-pattern-p pattern))
                         from-start))
         (trial-snap (and timeline (timeline-snapshot timeline)))
         (at-trial-beat (and at (resolve-at-beat at trial-snap)))
         (log (scheduler-log scheduler)))
    (let* ((start (with-scheduler-lock (scheduler)
                    (let ((horizon (effective-horizon scheduler timeline trial-snap)))
                      (if at-trial-beat
                          (max at-trial-beat horizon)
                          (next-quant-boundary horizon quant trial-snap)))))
           (trial-context (make-context :seed seed :salt salt
                                        :timeline trial-snap
                                        :loop (and trial-snap (timeline-loop trial-snap))
                                        :swing swing :part part
                                        :swap-beats (if trial-snap
                                                        (elapsed->position trial-snap start)
                                                        start))))
      (multiple-value-bind (events trial-end)
          (handler-case (trial-player pattern start trial-context :from-start from-start)
            (contained-error (c)
              (log-error log (list name (type-of c) (princ-to-string c)) c
                         :player name)
              (return-from play-on (values :kept nil c))))
        (warn-empty-trial log name events start trial-end)
        (when launch
          ;; Checked under the API lock, which PLAY-PATTERN holds until the
          ;; launch, so no other scheduler can start in between.
          (let ((running (sb-thread:with-recursive-lock (*api-lock*)
                           (active-scheduler))))
            (when running
              (setf scheduler running
                    launch nil))))
        (build-instruments scheduler (trial-instruments events))
        (let ((swap (with-scheduler-lock (scheduler)
                      ;; If an earlier pending swap on ANY timeline is already
                      ;; past its timeline's claimed horizon (e.g. a step is in
                      ;; flight outside the lock), promote it before installing
                      ;; the new replacement so it is not lost on a timeline switch.
                      (let ((old (gethash name (scheduler-players scheduler))))
                        (when (and old (player-pending old))
                          (let* ((old-ptl (player-pending-timeline old))
                                 (old-horizon
                                   (if (and *active-cue-context*
                                            (eq scheduler (getf *active-cue-context* :scheduler)))
                                       (cond ((null old-ptl)
                                              (or (getf *active-cue-context* :def-beats)
                                                  (scheduler-horizon scheduler)))
                                             ((eq old-ptl (getf *active-cue-context* :timeline))
                                              (getf *active-cue-context* :cue-beats))
                                             (t
                                              (let ((entry (assoc old-ptl (getf *active-cue-context* :tl-beats) :test #'eq)))
                                                (if entry
                                                    (cdr entry)
                                                    (let ((clk (gethash old-ptl (scheduler-timeline-clocks scheduler))))
                                                      (if clk
                                                          (timeline-clock-horizon-beats clk)
                                                          (timeline-current-horizon scheduler old-ptl
                                                                                    (timeline-snapshot old-ptl))))))))
                                       (if (null old-ptl)
                                           (scheduler-horizon scheduler)
                                           (let ((clk (gethash old-ptl (scheduler-timeline-clocks scheduler))))
                                             (if clk
                                                 (timeline-clock-horizon-beats clk)
                                                 (timeline-current-horizon scheduler old-ptl
                                                                           (timeline-snapshot old-ptl))))))))
                            (when (< (player-swap-beats old) old-horizon)
                              (promote-player old)))))
                      (let* ((pub-snap (and timeline (timeline-snapshot timeline)))
                             (horizon (progn
                                        (when timeline
                                          (ensure-timeline-clock scheduler timeline pub-snap))
                                        (effective-horizon scheduler timeline pub-snap)))
                             (swap (if at
                                       (max (resolve-at-beat at pub-snap) horizon)
                                       (max start (next-quant-boundary horizon quant pub-snap))))
                             (pub-context (make-context :seed seed :salt salt
                                                        :timeline pub-snap
                                                        :loop (and pub-snap (timeline-loop pub-snap))
                                                        :swing swing :part part
                                                        :swap-beats (if pub-snap
                                                                        (elapsed->position pub-snap swap)
                                                                        swap))))
                        (publish-player (scheduler-players scheduler) name
                                        pattern swap pub-context timeline
                                        (and from-start swap))))))
          (when launch
            (launch-scheduler scheduler))
          (values :scheduled swap))))))

(defun play-pattern (name pattern &key (seed (session-seed)) (salt 0)
                                       (from-start :default) (quant :bar quant-p)
                                       at timeline swing part)
  "Plays PATTERN as player NAME, from the next quantisation boundary not yet
sent (or from explicit beat position AT); a player already named NAME is
replaced there, so no onset is played by both versions. QUANT controls the swap
boundary: :BAR (the default, next bar boundary on TIMELINE, or a multiple of
+CYCLE+ beats when TIMELINE is NIL), a positive exact rational number of beats
(as from BEATS), or NIL to swap immediately at the current horizon. A float
QUANT signals TIME-NOT-RATIONAL; any other invalid QUANT signals PLAY-ERROR.
AT schedules the swap at an exact non-negative rational beat or (BAR n [beat])
position on TIMELINE (or the current horizon if later); passing both :AT and an
explicit :QUANT signals PLAY-ERROR. Inside a live cue handler, passing :AT beats
starts or replaces the player at the cue's exact beat position even within the
current lookahead window. SEED is the integer seed of the
pattern's random choices, defaulting to (SESSION-SEED). SALT is an integer
player salt (default 0) mixed independently into every random function's own
salt. Players sharing a seed share random choices unless separated by a
different SEED or SALT; player names never affect randomness. The scheduler
starts on the engine client's current server if it is not running; with no
server, PLAY-ERROR is signalled. A
scheduler started this way runs the trial and the builds first, and its
0 beats is the engine's time when its thread starts plus *LOOKAHEAD*. The
scheduler keeps the server it started on: after the engine client boots
another server, PLAY-PATTERN goes on sending to the old one until
SHUTDOWN-SCHEDULER, and the next PLAY-PATTERN then starts on the new one.
Called by a pattern function in the scheduler's own thread, it never starts a
scheduler: with none running (it is shutting down), the call is logged as a
PLAY-ERROR and the values are :KEPT, NIL and the condition.

First PATTERN is queried over one bar of TIMELINE (or one cycle when TIMELINE
is NIL) from the boundary (a trial). If that
fails, the error is logged, any old player goes on unchanged, and the values
are :KEPT, NIL and the condition. Otherwise every instrument found in the
trial is built (in the caller's thread, so the scheduler rarely compiles),
then the player is published, and the values are :SCHEDULED and the swap
beat: the boundary the trial assumed, or a later one if the scheduler has
sent past it meanwhile. A new name starts at the swap; a replaced
player plays the old pattern up to it. The trial runs outside the scheduler's
lock, so a pattern function may call this API. A failed trial does not start
the scheduler. A trial that succeeds with no notes logs one warning for the
call, under (NAME :EMPTY-TRIAL), suggesting PHRASE outermost or :FROM-START
T, since the usual cause is a phrase played at beats that have gone by; the
player is still published. An instrument whose build fails is only logged: the status is
still :SCHEDULED, and the notes that use it are not sent but logged, without
the scheduler trying the build again. A later PLAY-PATTERN whose trial uses
the instrument builds it again, so after fixing a synthdef, play the pattern
again.

TIMELINE (a TIMELINE, TIMELINE-SNAPSHOT, or NIL) provides the player's own
clock (tempo maps, ramps, and loops), meter, swing, scale, mode, harmony, and
transposition lanes: each field whose value is a symbolic pitch (:A4,
(NAMI-SCALES:DEGREE 2), ...) is resolved to Hz at the event's onset via
PITCH-ENV-AT. A pitch that cannot resolve (a degree with no mode, say) is an
error in that event: logged, and that note dropped. Any other value signals
PLAY-ERROR.

SWING is an optional player-level swing spec (exact rational in [0, 1),
(:AMOUNT s [:EVERY sub]), (:SCALE k [:EVERY sub]), or (:EVERY sub)) and PART an
optional keyword naming a part for timeline :SWING lane lookup (4-level swing,
warped once per event). SWING works both with and without TIMELINE.

FROM-START T places PATTERN's 0 beats at the swap, so it plays from its
beginning whenever it is played, and its cycle and pass numbers (and so its
seeded random choices) count from there. With FROM-START NIL, PATTERN keeps
absolute beats from the scheduler's start, so players stay in phase with each
other. The default, :DEFAULT, is T for a phrase (a pattern with a length; see
PHRASE) and NIL otherwise: a phrase plays once from the swap and ends, and a
cyclic pattern keeps its phase. Combining explicit :FROM-START T with a (LAND-ON :SAM ...) pattern signals
PLAY-ERROR because LAND-ON :SAM places the phrase at an absolute sam relative
to the swap point (note that a LAND-ON :SAM built dynamically inside a PFLATMAP
function cannot be checked against :FROM-START T before it is queried). A transformed phrase is still a phrase: the
! operators and the other transformations keep its length (see PHRASE), so
(play-pattern 'x (!> (phrase (euclid 3 8) 4) (fields ...))) plays it from its
start. With FROM-START NIL a phrase plays only if its beats [0, length) are
still ahead of the scheduler, which in practice means right after the
scheduler starts: use it to line a phrase up with absolute beats at the
start of a session. The swap is the one actually used: when the
scheduler has sent past the trial's boundary, PATTERN's 0 beats is the later
position, and the trial queried it placed at the boundary it assumed.

Each pattern event's value must be a fields map with an :INSTRUMENT, the
synthdef's symbol; see EVENT-NOTES. An error in a later event is logged and
that note is skipped.

The engine example boots a :NULL engine (no audio device) and plays a tone;
a new scheduler's first swap is at 0 beats. The first plain one stops any
scheduler, then shows the error with no engine. The second defines a
synthdef (on the Lisp side only) and plays a phrase on a scheduler stepped
by hand with a recording backend (no engine): at 120 bpm B beats is at
1/5 + B/2 s. The scheduler has sent up to 2 beats when the phrase is played,
so the swap is at 4 beats, and the phrase's notes, at 0 and 2 beats,
sound at 4 and 6 beats.

Examples (engine):
  (progn
    (engine:defsynth play-doc-tone ((freq 440))
      (out 0 (* 1/4 (sin-osc freq))))
    (let ((server (engine:boot :driver :null)))
      (unwind-protect
           (multiple-value-list
            (play-pattern 'doc-tone (per-cycle (fields :instrument 'play-doc-tone :freq 440))))
        (shutdown-scheduler)
        (engine:quit server))))
  => (:SCHEDULED 0)

Examples:
  (let ((engine:*server* nil))
    (shutdown-scheduler)
    (handler-case (play-pattern 'lead (fields :instrument 'sine :freq 440))
      (play-error () :no-engine)))
  => :NO-ENGINE
  (progn
    (engine:defsynth from-start-doc-tone ((freq 440))
      (out 0 (* 1/4 (sin-osc freq))))
    (let* ((backend (make-recording-backend))
           (s (nami-play::make-scheduler
               backend :log (make-rate-limited-log :stream (make-broadcast-stream))))
           (nami-play::*scheduler* s)
           (tone (fields :instrument 'from-start-doc-tone :freq 440)))
      (flet ((run-to (seconds)
               (loop for now from (backend-now backend) to seconds by 1/10
                     do (setf (backend-now backend) now)
                        (nami-play::scheduler-step s))))
        (run-to 1)
        (let ((played (multiple-value-list
                       (play-pattern 'intro (phrase (seq tone tone) 4)))))
          (run-to 5)
          (list played (mapcar #'third (recording-notes backend)))))))
  => ((:SCHEDULED 4) (11/5 16/5))"
  (check-from-start-land-on-sam pattern from-start)
  (when (and at quant-p)
    (error 'play-error :value at
                       :detail "cannot pass both :at and :quant to PLAY-PATTERN"))
  (sb-thread:with-recursive-lock (*api-lock*)
    ;; A new scheduler runs the trial and the builds with horizon 0 before its
    ;; thread starts, so the first player starts at 0 beats.
    (let ((running (active-scheduler)))
      (cond (running
             (if at
                 (play-on running name pattern :seed seed :salt salt
                          :from-start from-start :at at :timeline timeline
                          :swing swing :part part)
                 (play-on running name pattern :seed seed :salt salt
                          :from-start from-start :quant quant :timeline timeline
                          :swing swing :part part)))
            (*in-scheduler-thread*
             ;; A pattern function in a scheduler thread that is stopping:
             ;; starting a scheduler here would outlive the shutdown.
             (let ((c (make-condition
                       'play-error
                       :value name
                       :detail "PLAY-PATTERN was called in the scheduler thread with no scheduler running; the player is not started")))
               (safe-log (scheduler-log *in-scheduler-thread*)
                         (list name 'play-error :in-scheduler-thread) c name)
               (values :kept nil c)))
            (t
             (if at
                 (play-on (engine-scheduler) name pattern :seed seed :salt salt
                          :from-start from-start :at at :timeline timeline
                          :swing swing :part part :launch t)
                 (play-on (engine-scheduler) name pattern :seed seed :salt salt
                          :from-start from-start :quant quant :timeline timeline
                          :swing swing :part part :launch t)))))))

(defun stop-pattern (name)
  "Stops player NAME: it renders nothing from the next window not yet sent.
Notes already sent end with their own frees. Stopping a name that is not
playing does nothing. Returns NIL.

Examples:
  (stop-pattern 'nothing-playing)
  => NIL"
  (let ((s (active-scheduler)))
    (when s
      (with-scheduler-lock (s)
        (remhash name (scheduler-players s))
        (prune-timeline-clocks s))))
  nil)

(defun stop-all-patterns ()
  "Stops every player, as STOP-PATTERN does. The scheduler keeps running.
Returns NIL.

Examples:
  (stop-all-patterns)
  => NIL"
  (let ((s (active-scheduler)))
    (when s
      (with-scheduler-lock (s)
        (clrhash (scheduler-players s))
        (prune-timeline-clocks s))))
  nil)

(defun pattern-players ()
  "Returns a list of the names of the players, in no particular order: NIL
when the scheduler is not running.

Examples:
  (pattern-players)
  => NIL"
  (let ((s (active-scheduler)))
    (when s
      (with-scheduler-lock (s)
        (loop for name being the hash-keys of (scheduler-players s) collect name)))))

(defun pattern-tempo ()
  "Returns the tempo in beats per minute: the running scheduler's, or the one
a scheduler will start at (120 by default). Set it with SETF: the new tempo,
a positive exact rational, applies from the first window not yet sent, so
notes already sent keep their times. A float signals TIME-NOT-RATIONAL.

Examples:
  (pattern-tempo)
  => 120
  (handler-case (setf (pattern-tempo) 140.0)
    (time-not-rational () :not-rational))
  => :NOT-RATIONAL"
  (let ((s (active-scheduler)))
    (if s
        (with-scheduler-lock (s)
          (transport-bpm (scheduler-transport s)))
        *tempo*)))

(defun (setf pattern-tempo) (bpm)
  "Sets the tempo to BPM beats per minute, a positive exact rational, and
returns BPM. A running scheduler applies it from the first window not yet
sent; notes already sent keep their times. A scheduler started later begins at
this tempo. A float signals TIME-NOT-RATIONAL and a non-positive BPM signals
PATTERN-ERROR, with the tempo unchanged.

Examples:
  (let ((nami-play::*scheduler* nil) (nami-play::*tempo* 120))
    (list (setf (pattern-tempo) 90) (pattern-tempo)))
  => (90 90)
  (handler-case (setf (pattern-tempo) 0) (pattern-error () :rejected))
  => :REJECTED"
  (check-bpm bpm)
  (let ((s (active-scheduler)))
    (when s
      (set-scheduler-tempo s bpm)))
  (setf *tempo* bpm))

(defun late-count ()
  "Returns six values from the scheduler (zeros and NIL when none has run):
LATE, notes sent less than the backend's lead before their onset, or reported
late by the engine although sent in time; each note counts once. DROPPED,
notes more than *LOOKAHEAD* past their onset when their window rendered,
which were not sent. ENGINE-LATE, the engine's :LATE notifications while the
scheduler ran (a note's play and its free may each send one); each is also
logged to *LOG*, rate-limited, as an ENGINE-LATE-NOTE, instead of being
printed by the engine client. The hook sees the engine client's
notifications from every server, so a :LATE from a RENDER-PATTERN during live
play, or from a second server, is counted in ENGINE-LATE too. MIN-MARGIN, the
smallest margin of the notes sent, in seconds: onset minus the backend's lead
minus the time it was sent, negative for a late note; NIL when none was sent.
The engine backend's lead is the engine's required lead (its device latency
plus one callback period). A note exactly one
*LOOKAHEAD* late counts as LATE, not DROPPED. STALLED-BEATS (a rational) and
STALLED-SECONDS (a real), the spans the scheduler skipped after stalls,
summed: when a step finds the first beat not yet sent more than four
lookaheads behind the clock (the computer slept, say), it resumes from now on
the same beat grid without querying the missed span, whose notes would be
dropped, or sent late, anyway; it logs one line, rate-limited, and adds the
span here, exactly; no note in it counts as LATE or DROPPED. The values of a
stopped scheduler stay readable until a new one starts.

Examples:
  (multiple-value-list (late-count))
  => (0 0 0 NIL 0 0)"
  (let ((s *scheduler*))
    (if s
        (with-scheduler-lock (s)
          (values (scheduler-late s) (scheduler-dropped s) (scheduler-engine-late s)
                  (scheduler-min-margin s)
                  (scheduler-stalled-beats s) (scheduler-stalled-seconds s)))
        (values 0 0 0 nil 0 0))))

(defun reset-late-count ()
  "Sets the three counts and the two stall totals of LATE-COUNT to zero and
its MIN-MARGIN to NIL.
Notes sent on time before the reset are still counted late if the engine
reports them late afterwards. Returns NIL.

Examples:
  (reset-late-count)
  => NIL
  (progn (reset-late-count) (multiple-value-list (late-count)))
  => (0 0 0 NIL 0 0)"
  (let ((s *scheduler*))
    (when s
      (with-scheduler-lock (s)
        (setf (scheduler-late s) 0
              (scheduler-dropped s) 0
              (scheduler-engine-late s) 0
              (scheduler-min-margin s) nil
              (scheduler-stalled-beats s) 0
              (scheduler-stalled-seconds s) 0))))
  nil)

(defun shutdown-scheduler ()
  "Stops the scheduler: its thread finishes its step and is joined, the
players are dropped, and the engine client's notification hook is restored.
The join waits at most a set time (by default 5 seconds); a thread still busy
after that (a note or a build that hangs) is logged with a warning and left to
finish its step, and the scheduler is stopped all the same.
Notes already sent end with their own frees. Doing it again, or with no
scheduler, does nothing. Returns NIL.

Examples:
  (shutdown-scheduler)
  => NIL"
  ;; Marked stopped under the API lock, so no PLAY-PATTERN can still pick it
  ;; as the running scheduler; joined after the lock is released, so a
  ;; pattern function in the scheduler thread that calls PLAY-PATTERN does not
  ;; wait on the lock until the join times out.
  (let ((s (sb-thread:with-recursive-lock (*api-lock*)
             (let ((s *scheduler*))
               (when s
                 (mark-stopping s))
               s))))
    (when s
      (stop-scheduler s)))
  nil)
