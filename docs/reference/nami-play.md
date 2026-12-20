# nami-play

Nami play: plays nami-patterns patterns on the Nami engine.

## Functions

### cue-handler

`(action)`

Returns the registered live cue handler function for ACTION (compared with
EQUAL), or NIL if none is registered.

Examples:

```lisp
(cue-handler :no-such-cue-action)
=> NIL
```

### event-notes

`(event transport &optional pitch-env &key (pass 0))`

Turns the onset EVENT into notes for the engine, a list of
(instrument args onset end) with the times in seconds on TRANSPORT. A field
whose value is a symbolic pitch (NAMI-SCALES:PITCH-P) is resolved to Hz in
PITCH-ENV, which may be NIL (an empty pitch environment, where note names and
MIDI numbers resolve in 12-EDO at A = 440 Hz), a NAMI-SCALES:PITCH-ENV, or a
TIMELINE / TIMELINE-SNAPSHOT (resolved at EVENT's whole-start and PASS via
PITCH-ENV-AT). A pitch that cannot be resolved signals BAD-EVENT, with a
USE-VALUE restart for the field's value.
The event's value must be a fields map; tuples in it expand, one note per
element. Its :instrument is the synthdef's symbol. The fields :instrument,
:part, :voice, :rest, :legato and :nudge are not sent; every other field must
be a number and a parameter of the instrument, and ARGS is a fresh plist of
them in key order. The note starts at the whole's start plus :nudge (beats)
and lasts the whole's length times :legato (default 1). :rest true gives no
notes. Signals BAD-EVENT for a value that is not a fields map, a missing or
undefined :instrument, a non-numeric field, a non-positive or non-numeric
:legato, a non-numeric :nudge, an :instrument that is not a symbol, and
UNKNOWN-PARAMETER for a field the instrument lacks.

Examples:

```lisp
(progn
  (engine:defsynth event-notes-doc-tone ((freq 440) (amp 1/4)) (out 0 (* freq amp)))
  (event-notes (make-event :whole-start 1 :whole-end 3/2
                           :part-start 1 :part-end 3/2
                           :value (fields :instrument 'event-notes-doc-tone
                                          :freq 440 :amp 1/4))
               (make-transport :bpm 120 :origin 10)))
=> ((EVENT-NOTES-DOC-TONE (:FREQ 440 :AMP 1/4) 21/2 43/4))
(event-notes (make-event :whole-start 1 :whole-end 3/2
                         :part-start 1 :part-end 3/2
                         :value (fields :instrument 'sine :rest t))
             (make-transport))
=> NIL
(event-notes (make-event :whole-start 0 :whole-end 1
                         :part-start 0 :part-end 1
                         :value (fields :instrument 'event-notes-doc-tone
                                        :freq (nami-scales:degree 0)))
             (make-transport)
             (nami-scales:make-pitch-env :mode (nami-scales:mode :minor :a3)))
=> ((EVENT-NOTES-DOC-TONE (:FREQ 220.0d0) 0 1/2))
(let ((tl (make-timeline)))
  (timeline-set tl :mode (bar 1) (nami-scales:mode :minor :a3))
  (event-notes (make-event :whole-start 0 :whole-end 1
                           :part-start 0 :part-end 1
                           :value (fields :instrument 'event-notes-doc-tone
                                          :freq (nami-scales:degree 0)))
               (make-transport) (timeline-snapshot tl)))
=> ((EVENT-NOTES-DOC-TONE (:FREQ 220.0d0) 0 1/2))
```

### late-count

`nil`

Returns six values from the scheduler (zeros and NIL when none has run):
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

```lisp
(multiple-value-list (late-count))
=> (0 0 0 NIL 0 0)
```

### log-counts

`(log)`

Returns an alist of key to the total number of occurrences logged under it.

Examples:

```lisp
(let ((log (make-rate-limited-log :stream (make-broadcast-stream))))
  (log-error log '(nil simple-error "x") (make-condition 'simple-error))
  (log-counts log))
=> (((NIL SIMPLE-ERROR "x") . 1))
```

### log-error

`(log key condition &key player)`

Logs CONDITION for PLAYER under KEY, any list (compared with EQUAL) that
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
interval are only counted; the next one after it prints "(repeated N
times)" for the suppressed ones, then starts a new interval. It is safe to
call from several threads at once. Returns NIL.

Examples:

```lisp
(let ((log (make-rate-limited-log :stream (make-broadcast-stream))))
  (log-error log '(nil simple-error "x") (make-condition 'simple-error))
  (cdar (log-counts log)))
=> 1
```

### make-engine-backend

`(server)`

Wraps the engine client SERVER (the value of its boot function) as a backend.

Examples:

```lisp
(typep (make-engine-backend nil) 'engine-backend)
=> T
```

### make-rate-limited-log

`(&key (stream *error-output*) (interval 10) clock)`

Makes a log that prints the first occurrence of each error key and then
at most one line per INTERVAL seconds for it. CLOCK is a function of no
arguments returning seconds (default: wall time). Returns the log.

Examples:

```lisp
(log-counts (make-rate-limited-log :stream (make-broadcast-stream)))
=> NIL
```

### make-recording-backend

`(&key (now 0) (lead 0))`

Makes a recording backend whose clock reads NOW seconds and whose lead is
LEAD seconds; set them with (setf backend-now) and (setf backend-lead).
Returns the backend.

Examples:

```lisp
(backend-now (make-recording-backend :now 3))
=> 3
(backend-lead (make-recording-backend :lead 1/40))
=> 1/40
```

### make-transport

`(&key (bpm 120) (origin 0))`

Makes a transport with tempo BPM (beats per minute) whose 0-beats point falls
at ORIGIN seconds. BPM and ORIGIN must be exact rationals, and BPM positive; a
float signals TIME-NOT-RATIONAL and a non-positive BPM signals PATTERN-ERROR.
Returns the transport.

Examples:

```lisp
(beats->seconds (make-transport :bpm 120 :origin 10) 1)
=> 21/2
(handler-case (make-transport :bpm 120.0) (time-not-rational () :signalled))
=> :SIGNALLED
```

### new-session-seed

`nil`

Draws a fresh 64-bit random seed from (MAKE-RANDOM-STATE T), sets it as the
session seed (and on the engine server via NAMI:SET-RANDOM-SEED when booted and
available), logs "session seed: N", and returns N.

Examples:

```lisp
(let ((engine:*server* nil) (nami-play::*session-seed* 0))
  (let ((n (with-output-to-string (*standard-output*) (new-session-seed))))
    (not (null (search "session seed:" n)))))
=> T
```

### next-boundary

`(beats)`

Returns the smallest cycle boundary (a multiple of +CYCLE+ beats) that is
at least BEATS, an exact rational.

Examples:

```lisp
(next-boundary 5)
=> 8
(next-boundary 8)
=> 8
```

### pattern-players

`nil`

Returns a list of the names of the players, in no particular order: NIL
when the scheduler is not running.

Examples:

```lisp
(pattern-players)
=> NIL
```

### pattern-tempo

`nil`

Returns the tempo in beats per minute: the running scheduler's, or the one
a scheduler will start at (120 by default). Set it with SETF: the new tempo,
a positive exact rational, applies from the first window not yet sent, so
notes already sent keep their times. A float signals TIME-NOT-RATIONAL.

Examples:

```lisp
(pattern-tempo)
=> 120
(handler-case (setf (pattern-tempo) 140.0)
  (time-not-rational () :not-rational))
=> :NOT-RATIONAL
```

### play-pattern

`(name pattern &key (seed (session-seed)) (salt 0) (from-start :default) (quant :bar quant-p) at timeline swing part)`

Plays PATTERN as player NAME, from the next quantisation boundary not yet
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

```lisp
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
```

Examples:

```lisp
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
=> ((:SCHEDULED 4) (11/5 16/5))
```

### recording-notes

`(backend)`

The notes recorded by BACKEND, oldest first, each (instrument args onset end).

Examples:

```lisp
(recording-notes (make-recording-backend))
=> NIL
```

### register-cue-handler

`(action fn)`

Registers FN as the live handler for cues whose CUE-ACTION matches ACTION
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

```lisp
(let ((fn (lambda (cue tl beats pass)
            (declare (ignore cue tl beats pass))
            nil)))
  (unwind-protect
       (eq fn (register-cue-handler :doc-example-cue fn))
    (unregister-cue-handler :doc-example-cue)))
=> T
```

### render-pattern

`(pattern path &key beats (bpm 120 bpm-p) timeline swing part (tail 1) (seed (session-seed)) (salt 0) (sample-rate 48000) (format :f32))`

Renders PATTERN from 0 to BEATS elapsed beats to the WAV file PATH through
the engine's offline path (a :null engine that renders faster than real time).
Returns PATH, or NIL if the render was aborted (see below).

TIMELINE is a TIMELINE, TIMELINE-SNAPSHOT, or NIL. When TIMELINE is NIL, an
implicit 4/4 timeline at BPM beats per minute (default 120) is used; passing
both a non-nil TIMELINE and an explicit :BPM signals PLAY-ERROR. When TIMELINE
is given, a single immutable snapshot is captured at the start of the render
and supplies meter, tempo (including ramps), loops, swing, scale, mode,
harmony, and transposition. Cues on TIMELINE never execute offline. SWING is an
optional player-level swing spec and PART an optional keyword naming a part for
timeline :SWING lookup (4-level swing, warped once per event).

The file lasts the exact duration of BEATS elapsed beats on the timeline (across
tempo maps, ramps, and loops), plus TAIL seconds (default 1) for the notes'
ends and any ringing. BEATS, BPM and TAIL are exact rationals (a float signals
TIME-NOT-RATIONAL, before the engine starts); BEATS and BPM are positive and
TAIL not negative. A missing or non-positive BEATS, a negative TAIL, an invalid
TIMELINE, or passing both :TIMELINE and :BPM signals PLAY-ERROR, and a
non-positive BPM signals PATTERN-ERROR. SEED is the integer seed of the
pattern's random choices (defaulting to (SESSION-SEED)), SALT an integer player
salt (default 0) mixed independently into every random function's own salt,
SAMPLE-RATE the file's rate in Hz and FORMAT the engine's sample format, :F32
or :F64.

The pattern is played as PLAY-PATTERN plays it (see EVENT-NOTES): each event's
value is a fields map with an :INSTRUMENT, the synthdef's symbol, which must be
defined (DEFSYNTH); it is built as needed. An error in an event is signalled,
with two restarts (three for a pitch that cannot resolve, which also offers
USE-VALUE for the field's value): SKIP-EVENT drops that note and goes on (the
file is written without it), and ABORT abandons the render: no file is written
and NIL is returned. Leaving by any other non-local exit writes no file either.

Rendering needs the engine (run `make engine client`). The plain examples show
what is checked before it starts; the engine example renders one beat.

Examples (engine):

```lisp
(let ((path (merge-pathnames
             (format nil "nami-play-doc-~36R.wav"
                     (random (expt 36 8) (make-random-state t)))
             (uiop:temporary-directory))))
  (engine:defsynth render-doc-tone ((freq 440))
    (out 0 (* 1/4 (sin-osc freq))))
  (unwind-protect
       (and (equal (render-pattern
                    (per-cycle (fields :instrument 'render-doc-tone :freq 440))
                    path :beats 1)
                   path)
            (probe-file path)
            (plusp (with-open-file (s path :element-type '(unsigned-byte 8))
                     (file-length s))))
    (uiop:delete-file-if-exists path)))
=> T
```

Examples:

```lisp
(handler-case (render-pattern (per-cycle (fields :instrument 'sine)) "out.wav"
                              :beats 4 :bpm 120.0)
  (time-not-rational () :not-rational))
=> :NOT-RATIONAL
(handler-case (render-pattern (per-cycle (fields :instrument 'sine)) "out.wav"
                              :beats 4 :timeline (make-timeline) :bpm 120)
  (play-error () :conflict))
=> :CONFLICT
```

### reset-late-count

`nil`

Sets the three counts and the two stall totals of LATE-COUNT to zero and
its MIN-MARGIN to NIL.
Notes sent on time before the reset are still counted late if the engine
reports them late afterwards. Returns NIL.

Examples:

```lisp
(reset-late-count)
=> NIL
(progn (reset-late-count) (multiple-value-list (late-count)))
=> (0 0 0 NIL 0 0)
```

### session-seed

`nil`

Returns the current session random seed, an (unsigned-byte 64).
When an engine server is booted and NAMI:SERVER-SEED is available, reads the
server's global seed; otherwise returns the Lisp session seed (default 0).

Examples:

```lisp
(let ((engine:*server* nil) (nami-play::*session-seed* 0))
  (session-seed))
=> 0
```

### set-transport-bpm

`(transport bpm at-beats)`

Changes the tempo of TRANSPORT to BPM from AT-BEATS on, re-anchoring there:
beats before AT-BEATS keep their times, and later beats run at the new tempo.
AT-BEATS must not be before the last tempo change. BPM must be a positive exact
rational (a float signals TIME-NOT-RATIONAL). Returns TRANSPORT.

Examples:

```lisp
(let ((tr (make-transport :bpm 120 :origin 2)))
  (set-transport-bpm tr 60 4)
  (list (beats->seconds tr 3) (beats->seconds tr 6)))
=> (7/2 6)
```

### shutdown-scheduler

`nil`

Stops the scheduler: its thread finishes its step and is joined, the
players are dropped, and the engine client's notification hook is restored.
The join waits at most a set time (by default 5 seconds); a thread still busy
after that (a note or a build that hangs) is logged with a warning and left to
finish its step, and the scheduler is stopped all the same.
Notes already sent end with their own frees. Doing it again, or with no
scheduler, does nothing. Returns NIL.

Examples:

```lisp
(shutdown-scheduler)
=> NIL
```

### skip-event

`(&optional condition)`

Invokes the SKIP-EVENT restart, which an offline render offers when a note
fails: the note is dropped and rendering goes on with the rest. CONDITION, when
given, selects the restarts established for that condition. Signals
CONTROL-ERROR when there is no such restart.

Examples:

```lisp
(restart-case (skip-event) (skip-event () :skipped))
=> :SKIPPED
(handler-case (skip-event) (control-error () :no-restart))
=> :NO-RESTART
```

### stop-all-patterns

`nil`

Stops every player, as STOP-PATTERN does. The scheduler keeps running.
Returns NIL.

Examples:

```lisp
(stop-all-patterns)
=> NIL
```

### stop-pattern

`(name)`

Stops player NAME: it renders nothing from the next window not yet sent.
Notes already sent end with their own frees. Stopping a name that is not
playing does nothing. Returns NIL.

Examples:

```lisp
(stop-pattern 'nothing-playing)
=> NIL
```

### unregister-cue-handler

`(action)`

Removes the registered live cue handler for ACTION (compared with EQUAL).
Returns T if a handler was removed, or NIL if none was registered.

Examples:

```lisp
(progn
  (register-cue-handler :doc-unreg-cue (lambda (c tl b p) (declare (ignore c tl b p))))
  (list (unregister-cue-handler :doc-unreg-cue)
        (unregister-cue-handler :doc-unreg-cue)))
=> (T NIL)
```

## Generic functions

### backend-build

`(backend instrument)`

Prepares INSTRUMENT (a synthdef symbol) for playing.

Examples:

```lisp
(backend-build (make-recording-backend) 'sine)
=> NIL
```

### backend-lead

`(backend)`

How long before a note's onset the backend must have received
it, in seconds. The scheduler counts a note sent later than that as late. A
recording backend's lead is 0 unless given (MAKE-RECORDING-BACKEND's :LEAD, or
SETF); the engine backend's is its server's required lead (the device latency
D plus one callback period).

Examples:

```lisp
(backend-lead (make-recording-backend))
=> 0
(backend-lead (make-recording-backend :lead 3/100))
=> 3/100
```

### backend-note

`(backend instrument args onset end)`

Plays INSTRUMENT with ARGS (a plist) from ONSET to END, both in seconds.
Returns the note's id: a non-NIL object that identifies the note in the
backend's notifications (the engine backend's node id; the recording backend's
1-based index of the note in its recording), or NIL when the backend has none.

Examples:

```lisp
(let ((b (make-recording-backend)))
  (list (backend-note b 'sine '(:freq 440) 1 2)
        (backend-note b 'saw '() 3 4)
        (recording-notes b)))
=> (1 2 ((SINE (:FREQ 440) 1 2) (SAW NIL 3 4)))
```

### backend-now

`(backend)`

The backend's current time in seconds.

Examples:

```lisp
(backend-now (make-recording-backend))
=> 0
```

### backend-server

`(object)`

Returns the engine client server that an ENGINE-BACKEND plays on, as
given to MAKE-ENGINE-BACKEND.

Examples:

```lisp
(backend-server (make-engine-backend :a-server))
=> :A-SERVER
(backend-server (make-engine-backend nil))
=> NIL
```

### bad-event-event

`(condition)`

Returns the event that a BAD-EVENT is about (NIL when not known).

Examples:

```lisp
(bad-event-event (make-condition 'bad-event :event :an-event))
=> :AN-EVENT
```

### bad-event-field

`(condition)`

Returns the field of the event that a BAD-EVENT is about, a keyword, or
NIL when the problem is not in a field (the value is not a fields map).

Examples:

```lisp
(bad-event-field (make-condition 'bad-event :field :legato))
=> :LEGATO
(bad-event-field (make-condition 'bad-event))
=> NIL
```

### bad-event-player

`(condition)`

Returns the name of the player whose event a BAD-EVENT is about, or NIL
when it is not known (EVENT-NOTES does not know it).

Examples:

```lisp
(bad-event-player (make-condition 'bad-event :player 'lead))
=> LEAD
(bad-event-player (make-condition 'bad-event))
=> NIL
```

### bad-event-reason

`(condition)`

Returns the reason text of a BAD-EVENT, a string. It is "bad event"
when none was given.

Examples:

```lisp
(bad-event-reason (make-condition 'bad-event :reason "no instrument"))
=> "no instrument"
(bad-event-reason (make-condition 'bad-event))
=> "bad event"
```

### beats->seconds

`(nami-patterns::object beats)`

Convert BEATS (an exact rational count of beats from the
start) to seconds on OBJECT (a TIMELINE, TIMELINE-SNAPSHOT, or TRANSPORT).

Examples:

```lisp
(beats->seconds (make-timeline :tempo 120) 2)
=> 1
```

### engine-late-note-late-by

`(condition)`

Returns how late the engine applied the node of an ENGINE-LATE-NOTE, in
samples.

Examples:

```lisp
(engine-late-note-late-by (make-condition 'engine-late-note :late-by 480))
=> 480
```

### engine-late-note-node-id

`(condition)`

Returns the engine node id of an ENGINE-LATE-NOTE.

Examples:

```lisp
(engine-late-note-node-id (make-condition 'engine-late-note :node-id 12))
=> 12
```

### engine-notification-error-kind

`(condition)`

Returns the kind of an ENGINE-NOTIFICATION-ERROR, as the engine sent it.

Examples:

```lisp
(engine-notification-error-kind
 (make-condition 'engine-notification-error :kind :bad-node))
=> :BAD-NODE
```

### engine-notification-error-message

`(condition)`

Returns the engine's message text of an ENGINE-NOTIFICATION-ERROR.

Examples:

```lisp
(engine-notification-error-message
 (make-condition 'engine-notification-error :message "m"))
=> "m"
```

### engine-notification-error-node-id

`(condition)`

Returns the engine node id an ENGINE-NOTIFICATION-ERROR is about.

Examples:

```lisp
(engine-notification-error-node-id
 (make-condition 'engine-notification-error :node-id 7))
=> 7
```

### seconds->beats

`(nami-patterns::object nami-patterns::seconds)`

Convert SECONDS (an exact rational or real) to beats from the
start on OBJECT (a TIMELINE, TIMELINE-SNAPSHOT, or TRANSPORT).

Examples:

```lisp
(seconds->beats (make-timeline :tempo 120) 1)
=> 2
```

### unknown-parameter-cause

`(condition)`

Returns the engine client's own condition behind an UNKNOWN-PARAMETER,
which lists the parameters the instrument has, or NIL when there is none.

Examples:

```lisp
(unknown-parameter-cause (make-condition 'unknown-parameter))
=> NIL
```

### unknown-parameter-field

`(condition)`

Returns the field (a keyword) that an UNKNOWN-PARAMETER names: the one
the instrument lacks.

Examples:

```lisp
(unknown-parameter-field (make-condition 'unknown-parameter :field :cutoff))
=> :CUTOFF
```

### unknown-parameter-instrument

`(condition)`

Returns the instrument (a synthdef symbol) that an UNKNOWN-PARAMETER
is about.

Examples:

```lisp
(unknown-parameter-instrument
 (make-condition 'unknown-parameter :instrument 'sine))
=> SINE
```

## Setf functions

### (setf backend-lead)

`(new-value object)`

Sets the lead that a RECORDING-BACKEND reports, in seconds. Returns the
new lead. Only the recording backend has a settable lead.

Examples:

```lisp
(let ((b (make-recording-backend)))
  (setf (backend-lead b) 1/50)
  (backend-lead b))
=> 1/50
```

### (setf backend-now)

`(new-value object)`

Sets the time that a RECORDING-BACKEND reports, in seconds. Returns the
new time. Only the recording backend has a settable clock.

Examples:

```lisp
(let ((b (make-recording-backend)))
  (setf (backend-now b) 3)
  (backend-now b))
=> 3
```

### (setf pattern-tempo)

`(bpm)`

Sets the tempo to BPM beats per minute, a positive exact rational, and
returns BPM. A running scheduler applies it from the first window not yet
sent; notes already sent keep their times. A scheduler started later begins at
this tempo. A float signals TIME-NOT-RATIONAL and a non-positive BPM signals
PATTERN-ERROR, with the tempo unchanged.

Examples:

```lisp
(let ((nami-play::*scheduler* nil) (nami-play::*tempo* 120))
  (list (setf (pattern-tempo) 90) (pattern-tempo)))
=> (90 90)
(handler-case (setf (pattern-tempo) 0) (pattern-error () :rejected))
=> :REJECTED
```

## Variables and symbol macros

### *log*

The player's error log, a rate-limited log writing to the error output.

Examples:

```lisp
(listp (log-counts *log*))
=> T
```

### *lookahead*

How far ahead of the engine's clock the scheduler sends notes, in seconds
(an exact rational): 1/5 by default. A scheduler reads it when it starts.
A note whose onset is more than this far in the past when its window renders
is dropped.

Examples:

```lisp
*lookahead*
=> 1/5
```

### *tick*

The time between the scheduler's steps, in seconds (an exact rational):
1/50 by default. A scheduler reads it when it starts.

Examples:

```lisp
*tick*
=> 1/50
```

### +cycle+

The length of a cycle in beats: 4. Cycle boundaries are where a replaced
player swaps in.

Examples:

```lisp
+cycle+
=> 4
```

## Conditions

### bad-event

An event could not be turned into notes: its value is not
a fields map, it has no :instrument (or the instrument has no synthdef), a
field is not a number, or :legato is not positive. The readers BAD-EVENT-EVENT,
BAD-EVENT-PLAYER, BAD-EVENT-REASON and BAD-EVENT-FIELD give the event, the
player (nil when not known), the reason text and the offending field (nil when
the value is not a fields map). OFFENDING-VALUE gives the bad value itself,
which the report prints; the reason text does not hold it, so the live log
keeps one rate-limited key for every bad value of the same kind.

Examples:

```lisp
(handler-case (event-notes (make-event :whole-start 0 :whole-end 1
                                       :part-start 0 :part-end 1
                                       :value (fields :freq 440))
                           (make-transport))
  (bad-event (c) (bad-event-field c)))
=> :INSTRUMENT
```

### engine-late-note

An engine :LATE notification, as the scheduler logs it:
the engine applied node ENGINE-LATE-NOTE-NODE-ID ENGINE-LATE-NOTE-LATE-BY
samples late. While the scheduler runs, every :LATE goes to its rate-limited
log under the one key (NIL ENGINE-LATE-NOTE), so all of them share one rate
limit; LATE-COUNT counts them exactly. It is a WARNING, and is never
signalled.

Examples:

```lisp
(princ-to-string (make-condition 'engine-late-note :node-id 12 :late-by 480))
=> "the engine applied node 12 480 samples late"
(subtypep 'engine-late-note 'error)
=> NIL
```

### engine-notification-error

An engine :ERROR notification (an error that answers no
request), as the scheduler logs it: its kind, node id and message. While the
scheduler runs, each goes to its rate-limited log under the key (NIL
ENGINE-NOTIFICATION-ERROR kind), so each kind has its own rate limit. It is a
WARNING, and is never signalled.

Examples:

```lisp
(princ-to-string (make-condition 'engine-notification-error
                                 :kind :bad-node :node-id 7 :message "m"))
=> "the engine reported an error of kind :BAD-NODE for node 7: m"
(subtypep 'engine-notification-error 'error)
=> NIL
```

### play-error

The root of the errors the player signals. It is a
PATTERN-ERROR, so its detail and offending value read as for the pattern
library.

Examples:

```lisp
(subtypep 'play-error 'pattern-error)
=> T
(handler-case (error 'bad-event :event nil :reason "no") (play-error () :signalled))
=> :SIGNALLED
```

### unknown-parameter

An event has a field that its instrument does not have as a
parameter. UNKNOWN-PARAMETER-FIELD and UNKNOWN-PARAMETER-INSTRUMENT name them;
UNKNOWN-PARAMETER-CAUSE is the engine client's own condition, which lists the
parameters the instrument has.

Examples:

```lisp
(progn
  (engine:defsynth unknown-parameter-doc-tone ((freq 440)) (out 0 freq))
  (handler-case (event-notes (make-event :whole-start 0 :whole-end 1
                                         :part-start 0 :part-end 1
                                         :value (fields :instrument 'unknown-parameter-doc-tone
                                                        :cutoff 1000))
                             (make-transport))
    (unknown-parameter (c) (unknown-parameter-field c))))
=> :CUTOFF
```

## Classes and types

### engine-backend

A backend that plays on an engine client server object.
Make one with MAKE-ENGINE-BACKEND. BACKEND-NOW reads the server's clock,
BACKEND-BUILD builds the instrument's synthdef for the server's block size,
BACKEND-NOTE sends a play command at the onset and a free at the end and
returns the node id, and BACKEND-LEAD is the server's required lead.

Examples:

```lisp
(backend-server (make-instance 'engine-backend :server :a-server))
=> :A-SERVER
```

### recording-backend

A backend that only records notes, for tests. Make one with
MAKE-RECORDING-BACKEND. BACKEND-BUILD does nothing and BACKEND-NOTE records the
note, so RECORDING-NOTES returns what was played. Its clock is BACKEND-NOW,
which holds still until set, and its lead is BACKEND-LEAD, 0 until set.

Examples:

```lisp
(let ((b (make-recording-backend :now 1)))
  (setf (backend-now b) 5/2)
  (backend-now b))
=> 5/2
```

---

Generated by lisp/patterns/tools/reference.lisp; do not edit.
