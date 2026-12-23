(in-package #:nami-play)

;;; Offline rendering of a pattern to a WAV file, through the engine's offline
;;; path: the pattern is queried and its notes sent, with their times in
;;; seconds, to an engine started by the client's RENDER-OFFLINE, which then
;;; renders them faster than real time.

(defun render-pattern-to-backend (pattern beats snap base-context transport backend)
  "Queries PATTERN over [0, BEATS) elapsed beats on SNAP (splitting at loop
boundaries) and sends onset notes to BACKEND using TRANSPORT. Cues on SNAP
never run offline. Offers SKIP-EVENT per event (leaving ABORT to the caller)."
  (let ((player (make-player 'render pattern nil 0 base-context))
        (count 0))
    (dolist (seg (split-loop-segments snap 0 beats) count)
      (destructuring-bind (e0 e1 p0 p1 pass) seg
        (declare (ignore e1))
        (let* ((ctx (if (= pass (context-pass base-context))
                        base-context
                        (context-with base-context :pass pass)))
               (beat-offset (- e0 p0))
               (events (player-query player pattern p0 p1 ctx)))
          (dolist (event events)
            (when (event-onset-p event)
              (incf count (send-event player event transport backend *log* nil
                                      :context ctx
                                      :beat-offset beat-offset)))))))))

(defun render-pattern (pattern path &key beats (bpm 120 bpm-p) timeline swing part
                                         (tail 1) (seed (session-seed)) (salt 0)
                                         (sample-rate 48000) (format :f32))
  "Renders PATTERN from 0 to BEATS elapsed beats to the WAV file PATH through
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
non-positive BPM signals PATTERN-ERROR. SEED is the (unsigned-byte 64) seed of
the pattern's random choices and the offline engine (defaulting to
(SESSION-SEED)), SALT an integer player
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
  (let ((path (merge-pathnames
               (format nil \"nami-play-doc-~36R.wav\"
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

Examples:
  (handler-case (render-pattern (per-cycle (fields :instrument 'sine)) \"out.wav\"
                                :beats 4 :bpm 120.0)
    (time-not-rational () :not-rational))
  => :NOT-RATIONAL
  (handler-case (render-pattern (per-cycle (fields :instrument 'sine)) \"out.wav\"
                                :beats 4 :timeline (make-timeline) :bpm 120)
    (play-error () :conflict))
  => :CONFLICT"
  (when (and timeline bpm-p)
    (error 'play-error :value bpm
                       :detail "render-pattern cannot take both :timeline and :bpm"))
  (check-timeline timeline)
  (check-time (or beats (error 'play-error :detail "render-pattern needs :beats")))
  (unless timeline
    (check-bpm bpm))
  (check-time tail)
  (unless (plusp beats)
    (error 'play-error :value beats
                       :detail (format nil "beats must be positive, got ~S" beats)))
  (when (minusp tail)
    (error 'play-error :value tail
                       :detail (format nil "tail must not be negative, got ~S" tail)))
  (let* ((snap (if timeline
                   (timeline-snapshot timeline)
                   (timeline-snapshot (make-timeline :tempo bpm))))
         (lp (timeline-loop snap))
         (context (make-context :seed seed :salt salt :timeline snap
                                :loop lp :swing swing :part part :swap-beats 0))
         (transport (make-timeline-transport snap))
         (duration (+ (beats->seconds transport beats) tail)))
    ;; ABORT unwinds through RENDER-OFFLINE before it sends the render command,
    ;; so nothing is written.
    (restart-case
        (progn
          (engine:render-offline
           (lambda ()
             (render-pattern-to-backend pattern beats snap context transport
                                        (make-engine-backend engine:*server*)))
           path :duration duration :sample-rate sample-rate :format format
                :seed seed)
          path)
      (abort ()
        :report "Abandon the render; no file is written."
        nil))))
