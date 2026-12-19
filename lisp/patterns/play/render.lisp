(in-package #:nami-play)

;;; Offline rendering of a pattern to a WAV file, through the engine's offline
;;; path: the pattern is queried and its notes sent, with their times in
;;; seconds, to an engine started by the client's RENDER-OFFLINE, which then
;;; renders them faster than real time.

(defun render-pattern (pattern path &key beats (bpm 120) (tail 1)
                                         (seed (session-seed)) (salt 0)
                                         (sample-rate 48000) (format :f32) pitch-env)
  "Renders PATTERN from 0 to BEATS beats to the WAV file PATH through the
engine's offline path (a :null engine that renders faster than real time).
Returns PATH, or NIL if the render was aborted (see below). The file lasts
BEATS at BPM beats a minute, plus TAIL seconds (default 1) for the notes' ends
and any ringing. BEATS, BPM and TAIL are exact rationals (a float signals
TIME-NOT-RATIONAL, before the engine starts); BEATS and BPM are positive and
TAIL not negative. A missing or non-positive BEATS or a negative TAIL signals
PLAY-ERROR, and a non-positive BPM signals PATTERN-ERROR (PLAY-ERROR is a kind
of PATTERN-ERROR, so handling PLAY-ERROR does not catch it). SEED is the
integer seed of the pattern's random choices (defaulting to (SESSION-SEED)),
SALT an integer player salt (default 0) mixed independently into every random
function's own salt, PITCH-ENV the pitch environment
its symbolic pitches resolve against (see PLAY-PATTERN), SAMPLE-RATE the file's rate in Hz
and FORMAT the engine's sample format, :F32 or :F64. The duration is computed
exactly, and becomes frames only as the engine rounds it.

The pattern is played as PLAY-PATTERN plays it (see EVENT-NOTES): each event's
value is a fields map with an :INSTRUMENT, the synthdef's symbol, which must be
defined (DEFSYNTH); it is built as needed. An error in an event is signalled,
with two restarts (three for a pitch that cannot resolve, which also offers
USE-VALUE for the field's value): SKIP-EVENT drops that note and goes on (the file is
written without it), and ABORT abandons the render: no file is written and
NIL is returned. Leaving by any other non-local exit writes no file either.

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
                                :beats 3.5)
    (time-not-rational () :not-rational))
  => :NOT-RATIONAL"
  (check-pitch-env pitch-env)
  (check-time (or beats (error 'play-error :detail "render-pattern needs :beats")))
  (check-bpm bpm)
  (check-time tail)
  (unless (plusp beats)
    (error 'play-error :value beats
                       :detail (format nil "beats must be positive, got ~S" beats)))
  (when (minusp tail)
    (error 'play-error :value tail
                       :detail (format nil "tail must not be negative, got ~S" tail)))
  (let ((duration (+ (* beats (/ 60 bpm)) tail))
        (transport (make-transport :bpm bpm))
        (context (make-context :seed seed :salt salt))
        (players (make-player-table)))
    (publish-player players 'render pattern 0 context pitch-env)
    ;; ABORT unwinds through RENDER-OFFLINE before it sends the render command,
    ;; so nothing is written.
    (restart-case
        (progn
          (engine:render-offline
           (lambda ()
             (render-window players 0 beats transport (make-engine-backend engine:*server*)
                            *log* :abort-restart nil))
           path :duration duration :sample-rate sample-rate :format format)
          path)
      (abort ()
        :report "Abandon the render; no file is written."
        nil))))
