# Playing with timelines, swing and cues

This guide connects [timelines](timelines.md) and [scales](scales-and-pitch.md)
to live playback (`play-pattern`) and offline rendering (`render-pattern`):
quantised swaps (`:quant`), multiple independent and derived timelines, loops
and tempo ramps, 4-level swing, landing phrases on sam (`land-on :sam`), and
live `:cue` handlers.

The blocks run in order in one session. Everything except the load and boot
blocks runs as part of `nami-play/engine-tests` on the engine's `:null` driver.

## Setup

Build the engine and client once (`make engine client`), then load `:nami-play`:

```lisp no-run
(asdf:load-asd (merge-pathnames "lisp/nami-engine.asd" (uiop:getcwd)))
(asdf:load-asd (merge-pathnames "lisp/patterns/nami-scales.asd" (uiop:getcwd)))
(asdf:load-asd (merge-pathnames "lisp/patterns/nami-patterns.asd" (uiop:getcwd)))
(asdf:load-asd (merge-pathnames "lisp/patterns/nami-play.asd" (uiop:getcwd)))
(ql:quickload :nami-play)
```

Define a package and boot the engine (use `(engine:boot)` for audio, or
`(engine:boot :driver :null)` for silent testing):

```lisp
(defpackage #:timelines-play-guide
  (:use #:cl #:nami-patterns #:nami-scales #:nami-play)
  (:local-nicknames (#:engine #:nami)))
```

```lisp
(in-package #:timelines-play-guide)
```

```lisp no-run
(engine:boot)
```

Define a small sine synth for the examples below:

```lisp
(engine:defsynth guide-sine ((freq 440) (amp 1/4))
  (out 0 (* amp (sin-osc freq))))
```

## Playing on a timeline and `:quant`

Create a timeline with a meter, tempo, mode and harmony. When you pass
`:timeline` to `play-pattern`, each symbolic pitch in the pattern (such as
`(degree 0)` or `(chord-tone :root)`) resolves at its event onset against the
timeline's `:scale`, `:mode`, `:harmony` and `:transpose` lanes:

```lisp
(defparameter *tl* (make-timeline :name :main :meter '(4 4) :tempo 120))
(timeline-set *tl* :mode (bar 1) (mode :dorian :d4))
(timeline-set *tl* :harmony (bar 1) (chord :dm7 :octave 3))
(timeline-set *tl* :harmony (bar 2) (chord :g7 :octave 3))
```

```lisp
(defparameter *melody*
  (!> (as-field :freq (seq (degree 0) (degree 2) (degree 4) (degree 6)))
      (fields :instrument 'guide-sine :amp 1/5 :legato 1/2)))

(defparameter *bass*
  (!> (as-field :freq (seq (chord-tone :root) (chord-tone :fifth)))
      (fields :instrument 'guide-sine :amp 1/5 :legato 1/2)))
```

`:quant` controls where `play-pattern` starts or replaces a player:

- `:bar` (the default) snaps to the next bar boundary on the timeline (respecting
  meter changes).
- `(beats n)` (a positive exact rational) snaps to the next multiple of `n` beats.
- `nil` swaps immediately at the current scheduler horizon.

```lisp
(play-pattern 'melody *melody* :timeline *tl* :quant :bar)
=> :SCHEDULED
(play-pattern 'bass *bass* :timeline *tl* :quant (beats 2))
=> :SCHEDULED
(play-pattern 'bass *bass* :timeline *tl* :quant nil)
=> :SCHEDULED
```

## Multiple timelines: independent and derived

Players on different timelines run concurrently on their own clocks. An
independent timeline has its own tempo and meter; a derived timeline
(`derive-timeline`) inherits its parent's lanes and scales time by `:ratio`
(for example `:ratio 2` for double time):

```lisp
(defparameter *double* (derive-timeline *tl* :name :double-time :ratio 2))
(defparameter *other* (make-timeline :name :independent :meter '(3 4) :tempo 90))
(timeline-set *other* :mode (bar 1) (mode :major :c4))
```

```lisp
(play-pattern 'double-melody *melody* :timeline *double* :quant :bar)
=> :SCHEDULED
(play-pattern 'other-melody *melody* :timeline *other* :quant :bar)
=> :SCHEDULED
(length (pattern-players))
=> 4
```

## Loops, tempo ramps, and offline `render-pattern`

Timelines support loops (`set-loop`) and tempo ramps (`:kind :ramp :curve :linear`)
both live and offline. Live edits to `:tempo` or `:loop` re-anchor smoothly at
the current horizon without jumps, duplicate notes, or dropped bars.

`render-pattern` accepts `:timeline`, `:swing`, and `:part`, and splits `[0, beats)`
across loop passes while computing the exact WAV duration across tempo maps and
ramps. Passing both `:timeline` and an explicit `:bpm` signals `play-error`
(the timeline owns tempo), and `:cue` entries on a timeline **never** run during
offline `render-pattern`:

```lisp
(defparameter *ramp-tl* (make-timeline :name :ramp :tempo 60))
(timeline-set *ramp-tl* :tempo 0 60 :kind :ramp :curve :linear)
(timeline-set *ramp-tl* :tempo 4 120)
(timeline-set *ramp-tl* :mode (bar 1) (mode :dorian :d4))
(set-loop *ramp-tl* 1)
```

```lisp
(handler-case (render-pattern *melody* "ignored.wav" :beats 4 :timeline *ramp-tl* :bpm 120)
  (play-error () :conflict))
=> :CONFLICT
```

Render 8 elapsed beats (two passes of the 1-bar loop) with a tempo ramp and
player-level swing to a temporary WAV file:

```lisp
(defparameter *wav*
  (merge-pathnames (format nil "nami-timelines-guide-~36R.wav"
                           (random (expt 36 8) (make-random-state t)))
                   (uiop:temporary-directory)))
```

```lisp
(equal (render-pattern *melody* *wav* :beats 8 :timeline *ramp-tl* :swing 1/3 :tail 1/4)
       *wav*)
=> T
(and (probe-file *wav*) t)
=> T
(progn (uiop:delete-file-if-exists *wav*)
       (probe-file *wav*))
=> NIL
```

## 4-level swing

Swing resolves from least to most specific across four levels, and every event
is warped **exactly once** (never double-warped):

1. Timeline overall (`:default` if `:swing` holds a part plist, else the lane value)
2. Timeline part (looked up by `:part` on `play-pattern` / `render-pattern` / `with-swing`)
3. Player `:swing`
4. Pattern `(with-swing ...)`

Each level may be an exact rational in `[0, 1)`, `(:amount s [:every sub])`,
`(:scale k [:every sub])` to scale the level below, or `(:every sub)`:

```lisp
(defparameter *swing-tl* (make-timeline :name :swing-demo :tempo 120))
(timeline-set *swing-tl* :mode (bar 1) (mode :dorian :d4))
(timeline-set *swing-tl* :swing (bar 1) '(:default 1/3 :lead (:scale 1/2)))
(multiple-value-list (resolve-swing *swing-tl* (bar 1) :part :lead))
=> (1/6 NIL)
```

Play with timeline part swing, player-level `:swing`, or pattern-level
`with-swing`:

```lisp
(play-pattern 'swung-lead *melody* :timeline *swing-tl* :part :lead)
=> :SCHEDULED
(play-pattern 'swung-override (with-swing '(:scale 1/2) *melody*)
              :timeline *swing-tl* :swing 1/3)
=> :SCHEDULED
```

## Landing on sam (`land-on :sam`)

`(land-on :sam phrase)` places a finite phrase so it lands on the first sam
(bar beat 1) at or after `swap-beats + anchor` (where `swap-beats` is the live
swap point, or `0` offline). With `:align :end` (the default), the phrase's end
lands on sam; with `:align :last-onset`, the last discrete event's onset lands
on sam:

```lisp
(defparameter *fill*
  (!> (then (phrase (as-field :freq (degree 0)) 1)
            (phrase (as-field :freq (degree 2)) 1)
            (phrase (as-field :freq (degree 4)) 1))
      (fields :instrument 'guide-sine :amp 1/5)))

(let ((ctx (make-context :timeline *tl* :swap-beats 4)))
  (list (mapcar #'event-whole-start (query (land-on :sam *fill*) 4 12 ctx))
        (mapcar #'event-whole-start (query (land-on :sam *fill* :align :last-onset) 4 12 ctx))))
=> ((5 6 7) (6 7 8))
```

`land-on :sam` drops phrase length so `play-pattern`'s default `:from-start :default`
resolves to `nil` (keeping absolute timeline beats). Combining `land-on :sam`
with an explicit `:from-start t` signals `play-error` (note that a `land-on :sam`
built dynamically inside a `pflatmap` function cannot be checked against
`:from-start t` before it is queried):

```lisp
(play-pattern 'sam-fill (land-on :sam *fill* :align :last-onset) :timeline *tl*)
=> :SCHEDULED
(handler-case (play-pattern 'sam-fill (land-on :sam *fill*) :timeline *tl* :from-start t)
  (play-error () :conflict))
=> :CONFLICT
```

## Live `:cue` handlers

A `:cue` lane on a timeline holds pure data (`make-cue`). During live playback,
registered handlers fire once per scheduler window (never offline during
`render-pattern`, and never on stalls). A derived child timeline's own cues fire
only when something plays on that child (or one of its descendants). Register,
inspect, and remove handlers with `register-cue-handler`, `cue-handler`, and
`unregister-cue-handler`.

**Important — ahead-of-time execution:** Cue handlers run when their scheduler
window is processed, which is **ahead of time** (up to `*lookahead*` seconds
before the cue sounds), not at wall-clock time. Each handler receives
`(cue timeline beats pass)`, where `beats` is the cue's exact elapsed beat
position on `timeline` (monotonic across loop passes). Always schedule actions
by `beats` — for example, pass `:at beats` to `play-pattern` so a cue-started
player begins at the cue's exact beat position rather than at window time:

```lisp
(defparameter *cue-tl* (make-timeline :name :cues :tempo 120))
(timeline-set *cue-tl* :mode (bar 1) (mode :dorian :d4))
(timeline-set *cue-tl* :cue (bar 2) (make-cue :drop :start-drop :data '(:amp 1/4)))
(let ((pair (first (cues-in *cue-tl* 0 8))))
  (list (car pair) (cue-name (cdr pair)) (cue-action (cdr pair))))
=> (4 :DROP :START-DROP)
```

```lisp
(defparameter *drop-pat*
  (!> (as-field :freq (seq (degree 0) (degree 4)))
      (fields :instrument 'guide-sine :amp 1/4 :legato 1/2)))

(register-cue-handler
 :start-drop
 (lambda (cue tl beats pass)
   (declare (ignore cue pass))
   ;; Schedule by BEATS so the player starts at the cue's exact beat position.
   (play-pattern 'drop *drop-pat* :timeline tl :at beats)))
(functionp (cue-handler :start-drop))
=> T
```

You can also pass `:at` directly to `play-pattern` with a beat number or
`(bar n [beat])` position on the timeline:

```lisp
(multiple-value-list (play-pattern 'drop *drop-pat* :timeline *cue-tl* :at (bar 2)))
=> (:SCHEDULED 4)
```

## Session seed

`play-pattern` and `render-pattern` default `:seed` to `(session-seed)` (and
`:salt` to `0`), so random patterns are reproducible within a session and
independent across players given distinct `:salt` values. Currently
`session-seed` uses a Lisp-side seed; when engine plan 3b2 adds `server-seed`,
`session-seed` will read it directly from the engine server.

## Clean up

Stop all players and unregister the cue handler:

```lisp
(stop-all-patterns)
=> NIL
(unregister-cue-handler :start-drop)
=> T
(cue-handler :start-drop)
=> NIL
```
