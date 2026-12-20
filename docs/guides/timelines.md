# Timelines, meters, swing and lanes

A timeline holds the musical context across time: meter, tempo, swing, loops,
harmony, scales and arbitrary parameter lanes. Patterns remain pure functions of
`(span, context)` — when a query starts, the context captures an immutable
`timeline-snapshot` so a query never sees mid-query mutations.

All blocks below except the load block run in one session and are executed by
`nami-patterns/tests`.

## Setup

Start SBCL from the repository root with Quicklisp loaded:

```lisp no-run
(asdf:load-asd (merge-pathnames "lisp/patterns/nami-scales.asd" (uiop:getcwd)))
(asdf:load-asd (merge-pathnames "lisp/patterns/nami-patterns.asd" (uiop:getcwd)))
(ql:quickload :nami-patterns)
```

Define a package for this guide:

```lisp
(defpackage #:timelines-guide
  (:use #:cl #:nami-patterns #:nami-scales))
```

```lisp
(in-package #:timelines-guide)
```

## Creating a timeline, 1-based bars, and 0-based cycles

`make-timeline` defaults to 4/4 meter, 120 bpm, and quarter-note beat units.
Musical bar and beat positions are **1-based** with `(bar n &optional (beat 1))`,
whereas `(beats n)` counts exact beat durations and pattern cycles (`cycle-of`,
`cycle-number`, `every-n`) are **0-based**:

```lisp
(defparameter *tl* (make-timeline :name :demo :meter '(4 4) :tempo 120))
(bar->beats *tl* (bar 1))
=> 0
(bar->beats *tl* (bar 2))
=> 4
(bar->beats *tl* (bar 2 3))
=> 6
(beats 3)
=> 3
```

## Meter changes: stretch-to-fit vs fixed grid (4/4 to 7/8)

When a context carries a timeline, `:cycle` defaults to `:bar`: cycle `n` is bar
`n + 1`. By default (`:cycle :bar`), patterns **stretch-to-fit** each bar:
`seq` and `steps` divide each bar proportionally, and `cat` scales child
cycles linearly into the target bar.

Suppose bar 1 is 4/4 (4 beats) and bar 2 changes to 7/8 (7/2 quarter-note
beats):

```lisp
(defparameter *meter-tl* (make-timeline :name :meter-demo))
(timeline-set *meter-tl* :meter (bar 2) (meter '(7 8)))
(defparameter *ctx* (make-context :timeline *meter-tl*))
```

In stretch-to-fit mode (`:cycle :bar`), 4 steps take 1 beat each in bar 1 (4/4)
and 7/8 of a beat each in bar 2 (7/8):

```lisp
(let ((es (query (seq 1 2 3 4) 0 15/2 *ctx*)))
  (list (length es)
        (- (event-whole-end (first es)) (event-whole-start (first es)))
        (- (event-whole-end (fifth es)) (event-whole-start (fifth es)))))
=> (8 1 7/8)
```

To keep a **fixed grid** across meter changes (for example a 4-beat polymetric
ostinato ignoring the 7/8 bar line), wrap the pattern with `(with-cycle (beats 4) p)`:

```lisp
(let ((es (query (with-cycle (beats 4) (seq 1 2 3 4)) 0 8 *ctx*)))
  (list (length es)
        (event-whole-start (fifth es))
        (event-whole-end (fifth es))))
=> (8 4 5)
```

## Meters, groupings, Suladi Sapta Talas, and nadai

Meters carry beat groupings (`meter-grouping`). All 35 Suladi Sapta Talas and
6 named shortcuts (`:adi`, `:rupaka`, `:misra-chapu`, `:khanda-chapu`,
`:triputa`, `:jhampa`) are built in via `tala`, and `nadai-subdivision`
returns exact rational subdivisions per beat:

```lisp
(meter-grouping (meter '(7 8) :grouping '(2 2 3)))
=> (2 2 3)
(meter-bar-length (tala :adi))
=> 8
(meter-anga-at (tala :triputa :tisra) 1)
=> 1
(nadai-subdivision :tisra)
=> 3
```

## Tempo steps and linear ramps

`timeline-set` on `:tempo` adds step changes (`:held`, the default) or linear
ramps (`:kind :ramp :curve :linear`). `beats->seconds` and `seconds->beats`
convert exactly between beats and seconds:

```lisp
(defparameter *tempo-tl* (make-timeline :name :tempo :tempo 120))
(timeline-set *tempo-tl* :tempo 0 60 :kind :ramp :curve :linear)
(timeline-set *tempo-tl* :tempo 4 120)
(beats->seconds *tempo-tl* 4)
=> 2.772588722239781d0
(seconds->beats *tempo-tl* (beats->seconds *tempo-tl* 4))
=> 4
```

## Swing warp and the 4-level swing hierarchy

`swing-warp` and `swing-unwarp` map uniform subdivisions to swung times and
back; `swing-by` applies a swing amount (rational or patterned) across a
subdivision (`:every`, default `1/2`).

Timelines support a 4-level swing hierarchy resolved by `resolve-swing`:
pattern (`with-swing`) → player (`:player-swing`) → timeline part (`timeline-set
tl :swing ...`) → timeline overall, with `(:scale factor)` chaining:

```lisp
(swing-warp 1/3 1 1/2)
=> 2/3
(mapcar #'event-part-start (query (swing-by 1/3 2 (fast 2 (seq :a :b))) 0 4))
=> (0 4/3 2 10/3)
(let ((st (make-timeline)))
  (timeline-set st :swing 0 2/3)
  (timeline-set st :swing (bar 2) '(:default 2/3 :lead (:scale 1/2)))
  (resolve-swing st (bar 2) :part :lead))
=> 1/3
```

## Generalized lanes, standard lanes, and `(lane name)`

Any keyword can be a lane on a timeline via `timeline-set` and queried with
`lane-at`. Entries support four kinds: `:held` (step), `:ramp` (linear
interpolation), `:computed` (function of `(snap beats pass)`), and `:pattern`
(queried at `beats`).

Standard lanes have dedicated accessors (`section-at`, `intensity-at`,
`metric-weight-at`, `density-at`, `transpose-at`, `register-at`,
`key-signature-at`, `harmony-at`, `scale-at`, `nadai-at`, `groove` /
`apply-groove`, and pure-data `cue` / `cues-in`).

Inside a pattern, `(lane name &key default)` reads a lane as a continuous
pattern, and `with-timeline` binds a snapshot for queries:

```lisp
(timeline-set *tl* :intensity 0 0 :kind :ramp :curve :linear)
(timeline-set *tl* :intensity 4 1)
(timeline-set *tl* :section (bar 1) :verse)
(timeline-set *tl* :cue (bar 2) '(:drop-in))
(section-at *tl* (bar 1))
=> :VERSE
(intensity-at *tl* 2)
=> 1/2
(cues-in *tl* 4 8)
=> ((4 :DROP-IN))
(mapcar #'event-value
        (query (with-timeline *tl* (segment 2 (lane :intensity))) 0 4))
=> (1/4 3/4)
(mapcar #'event-value
        (query (with-timeline *tl* (segment 1 (lane :missing :default :ok))) 0 8))
=> (:OK :OK)
```

Grooves apply microtiming and velocity offsets without touching event wholes:

```lisp
(defparameter *g* (make-groove 1/2 '(0 1/20) '(100 70)))
(timeline-set *tl* :groove 0 *g*)
(let ((e (second (query (apply-groove *tl* (fast 8 (fields :amp 1))) 0 1))))
  (list (event-part-start e) (field (event-value e) :velocity)))
=> (11/20 70)
```

## Derived timelines and `convert-position`

`derive-timeline` creates a child timeline with an optional `:ratio` (for
tempo/metric modulation) that inherits parent lanes unless overridden.
`convert-position` maps positions in beats between any two timelines sharing a
common ancestor:

```lisp
(defparameter *child* (derive-timeline *tl* :name :double-time :ratio 2))
(section-at *child* (bar 1))
=> :VERSE
(convert-position *tl* *child* 4)
=> 8
```

## Loops

`set-loop` sets a loop region on a timeline (`(set-loop tl 4)` for bars 1–4,
`(set-loop tl (bar 5) (bar 9))` for an explicit span, or `nil` to clear).
`elapsed->position` and `position->next-elapsed` map between monotonic elapsed
beats and wrapping timeline positions:

```lisp
(set-loop *tl* 2)
(timeline-loop *tl*)
=> (0 . 8)
(multiple-value-list (elapsed->position *tl* 10))
=> (2 1)
(position->next-elapsed *tl* 4 10)
=> 12
```

## Pitch resolution on timelines

`pitch-env-at` builds a `nami-scales:pitch-env` at a beat from `:scale`,
`:mode` (falling back to `:scale` if `:scale` holds a `nami-scales:mode`),
`:harmony`, and `:transpose`. `resolve-pitch-at` resolves a symbolic pitch
directly:

```lisp
(timeline-set *tl* :mode 0 (mode :dorian :d4))
(timeline-set *tl* :transpose 0 0)
(resolve-pitch-at *tl* 0 (degree 4))
=> 440.0d0
```

## Phrase-level `:over` and session seed / `:salt`

`rev`, `linger`, `rotate`, `rotate-each`, `zoom`, `chunk`, and `palindrome` accept `:over`
(a positive rational number of beats) to span multiple cycles or split a
`phrase` into equal windows. Random patterns mix the
context `:seed` and `:salt` (passed via `make-context :salt ...` or
`play-pattern :salt ...`) independently so different voices stay reproducible
without colliding:

```lisp
(mapcar #'event-value (query (rev (slow 2 (seq 1 2 3 4)) :over 8) 0 8))
=> (4 3 2 1)
(not (equal (mapcar #'event-value (query (fast 8 (choose '(:a :b :c :d))) 0 4 (make-context :seed 1 :salt 0)))
            (mapcar #'event-value (query (fast 8 (choose '(:a :b :c :d))) 0 4 (make-context :seed 1 :salt 1)))))
=> T
```


## Alignment operators: `land-on`, `eduppu`, `tihai`, `korvai`

Alignment operators place finite phrases relative to a target bar/beat or sam:

- `land-on` places a phrase so its end (`:align :end`, default) or last discrete
  event onset (`:align :last-onset`) lands on `:sam` (the first bar beat 1 at or
  after `context-swap-beats + anchor`), a fixed `(bar n [beat])`, or `(beats b)`
  target, dropping phrase length.
- `eduppu` offsets a pattern by a signed exact rational in `:beats` (default) or
  `:nadai` subdivisions (using the nadai active at the sam being offset from).
- `tihai` repeats a phrase `pala` 3 times (default) with an exact rational `:gap`
  (or solved from `:total-length`), optionally landing on `:target` (default
  `:align :last-onset`).
- `korvai` concatenates a `purvanga` and `uttaranga` with `then`, optionally
  landing on `:target`.

```lisp
(let* ((pala (then (phrase :ta 1) (phrase :dha 1)))
       (th (tihai pala :gap 1/2 :target (bar 3 1))))
  (mapcar #'event-whole-start (query th 0 12 (make-context :timeline *tl*))))
=> (2 3 9/2 11/2 7 8)
(mapcar #'event-whole-start
        (query (eduppu -1/2 (then (phrase :a 1) (phrase :b 1))) -1 3))
=> (-1/2 1/2)
```

## Where to go next

- [Playing with timelines, swing and cues](playing-with-timelines.md): live
  playback and offline rendering with timelines, `:quant`, loops, tempo ramps,
  4-level swing, `land-on :sam`, and live `:cue` handlers.
- [nami-patterns reference](../reference/nami-patterns.md) and
  [nami-play reference](../reference/nami-play.md).
