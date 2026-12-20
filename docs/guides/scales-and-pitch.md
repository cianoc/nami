# Tutorial: write a tune by scale degree and hear it in three tunings

You will write a short tune in D Dorian as scale degrees rather than
frequencies, move it up the mode, play it in 12-tone equal temperament, in just
intonation and in 31 equal divisions of the octave, and add a G7 chord under it
by chord tone. You need basic Lisp and an SBCL REPL, and you should know what a
scale degree is; you need no tuning theory.

The blocks run in order in one session. All but the load block and the last
one, which needs the engine, run as part of the project's tests.

## Setup

Start SBCL from the repository root with Quicklisp loaded, and load the
systems. `nami-scales` holds tunings, scales, modes and pitches; `nami-patterns`
depends on it:

```lisp no-run
(asdf:load-asd (merge-pathnames "lisp/patterns/nami-scales.asd" (uiop:getcwd)))
(asdf:load-asd (merge-pathnames "lisp/patterns/nami-patterns.asd" (uiop:getcwd)))
(ql:quickload :nami-patterns)
```

Define a package for the session that uses both:

```lisp
(defpackage #:pitch-tutorial
  (:use #:cl #:nami-patterns #:nami-scales))
```

```lisp
(in-package #:pitch-tutorial)
```

## Resolve a note name

A pitch in Nami is a symbolic value, such as a note name, a scale degree or a
chord tone. It becomes a frequency only when it is *resolved* against a pitch
environment, which says what scale, mode and harmony are in force.
`make-pitch-env` with no arguments gives an empty one, where note names and
MIDI numbers resolve in 12-tone equal temperament with A4 at 440 Hz:

```lisp
(resolve-pitch :a4 (make-pitch-env))
=> 440.0d0
(resolve-pitch :c4 (make-pitch-env))
=> 261.6255653005986d0
(resolve-pitch (midi 69) (make-pitch-env))
=> 440.0d0
```

A note name is a keyword: a letter, any accidentals (`+` sharp, `-` flat) and
an octave, so `:f+3` is F sharp 3 and `:b-4` is B flat 4.

A scale degree needs a mode, and the empty environment has none, so this
signals `pitch-error`. The condition says what was missing:

```lisp
(handler-case (resolve-pitch (degree 0) (make-pitch-env))
  (pitch-error (c) (pitch-error-missing c)))
=> :MODE
```

## Write the tune by degree

`mode` builds a mode from a name and a root note. Put it in an environment and
degrees resolve. Degree 0 is the root; degrees count up the mode and wrap into
the next octave:

```lisp
(defparameter *d-dorian* (mode :dorian :d4))
(defparameter *env* (make-pitch-env :mode *d-dorian*))
```

```lisp
(resolve-pitch (degree 0) *env*)
=> 293.6647679174076d0
(resolve-pitch (degree 4) *env*)
=> 440.0d0
(resolve-pitch (degree 7) *env*)
=> 587.3295358348151d0
(resolve-pitch (degree 2 :octave -1) *env*)
=> 174.61411571650194d0
```

Degree 7 is the root an octave up; `:octave -1` moves a degree down an octave.

The tune is a pattern whose values are degrees. A list of pitches is a chord,
so the last step plays degrees 0 and 4 together:

```lisp
(defparameter *tune*
  (seq (degree 0) (degree 2) (degree 4) (list (degree 0) (degree 4))))
```

```lisp
(mapcar #'event-value (query *tune* 0 4))
=> (#<DEGREE 0> #<DEGREE 2> #<DEGREE 4> #<TUPLE #<DEGREE 0> #<DEGREE 4>>)
```

The pattern holds no frequencies. The same pattern played against another
environment gives other notes, which is what the rest of this tutorial does.

## Move the tune up the mode

The pattern arithmetic operators work on pitches. Adding a number to a degree
moves it that many degrees, so the tune stays in D Dorian:

```lisp
(mapcar #'event-value (query (!+ *tune* 1) 0 4))
=> (#<DEGREE 1> #<DEGREE 3> #<DEGREE 5> #<TUPLE #<DEGREE 1> #<DEGREE 5>>)
```

Each kind of pitch moves in its own unit: degrees by degrees, MIDI numbers by
semitones, cents by cents. A note name has no such unit (is `:c4` plus one a
C sharp or a D?), so adding to one signals `fields-error`:

```lisp
(handler-case (query (!+ :c4 1) 0 4)
  (fields-error () :no-arithmetic-on-note-names))
=> :NO-ARITHMETIC-ON-NOTE-NAMES
```

To transpose note names, transpose the environment instead: its `:transpose`
argument shifts every resolved pitch by a number of steps, or by an interval
such as `(ratio-pitch 3/2)`, a just fifth:

```lisp
(resolve-pitch (degree 0) (make-pitch-env :mode *d-dorian* :transpose 2))
=> 329.6275569128699d0
```

## Hear it in just intonation

A mode sits on a scale, and a scale on a tuning. `mode` uses 12-tone equal
temperament unless you name another scale. `:just-c` is a 5-limit just
intonation scale on C, so the same Dorian on D now has pure intervals, and its
degree 4 is a little flat of 440:

```lisp
(defparameter *just-dorian* (mode :dorian :d4 :scale :just-c))
```

```lisp
(resolve-pitch (degree 4) (make-pitch-env :mode *just-dorian*))
=> 436.0426088343311d0
```

The tune is unchanged; only the environment differs. `read-scl` reads a Scala
`.scl` file into a tuning, and `make-scale` puts it at a reference pitch, so
any tuning in the Scala archive works the same way.

## Hear it in 31-EDO

The named modes (`:dorian`, `:major` and the rest) are written for 12-step
tunings. In another equal division you give the mode's step sizes yourself with
`make-mode`. In 31-EDO a whole tone is 5 steps and a diatonic semitone 3:

```lisp
(defparameter *dorian-31*
  (make-mode :31-edo-a440 :d4 '(5 3 5 5 5 3 5) :name :dorian))
```

```lisp
(mode-degrees *dorian-31*)
=> #(0 5 8 13 18 23 26)
(resolve-pitch (degree 2) (make-pitch-env :mode *dorian-31*))
=> 351.840821691297d0
```

Degree 2, the F, is 351.8 Hz, against 349.2 Hz in 12-EDO.

Note names in an equal division other than 12 also take `^` and `v`, one step
up or down ("ups and downs" notation). In 31-EDO, `:e^4` is one step above E4,
which is also F flat 4:

```lisp
(step-names (find-scale :31-edo-a440) (note-step (find-scale :31-edo-a440) :e^4))
=> (:E^4 :FVV4 :F-4 :E+V4 :D++^^4 :F--^^4)
```

In 12-EDO one step is a sharp or a flat, so `^` and `v` there signal
`pitch-error`, naming the tuning.

## Add the harmony

A chord is built from a symbol (`:g7`, `:dm9`, `:c/e`) or from a root and a
quality. Put it in the environment as the harmony, and `chord-tone` picks tones
from it by function or by position, counting the chord's notes up from 1 at
the root:

```lisp
(defparameter *g7* (chord :g7 :octave 3))
(defparameter *g7-env* (make-pitch-env :mode *d-dorian* :harmony *g7*))
```

```lisp
(resolve-pitch (chord-tone :root) *g7-env*)
=> 195.99771799087463d0
(resolve-pitch (chord-tone :seventh) *g7-env*)
=> 349.2282314330039d0
(resolve-pitch (chord-tone 2) *g7-env*)
=> 246.94165062806206d0
```

A bass line by chord tone follows the harmony when the harmony changes, the way
the tune by degree follows the mode.

## Play it

Playing needs the engine (see the [getting-started tutorial](getting-started.md)
for building and booting it). A timeline carries the scale, mode, harmony and
transposition over time — put `*dorian-31*` (and optionally `*g7*`) on a
timeline, and pass `:timeline` to `play-pattern` or `render-pattern`:

```lisp
(defparameter *tl* (make-timeline :name :dorian-demo))
(timeline-set *tl* :mode (bar 1) *dorian-31*)
(timeline-set *tl* :harmony (bar 1) *g7*)
(resolve-pitch-at *tl* (bar 1) (degree 2))
=> 351.840821691297d0
```

Each field whose value is a pitch is resolved at the event's onset and sent to
the synth as its frequency in Hz:

```lisp no-run
(nami-play:play-pattern 'tune
                        (!> (as-field :freq *tune*) (fields :instrument 'sine :amp 1/4))
                        :timeline *tl*)
```

A pitch that cannot resolve, such as a degree played with no mode on the
timeline, is an error in that event only: while playing live it is logged and
the note dropped; in `render-pattern` it is signalled with a `use-value`
restart as well as `skip-event` and `abort`.

## Where to go next

- [Timelines, meters, swing and lanes](timelines.md) and
  [playing with timelines, swing and cues](playing-with-timelines.md) show how
  to change modes, harmony, meters and tempo over time while playing or
  rendering.
- `nearest-note` and `nearest-degree` find the note or degree closest to a
  frequency, with the error in cents.
- Fractional degrees, such as `(degree 1/2)`, fall between two degrees,
  interpolated in cents.
- `mode-subset` and `mode-rotate` derive modes from modes; `chord` takes
  `:quality`, `:intervals` and `:bass` for chords that have no symbol.
- `key-table` gives the frequency of every MIDI key in a scale, for an engine
  tuning table.
- The full API is in the [nami-scales reference](../reference/nami-scales.md).
