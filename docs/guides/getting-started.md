# Tutorial: play a pattern, change it while it plays, and render it to a file

You will define a small sine synth, play a four-note pattern on it in a live
session, replace the pattern without stopping the sound, stop it, and then
render the same pattern to a WAV file. You need to know basic Lisp and have an
SBCL REPL; no music theory is needed.

The blocks run in order in one session. Everything except the load and boot blocks is run
as part of the project's tests, on the engine's `:null` driver, which makes no
sound. With the real driver you hear it.

## Setup

Build the engine and the client library once, from the repository root:

    make engine client

Start SBCL from the repository root, with Quicklisp loaded, and load the
systems. `nami-play` depends on `nami-patterns` (which depends on `nami-scales`,
the tunings and pitches) and on `nami-engine`, the engine's Lisp client:

```lisp no-run
(asdf:load-asd (merge-pathnames "lisp/nami-engine.asd" (uiop:getcwd)))
(asdf:load-asd (merge-pathnames "lisp/patterns/nami-scales.asd" (uiop:getcwd)))
(asdf:load-asd (merge-pathnames "lisp/patterns/nami-patterns.asd" (uiop:getcwd)))
(asdf:load-asd (merge-pathnames "lisp/patterns/nami-play.asd" (uiop:getcwd)))
(ql:quickload :nami-play)
```

Define a package for the session. It uses the two Nami systems and gives the
engine client a short local nickname, `engine`, so that the rest of the code
does not depend on the client's own package name:

```lisp
(defpackage #:tutorial
  (:use #:cl #:nami-patterns #:nami-play)
  (:local-nicknames (#:engine #:nami))) ; engine client name
```

```lisp
(in-package #:tutorial)
```

## Boot the engine

The engine is a separate process. `engine:boot` starts it and makes it the
client's current server. The default driver plays through your audio device,
so check your volume first:

```lisp no-run
(engine:boot)
```

To follow this tutorial without sound, use `(engine:boot :driver :null)`. The
`:null` driver has a clock that stands still until something renders, so a
pattern plays in the scheduler's bookkeeping but you hear nothing, and
`render-pattern` below is the only step that produces audio.

## Define a synth

A pattern holds data, not sound. Each event carries a fields map naming an
instrument, and the instrument is a synth defined with `engine:defsynth`. This
one is a sine with a frequency and an amplitude:

```lisp
(engine:defsynth sine-tone ((freq 440) (amp 1/4))
  (out 0 (* amp (sin-osc freq))))
```

The name `sine-tone` is what the events will carry as their `:instrument`.
`defsynth` only records the definition. The engine builds it, with Odin, when a
pattern first uses it, so the first `play-pattern` takes a moment.

## Write a pattern

`seq` puts its steps into one cycle, which is 4 beats. `as-field` turns each
number into a fields map with a `:freq`, and `!>` adds the instrument and
amplitude to every event:

```lisp
(defparameter *tune*
  (!> (as-field :freq (seq 220 330 440 330))
      (fields :instrument 'sine-tone :amp 1/4)))
```

You can check a pattern without the engine by querying it for the events
between two beats:

```lisp
(mapcar #'event-part-start (query *tune* 0 4))
=> (0 1 2 3)
```

## Shorter syntax

The `nami-syntax` system adds brackets for the common forms. It is optional;
every form has a plain equivalent. Load it, then opt in with `in-readtable`:

```lisp no-run
(asdf:load-asd (merge-pathnames "lisp/patterns/nami-syntax.asd" (uiop:getcwd)))
(ql:quickload :nami-syntax)
```

```lisp
(named-readtables:in-readtable nami-syntax:syntax)
```

From here on the blocks use it: `{a b c}` reads as `(seq a b c)`, `#{a b}` as
`(cat a b)`, and `[a b]` as `(list a b)`. A list in a value position is a
tuple, which plays as a chord. Where a function takes a pattern, a list that
holds patterns is a stack; inside `fields` a list is always a tuple, so a field
that changes over time is made with `as-field` and merged in, as the tune does.
A `_` at the top level of braces is silence. `#f(…)` reads as `(fields …)`;
its values are evaluated as usual, but a bare symbol after `:instrument` is
quoted for you, so `#f(:instrument sine-tone)` names the instrument (call
`fields` if the instrument is in a variable). Here is the tune again:

```lisp
(defparameter *tune*
  (!> (as-field :freq {220 330 440 330})
      #f(:instrument sine-tone :amp 1/4)))
```

```lisp
(mapcar #'event-part-start (query *tune* 0 4))
=> (0 1 2 3)
```

A vector is not a list: it stays one value, and `nami-play` rejects a vector
field until the engine takes array parameters.

Evaluate the `in-readtable` form (or compile the file) once, and SLIME and Sly
then read the file's forms with it. Paredit and smartparens pair `{ }` and
`[ ]`.

## Play it

`play-pattern` takes a name for the player and a pattern. It starts the
scheduler if it is not running, builds `sine-tone`, and schedules the pattern
from the next cycle boundary:

```lisp
(play-pattern 'lead *tune*)
=> :SCHEDULED
```

It returns two values, `:scheduled` and the beat at which the player starts.
The pattern repeats every cycle, four notes a cycle at 120 beats a minute.

```lisp
(pattern-players)
=> (LEAD)
```

## Change it while it plays

Call `play-pattern` again with the same name. The new pattern replaces the old
one at the next cycle boundary that has not been sent to the engine yet, so
the old version plays out its cycle and no note is played by both:

```lisp
(play-pattern 'lead
              (!> (as-field :freq {220 330 440 550 660 550 440 330})
                  #f(:instrument sine-tone :amp 1/4)))
=> :SCHEDULED
```

```lisp
(pattern-players)
=> (LEAD)
```

There is still one player. If the new pattern signals an error when it is
queried, `play-pattern` logs the error and keeps the old pattern. Its values
are then `:kept`, `nil` and the condition. Here `as-field` is given a string
where it needs a keyword:

```lisp
(nth-value 0 (play-pattern 'lead (as-field "freq" {220 330})))
=> :KEPT
```

```lisp
(pattern-players)
=> (LEAD)
```

The player named `lead` is still there, playing the pattern from before.

## Stop it

```lisp
(stop-pattern 'lead)
=> NIL
```

```lisp
(pattern-players)
=> NIL
```

Notes already sent to the engine end with their own frees, so the last notes
finish rather than cut off. The scheduler keeps running with no players;
`(shutdown-scheduler)` stops it, and `(engine:quit engine:*server*)` stops the
engine.

## Rhythms and phrases

`euclid` makes a rhythm: its notes are empty `fields` maps, so you merge the
values in with `!>`. The `!` marks the side whose rhythm is kept, so here the
rhythm is `euclid`'s and the fields come from the right. `[ ]` in a value
position is a chord:

```lisp
(defparameter *hits*
  (!> (euclid 3 8)
      #f(:instrument sine-tone :freq [110 165] :amp 1/8)))
```

```lisp
(mapcar #'event-part-start (query *hits* 0 4))
=> (0 3/2 3)
```

A pattern repeats for ever. `phrase` gives it a length, and a phrase plays
once. `play-pattern` starts a phrase at its start (0 beats) at the swap
(`:from-start` is true by default for a phrase), so it plays from its
beginning whenever you play it, and then ends. The length survives the `!`
operators and the other transformations, so the phrase can be inside the
merge, as here, or outside it:

```lisp
(play-pattern 'hits
              (!> (phrase (euclid 3 8) 4)
                  #f(:instrument sine-tone :freq [110 165] :amp 1/8)))
=> :SCHEDULED
```

`fast` and `slow` scale the length, and `shift` moves its end:

```lisp
(phrase-length (fast 2 (phrase *hits* 4)))
=> 2
```

```lisp
(stop-pattern 'hits)
=> NIL
```

Pass `:from-start t` to play a repeating pattern from its beginning too. With
`:from-start nil` a phrase keeps absolute beats, so it plays only if its beats
are still ahead of the scheduler, which in practice means right after the
scheduler starts; use it to line a phrase up with absolute beats at the start
of a session. A phrase whose beats have gone by plays nothing, and
`play-pattern` logs a warning suggesting `:from-start t`.

## Bracket modifiers

Inside `{ }` and `#{ }`, Tidal-style modifiers attach directly (with no
whitespace) to atoms and compound forms:

- `*r` speeds up (`fast`), `/r` slows down (`slow`). Numeric literals such as
  `1/2` or `1.5` are never split at `/` or `.`, so `{1/2/2}` slows `1/2` by 2.
- `?` (or `?p`) thins events (`degrade-by`, default `1/2`). Note that any
  symbol ending in `?` inside braces is read as a degrade modifier, not as a
  Lisp predicate name.
- `(k n)` or `(k n r)` right after an element (no space before `(`) spreads it
  over a Euclidean rhythm (`euclid`).
- `!n` repeats the element `n` times in the enclosing braces.
- `@w` sets a `timecat` weight inside `{ }` (unweighted siblings default to 1;
  `@w` inside `#{ }` signals a `reader-error`).

Pattern modifiers (`*`, `/`, `?`, `(k n [r])`) chain left-to-right, followed by
`!n` and `@w`:

```lisp
(mapcar #'event-value (query {:a*2 :b} 0 4))
=> (:A :A :B)
```

```lisp
(mapcar #'event-part-end (query {:a@3 :b} 0 4))
=> (3 4)
```

```lisp
(mapcar #'event-whole-start (query {:bd(3 8)} 0 4))
=> (0 3/2 3)
```

## Render to a file

`render-pattern` renders a pattern from 0 beats through a fixed number of beats
to a WAV file, faster than real time and with no audio device. It starts its
own offline engine for the render and does not touch the live one. `:beats` is
required; the file lasts that many beats plus a tail (1 second by default) for
the notes' ends:

```lisp
(defparameter *wav*
  (merge-pathnames (format nil "nami-play-tutorial-~36R.wav"
                           (random (expt 36 8) (make-random-state t)))
                   (uiop:temporary-directory)))
```

```lisp
(equal (render-pattern *tune* *wav* :beats 8 :bpm 120) *wav*)
=> T
```

```lisp
(and (probe-file *wav*) t)
=> T
```

Beats, tempo and tail are exact rationals; a float such as `:bpm 120.0`
signals `time-not-rational` before anything starts. An event that cannot be
turned into a note, such as one with no `:instrument`, signals `bad-event`
with two restarts: `skip-event` leaves that note out and goes on, and `abort`
writes no file.

```lisp
(handler-case (render-pattern *tune* *wav* :beats 8 :bpm 120.0)
  (time-not-rational () :refused))
=> :REFUSED
```

```lisp
(progn (uiop:delete-file-if-exists *wav*)
       (probe-file *wav*))
=> NIL
```

## Where to go next

- [nami-play reference](../reference/nami-play.md): `pattern-tempo` to change
  the tempo while playing, `late-count` to see how many notes the scheduler
  sent late, and the other players' controls.
- [nami-patterns reference](../reference/nami-patterns.md): the combinators for
  rhythm, randomness and transformation, such as `euclid`, `every-n`, `rev`,
  `sometimes` and `off`, and the `!` operators.
- [nami-syntax reference](../reference/nami-syntax.md): the readtable.
- [Scales and pitch](scales-and-pitch.md): write tunes by scale degree and
  chord tone in equal, just, or microtonal tunings.
- [Timelines, meters, swing and lanes](timelines.md) and
  [playing with timelines, swing and cues](playing-with-timelines.md):
  meter changes, tempo ramps, loops, 4-level swing, `land-on :sam`, and live
  cues.
