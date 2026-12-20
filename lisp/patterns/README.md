# Nami patterns

Common Lisp systems for writing music as patterns. `nami-patterns` is a
library of patterns in the style of TidalCycles: a pattern is a function from a
span of time to the events in it, and time is exact (rationals, counted in
beats). `nami-scales` gives the pitches in them: tunings (exact ratios, cents,
equal divisions, Scala files), scales, modes, note names, degrees and chords.
`nami-play` plays patterns on the Nami audio engine, live or offline to a WAV
file. `nami-syntax` is an optional reader syntax for them.

```lisp
(mapcar #'event-value (query (every-n 2 #'rev (seq 1 2 3 4)) 0 8))
=> (4 3 2 1 1 2 3 4)
```

`seq` fits its steps into one cycle (4 beats), `every-n` reverses every second
cycle, and `query` returns the events between beats 0 and 8. `nami-patterns`
depends on nothing but SBCL and `nami-scales`, and runs without the engine.

## Installation

The systems are not in Quicklisp. Clone the repository and build the engine
first; see the top-level `README.md` for the Odin and C toolchain it needs.

- SBCL 2.6.11 exactly. `lisp/patterns/test.sh` refuses any other version, and
  the version is pinned in `tools/sbcl-version`.
- Quicklisp, with `cffi`, `bordeaux-threads`, `named-readtables` and
  `parachute` available.
- From the repository root, build the engine and the client library:

      make engine client

Then, in SBCL from the repository root:

```lisp no-run
(asdf:load-asd (merge-pathnames "lisp/nami-engine.asd" (uiop:getcwd)))
(asdf:load-asd (merge-pathnames "lisp/patterns/nami-scales.asd" (uiop:getcwd)))
(asdf:load-asd (merge-pathnames "lisp/patterns/nami-patterns.asd" (uiop:getcwd)))
(asdf:load-asd (merge-pathnames "lisp/patterns/nami-play.asd" (uiop:getcwd)))
(asdf:load-asd (merge-pathnames "lisp/patterns/nami-syntax.asd" (uiop:getcwd)))
(ql:quickload '(:nami-play :nami-syntax))
```

`nami-play` depends on `nami-patterns` and on `nami-engine`, the engine's Lisp
client. `nami-syntax` is optional and needs only `named-readtables`. To use
the patterns alone, load only `nami-scales.asd` and `nami-patterns.asd`, and
`(asdf:load-system :nami-patterns)`. Scale degrees, tunings and chords are
taught in [docs/guides/scales-and-pitch.md](../../docs/guides/scales-and-pitch.md).

## Usage

Patterns are built from values, `fields` maps and combinators, and queried for
events:

```lisp
(mapcar #'event-part-start (query (euclid 3 8) 0 4))
=> (0 3/2 3)
```

The `!` operators merge two patterns. The `!` marks the side whose rhythm is
kept, so `!>` keeps the left rhythm and lets the right fields win; `>!` keeps
the right rhythm, and `!>!` keeps both. The same exist for `+`, `-`, `*`,
`/` and `%` (`!+`, `+!`, `!+!`, and so on). `euclid` and `rhythm-tree` notes are
empty `fields` maps, so a rhythm takes its values by merging:

```lisp
(mapcar #'event-value (query (!> (euclid 3 8) (fields :freq 48)) 0 4))
=> (#<FIELDS :FREQ 48> #<FIELDS :FREQ 48> #<FIELDS :FREQ 48>)
```

A list in a value position is a tuple, which plays as a chord. Where a
function takes a pattern, a list that holds patterns is a stack. Inside
`fields` a list is always a tuple of values: to give a field a patterned
value, make it with `as-field` and merge it in. A vector stays one value;
`nami-play` rejects a vector field until the engine takes array parameters.

```lisp
(mapcar #'event-value (query (seq (list 60 64 67) 72) 0 4))
=> (#<TUPLE 60 64 67> 72)
```

To play, boot the engine, define a synth, and give `play-pattern` a name and a
pattern whose values are `fields` maps with an `:instrument`. The getting
started guide walks through this, and through `render-pattern` for offline
renders.

A pattern repeats for ever; `phrase` gives it a length in beats, and
`play-pattern` plays a phrase once, from its start. The length survives the
`!` operators and the other transformations (`fast` and `slow` scale it, and
`shift` moves its end), so a phrase can sit anywhere in an expression:

```lisp
(phrase-length (!> (phrase (euclid 3 8) 4) (fields :freq 48)))
=> 4
(phrase-length (fast 2 (!> (phrase (euclid 3 8) 4) (fields :freq 48))))
=> 2
```

`(play-pattern 'hits (!> (phrase (euclid 3 8) 4) ...))` therefore plays the
hits from their start. Pass `:from-start nil` only to line a phrase up with
absolute beats right after the scheduler starts: a phrase whose beats have
gone by plays nothing, and `play-pattern` logs a warning.

## Shorter syntax

`nami-syntax` is an optional system with a readtable for the common forms.
Load it after `nami-patterns` (the Installation block above does) and opt in
with `in-readtable`; nothing else depends on it, and every form has a plain
equivalent.

```lisp
(named-readtables:in-readtable nami-syntax:syntax)
(mapcar #'event-value (query {60 _ [64 67]} 0 4))
=> (60 #<TUPLE 64 67>)
```

- `[a b]` reads as `(list a b)`: a chord, or, where a function takes a
  pattern, a stack if it holds patterns. Inside `fields` it is always a
  chord; use `as-field` for a patterned field.
- `[]` reads as `(list)`, which is nil: the empty `fields` map, not silence.
- `{a b}` reads as `(seq a b)`, and `#{a b}` as `(cat a b)`.
- `_` at the top level of braces is silence. `{}` is silence too.
- `#f(:freq 440 :amp 0.2)` reads as `(fields :freq 440 :amp 0.2)`. The values
  are evaluated, except that a bare symbol after `:instrument` is quoted:
  `#f(:instrument tone)` is `(fields :instrument 'tone)`. Call `fields` to take
  the instrument from a variable.

A vector `#(a b)` is not a list: it stays one value. Evaluate the
`in-readtable` form (or compile the file) once, and SLIME and Sly then read the
file's forms with it. Paredit and smartparens pair `{ }` and `[ ]`.

## Tests

From the repository root:

    lisp/patterns/test.sh            # the three systems, no engine
    lisp/patterns/test.sh engine     # tests that boot the engine
    lisp/patterns/test.sh docs       # regenerate docs/reference

## Documentation

- [Getting started](../../docs/guides/getting-started.md): play a pattern, change it while it plays, stop it, play a phrase once and render it to a file.
- [Scales and pitch](../../docs/guides/scales-and-pitch.md): write a tune by scale degree and hear it in three tunings.
- [Timelines, meters, swing and lanes](../../docs/guides/timelines.md): meters, Suladi Sapta Talas, tempo ramps, 4-level swing, lanes, derived timelines, loops, and pitch resolution.
- [nami-scales reference](../../docs/reference/nami-scales.md)
- [nami-patterns reference](../../docs/reference/nami-patterns.md)
- [nami-play reference](../../docs/reference/nami-play.md)
- [nami-syntax reference](../../docs/reference/nami-syntax.md)

## Status

Early. `nami-play` plays at a fixed tempo with a 4-beat cycle and numeric field
values only; the API will change as timelines and scales arrive.

## License

GPL-3.0-or-later. See [LICENSE](../../LICENSE).
