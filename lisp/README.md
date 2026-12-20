# nami-engine

The Common Lisp client for the Nami audio engine. You define synths and ugens
in Lisp; the client compiles them to Odin, builds them into shared libraries,
starts the engine as a separate process and controls it through shared-memory
rings: it plays nodes at scheduled times, sets their parameters and frees
them. It also renders offline to WAV files, and the system
`nami-engine/measure` measures ugens (frequency response, THD, alias energy,
latency, cost) with no engine running.

```lisp
(nami:defsynth tone ((freq 220) (cutoff 1000) (amp 1/4))
  (out 0 (* amp (lpf (saw freq) cutoff))))
=> TONE
(nami:synthdef-params 'tone)
=> (("freq" 220.0d0) ("cutoff" 1000.0d0) ("amp" 0.25d0))
```

A synthdef is compiled to a graph when the `defsynth` form is evaluated; the
first `play` builds and loads it.

## Installation

The client is not in Quicklisp. It needs the engine, the client library
(`build/libnami_client`) and, for `nami-engine/measure`, the offline harness,
all built from this repository with Odin and a C compiler. The top-level
[`README.md`](../README.md#prerequisites) lists the prerequisites: Odin
`dev-2026-12`, SBCL 2.6.11 exactly, and the Quicklisp libraries `cffi`,
`bordeaux-threads`, `parachute` and `named-readtables`. From the repository
root:

    make

Then, in SBCL started from the repository root:

```lisp no-run
(asdf:load-asd (merge-pathnames "lisp/nami-engine.asd" (uiop:getcwd)))
(asdf:load-system :nami-engine)
(asdf:load-system :nami-engine/measure)   ; optional: the measurements
```

The package is `nami`. `nami-engine/measure` has no short nickname; give it a
package-local one, such as `(:local-nicknames (#:measure #:nami-engine/measure))`.

## Usage

`boot` starts an engine and makes it the current server, `*server*`. By
default it plays through the default audio device; `:driver :null` opens no
device:

```lisp no-run
(nami:boot)
```

`play` starts a node of a synthdef at a time in seconds (`now` is the time
being heard) and returns its id. `set-param` and `free` act on a node at a
time of their own:

```lisp
(defparameter *node* (nami:play 'tone :at (+ (nami:now) 1/10) :args '(:freq 330)))
(nami:set-param *node* :cutoff 3000 :at (+ (nami:now) 1))
(nami:free *node* :at (+ (nami:now) 2))
```

```lisp
(nami:quit)
=> NIL
```

`defugen` defines a ugen in the same language as a synth body, with state
variables that persist from one sample to the next; the built-in `saw`,
`sin-osc`, `lpf` and the rest are defined this way. A one-pole lowpass:

```lisp
(nami:defugen leaky (in (coef :range (0 1) :default 1/2))
  :description "One-pole lowpass."
  (state (z 0))
  (let ((y (+ (* (- 1 coef) in) (* coef z))))
    (setf z y)
    y))
=> LEAKY
```

`render-offline` renders whatever a function schedules to a WAV file, on an
engine of its own, and returns the file's path:

```lisp
(defparameter *wav* (merge-pathnames "nami-tone.wav" (uiop:temporary-directory)))
(file-namestring
 (nami:render-offline (lambda () (nami:free (nami:play 'tone :at 0) :at 1))
                      *wav* :duration 3/2))
=> "nami-tone.wav"
(delete-file *wav*)
=> T
```

## Documentation

- [`docs/guides/engine-getting-started.md`](../docs/guides/engine-getting-started.md):
  a tutorial that plays, changes, measures and renders a synth.
- [`docs/guides/writing-ugens.md`](../docs/guides/writing-ugens.md):
  a guide to writing your own ugens, with references, contract tests and
  measurements.
- [`docs/reference/nami-engine.md`](../docs/reference/nami-engine.md) and
  [`docs/reference/nami-engine-measure.md`](../docs/reference/nami-engine-measure.md):
  every export, generated from the docstrings by `make docs`.
- [`docs/spec.md`](../docs/spec.md): the design of the engine and the language.

The examples in this file, the guides and the docstrings run as tests: `make
test` from the repository root runs them with the rest, on the `:null` driver.

## License

GPL-3.0-or-later.
