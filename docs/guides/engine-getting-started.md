# Tutorial: a filtered bass, played live, measured and rendered to a file

You will define a filtered saw synth with parameters, play two notes on it at
scheduled times, open its filter while it plays, write a small ugen of your
own with `defugen`, measure that ugen's frequency response, and render the
notes to a WAV file. You need basic Lisp and an SBCL REPL; no DSP background
is assumed beyond knowing what a lowpass filter does.

The blocks run in order in one session. Everything except the setup and boot
blocks runs as part of the project's tests (`make test`), on the engine's
`:null` driver, which opens no audio device and makes no sound. With the real
driver you hear the notes.

## Setup

Build the engine, the client library and the offline harness once, from the
repository root (the top-level `README.md` lists what the build needs):

    make

Start SBCL from the repository root, with Quicklisp loaded, and load the
client and its measurement tools:

```lisp no-run
(asdf:load-asd (merge-pathnames "lisp/nami-engine.asd" (uiop:getcwd)))
(asdf:load-system :nami-engine/measure)
```

The client's package is `nami`. Its exported names do not clash with
`common-lisp`, so a session package can use it. The measurement package,
`nami-engine/measure`, gets a local nickname:

```lisp
(defpackage #:engine-tutorial
  (:use #:cl #:nami)
  (:local-nicknames (#:measure #:nami-engine/measure)))
```

```lisp
(in-package #:engine-tutorial)
```

## Boot the engine

The engine is a separate process. `boot` starts it, connects to it and makes
it the current server, `*server*`, which the other functions use by default.
The default driver plays through your default audio device, so check your
volume first:

```lisp no-run
(boot)
```

To follow along without sound, use `(boot :driver :null)` instead. The
`:null` driver renders only when asked, so its clock stands still: notes are
scheduled and accepted, but you hear nothing. `(boot :device "BlackHole")`
picks an output device by name.

## Define a synth

`defsynth` defines a synthdef: its parameters, each with a default, and a body
that writes signals to output channels with `out`. This one is a saw through
a resonant lowpass, written to both channels:

```lisp
(defsynth bass ((freq 110) (cutoff 800) (q 2) (amp 1/5))
  (out 0 (let ((voice (* amp (lpf (saw freq) cutoff q))))
           (list voice voice))))
=> BASS
```

The body's operators (`saw`, `lpf`, `out` and the arithmetic) are matched by
name, so they need no package prefix. `(list voice voice)` is a two-channel
signal, and `out` sends its channels to outputs 0 and 1. Write `1/5` rather
than `0.2`: a single-float literal is converted through its printed form, with
a style warning. The parameters are double-floats, in the order written:

```lisp
(synthdef-params 'bass)
=> (("freq" 110.0d0) ("cutoff" 800.0d0) ("q" 2.0d0) ("amp" 0.2d0))
```

`defsynth` compiles the body to the synth's graph but builds nothing yet. The
first `play` builds it with the Odin compiler, which takes a few seconds, and
caches the library; later plays of the same definition start at once.

## Play two notes at scheduled times

Times are seconds on the session timeline. `now` is the time being heard now,
so a note at `(+ (now) 1/2)` is heard half a second later. Scheduling ahead
gives the engine time to receive the command, and puts both notes on the
engine's sample clock rather than on the timing of your REPL:

```lisp
(defparameter *start* (+ (now) 1/2))
(defparameter *low* (play 'bass :at *start* :args '(:freq 110)))
(defparameter *high* (play 'bass :at (+ *start* 1) :args '(:freq 165 :cutoff 1200)))
```

`play` returns the new node's id, an integer. `:args` sets parameters for
this node; the others keep their defaults. The second note starts a second
later, a fifth above the first, and the two then sound together.

## Change a parameter while it plays

`set-param` changes one parameter of a running node, at a time of its own.
This opens the low note's filter two seconds in:

```lisp
(set-param *low* :cutoff 2400 :at (+ *start* 2))
```

It returns the command's future, which holds the engine's reply (`await`
waits for it); you need not wait. A parameter name the synthdef does not have
is caught in the client, before anything is sent, as an `unknown-param`
condition:

```lisp
(handler-case (set-param *low* :cutof 2400)
  (unknown-param (c) (princ-to-string c)))
=> "Synthdef BASS has no parameter :CUTOF; its parameters are freq, cutoff, q, amp."
```

`free` stops a node at a given time. Both notes end four seconds in:

```lisp
(free *low* :at (+ *start* 4))
(free *high* :at (+ *start* 4))
```

## Write a ugen

`saw` and `lpf` are ugens defined in Lisp with `defugen`, and you can write
your own the same way. A ugen has inputs, which may have ranges and defaults,
an optional `state` form with per-instance variables, and a body that computes
one output sample from the inputs and the state.

This one is a DC blocker: a one-pole highpass that removes any constant
offset and keeps the audible range. `x1` and `y1` hold the previous input and
output; `setf` updates them for the next sample. `freq` is the cutoff, and
`(sample-rate)` is the rate the synth runs at:

```lisp
(defugen dc-block (in (freq :range (1 1000) :default 20 :units "Hz"))
  :description "One-pole highpass that removes DC."
  (state (x1 0) (y1 0))
  (let* ((r (exp (/ (* -2 pi freq) (sample-rate))))
         (y (+ (- in x1) (* r y1))))
    (setf x1 in)
    (setf y1 y)
    y))
=> DC-BLOCK
```

`in` has no default, so it is required, and it is the ugen's audio input.
Use it in the synth by defining `bass` again:

```lisp
(defsynth bass ((freq 110) (cutoff 800) (q 2) (amp 1/5))
  (out 0 (let ((voice (* amp (dc-block (lpf (saw freq) cutoff q)))))
           (list voice voice))))
=> BASS
```

Notes already playing keep the old version; the next `play` builds and loads
the new one.

## Measure its response

`measure:measure-response` runs a ugen offline through the measurement
harness, with no engine process: it feeds a unit impulse to the ugen's audio
input, records 65536 samples of output at 48 kHz and takes their spectrum. A
ugen is given as a spec, its name and the inputs to set:

```lisp
(defparameter *response* (measure:measure-response '(dc-block :freq 20)))
```

`measure:magnitude-at` reads the magnitude in dB at a frequency. The spectrum
has a bin every 48000/65536 Hz (about 0.73 Hz), so 20 Hz falls between bins
and the value is interpolated:

```lisp
(format nil "~,1F dB at 20 Hz, ~,1F dB at 1000 Hz"
        (measure:magnitude-at *response* 20)
        (measure:magnitude-at *response* 1000))
=> "-3.0 dB at 20 Hz, 0.0 dB at 1000 Hz"
```

The cutoff is the -3 dB point, and the pass band is flat. You can check the
measurement against the filter's transfer function, H(z) = (1 - z⁻¹) / (1 -
r z⁻¹), evaluated on the unit circle:

```lisp
(defun dc-block-db (hz &key (cutoff 20) (sample-rate 48000))
  (let ((r (exp (/ (* -2 pi cutoff) sample-rate)))
        (z (cis (/ (* -2 pi hz) sample-rate))))
    (* 20 (log (abs (/ (- 1 z) (- 1 (* r z)))) 10))))
```

```lisp
(format nil "~,1F dB at 20 Hz, ~,1F dB at 1000 Hz" (dc-block-db 20) (dc-block-db 1000))
=> "-3.0 dB at 20 Hz, 0.0 dB at 1000 Hz"
```

To make such a check a test that runs with the others, see `deftest-ugen` in
the measurement reference.

## Render to a file

`render-offline` starts a second engine with the `:null` driver, calls a
function that schedules notes, renders a fixed duration to a WAV file faster
than real time, and quits that engine. The live server is left alone. Inside
the function, times are absolute, from 0:

```lisp
(defparameter *wav* (merge-pathnames "nami-bass.wav" (uiop:temporary-directory)))
```

```lisp
(render-offline (lambda ()
                  (let ((low (play 'bass :at 0 :args '(:freq 110)))
                        (high (play 'bass :at 1/2 :args '(:freq 165 :cutoff 1200))))
                    (set-param low :cutoff 2400 :at 1)
                    (free low :at 2)
                    (free high :at 2)))
                *wav*
                :duration 5/2
                :format :f32)
```

It returns the path. The file has two channels, one per engine output, of
32-bit floats at 48 kHz: 2.5 seconds is 120000 frames of 8 bytes, after the
header:

```lisp
(with-open-file (s *wav* :element-type '(unsigned-byte 8))
  (file-length s))
=> 960056
```

The tests delete the file afterwards; so can you:

```lisp
(delete-file *wav*)
=> T
```

## Stop the engine

```lisp
(quit)
=> NIL
```

`quit` asks the engine to exit and waits for it. Nodes still playing stop
with it.

## Where to go next

- [`docs/guides/writing-ugens.md`](writing-ugens.md): writing your own
  ugens, with state arrays, loops, delay lines, Lisp references, contract
  tests and measurements.
- [`docs/reference/nami-engine.md`](../reference/nami-engine.md): every
  export of `nami`, including the full `defsynth` language (multichannel
  expansion, `select`, compile-time `if`, one-sample feedback with `z1` and `fb`), `defugen`'s
  metadata options, `samples` for sample-exact times, and server profiles.
- [`docs/reference/nami-engine-measure.md`](../reference/nami-engine-measure.md):
  THD, alias energy, latency, cost, and `deftest-ugen`.
- [`lisp/README.md`](../../lisp/README.md): the client in brief.
- [`docs/guides/getting-started.md`](getting-started.md): playing patterns on
  the engine with `nami-play`.
