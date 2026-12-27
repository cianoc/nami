# Guide: writing, testing and measuring your own ugens

You will write a lowpass filter as a ugen, give it a Lisp reference that
the compiled code must match bit for bit, run the contract tests every ugen
should pass, and measure its frequency response, distortion, aliasing,
intermodulation, zipper noise and cost. You will then turn it into a cascade
of a variable number of stages with a state array and a `loop`, write a comb
filter on a delay line, model a diode clipper with an equation solver, see how
such a solver can get stuck and how to prevent it, excite the comb with noise
that repeats from a seed, model a string with a check that refuses sample rates
it can't run at, and see where to keep such ugens in a system of your own. Last,
you play two of them through the engine and listen.

The guide assumes you have read [the getting-started
tutorial](engine-getting-started.md), or at least know what `defsynth` and
`defugen` look like. Everything up to the last section runs offline in
the measurement harness: no engine process and no audio device. The blocks
run in order in one session, and run as part of the project's tests
(`make test`); the last section, which plays the synths through the
engine, does not.

## Setup

Build the engine, the client and the offline harness once, from the
repository root:

    make

Start SBCL from the repository root, with Quicklisp loaded, and load the
measurement system, which loads the client too:

```lisp no-run
(asdf:load-asd (merge-pathnames "lisp/nami-engine.asd" (uiop:getcwd)))
(asdf:load-system :nami-engine/measure)
```

Your ugens go in a package of your own that uses `nami`, with a nickname
for the measurement package:

```lisp
(defpackage #:my-ugens
  (:use #:cl #:nami)
  (:local-nicknames (#:measure #:nami-engine/measure)))
```

```lisp
(in-package #:my-ugens)
```

## A one-pole lowpass

A one-pole lowpass computes each output sample as y = (1 − b) x + b z,
where z is the previous output and b = exp(−2π f / sr) sets the cutoff f.
As a ugen:

```lisp
(defugen my-lowpass (in (freq :range (1 20000) :default 1000 :units "Hz"))
  :description "One-pole lowpass, 6 dB/octave."
  :characteristic (:cutoff freq)
  (state (z 0))
  (let* ((b (exp (/ (* -2 pi (min freq (* 49/100 (sample-rate)))) (sample-rate))))
         (y (+ (* (- 1 b) in) (* b z))))
    (setf z y)
    y))
=> MY-LOWPASS
```

Every ugen input is an f64 (or an array, for an input declared `:type
(array :max n)`, or a literal, for one declared `:one-of`: see below). The two
inputs play different roles in testing:

- `in` has no range. It is an audio input: the measurement harness feeds it
  a signal (an impulse, noise, a sine).
- `freq` has a range, so the harness treats it as a parameter. The contract
  tests draw its values from the range, log-uniformly because its units are
  `"Hz"`, and `:characteristic (:cutoff freq)` tells them that `freq` sets
  a cutoff they can measure.

`(min freq (* 49/100 (sample-rate)))` keeps the cutoff below Nyquist
whatever the caller sends. `(state (z 0))` declares a variable that each
instance (and each channel) keeps from one sample to the next, and `setf`
gives it its value for the next sample. Write `49/100` rather than `0.49`:
a single-float literal is converted through its printed form, with a style
warning.

An input's range describes what the ugen accepts; it does not travel into
a synth. Inside a synth, ranges come from the synth's own parameters,
declared directly or through a parameter type such as `freq`:

```lisp
(defsynth lowpass-voice ((cutoff :type freq))
  (out 0 (* 1/4 (my-lowpass (saw 110) cutoff))))
=> LOWPASS-VOICE
```

```lisp
(multiple-value-list (synthdef-value-range 'lowpass-voice 'cutoff))
=> (20.0d0 20000.0d0 NIL)
(third (multiple-value-list (synthdef-value-range 'lowpass-voice '(my-lowpass (saw 110) cutoff))))
=> (:STATE MY-LOWPASS)
```

`synthdef-value-range` runs the compiler's range analysis on a form as the
synth's body would compute it. The filter's output is unbounded, and the
third value says why: it reads a state variable. That matters when a range
has to size something, such as a delay line (see the comb filter below). A
ugen whose output has a fixed bound whatever its state, such as a sine
oscillator, can promise it with `:output-range (-1 1)`.

The synth keeps `cutoff` in its range: a value outside it is clamped where it
enters the synth, at the start and at every change. NaN changes nothing. A
default outside the range is a compile error; one outside it only at some
sample rates is clamped, with a warning, when the synth is loaded at such a
rate. To let a parameter take any value, declare it `:clamp nil`; its range is
then only information, for a GUI and for sizing delay lines:

```lisp
(defsynth open-voice ((cutoff :type freq :default 1000)
                      (gain :range (0 1) :default 1/2 :clamp nil))
  (out 0 (* gain (my-lowpass (saw 110) cutoff))))
(mapcar (lambda (p) (getf p :clamp)) (synthdef-param-info 'open-voice))
=> (T NIL)
```

A ugen gets no such protection from its own ranges. An argument can be any
signal, so `my-lowpass` must behave with whatever `cutoff` it is given.

For a sound, use `saw` and `pulse`, which are band-limited. To move a
parameter, use their plain shapes `lf-saw` and `lf-pulse`: they stay within -1
and 1 and jump at once, where the band-limited ones ring past their ends at
every jump. Here `lf-pulse` switches the cutoff between 400 and 2000 Hz four
times a second:

```lisp
(defsynth switched-voice ((rate :range (1/10 20) :default 4))
  (out 0 (* 1/4 (my-lowpass (saw 110) (+ 1200 (* 800 (lf-pulse rate)))))))
=> SWITCHED-VOICE
```

## A Lisp reference

`:reference` gives the ugen a plain Lisp version of itself. It is a
function of the sample rate that returns a fresh closure, so each run
starts from fresh state. The closure takes the list of every input's value
at one sample, in declaration order, and returns that sample's output. It
must compute the same equations in the same order as the body, since
floating-point arithmetic changes with the order: `(* -2 pi freq)` in the
body is `(* (* -2d0 pi) freq)` here.

```lisp
(defugen my-lowpass (in (freq :range (1 20000) :default 1000 :units "Hz"))
  :description "One-pole lowpass, 6 dB/octave."
  :characteristic (:cutoff freq)
  :reference (lambda (sample-rate)
               (let ((sr (float sample-rate 1d0))
                     (z 0d0))
                 (lambda (inputs)
                   (destructuring-bind (x freq) inputs
                     (let* ((b (exp (/ (* (* -2d0 pi) (min freq (* 0.49d0 sr))) sr)))
                            (y (+ (* (- 1d0 b) x) (* b z))))
                       (setf z y))))))
  (state (z 0))
  (let* ((b (exp (/ (* -2 pi (min freq (* 49/100 (sample-rate)))) (sample-rate))))
         (y (+ (* (- 1 b) in) (* b z))))
    (setf z y)
    y))
=> MY-LOWPASS
```

Defining a ugen again replaces it. The reference exists so that the
compiled code can be checked against something you can read, and the
contract tests, next, do that: they run both on the same white noise and
compare every bit of every sample.

An input declared `:expand nil` that is several channels wide is a list of
its channels' values in the closure's list, and an array input is a vector
of its current elements, whose length is the array's current length.
A ugen with several output channels returns a list of their values.

## Contract tests

`measure:define-contract-tests` defines a Parachute test per ugen, named
`contract/<ugen>` in the current package, that checks what every ugen
should do, from its metadata alone:

```lisp
(measure:define-contract-tests :ugens (my-lowpass))
=> 1
```

```lisp
(parachute:status (parachute:test 'contract/my-lowpass :report 'parachute:quiet))
=> :PASSED
```

The test builds the ugen's wrapper (a synthdef with a parameter per ranged
input and an audio input per unranged one) several ways and runs eight
checks, each at 48 kHz and block size 64 unless it says otherwise:

1. Latency: an impulse on each audio input in turn never changes the output
   sooner than the number of samples the ugen declares with `:latency`
   (default 0), at the default parameters, with every ranged input at its
   minimum or with every one at its maximum, and first changes it exactly
   that much later at one of the three. A change is a difference from the
   same run without the impulse, so what the ugen puts out by itself doesn't
   count. The other inputs are silent in one pair of runs, held at 1 in
   another, where either factor of a product shows, and white noise in a
   third, for a gain that a steady input doesn't open. The change with the
   others silent is the input's own. If that is early at any setting, the
   input fails. If it comes at the declared latency at one, the input passes,
   and a note says so if it acts earlier through the others at any setting:
   expected for a shared gain, but it can also mean that the input's own sound
   leaks through early when another input opens the path.
   Otherwise the earliest change of the three counts. A note names an input
   that changes nothing. An output that no input changes fails if it is
   silent, and gets a note if it has a signal of its own, such as noise. An
   input declared `:align nil` (below) is not checked, and a note says that
   too. Skipped for a ugen with no audio input.
2. Bounded: with white noise in and 32 sets of parameters drawn from their
   ranges, the output stays finite and within `:max-output` (default 1e6).
   Then NaN, infinities, 1e300 and the smallest normal double go into each
   audio input for 64 samples, and NaN, infinities, ±1e300 and the largest
   doubles into each parameter, at the start and as an event at sample 1000.
   The wrapper's parameters are not clamped, so they all reach the ugen.
   A non-finite output from these is printed as a note, not a failure; a
   run that does not finish fails.
3. Block size: the output at block size 64 and at the ugen's
   `:min-block-size` (default 1) is bit-identical, with every parameter
   moved at sample 1000. Skipped for a ugen that uses
   `(local-feedback (y :block) ...)`, whose output depends on the block
   size by design.
4. Sample rate: the frequency named by `:characteristic`, set to 1000 Hz,
   measures within 0.5% of 1000 Hz at 44.1, 48 and 96 kHz, on every path
   from an audio input to an output, with the other parameters at their
   defaults. A ugen with a path that does not have the characteristic, such
   as a dry signal beside the filtered one, must omit `:characteristic`.
   Skipped without one.
5. SIMD vs scalar: the wrapper widened to 2, 3 and 4 channels, each with
   its own parameters and noise, gives bit-identical output built with and
   without SIMD, and each channel is bit-identical to a one-channel run with
   its parameters.
6. Determinism: two runs are bit-identical.
7. Reference: over 8192 samples of white noise, with every parameter at
   its default and then moved at sample 1000, no two to the same value,
   the compiled output and the `:reference` are bit-identical. There is no
   tolerance. Only the sign of a zero is not compared, since a bus turns
   −0.0 into 0.0. A note says so when an output channel is silent, or
   constant from sample 1000 on, as the comparison then shows little.
   Skipped without a `:reference`.
8. Output range: with check 2's noise and 32 sets of parameters, each run
   moving to the next set at sample 48040, every sample is within the
   `:output-range`. Skipped without an `:output-range`.

Every audio input has noise of its own, and every check covers every
output channel. An input declared `:expand nil` gets the channels its
`:width` declares, or those you give it with
`:input-widths ((my-ugen :x 8))`. With neither it runs at one channel, and
the test prints a note that says so. A ugen with literal inputs (below) runs
all the checks for each of their values.

An array input is full, with all its `:max` elements, in most checks. Checks
2 and 8 vary its length over their 32 runs, from `:max` down to 0, and check
7 runs once from each of the lengths `:max`, `:max` − 1, 1 and 0, moving to
the next at sample 1000; with several array inputs it runs once more with
lengths that differ. So a body or a reference that divides by the length must
allow for an empty array, and a reference must not read past the vector it is
given: in the body `aref` clamps its index, in Lisp it is an error. The
messages give the lengths.

`:latency` is the delay a ugen can't avoid, such as a lookahead: delay
compensation, when plan 4 builds it, will delay the other signals to match.
A delay that is the ugen's purpose is not latency. If a parameter can take
it to 0, as in `delay-l`, check 1 passes. If none can, declare the input
`:align nil`. Here the key of a ducker always arrives late:

```lisp
(defugen my-late-ducker (in
                         (key :align nil)
                         (time :range (1/1000 1/100) :default 1/200 :units "s"))
  :description "IN, turned down by KEY, which arrives TIME seconds late."
  (* in (- 1 (min 1 (abs (delay-l key time :max 1/100))))))
=> MY-LATE-DUCKER
```

`:align nil` means more than "skip this check". It says that the input's
timing against the others is part of the effect, because the ugen delays it
on purpose or reads it ahead of them, so delay compensation must leave it
alone. For an input that is late by mistake, correct the ugen or its
`:latency`.

It is also the wrong answer for an input that carries the sound as well as
controlling it, such as either channel of a stereo look-ahead limiter: delay
compensation would leave the sound itself out of line. Delay the sound by the
look-ahead and declare that as `:latency`. Check 1 then passes, with a note
that each channel acts earlier through the other, by the gain they share.
The note is only for an early path that another audio input opens, and it
stays a note where a parameter, such as a balance, mutes the channel itself.
An input whose own sound gets through early at any of the three settings
fails, as the undelayed dry signal of a dry/wet mix does, even if the mix is
fully wet by default: delay the dry signal too.

So `my-lowpass` passes with its NaN notes: NaN in gives NaN out, which the
engine handles by muting the node. It skips check 8, since it declares no
`:output-range`.

When check 7 fails, its message gives the first sample where the two
differ, with both values and their bits. This reference multiplies in
another order than the body, which changes the last bit of some samples:

```lisp no-run
(defugen my-scale (in (g :range (0 1) :default 1/3))
  :description "IN times G times 0.7."
  :reference (lambda (sample-rate)
               (declare (ignore sample-rate))
               (lambda (inputs)
                 (* (first inputs) (* (second inputs) 0.7d0))))
  (* (* in g) 7/10))
```

Its contract test fails, on Apple silicon with this message (one line):

```text
contract 7 (reference) my-scale: white-noise (seed 1), default params,
moved at sample 1000 to (:g 0.25): compiled and reference first differ at
sample 9: compiled 0.02413126959160645d0 (#x3F98B5DE16D3DFF3),
reference 0.024131269591606448d0 (#x3F98B5DE16D3DFF2)
```

When this happens, either the reference or the body is wrong, or they
compute the same thing in different orders; write the reference in the
body's order. One other difference is possible: compiled code flushes
subnormal numbers (below about 2.2e-308) to zero, as the engine does, and
Lisp does not. A state that decays that far can differ from its reference.
The check still fails then, but its message says that the compiled code
matches the reference when it runs without flushing.

What only your ugen should do goes in a test of your own, written with
`measure:deftest-ugen`. `measure:ugen-output` runs the wrapper in the
harness at 48 kHz and returns its output:

```lisp
(measure:deftest-ugen my-lowpass-keeps-silence
  (parachute:true (every #'zerop (measure:ugen-output '(my-lowpass :freq 1234.5) 4096))))
=> MY-LOWPASS-KEEPS-SILENCE
(parachute:status (parachute:test 'my-lowpass-keeps-silence :report 'parachute:quiet))
=> :PASSED
```

## Measure the lowpass

`measure:measure-response` feeds an impulse to the ugen's audio input,
records 65536 samples and takes their spectrum. `measure:magnitude-at` and
`measure:phase-at` read it at any frequency, interpolating between bins
(here 48000/65536 Hz apart, so 1234.5 Hz is between two):

```lisp
(defparameter *response* (measure:measure-response '(my-lowpass :freq 1000)))
```

The filter's transfer function is H(z) = (1 − b) / (1 − b z⁻¹). Evaluated
on the unit circle, it gives the exact magnitude and phase to compare with:

```lisp
(defun one-pole (hz cutoff &key (sample-rate 48000))
  "The one-pole lowpass's response at HZ, a complex number."
  (let ((b (exp (/ (* -2 pi cutoff) sample-rate)))
        (z (cis (/ (* -2 pi hz) sample-rate))))
    (/ (- 1 b) (- 1 (* b z)))))
=> ONE-POLE
```

```lisp
(list (format nil "~,1F dB" (measure:magnitude-at *response* 1234.5))
      (format nil "~,1F dB" (* 20 (log (abs (one-pole 1234.5 1000)) 10))))
=> ("-4.0 dB" "-4.0 dB")
(list (format nil "~,3F rad" (measure:phase-at *response* 1234.5))
      (format nil "~,3F rad" (phase (one-pole 1234.5 1000))))
=> ("-0.811 rad" "-0.811 rad")
```

Harmonic distortion is next. A linear filter adds no harmonics, so its THD
is whatever the analysis cannot resolve. `measure:thd` takes a signal, so
feed the filter a sine yourself, and analyse the second half of the
output, after the filter has settled:

```lisp
(defun sine (frames hz &key (sample-rate 48000))
  (let ((x (make-array frames :element-type 'double-float)))
    (dotimes (i frames x)
      (setf (aref x i) (sin (/ (* 2 pi hz i) sample-rate))))))
=> SINE
```

```lisp
(defparameter *clean*
  (measure:ugen-output '(my-lowpass :freq 1000) 16384 :inputs (list (sine 16384 5432.1d0))))
```

```lisp
(< (measure:thd (subseq *clean* 8192) 48000 5432.1d0) -100)
=> T
```

A typical value is between −120 and −150 dB. That is the floor of the
analysis window, not a property of the filter, and it varies with the
frequency and the machine, so test it against a bound, not a value.

Aliasing needs a nonlinearity to mean anything. This variant drives the
input into a soft clipper, x / (1 + |x|), before the lowpass. Ugens call
other ugens, and each call gets its own state:

```lisp
(defugen my-drive (in (freq :range (1 20000) :default 1000 :units "Hz")
                      (drive :range (1 10) :default 4))
  :description "A soft clipper driven by DRIVE, then MY-LOWPASS."
  (let ((x (* drive in)))
    (my-lowpass (/ x (+ 1 (abs x))) freq)))
=> MY-DRIVE
```

`measure:alias-energy` fits the harmonics of the given fundamental to the
signal and returns the energy left over, in dB relative to the whole signal
less its DC offset. The clipper's harmonics above Nyquist fold back between the harmonics below it.
Again only the second half counts, since the filter's start-up transient
is not harmonic either:

```lisp
(defparameter *driven*
  (measure:ugen-output '(my-drive :freq 1000 :drive 8) 16384 :inputs (list (sine 16384 5432.1d0))))
```

```lisp
(list (< (measure:alias-energy (subseq *clean* 8192) 48000 5432.1d0) -200)
      (> (measure:alias-energy (subseq *driven* 8192) 48000 5432.1d0) -40))
=> (T T)
```

The clean filter's residual is at the numerical floor (about −240 dB),
while the driven one leaves about −14 dB of aliasing at this frequency; a
fundamental of 1234.5 Hz gives about −48 dB, since fewer harmonics fold.
Oversampling the clipper (plan 4) is the usual cure.

One fundamental can flatter a ugen or be unkind to it.
`measure:sweep-alias-energy` sweeps it instead, from 100 Hz to 10 kHz over
two seconds unless told otherwise. It makes the sweep itself: `:input` names
the audio input that gets it, as a sine, and `:level` sets the sine's
amplitude. (For an oscillator, `:param` names the parameter to sweep, `:freq`
if you give neither.)

```lisp
(> (measure:sweep-alias-energy '(my-drive :freq 1000 :drive 8) :input :in)
   (measure:sweep-alias-energy '(my-lowpass :freq 1000) :input :in))
=> T
```

On an Apple M-series Mac the driven filter reads about −31 dB, and the plain
one, which cannot alias, about −76 dB. That second figure is the floor of the
measurement for this filter: its gain changes as the sweep passes, so the
sine it lets through is not quite a steady harmonic. (Its start-up from silence
does not count: `:settle` ignores the start of the output, about 0.17 seconds
by default.) A reading at the floor says nothing about how much lower the
aliasing is, so measure a clean ugen of the same kind before you trust a low
number.

Music is rarely one sine at a time. Two tones through a nonlinearity also make
tones at the sums and differences of their multiples, which are harmonics of
neither and so sound out of tune. `measure:intermodulation` gives their power
relative to the two tones, in dB. It takes a signal, like `thd`, and the two
frequencies. Choose two that are no simple multiples of each other, and leave out
the start-up:

```lisp
(defparameter *two-tones*
  (map 'vector (lambda (a b) (/ (+ a b) 2)) (sine 57600 1013.7d0) (sine 57600 1187.3d0)))
```

```lisp
(defun two-tone-test (spec)
  (measure:intermodulation (subseq (measure:ugen-output spec 57600 :inputs (list *two-tones*)) 9600)
                           48000 1013.7d0 1187.3d0))
=> TWO-TONE-TEST
(< (two-tone-test '(my-lowpass :freq 1000)) -200)
=> T
(round (two-tone-test '(my-drive :freq 1000 :drive 8)))
=> -12
(round (two-tone-test '(my-drive :freq 1000 :drive 1)))
=> -20
```

A linear ugen makes no such products, so the lowpass is at the numerical floor
(about −290 dB). The clipper makes many. It treats both signs of its input alike,
so the strong ones have an odd order: here 2 f1 − f2 at 840.1 Hz and 2 f2 − f1 at
1360.9 Hz, right beside the tones, where no filter gets rid of them. The second
value lists each product with its level. `:order` (default 3) is the highest sum
of the two multiples that counts, so compare readings of the same order, and at
the same input level: a quieter input distorts less.

So far no parameter has moved. When one jumps, as `set-param` makes it, the
output can click, and a run of such jumps, from a slider say, is heard as zipper
noise. `measure:zipper-noise` runs the ugen on a 1 kHz sine twice, once with the
parameter jumping from `:from` to `:to` and once with it ramping there over 4800
samples, and gives the power above 4 kHz of the difference, relative to the
input:

```lisp
(round (measure:zipper-noise '(my-lowpass) :param :freq :from 1000 :to 4000))
=> -50
```

For comparison, a bare gain that jumps from 0 to 1 reads −36 dB. The filter's
output cannot jump, since its state doesn't, but its slope does.

The sine is at its peak when the parameter jumps. That is the worst moment for a
gain, but for a filter another may be worse. `:phase` moves the sine, in radians
past its peak, so try the jump at several places in the cycle and take the
highest reading:

```lisp
(round (loop for eighth below 8
             maximize (measure:zipper-noise '(my-lowpass) :param :freq :from 1000 :to 4000
                                                          :phase (* 2 pi eighth 1/8))))
=> -47
```

The cure is to smooth the parameter, which `my-lowpass` can do as well as any
one-pole:

```lisp
(defugen my-smooth-lowpass (in (freq :range (1 20000) :default 1000 :units "Hz"))
  :description "MY-LOWPASS with its cutoff smoothed by a one-pole at 10 Hz."
  (my-lowpass in (my-lowpass freq 10)))
=> MY-SMOOTH-LOWPASS
(round (measure:zipper-noise '(my-smooth-lowpass) :param :freq :from 1000 :to 4000))
=> -101
```

The smoothing takes 51 dB off the click, at the price of a cutoff that arrives
late. The reading depends on the jump, its moment and the other parameters, so use
it to compare two versions of a ugen on the same jump.

Last, cost: `measure:cost-ns-per-sample` times the wrapper over a million
samples of white noise and returns the best of five runs, in nanoseconds
per sample.

```lisp
(< (measure:cost-ns-per-sample '(my-lowpass :freq 1000)) 1000)
=> T
```

On an Apple M-series Mac it is about 6 ns. The number depends on the
machine and its load, so compare costs with each other rather than with a
fixed figure, as the next section does.

On two or more channels a ugen like this one is computed in SIMD lanes. That
isn't always faster: at 2 to 4 channels, code of your own that is mostly
division, such as a bitcrusher on integers, can be slower than without SIMD.
`measure:simd-gain` measures it both ways, `:width` channels wide; the `:ratio`
in its result is above 1 where SIMD is faster:

```lisp no-run
(measure:simd-gain '(my-lowpass :freq 1000) :width 2)
```

Where SIMD loses, turn it off: `(build-synthdef 'my-synth :simd nil)` builds a
synth without it, and `play` uses that build when `*simd*` is bound to `nil`
around the call, as in `(let ((*simd* nil)) (play 'my-synth))`. The output is the
same, bit for bit, so only the cost changes.

Next to a delay line, a runtime loop or a `local-feedback`, having many channels
isn't enough: what is computed together with one of these uses SIMD lanes only when
it is wide because of a vector at least 32 wide inside one channel, such as the 32
samples that `saw` keeps for each of its channels.

## A cascade of stages: a state array and a loop

Putting one-pole stages in series steepens the slope by 6 dB/octave per
stage. A stage count you can change while the synth runs needs a state
variable per stage, which a state array gives, and a loop whose count is a
value, not a literal:

```lisp
(defugen my-cascade (in (freq :range (1 20000) :default 1000 :units "Hz")
                        (stages :range (1 8) :default 4 :expand nil))
  :description "STAGES one-pole lowpasses in series, 6 dB/octave each."
  (state (z #(0 0 0 0 0 0 0 0)) (y 0))
  (let ((b (exp (/ (* -2 pi (min freq (* 49/100 (sample-rate)))) (sample-rate)))))
    (setf y in)
    (loop for i below stages :max 8
          do (setf y (+ (* (- 1 b) y) (* b (aref z i))))
             (setf (aref z i) y))
    y))
=> MY-CASCADE
```

`(z #(0 0 0 0 0 0 0 0))` declares eight state variables, one per element,
read with `(aref z i)` and set with `(setf (aref z i) x)`. An index outside
the array is clamped to it. The loop is the subset of CL's `loop` the
synth language takes; `do` runs its forms as statements that set state,
and each iteration sees the values the one before it set, so `y` carries
each stage's output into the next.

`:max 8` is required. The count `stages` is known only at run time, so the
compiler cannot size the loop's state from it, and a ugen's inputs have no
range at compile time. Without it:

```lisp
(handler-case
    (defugen my-bad-cascade (in (stages :range (1 8) :default 4 :expand nil))
      (state (z #(0 0 0 0 0 0 0 0)) (y 0))
      (setf y in)
      (loop for i below stages do (setf y (+ y (aref z i))) (setf (aref z i) y))
      y)
  (synth-compile-error (c)
    (and (search "has no maximum" (synth-compile-error-message c))
         (search ":MAX" (synth-compile-error-message c))
         t)))
=> T
```

(In a `defsynth`, a count read from a ranged parameter takes its maximum
from the range instead.) At run time the count is converted to an integer
by truncation and clamped: 2.5 stages run 2, a count above 8 runs 8, and a
negative or NaN count runs none. Memory follows the maximum, CPU the count.
`:expand nil` makes `stages` one value shared by every channel of a
multichannel call, since a loop's count is one channel. Without it, a call
that gives `stages` more than one channel is a compile error naming the
input, even when the channels agree:

```lisp
(defugen my-counter (n) (loop for i below n :max 8 sum 1))
=> MY-COUNTER
(handler-case (defsynth two-counts () (out 0 (my-counter (list 1 5))))
  (synth-compile-error (c)
    (and (search "Input N of MY-COUNTER" (synth-compile-error-message c)) t)))
=> T
```

Each stage multiplies the one-pole response, so in dB the stages add up:

```lisp
(loop for stages in '(1 2 4 8)
      collect (format nil "~,1F" (measure:magnitude-at
                                  (measure:measure-response `(my-cascade :freq 1000 :stages ,stages))
                                  1234.5)))
=> ("-4.0" "-8.0" "-16.0" "-32.1")
```

The cost follows the count:

```lisp
(defparameter *cost-ratio*
  (/ (measure:cost-ns-per-sample '(my-cascade :stages 8))
     (measure:cost-ns-per-sample '(my-cascade :stages 1))))
```

```lisp
(if (uiop:getenv "CI")
    (progn (format t "~&8 stages / 1 stage: ~,1F (not asserted on CI)~%" *cost-ratio*) t)
    (> *cost-ratio* 2))
=> T
```

On an M-series Mac eight stages cost about nine times as much as one. A
ratio of timings is still a timing: the project's tests assert it on macOS
and in the Linux check, and only print it on CI's shared machines, where
the `CI` environment variable is set and a busy neighbour can distort
any timing. Do the same in your own tests.

There is no `:characteristic` here: with more than one stage, the −3 dB
point lies below `freq`, so the sample-rate check would fail. Without it,
that check is skipped and the others run. A note says that `stages` ran
one channel wide, which is what it is meant to be:

```lisp
(measure:define-contract-tests :ugens (my-cascade))
=> 1
(parachute:status (parachute:test 'contract/my-cascade :report 'parachute:quiet))
=> :PASSED
```

## Choosing by width: a compile-time `if`

`select` chooses per sample and computes both of its values. `if` chooses
once, while the ugen compiles, and only the branch it chooses becomes code.
So its condition must be known then: numbers, keywords, `t`, `nil`, `let`
variables bound to them, and lengths, compared and combined with the usual
operators. The width of an `:expand nil` input is the call's, and the body is
compiled for each width, so a ugen can choose by it:

```lisp
(defugen my-downmix ((x :expand nil))
  :description "X down to one channel, each layout in its own way."
  (case (length x)
    (1 x)
    (2 (* 1/2 (+ (chan x 0) (chan x 1))))
    (t (/ (mix x) (sqrt (length x))))))
=> MY-DOWNMIX
(defsynth downmixes ((freq 110))
  (out 0 (list (my-downmix (saw freq))
               (my-downmix (saw (list freq (* 2 freq)))))))
=> DOWNMIXES
```

`when`, `unless`, `cond` and `ecase` work the same way. As statements they can
hold a `setf`, which happens only if it is chosen. A condition that depends on
an input or a parameter is a compile error that points to `select`:

```lisp
(handler-case (defugen my-gate (in open) (if (> open 0) in 0))
  (synth-compile-error (c) (synth-compile-error-message c)))
=> "The condition (> OPEN 0) of IF must be known when the body compiles, but it depends on OPEN, which is known only as the synth runs. SELECT chooses per sample, computing every value: (SELECT c a b)."
```

A branch that isn't chosen isn't compiled, so a mistake in it isn't reported.
Here `defugen` compiles `my-downmix` one channel wide, and only a call with two
channels compiles the second clause: test a ugen at every width it treats
differently. A ugen that would call itself only in such a branch is likewise
refused when that width is first compiled, which may be at a later call or at
another ugen's definition.

## A mode: a literal input

A ugen with several modes can take the mode as an input that is literal: it is
declared with the values it allows, `:one-of`, and the body is compiled once
for each of them. In the body the input is that value, so `case` can choose by
it:

```lisp
(defugen my-shaper (in
                    (drive :range (1 100) :default 1)
                    (mode :one-of (:soft :hard :fold) :default :soft))
  :description "A waveshaper with three curves."
  :output-range (-1 1)
  (let ((x (* drive in)))
    (ecase mode
      (:soft (/ x (+ 1 (abs x))))
      (:hard (max -1 (min 1 x)))
      (:fold (sin x)))))
=> MY-SHAPER
(defsynth shaped-voice ((freq :type freq) (drive :range (1 100) :default 4))
  (out 0 (* 1/4 (my-shaper (saw freq) drive :mode :fold))))
=> SHAPED-VOICE
```

`shaped-voice` holds only the code of `:fold`. A call gives one of the values as
it stands, a `let` variable bound to one, or a literal input of the ugen it is
in, which is how an outer ugen passes a mode on. A synth parameter can't be
one, since its value comes only as the synth runs:

```lisp
(handler-case (defsynth morphing-voice ((mode 0)) (out 0 (my-shaper (saw 110) 4 :mode mode)))
  (synth-compile-error (c) (synth-compile-error-message c)))
=> "Input MODE of MY-SHAPER is literal, one of :SOFT, :HARD, :FOLD: give it one of them, a variable that LET binds to one, or a literal input of the ugen being defined, not MODE, which is known only as the synth runs."
```

Give a keyword value by name, `:mode :fold`: on its own it would read as the
name of an input. The values can also be `t`, `nil` and numbers. A number is a
literal in the body as well, so with `(n :one-of (1 2 4))` you can write `n` as
the constant count of a `loop`, its `:max` or the index of `chan`. Without a
`:default` every call must give the input.

So there are two ways to choose:

- `if` and `case`, by a literal input or a width: the choice is fixed when the
  synth is compiled, and what isn't chosen costs nothing. Use them for the
  variants of an algorithm.
- `select` and `select-nth`, by a signal or a parameter: the choice can change
  at any sample, and every value is computed all the time. Use them for what a
  player switches while the sound goes on.

All the values are compiled at `defugen` (with several literal inputs every
combination, at most 64), so a mistake in any mode is an error there, unlike one
in a branch that only another width chooses. The contract tests run every check
for each value of each literal input, with the others at their defaults, and
their messages name the value. A measurement takes a mode like any other input:

```lisp
(measure:define-contract-tests :ugens (my-shaper))
=> 1
(parachute:status (parachute:test 'contract/my-shaper :report 'parachute:quiet))
=> :PASSED
(measure:ugen-output '(my-shaper :drive 4 :mode :hard) 2 :inputs (list (measure:dc 2 1/2)))
=> #(1.0d0 1.0d0)
```

A `:reference` gets the value in the input's place in its list, so it can choose
with `ecase` too. Modes that differ in their inputs, or in `:reference`,
`:latency` or `:characteristic`, are better as separate ugens.

## A comb filter on a delay line

A feedback comb filter adds its own output back in, delayed: y = x + g
y[n − D]. Its response has peaks at multiples of sr/D, of height 1/(1 − g),
with troughs of 1/(1 + g) between them. With a delay line:

```lisp
(defugen my-comb (in (time :range (1/2000 1/20) :default 47/48000 :units "s")
                     (g :range (0 99/100) :default 1/2))
  :description "A feedback comb: the loop's delay is TIME plus one sample."
  (fb (y) (+ in (* g (delay-l y time)))))
=> MY-COMB
```

`(fb (y) expr)` is `expr`, in which `y` names its value one sample
earlier, and `delay-l` delays that by `time` seconds, interpolating
linearly. So the loop's delay is `time` plus one sample: the default, 47
samples at 48 kHz, makes D = 48 and puts the peaks at multiples of
1000 Hz, which fall between the response's bins:

```lisp
(defparameter *comb* (measure:measure-response '(my-comb :g 1/2)))
```

```lisp
(mapcar (lambda (hz) (format nil "~,1F" (measure:magnitude-at *comb* hz)))
        '(1000 2000 3000 500 1500))
=> ("6.0" "6.0" "6.0" "-3.5" "-3.5")
(list (format nil "~,1F" (* 20 (log (/ 1 (- 1 1/2)) 10)))
      (format nil "~,1F" (* 20 (log (/ 1 (+ 1 1/2)) 10))))
=> ("6.0" "-3.5")
```

A delay line is sized when the synth is created, from the largest delay
time the time can take. In the contract tests' wrapper that is `time`'s
range, 50 ms. In a synth, it is the range of the argument at each call,
from the synth's parameters. A parameter type gives that range a name:

```lisp
(defparam-type comb-time :range (1/1000 1/20) :units "s" :default 1/100)
=> COMB-TIME
(defsynth comb-voice ((time :type comb-time) (g 1/2))
  (out 0 (* 1/4 (my-comb (saw 110) time g))))
=> COMB-VOICE
(multiple-value-list (synthdef-value-range 'comb-voice 'time))
=> (0.001d0 0.05d0 NIL)
```

So `comb-voice`'s line holds 50 ms. The built-in `seconds` type
alone would ask for a line an hour long, which the compiler refuses:

```lisp
(handler-case (defsynth comb-hour ((time :type seconds)) (out 0 (my-comb (saw 110) time)))
  (synth-compile-error (c)
    (and (search "above 4194304" (synth-compile-error-message c)) t)))
=> T
```

and a parameter with no range at all gives no maximum:

```lisp
(handler-case (defsynth comb-unsized ((time 1/100)) (out 0 (my-comb (saw 110) time)))
  (synth-compile-error (c) (synth-compile-error-message c)))
=> "The delay time of (MY-COMB (SAW 110) TIME) has no maximum: parameter time has no range. Give the delay one with :MAX, as in (DELAY-N X TIME :MAX 2), or give the time a range (a ranged parameter type, as in (TIME :TYPE SECONDS :RANGE (0 2)))."
```

`:max` belongs to the `delay-l` call: writing `(delay-l y time :max 1/20)`
in the ugen's body would fix the line at 50 ms whatever the caller's
range, and clamp longer times. A line holds at most 2^22 samples.

When the delay is a fixed number of samples, `local-feedback` says so
directly: it keeps a line of exactly that many samples, with no range to
size it from and no interpolation:

```lisp
(defugen my-comb-48 (in (g :range (0 99/100) :default 1/2))
  :description "A feedback comb with a loop of 48 samples."
  (local-feedback (y :delay 48) (+ in (* g y))))
=> MY-COMB-48
```

`y` is the form's value 48 samples earlier. The compiler can then compute
the body in chunks of up to 48 samples, vectorised across time, where `fb`
forces one sample at a time. Here the two combs give the same impulse
response bit for bit, since 47/48000 × 48000 is exactly 47:

```lisp
(mismatch (measure:response-impulse-response *comb*)
          (measure:response-impulse-response (measure:measure-response '(my-comb-48 :g 1/2))))
=> NIL
```

`(local-feedback (y :block) ...)` delays by the block size instead and
runs in whole blocks, but its output then depends on the block size, and
the contract tests' block-size check skips it. Both combs pass the contract
tests:

```lisp
(measure:define-contract-tests :ugens (my-comb my-comb-48))
=> 2
(mapcar (lambda (test) (parachute:status (parachute:test test :report 'parachute:quiet)))
        '(contract/my-comb contract/my-comb-48))
=> (:PASSED :PASSED)
```

## A diode clipper: `solve-newton`

The clipping stage of a distortion pedal can be as small as a resistor and two
diodes. The signal, u volts, goes through the resistor r to the output, v volts,
and from there the two diodes, one facing each way, lead to ground. At a low
voltage a diode lets almost no current through; above about half a volt it lets
through so much that v hardly rises any further. The current that arrives through
the resistor, (u − v)/r, is the current that the diodes take, which is
Is (e^(v/vt) − e^(−v/vt)). Is and vt are numbers that describe the diode, a tiny
current and a small voltage. Written as an equation:

    v − u + r Is (e^(v/vt) − e^(−v/vt)) = 0

v is both inside and outside the exponentials, so this can't be turned into a
formula for v. `solve-newton` finds v instead, at every sample, by Newton's
method. You give it the left side of the equation as a function of v, and a value
to start from. It takes the slope of the function there, moves v to where a
straight line with that slope would reach 0, and does the same again from the new
v. The compiler works out the slope. The solver stops after a step smaller than
1e-9, or after 8 steps; the options `:tolerance` and `:max-iterations` change
that.

```lisp
(defugen my-clipper (in (drive :range (1/10 100) :default 10))
  :description "IN times DRIVE volts, clipped by a resistor and two diodes."
  (let* ((u (* drive in))
         (vt 0.04568d0)
         (k (* 2200 2.52d-9))           ; r times Is
         (q (/ (abs u) (* 2 k)))
         (start (* (select (< u 0) -1 1)
                   (min (abs u) (* vt (log (+ q (sqrt (+ (* q q) 1)))))))))
    (solve-newton (lambda (v)
                    (+ (- v u) (* k (- (exp (/ v vt)) (exp (- (/ v vt)))))))
                  start)))
=> MY-CLIPPER
```

Here r is 2200 ohms, Is 2.52e-9 amperes and vt 0.04568 volts.

`start` is the smaller of two estimates of v, with the sign of u. The first is u
itself, which is nearly right for a quiet signal, when the diodes take almost
nothing. The second is what v would be if the current were u/r rather than
(u − v)/r, which is nearly right for a loud one. It is vt asinh(u / (2 r Is)); the
synth language has no asinh, so it is written with `log` and `sqrt`. Both lie
beyond the answer, never short of it, and from that side every step comes closer
without passing it. For 60,000 voltages from 0.0001 to 100, 6 steps were always
enough.

Starting from 0 looks simpler, but at 10 V it fails:

```lisp
(defugen my-clipper-from-0 (u)
  :description "MY-CLIPPER's equation for U volts, solved from 0."
  (let* ((vt 0.04568d0)
         (k (* 2200 2.52d-9)))
    (solve-newton (lambda (v)
                    (+ (- v u) (* k (- (exp (/ v vt)) (exp (- (/ v vt)))))))
                  0)))
=> MY-CLIPPER-FROM-0
(defun volts (spec u)
  "The output of SPEC for an input of U, to two decimals."
  (format nil "~,2F" (aref (measure:ugen-output spec 1 :inputs (list (measure:dc 1 u))) 0)))
=> VOLTS
(list (volts '(my-clipper-from-0) 10) (volts '(my-clipper :drive 1) 10))
=> ("9.68" "0.65")
```

At 0 the diodes take almost nothing, so the first step goes nearly all the way to
10 V. There the exponential is so steep that each further step takes off only
about vt, 0.05 V. It would need 211 steps, and after 8 it has reached 9.68 V.
Nothing warns you: `solve-newton` gives the last v, whether that is the answer or
not. To check a start, raise `:max-iterations` to 64, its highest value, and see
whether the output changes.

The clipper can't get stuck, as the ugen in the next section can. It works out its
start afresh from each sample's input and keeps nothing from the sample before, so
one bad sample can't spoil the next.

The reference takes the same steps in Lisp. It has to write out the slope that the
compiler finds, in the compiler's order: the slope of e^(v/vt) is e^(v/vt) times
1/vt, which can differ in the last bit from e^(v/vt) divided by vt.

```lisp
(defun clip-in-lisp (u)
  "The output of MY-CLIPPER for U volts."
  (let* ((vt 0.04568d0)
         (k (* 2200 2.52d-9))
         (q (/ (abs u) (* 2 k)))
         (v (* (if (< u 0) -1 1)
               (min (abs u) (* vt (log (+ q (sqrt (+ (* q q) 1)))))))))
    (loop repeat 8
          do (let* ((up (exp (/ v vt)))
                    (down (exp (- (/ v vt))))
                    (f (+ (- v u) (* k (- up down))))
                    (slope (+ 1 (* k (+ (* up (/ 1 vt)) (* down (/ 1 vt))))))
                    (step (/ f slope)))
               (decf v step)
               (when (< (abs step) 1d-9)
                 (return))))
    v))
=> CLIP-IN-LISP
```

`solve-newton` has one more rule: it stops before a step that would make v infinite
or NaN. That doesn't happen at the voltages of the reference check, so the function
leaves it out. Now define the ugen again, with the reference, and test it:

```lisp
(defugen my-clipper (in (drive :range (1/10 100) :default 10))
  :description "IN times DRIVE volts, clipped by a resistor and two diodes."
  :reference (lambda (sample-rate)
               (declare (ignore sample-rate))
               (lambda (inputs)
                 (clip-in-lisp (* (second inputs) (first inputs)))))
  (let* ((u (* drive in))
         (vt 0.04568d0)
         (k (* 2200 2.52d-9))           ; r times Is
         (q (/ (abs u) (* 2 k)))
         (start (* (select (< u 0) -1 1)
                   (min (abs u) (* vt (log (+ q (sqrt (+ (* q q) 1)))))))))
    (solve-newton (lambda (v)
                    (+ (- v u) (* k (- (exp (/ v vt)) (exp (- (/ v vt)))))))
                  start)))
=> MY-CLIPPER
(measure:define-contract-tests :ugens (my-clipper))
=> 1
(parachute:status (parachute:test 'contract/my-clipper :report 'parachute:quiet))
=> :PASSED
```

Now measure what the clipper adds to a sine. It has no state, so there is no
start-up to skip:

```lisp
(defun clipped-sine (drive)
  (measure:ugen-output `(my-clipper :drive ,drive) 8192 :inputs (list (sine 8192 1234.5d0))))
=> CLIPPED-SINE
(< (measure:thd (clipped-sine 1/10) 48000 1234.5d0)
   (measure:thd (clipped-sine 10) 48000 1234.5d0))
=> T
(< (measure:sweep-alias-energy '(my-clipper :drive 1/10) :input :in)
   (measure:sweep-alias-energy '(my-clipper :drive 10) :input :in))
=> T
```

On an Apple M-series Mac the sine's THD is about −84 dB at 0.1 V, −15 dB at 1 V
and −9 dB at 10 V: `drive` takes it from clean to a wave with flat tops. The sweep
reads about −97, −27 and −17 dB at the same voltages, so driven hard the clipper
aliases a lot. Oversampling is again the usual cure.

The solver isn't cheap. On the same Mac the clipper costs about 120 ns per sample
of noise, some twenty times as much as `my-lowpass`.

## An equation solver that holds its last answer

Not every equation has a start as easy to work out as the clipper's. The last
sample's answer, kept in a state variable, is often a good one, as long as the
signal changes little from one sample to the next. This ugen starts from it to
find the x for which e^(p·x) = y, which is log(y)/p:

```lisp
(defugen held-log (y p)
  :description "log(Y) / P, by Newton's method from the last answer."
  (state (last 0))
  (setf last (solve-newton (lambda (x) (- (exp (* p x)) y)) last))
  last)
=> HELD-LOG
```

Run it on y = 3, with p = 1 except for ten samples of p = 1/1000. The
answer is log(3), 1.10, before and after them, and 1098.61 during them:

```lisp
(defun held-log-run (spec)
  "The output of SPEC at samples 99, 109 and 4799; P is 1/1000 from 100 to 109."
  (let ((p (measure:dc 4800 1)))
    (fill p 1d-3 :start 100 :end 110)
    (let ((out (measure:ugen-output spec 4800 :inputs (list (measure:dc 4800 3) p))))
      (mapcar (lambda (n) (format nil "~,2F" (aref out n))) '(99 109 4799)))))
=> HELD-LOG-RUN
(held-log-run '(held-log))
=> ("1.10" "1098.61" "1098.61")
```

It never comes back. With p = 1 again, the next sample starts from 1098.61,
where `exp` overflows. The step isn't a number, so `solve-newton` keeps x as
it was, and every later sample starts from the same place. A start held in
state, with `exp` in the equation, can stick like this at a finite, wrong
value for good, and nothing in the output marks it as wrong. It takes only
a few samples at which the derivative is close to 0 (for a vector, at which
its matrix is close to singular), because one step can then be huge.

So clamp a held start:

```lisp
(defugen held-log-clamped (y p)
  :description "HELD-LOG, starting from no further than 10 from 0."
  (state (last 0))
  (setf last (solve-newton (lambda (x) (- (exp (* p x)) y)) (max -10 (min 10 last))))
  last)
=> HELD-LOG-CLAMPED
(held-log-run '(held-log-clamped))
=> ("1.10" "1098.61" "1.10")
```

The clamp limits the start, not the answer, which still reaches 1098.61.
Choose limits a little wider than the answers you usually expect, and small
enough that `exp` can't overflow there: e^x does so above about 709. A
clamped start can still stick where the slope at the clamp is almost 0, so
put the clamp where f still has a clear slope.

## Noise and seeds

A comb rings when something excites it. Noise contains every frequency, so
a noise-excited comb is heard at its peaks. A ugen can call the random
ugens (`white-noise`, `rand-uniform`, `rand-bipolar`, `irand`, `dust`,
`lf-noise0` and `lf-noise1`) like any other:

```lisp
(defugen my-noise-comb ((time :range (1/2000 1/20) :default 47/48000 :units "s")
                        (g :range (0 99/100) :default 9/10))
  :description "White noise through MY-COMB, scaled by 1 - G."
  (* (- 1 g) (my-comb (white-noise) time g)))
=> MY-NOISE-COMB
```

The comb's peaks are 1/(1 − g) high, so the factor 1 − g keeps the output
between −1 and 1.

The noise isn't different on each run. Every node has a seed, an unsigned
64-bit integer, and its random ugens produce the same numbers whenever the
seed is the same. In the harness the seed is `:seed`, 0 unless you give
one:

```lisp
(defun noise-comb-run (seed)
  (measure:ugen-output '(my-noise-comb) 4800 :seed seed))
=> NOISE-COMB-RUN
(equalp (noise-comb-run 1) (noise-comb-run 1))
=> T
(equalp (noise-comb-run 1) (noise-comb-run 2))
=> NIL
```

Each random call in a synth has a stream of its own: the first draws from
the node's seed, the second from the seed plus 1, and so on. Two calls of
`(white-noise)` are therefore two different noises, though two calls of
`(saw 110)` would be one saw. To use one noise twice, bind it with `let`:

```lisp
(defsynth two-noises () (out 0 (list (white-noise) (white-noise))))
=> TWO-NOISES
(defsynth one-noise () (out 0 (let ((n (white-noise))) (list n n))))
=> ONE-NOISE
(apply #'equalp (measure:run-synthdef 'two-noises :frames 64))
=> NIL
(apply #'equalp (measure:run-synthdef 'one-noise :frames 64))
=> T
```

A multichannel call counts as one call per channel, so `(my-noise-comb
(list 1/100 1/50))` has a different noise on each side. A `loop` with a
constant count makes one call per iteration. In a loop whose count is only
known at run time a random ugen is a compile error, because the iterations
would share one stream: draw the number outside the loop.

`measure:white-noise` is the same generator in Lisp. Call k of a synth is
`(measure:white-noise n :seed (+ seed k))` bit for bit, which gives a test
something exact to compare with:

```lisp
(equalp (second (measure:run-synthdef 'two-noises :frames 64 :seed 5))
        (measure:white-noise 64 :seed 6))
=> T
```

The contract tests run a random ugen with a fixed seed, so its results
repeat. They skip one comparison, a channel of a wide call against a
one-channel run, because those are different streams:

```lisp
(measure:define-contract-tests :ugens (my-noise-comb))
=> 1
(parachute:status (parachute:test 'contract/my-noise-comb :report 'parachute:quiet))
=> :PASSED
```

In the engine, a node's seed comes from the global seed and the node's ID,
so a score renders to the same samples every time. The global seed is 0
until you set it with `(boot :seed 42)` or `set-random-seed`, which
applies to nodes whose `play` the engine receives after it; one already
scheduled for a later time keeps the seed it was given. `play` takes a
`:seed` for one node, whatever the global seed is:

```lisp no-run
(set-random-seed 43)
(server-seed)
(play 'two-noises :seed 7)
```

## A string, and a check that it is stable

Some models only work at some sample rates. This string is cut into 20
segments of `dx` metres, and each sample moves every point by what its
neighbours did in the sample before:

```lisp
(defugen my-string (in (c :default 340) (dx :default 1/100))
  :description "A string fixed at both ends, 20 segments of DX m, its waves at C m/s."
  (state (u #(0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0))
         (old #(0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0)))
  (load-check (< (* c (/ 1 (sample-rate))) dx)
              "dx ~A is below the minimum ~A" dx (/ c (sample-rate)))
  (let* ((k (/ c (* dx (sample-rate))))
         (k2 (* k k)))
    ;; The next sample of each point, in OLD.
    (loop for i from 1 to 19
          do (setf (aref old i)
                   (- (+ (* 2 (- 1 k2) (aref u i))
                         (* k2 (+ (aref u (- i 1)) (aref u (+ i 1)))))
                      (aref old i))))
    (setf (aref old 4) (+ (aref old 4) in))
    ;; Swap: U is the newer again.
    (loop for i from 1 to 19
          do (let ((new (aref old i)))
               (setf (aref old i) (aref u i))
               (setf (aref u i) new)))
    (aref u 13)))
=> MY-STRING
```

In one sample a wave must cross less than one segment. If it crosses more,
the output grows until it overflows.

`load-check` states that limit. It runs once, when a synth that uses the ugen is
loaded, and nothing of it is left in the code that makes the sound. When the
test is false (0, or NaN) the load is refused, with your message: each `~A` is
replaced by the next argument, and `~~` gives a tilde.

This synth plucks the string with a 1 at its first sample. At 48 kHz a wave
crosses 7 mm in a sample, and the string rings:

```lisp
(defsynth plucked-string ()
  (out 0 (my-string (< (node-elapsed :samples) 1))))
=> PLUCKED-STRING
(< 0 (reduce #'max (first (measure:run-synthdef 'plucked-string :frames 4800))) 10)
=> T
```

At 22.05 kHz it would cross 15 mm, so the harness doesn't open it:

```lisp
(handler-case (measure:run-synthdef 'plucked-string :frames 4800 :sample-rate 22050)
  (measure:harness-error (c)
    (and (search "dx 0.01 is below the minimum 0.0154195" (princ-to-string c)) t)))
=> T
```

In the engine, `play` signals `stability-check-failed`, which holds the
message and the sample rate. No node starts. If you redefine a synth while it
plays and the new version fails its check, the old version goes on playing.

A check can use only what is known when the synth is loaded: numbers,
`(sample-rate)` and values computed from them. A ugen's check may read its
inputs, and then every call must give those inputs such values. A parameter is
a compile error:

```lisp
(handler-case (defsynth loose-string ((dx 1/100))
                (out 0 (my-string (< (node-elapsed :samples) 1) :dx dx)))
  (synth-compile-error (c)
    (and (search "Input DX of MY-STRING" (synth-compile-error-message c)) t)))
=> T
```

The contract tests drive a ugen's inputs with parameters and signals, so they
can't run one whose check reads an ordinary input. Nor can `measure:ugen-output`
and the measurements, which drive it in the same way, even when you give that
input a number. Make such an input literal, as
`(dx :one-of (1/100 1/50) :default 1/100)`, and they all can.

## Keep your ugens in a system of your own

Put your ugens in an ASDF system that depends on `nami-engine`, and their
tests in a second system that depends on `nami-engine/measure`:

```lisp no-run
(defsystem "my-ugens"
  :depends-on ("nami-engine")
  :components ((:file "package") (:file "ugens")))

(defsystem "my-ugens/tests"
  :depends-on ("my-ugens" "nami-engine/measure" "parachute")
  :components ((:file "tests"))
  :perform (test-op (o c) (uiop:symbol-call :parachute :test :my-ugens/tests)))
```

`tests.lisp` defines the package `my-ugens/tests`, whose tests the
`test-op` runs. It holds `(define-contract-tests :ugens (my-lowpass
my-cascade ...))`, listing your own ugens (`:all` would include every
built-in one), and your `deftest-ugen` tests. It must load after
`ugens.lisp`, since `define-contract-tests` looks the ugens up when it is
compiled; the dependency on `my-ugens` sees to that. ASDF has to find
`nami-engine`, for example by adding the repository's `lisp/` directory to
its source registry, and the tests need the harness that `make` builds.

How third-party ugen sets are packaged and versioned, especially ones with
native code, is still an open question in the spec ("Ugen library
packaging", under Risks), so treat this layout as a convention for now.

## Hear it

Everything so far ran offline. To hear the two synths, boot the engine
with its default driver, which plays through your default audio device
(check your volume), as in [the getting-started
tutorial](engine-getting-started.md):

```lisp no-run
(boot)
```

Play `lowpass-voice` with its cutoff low, then sweep the cutoff from 200 Hz
up to 6400 Hz over four seconds, one `set-param` every tenth of a second,
each scheduled at its own time:

```lisp no-run
(defparameter *lowpass* (play 'lowpass-voice :args '(:cutoff 200)))
(let ((start (+ (now) 1/2)))
  (loop for i from 0 to 40
        do (set-param *lowpass* :cutoff (* 200 (expt 2d0 (/ i 8))) :at (+ start (/ i 10)))))
```

The saw brightens as the cutoff rises, but even at 200 Hz it never sounds
fully dark: one pole takes away only 6 dB per octave, so its upper
harmonics are quieter, not gone. Stop it:

```lisp no-run
(free *lowpass*)
```

Then play `comb-voice` and sweep `time` from 1 ms to 20 ms, inside its
50 ms range:

```lisp no-run
(defparameter *comb-node* (play 'comb-voice :args '(:time 1/1000 :g 7/10)))
(let ((start (+ (now) 1/2)))
  (loop for i from 0 to 40
        do (set-param *comb-node* :time (* 1/1000 (expt 20d0 (/ i 40))) :at (+ start (/ i 10)))))
```

The comb adds a pitch of its own, at the rate its loop repeats, 1/(time +
one sample): about 980 Hz at the start, falling to about 50 Hz, over the
saw's steady 110 Hz. When that pitch meets one of the saw's harmonics, the
harmonic rings out. A higher `:g` makes the resonance sharper and louder:
the peaks are 1/(1 − g). Then stop the comb and the engine:

```lisp no-run
(free *comb-node*)
(quit)
```

## Where to go next

- [`docs/reference/nami-engine.md`](../reference/nami-engine.md):
  `defugen`'s options in full (`:latency`, `:max-output`,
  `:min-block-size`, `:output-range`, `:version`), the synth language
  under `defsynth` (multichannel expansion, numeric types, arrays, the
  delay lines), and `defparam-type`.
- [`docs/reference/nami-engine-measure.md`](../reference/nami-engine-measure.md):
  the test signals, `group-delay-at`, `thd+n`, `snr`, `measure-cost`,
  `simd-gain` and `assert-db`.
- [`docs/spec.md`](../spec.md), "The language" and "Testing and measuring
  ugens": the rules these checks come from.
