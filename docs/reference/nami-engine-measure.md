# nami-engine/measure

Measurement tools for Nami: the offline synthdef harness
(harness/harness.odin) and, built on it, test signals and measurements.

## Functions

### alias-energy

`(signal sr f0)`

The energy of SIGNAL that is neither DC nor harmonic of F0, in dB relative
to SIGNAL's total energy without its DC offset (the energy of SIGNAL less its
mean), so an offset does not change the reading.

Method: FIT-HARMONIC-MODEL with every harmonic k f0 below Nyquist, a
least-squares harmonic fit in the style of IEEE 1057's four-parameter sine
fit over the whole signal (harmonics within one bin, sr/N, of Nyquist are
left out, so energy there counts as alias energy), with f0 refined (from the parabolic-interpolated
FFT peak, then by a linearised frequency term until it converges). The fitted
DC and harmonics are subtracted; the residual's energy over that total is the
result. So an oscillator slightly off F0 is not counted as aliasing; anything
between harmonics is. Fewer than 4 periods of F0, a fit that does not
converge, or a fitted f0 more than 3 bins from F0 signals MEASUREMENT-ERROR; so
does a SIGNAL that is silent or nothing but an offset. With an offset about 1e6
times the rest of SIGNAL the fit does not converge.

Returns (values dB info), info a plist :F0 (the fitted frequency in Hz)
:HARMONICS :ITERATIONS :SAMPLES. For a fundamental that sweeps, see
SWEEP-ALIAS-ENERGY.

Examples:

```lisp
(let ((x (map 'vector #'+ (bin-sine 4096 64) (bin-sine 4096 100 :amp 1/1000))))
  (format nil "~,2F" (alias-energy x 48000 750)))
=> "-60.00"
```

### assert-db

`(actual expected &key (tolerance 0.1d0) at-most at-least)`

Checks a level in dB: ACTUAL within TOLERANCE of EXPECTED, or with
AT-MOST, ACTUAL <= EXPECTED, or with AT-LEAST, ACTUAL >= EXPECTED. Inside a
Parachute test it records a result like PARACHUTE:TRUE and returns its value;
elsewhere it returns T or signals MEASUREMENT-ERROR. (The examples bind
Parachute's context to NIL, as outside a test.)

Examples:

```lisp
(let ((parachute:*context* nil))
  (assert-db -60.05d0 -60))
=> T
(let ((parachute:*context* nil))
  (handler-case (assert-db -50 -60 :at-most t)
    (measurement-error (c) (measurement-error-message c))))
=> "assert-db failed: -50 dB, expected at most -60 dB."
```

### bin-sine

`(n bin &key (fft-size n) (amp 1.0d0) (phase 0.0d0))`

AMP * sin(2 pi BIN i / FFT-SIZE + PHASE): exactly on bin BIN of an FFT-SIZE
transform. The angle is reduced mod 2 pi in exact integer arithmetic first.
Returns N samples.

Examples:

```lisp
(bin-sine 4 1)
=> #(0.0d0 1.0d0 1.2246467991473532d-16 -1.0d0)
```

### burst

`(n &key (at 0) (length 64) (freq 1000.0d0) (sr 48000))`

Returns N samples holding a Hann-windowed sine burst of FREQ Hz (at sample
rate SR) and LENGTH samples starting at AT; zeros elsewhere.

Examples:

```lisp
(position-if #'plusp (burst 16 :at 4 :length 8))
=> 5
```

### characteristic-frequency

`(ugen-spec kind &key (sample-rate *sample-rate*))`

UGEN-SPEC's characteristic frequency in Hz. KIND :FUNDAMENTAL is the
parabolic-interpolated peak (in dB, Blackman-Harris window, above DC's main
lobe) of 65536 samples of its output; :CUTOFF the -3.01 dB point of its
response relative to the passband (DC for lowpass, Nyquist for highpass);
:CENTER the frequency of maximum magnitude, parabolic-interpolated.

Examples:

```lisp
(format nil "~,1F" (characteristic-frequency '(lpf :freq 1000 :q 0.707) :cutoff))
=> "999.8"
(round (characteristic-frequency '(sin-osc :freq 1000) :fundamental))
=> 1000
(round (characteristic-frequency '(bpf :freq 1000 :q 2) :center))
=> 1000
```

### click

`(n &key (at 0))`

Returns N samples holding a DC-free click: +1 at AT, -1 at AT+1.

Examples:

```lisp
(click 4 :at 1)
=> #(0.0d0 1.0d0 -1.0d0 0.0d0)
```

### close-synthdef-library

`(lib)`

Closes LIB and returns NIL. Safe to call more than once; LIB cannot be
run after.

Examples:

```lisp
(nami:defsynth doc-tone ((freq 440) (amp 1/4)) (out 0 (* amp (sin-osc freq))))
(let ((lib (open-synthdef-library (nami:build-synthdef 'doc-tone :block-size 64)
                                  :block-size 64)))
  (list (close-synthdef-library lib) (close-synthdef-library lib)))
=> (NIL NIL)
```

### cost-ns-per-sample

`(ugen-spec &key (sample-rate *sample-rate*) (frames 1048576) (repeat 5))`

The wall time of UGEN-SPEC's test wrapper per sample, in nanoseconds: the
best of REPEAT runs of FRAMES frames (white noise on audio inputs), timed by
ah_now_ns around ah_run alone. Returns (values ns info), info a plist
:FRAMES :REPEAT :TIMES-NS.

Examples:

```lisp
(plusp (cost-ns-per-sample '(onepole :freq 1000) :frames 4096 :repeat 1))
=> T
```

### dc

`(n value)`

Returns N samples of the constant VALUE (a real, as a double-float).

Examples:

```lisp
(dc 3 1/2)
=> #(0.5d0 0.5d0 0.5d0)
```

### dc-offset

`(signal)`

Returns the mean of SIGNAL, a double-float. Signals MEASUREMENT-ERROR for an
empty signal.

Examples:

```lisp
(dc-offset #(1d0 2d0 3d0))
=> 2.0d0
```

### denormal-cost

`(spec &key (ftz t) (frames 480000) (repeat 3))`

The cost of SPEC (MEASURE-COST, FRAMES frames, flush-to-zero when FTZ) on
normal input, white noise, and on decaying input (DECAYING-INPUT: silence,
a DENORMAL-TAIL starting at the first counted block, then silence) on every
audio input, each measured REPEAT times, alternating, and the fastest run
kept. Returns a plist: :NORMAL and :DECAYING, each a MEASURE-COST plist, and
:RATIO, decaying ns per sample divided by normal ns per sample: subnormal
arithmetic slows some CPUs (x86 without FTZ and DAZ) many times over; with
FTZ (the engine's mode) the ratio should be about 1. Compare
:MAX-NS-PER-BLOCK for spikes.

Examples:

```lisp
(loop for (key) on (denormal-cost '(lpf :freq 1000) :frames 192000 :repeat 1) by #'cddr
      collect key)
=> (:NORMAL :DECAYING :RATIO)
```

### denormal-tail

`(n)`

An exponential decay from 1 whose last sample is about 1e-315, so it
crosses the subnormal range (below 2.2e-308) before the end. Returns N
samples.

Examples:

```lisp
(let ((x (denormal-tail 1000)))
  (list (aref x 0) (< 0 (aref x 999) least-positive-normalized-double-float)))
=> (1.0d0 T)
```

### exp-sweep

`(n f0 f1 sr &key (fade 0))`

Farina's exponential sweep, sin(K (exp(t/L) - 1)), from F0 to F1 Hz over N
samples. FADE (samples, default 0: none) applies a half-Hann fade-in and
fade-out of that length, which tames the ripple of the abrupt ends.
Returns N samples at sample rate SR.

Examples:

```lisp
(length (exp-sweep 4800 20 20000 48000 :fade 64))
=> 4800
```

### exp-sweep-inverse

`(n f0 f1 sr)`

The inverse filter of `exp-sweep`: the sweep reversed in time with an
amplitude envelope exp((t - T)/L), t measured along the original sweep: it
starts at 1 (the sweep's highest frequency) and falls 6 dB per octave of time,
which flattens the sweep's 1/sqrt(f) spectrum. Convolving the two gives a
band-limited impulse at lag N-1. Returns N samples.

Examples:

```lisp
(length (exp-sweep-inverse 4800 20 20000 48000))
=> 4800
```

### fft-real

`(vector &optional re im)`

The unnormalised forward FFT of the real VECTOR (length n a power of two,
2 to 2^24), by the engine's own FFT: (values re im), each a
(simple-array double-float (n/2+1)). VECTOR may hold any reals, which are
converted to double-float.

RE and IM, given together, are the arrays to write the result to and return,
two different (simple-array double-float (n/2+1)), so that many frames can be
transformed without new arrays; without them the arrays are new. Any other type
or length signals HARNESS-ERROR. A VECTOR that is not itself a (simple-array
double-float (*)) is still converted to a new one. IFFT-REAL is the inverse.

Examples:

```lisp
(fft-real (coerce '(1d0 0d0 0d0 0d0) '(simple-array double-float (*))))
=> #(1.0d0 1.0d0 1.0d0)
(fft-real #(1 0 0 0))
=> #(1.0d0 1.0d0 1.0d0)
(nth-value 1 (fft-real (bin-sine 4 1)))
=> #(0.0d0 -2.0d0 0.0d0)
(let ((re (make-array 3 :element-type 'double-float))
      (im (make-array 3 :element-type 'double-float)))
  (fft-real #(1 0 0 0) re im)
  re)
=> #(1.0d0 1.0d0 1.0d0)
```

### free-synthdef-instance

`(inst)`

Frees INST and returns NIL. Safe to call more than once.

Examples:

```lisp
(nami:defsynth doc-tone ((freq 440) (amp 1/4)) (out 0 (* amp (sin-osc freq))))
(let ((lib (open-synthdef-library (nami:build-synthdef 'doc-tone :block-size 64)
                                  :block-size 64)))
  (unwind-protect (let ((inst (new-synthdef-instance lib)))
                    (list (free-synthdef-instance inst) (free-synthdef-instance inst)))
    (close-synthdef-library lib)))
=> (NIL NIL)
```

### ftz-enabled-p

`nil`

True if the calling thread flushes subnormal numbers to zero now (from the
harness). SBCL itself does not: RUN-SYNTHDEF sets the mode only inside its
harness calls.

Examples:

```lisp
(ftz-enabled-p)
=> NIL
```

### group-delay-at

`(r hz)`

The group delay of response R at HZ in samples: -dphi/domega by central
difference of the unwrapped phase, interpolated linearly between bins. At DC
and Nyquist the phase's symmetry makes the central difference one-sided.
HZ outside 0 to Nyquist signals MEASUREMENT-ERROR.

Examples:

```lisp
(format nil "~,2F" (group-delay-at (measure-response '(lpf :freq 1000 :q 0.707) :n 8192) 100))
=> "10.90"
```

### harness-error

`(control &rest args)`

Signals a HARNESS-ERROR whose message is CONTROL formatted with ARGS.

Examples:

```lisp
(handler-case (harness-error "~D frames" 3)
  (harness-error (c) (princ-to-string c)))
=> "3 frames"
```

### ifft-real

`(re im &optional x)`

The inverse of FFT-REAL, scaled by 1/n, by the engine's own FFT: the n real
samples, a (simple-array double-float (n)), whose spectrum is RE + j IM. RE and
IM hold bins 0 to n/2, so each has length n/2+1, where n is a power of two, 2 to
2^24. They may hold any reals, which are converted to double-float, and are not
changed. What IM holds at bins 0 and n/2 is ignored, as a real signal's spectrum
is real there.

X, when given, is the array to write the samples to and return, a (simple-array
double-float (n)), so that many frames can be transformed without new arrays;
without it the array is new. Any other type or length signals HARNESS-ERROR. An
RE or IM that is not itself a (simple-array double-float (*)) is still converted
to a new one.

Examples:

```lisp
(ifft-real #(1 1 1) #(0 0 0))
=> #(1.0d0 0.0d0 0.0d0 0.0d0)
(ifft-real #(4 0 0) #(0 0 0))
=> #(1.0d0 1.0d0 1.0d0 1.0d0)
(let ((x (make-array 4 :element-type 'double-float)))
  (ifft-real #(0 0 4) #(0 0 0) x)
  x)
=> #(1.0d0 -1.0d0 1.0d0 -1.0d0)
```

### impulse

`(n &key (at 0) (amp 1.0d0))`

Returns N zeros with AMP at sample AT (none when AT is outside the signal).

Examples:

```lisp
(impulse 4 :at 1)
=> #(0.0d0 1.0d0 0.0d0 0.0d0)
```

### impulse-response

`(ugen-spec &key (sample-rate *sample-rate*) (n 65536))`

The first N samples of UGEN-SPEC's output with a unit impulse at sample 0
on its first audio input (any others silent). UGEN-SPEC is (ugen-name .
param-plist), e.g. (lpf :freq 1000 :q 0.707). Returns a
(simple-array double-float (N)).

Examples:

```lisp
(length (impulse-response '(onepole :freq 1000) :n 64))
=> 64
(measured-latency (impulse-response '(onepole :freq 1000) :n 64) (impulse 64))
=> 0
```

### intermodulation

`(signal sr f1 f2 &key (order 3))`

The intermodulation of the tones F1 and F2 in SIGNAL (sample rate SR), in dB:
the power at the products |m F1 + n F2| and |m F1 - n F2|, m and n at least 1 and
m + n at most ORDER, relative to the power at F1 and F2. SIGNAL is what a ugen
makes of the sum of two sines (UGEN-OUTPUT's :INPUTS), without its start-up. A
linear ugen makes no products.

A frequency counts once, however many m and n give it. Left out are products at
0 Hz, those that fall on F1, F2 or a harmonic of either, where they cannot be
told from harmonic distortion (THD), and those at Nyquist or above: what folds
back from there is aliasing, which ALIAS-ENERGY measures. So choose tones of
which neither is a simple multiple of the other or of their difference.

Method: least squares on the whole of SIGNAL, of DC, F1, F2, all their harmonics
up to one bin (SR / samples) below Nyquist, and the products, all in one fit, so
that the tones do not leak into the products. Tones on no bin are measured as
exactly as any. F1 and F2 are taken as given, not refined: a sine of 1000.01 Hz
measured as one of 1000 Hz leaves a residue near it that reads as products.

Returns (values dB info), info a plist :PRODUCTS, a list of (m n Hz dB) with n
below 0 for a difference and dB relative to F1 and F2 as well; :RESIDUAL, the
power that the fit leaves, in the same dB; and :SAMPLES. A reading far below
:RESIDUAL may come from noise, a mistuned tone or products above ORDER.

Signals MEASUREMENT-ERROR when F1 or F2 is not between 0 and Nyquist, or both
are the same; when no product is left; when SIGNAL is shorter than a period of
either; when a product, F1 or F2 is less than one bin from another of the
frequencies or Nyquist, so that SIGNAL is too short to separate them (the error
names both, and the length they need); when F1 or F2 is not in SIGNAL, its power
being 10 dB or more below what the fit leaves; and for a SIGNAL that is not
finite.

Examples:

```lisp
(let ((x (multitone 48000 '(1013 1187))))   ; each of amplitude 1/2
  (format nil "~,2F" (intermodulation (map 'vector (lambda (v) (+ v (* 1/100 v v))) x)
                                     48000 1013 1187)))
=> "-46.02"
(let ((x (multitone 48000 '(1013 1187))))
  (mapcar (lambda (p) (subseq p 0 3))
          (getf (nth-value 1 (intermodulation x 48000 1013 1187 :order 2)) :products)))
=> ((1 -1 174.0d0) (1 1 2200.0d0))
(handler-case (intermodulation (multitone 48000 '(1000 2000)) 48000 1000 2000)
  (measurement-error (c) (subseq (princ-to-string c) 0 48)))
=> "intermodulation: there is no product to measure "
```

### library-load-block-size

`(lib)`

Returns the Load_Env.block_size LIB's synthdefs were loaded with, read
back from the harness.

Examples:

```lisp
(nami:defsynth doc-tone ((freq 440) (amp 1/4)) (out 0 (* amp (sin-osc freq))))
(let ((lib (open-synthdef-library (nami:build-synthdef 'doc-tone :block-size 64)
                                  :block-size 64)))
  (unwind-protect (library-load-block-size lib)
    (close-synthdef-library lib)))
=> 64
```

### linear-sweep

`(n f0 f1 sr)`

Returns a unit-amplitude sine sweeping linearly from F0 to F1 Hz over N
samples at sample rate SR.

Examples:

```lisp
(length (linear-sweep 480 100 1000 48000))
=> 480
```

### load-harness-library

`nil`

Loads the harness library from *HARNESS-LIBRARY-PATH* (once; again if the
path now names another file) and looks up its exports; returns its namestring.
Every function here calls it, so calling it directly is never required.
Signals HARNESS-ERROR when the library is missing (run `make harness`) or
lacks one of the harness's symbols.

Examples:

```lisp
(stringp (load-harness-library))
=> T
```

### magnitude-at

`(r hz)`

Returns the magnitude of response R at HZ, in dB, interpolated linearly in
dB between bins. HZ outside 0 to Nyquist signals MEASUREMENT-ERROR.

Examples:

```lisp
(let ((r (measure-response '(lpf :freq 1000 :q 0.707) :n 8192)))
  (list (format nil "~,2F" (magnitude-at r 1000))
        (format nil "~,2F" (magnitude-at r 0))))
=> ("-3.01" "0.00")
```

### measure-cost

`(spec &key (frames 480000) (block-size *block-size*) (sample-rate *sample-rate*) (simd t simd-p) (ftz t))`

The cost of running SPEC, block by block: SPEC is a ugen spec (its test
wrapper; see UGEN-SPEC) or the name of a synthdef (a symbol), built for
BLOCK-SIZE with :SIMD SIMD (a ugen spec's own :simd applies when SIMD is not
given; giving both, different, signals MEASUREMENT-ERROR), opened at
SAMPLE-RATE and run for FRAMES frames, white noise (seed 1 + channel) on
every audio input, the spec's parameters as start arguments, with
flush-to-zero when FTZ (RUN-SYNTHDEF's :FTZ), twice on fresh instances. The
first 16 blocks of each run are a warm-up and are not counted. The first run
times each block's `process` call (ah_run_timed, monotonic clock); from it
comes the group size: enough consecutive blocks to take
at least about 10 us on this machine (from the faster half of the blocks,
enlarged once if the groups' median falls short). The second run times whole
groups (ah_run_grouped: one clock read before and one after each group's
`process` calls). Returns a plist:
:NS-PER-SAMPLE, the median over groups of group time / group frames (per
frame: for a wrapper of several channels, all of them);
:NS-PER-BLOCK, that times BLOCK-SIZE;
:MAX-NS-PER-BLOCK, the slowest counted block of the first run, or, when that
is more, the slowest group's average per block, rounded up: some block took at
least so long, and it is never below :NS-PER-BLOCK;
:BLOCKS, the number of blocks counted (FRAMES / BLOCK-SIZE - 16);
:GROUPS, the number of groups timed (blocks after the last whole group are
not run in the grouped run); :GROUP-BLOCKS, blocks per group.
FRAMES must be a whole number of blocks giving at least 32 groups after the
warm-up (at least 48 blocks; for a synthdef taking T ns per block,
16 + 32 * ceiling(10000 / T) blocks), else MEASUREMENT-ERROR names the
frames needed. The default, 480000, gives 32 groups down to about 43 ns per
64-frame block.
A single call has no repeat: on macOS a slow spell of the machine can make
it read up to twice as slow, so compare costs by repeated runs (as
SIMD-GAIN and DENORMAL-COST do, best of 3 alternating) or by ratios.

Examples:

```lisp
(loop for (key) on (measure-cost '(onepole :freq 1000)) by #'cddr collect key)
=> (:NS-PER-SAMPLE :NS-PER-BLOCK :MAX-NS-PER-BLOCK :BLOCKS :GROUPS :GROUP-BLOCKS)
(handler-case (measure-cost '(onepole :freq 1000) :frames 1000)
  (measurement-error () :too-short))
=> :TOO-SHORT
```

### measure-response

`(ugen-spec &key (sample-rate *sample-rate*) (n 65536))`

The frequency response of UGEN-SPEC (see IMPULSE-RESPONSE) from its first
N samples, zero-padded to the next power of two. Returns a RESPONSE; query it
with MAGNITUDE-AT, PHASE-AT and GROUP-DELAY-AT. Signals MEASUREMENT-ERROR
for N below 2.

Examples:

```lisp
(format nil "~,2F" (magnitude-at (measure-response '(lpf :freq 1000 :q 0.707) :n 8192) 1000))
=> "-3.01"
```

### measured-latency

`(output input)`

The lag in samples (>= 0) at which OUTPUT best matches INPUT: the peak of
|cross-correlation|, by FFT. Returns (values lag info), info a plist
:FFT-SIZE :PADDED.

Examples:

```lisp
(measured-latency (impulse 16 :at 3) (impulse 16))
=> 3
```

### measurement-error

`(control &rest args)`

Signals a MEASUREMENT-ERROR whose message is CONTROL formatted with ARGS.

Examples:

```lisp
(handler-case (measurement-error "~D samples" 3)
  (measurement-error (c) (princ-to-string c)))
=> "3 samples"
```

### multitone

`(n bins &key (fft-size n) (amp 1.0d0))`

Returns N samples, the sum of a BIN-SINE per element of BINS, each of
amplitude AMP/(length BINS).

Examples:

```lisp
(multitone 4 '(1 2) :amp 2)
=> #(0.0d0 1.0000000000000002d0 1.2246467991473532d-16 -0.9999999999999999d0)
```

### new-synthdef-instance

`(lib &key (def (library-default-def lib)) (ftz t))`

A new instance of synthdef DEF of LIB (an index; default: the one
OPEN-SYNTHDEF-LIBRARY's :HASH chose, or the only one): zeroed state, then
`prepare`.
FTZ is RUN-SYNTHDEF's, for its later START- and RENDER-SYNTHDEF-INSTANCE.
Returns a SYNTHDEF-INSTANCE; free it with FREE-SYNTHDEF-INSTANCE.

Examples:

```lisp
(nami:defsynth doc-tone ((freq 440) (amp 1/4)) (out 0 (* amp (sin-osc freq))))
(let ((lib (open-synthdef-library (nami:build-synthdef 'doc-tone :block-size 64)
                                  :block-size 64)))
  (unwind-protect (let ((inst (new-synthdef-instance lib)))
                    (prog1 (state-equals-image-p inst)
                      (free-synthdef-instance inst)))
    (close-synthdef-library lib)))
=> T
```

### now-ns

`nil`

Returns CLOCK_MONOTONIC in nanoseconds, an integer, from the harness (for
timing runs).

Examples:

```lisp
(let ((a (now-ns))) (<= a (now-ns)))
=> T
```

### onset-sample

`(signal &key (threshold 1.0d-9))`

Returns the index of the first sample of SIGNAL with |x| > THRESHOLD, or
NIL.

Examples:

```lisp
(onset-sample (impulse 8 :at 5))
=> 5
(onset-sample (silence 4))
=> NIL
```

### open-synthdef-library

`(path &key (sample-rate 48000) block-size hash name)`

Opens the synthdef library at PATH in the harness: every synthdef's
shared data is built and `load` called at SAMPLE-RATE. BLOCK-SIZE, required,
is the block size the library was built for (BUILD-SYNTHDEF's :BLOCK-SIZE), a
power of two: `load` is given it in Load_Env.block_size, it is recorded, and
RUN-SYNTHDEF refuses any other. HASH, a synthdef's content hash
(BUILD-SYNTHDEF's second value), chooses the synthdef that runs when no :DEF
is given: a library built in a batch (BUILD-SYNTHDEFS) holds several, and
without HASH running it needs :DEF. Once the library is open, warns
(NAMI:DEFAULT-CLAMPED), for that synthdef or without HASH for each, of a declared
default that SAMPLE-RATE clamps, if the synthdef was built or hashed in this Lisp.
Synthdefs with the same body share a hash: NAME, a symbol, says which one is meant.
Without it, or with a name that has no synthdef under the hash (which is no error),
the hash alone tells: the warning names the one synthdef that was hashed as it, or,
when several were, names none and is only of defaults that all of them declare.
Returns a HARNESS-LIBRARY. Signals HARNESS-ERROR for a missing or invalid
BLOCK-SIZE or SAMPLE-RATE, a library the harness cannot open, one without a
synthdef of HASH, or one holding a synthdef, chosen or not, with a stability check
(LOAD-CHECK, see NAMI:DEFSYNTH) that fails at SAMPLE-RATE: the error then has that
synthdef's hash and the check's message.

Examples:

```lisp
(nami:defsynth doc-tone ((freq 440) (amp 1/4)) (out 0 (* amp (sin-osc freq))))
(let ((lib (open-synthdef-library (nami:build-synthdef 'doc-tone :block-size 64)
                                  :block-size 64)))
  (unwind-protect (library-sample-rate lib)
    (close-synthdef-library lib)))
=> 48000
(nami:defsynth doc-quiet () (out 0 1/8))
(destructuring-bind (tone (library hash))
    (nami:build-synthdefs '(doc-tone doc-quiet) :block-size 64)
  (declare (ignore tone))
  (let ((lib (open-synthdef-library library :block-size 64 :hash hash)))
    (unwind-protect (run-synthdef lib :frames 2)
      (close-synthdef-library lib))))
=> (#(0.125d0 0.125d0))
```

### param-ramp

`(param from to start end &key (steps 64))`

STEPS events moving PARAM from FROM (at START) to TO (at END), linearly in
value and position, as an event list for RUN-SYNTHDEF's :EVENTS.

Examples:

```lisp
(param-ramp :freq 100 400 0 30 :steps 4)
=> ((0 :FREQ 100.0d0) (10 :FREQ 200.0d0) (20 :FREQ 300.0d0) (30 :FREQ 400.0d0))
```

### param-step

`(param value at)`

Returns an event list for RUN-SYNTHDEF's :EVENTS with one event: PARAM
set to VALUE at sample AT.

Examples:

```lisp
(param-step :freq 880 100)
=> ((100 :FREQ 880))
```

### phase-at

`(r hz)`

Returns the unwrapped phase of response R at HZ, in radians, interpolated
linearly between bins. HZ outside 0 to Nyquist signals MEASUREMENT-ERROR.

Examples:

```lisp
(format nil "~,3F" (phase-at (measure-response '(lpf :freq 1000 :q 0.707) :n 8192) 1000))
=> "-1.571"
```

### pink-noise

`(n &key (seed 1))`

Paul Kellett's refined pink-noise filter applied to `white-noise`, scaled by
0.11 as in the published code. Returns N samples.

Examples:

```lisp
(pink-noise 2)
=> #(0.07353498273106943d0 0.05071233128734874d0)
```

### render-synthdef-instance

`(inst &key frames inputs events (block-size (library-block-size (synthdef-instance-lib inst))))`

Runs the started INST for FRAMES more frames, with INPUTS and EVENTS as
RUN-SYNTHDEF's (event positions from the start of this call); returns the
outputs and the wall time as RUN-SYNTHDEF does. Successive calls continue
where the last stopped.

Examples:

```lisp
(nami:defsynth doc-tone ((freq 440) (amp 1/4)) (out 0 (* amp (sin-osc freq))))
(let ((lib (open-synthdef-library (nami:build-synthdef 'doc-tone :block-size 64)
                                  :block-size 64)))
  (unwind-protect (with-synthdef-instance (inst lib)
                    (start-synthdef-instance inst :args '(:freq 12000))
                    (list (render-synthdef-instance inst :frames 2)
                          (render-synthdef-instance inst :frames 2)))
    (close-synthdef-library lib)))
=> ((#(0.0d0 0.25d0)) (#(3.061616997868383d-17 -0.25d0)))
```

### reset-synthdef-instance

`(inst)`

Test-only: runs `reset` on INST (restoring its initial state image; with
flush-to-zero, as `prepare`) and
returns it to its state after NEW-SYNTHDEF-INSTANCE, ready to be started
again. Returns INST.

Examples:

```lisp
(nami:defsynth doc-tone ((freq 440) (amp 1/4)) (out 0 (* amp (sin-osc freq))))
(let ((lib (open-synthdef-library (nami:build-synthdef 'doc-tone :block-size 64)
                                  :block-size 64)))
  (unwind-protect (with-synthdef-instance (inst lib)
                    (start-synthdef-instance inst)
                    (render-synthdef-instance inst :frames 8)
                    (reset-synthdef-instance inst)
                    (state-equals-image-p inst))
    (close-synthdef-library lib)))
=> T
```

### response-fft-size

`(instance)`

Returns the FFT size of the RESPONSE R: the impulse response's length
rounded up to a power of two.

Examples:

```lisp
(response-fft-size (measure-response '(lpf :freq 1000 :q 0.707) :n 6000))
=> 8192
```

### response-impulse-response

`(instance)`

Returns the measured impulse response of the RESPONSE R, a
(simple-array double-float (n)).

Examples:

```lisp
(length (response-impulse-response (measure-response '(lpf :freq 1000 :q 0.707) :n 8192)))
=> 8192
```

### response-info

`(instance)`

Returns the plist (:N n :FFT-SIZE size :PADDED padded :SAMPLE-RATE sr)
of the RESPONSE R.

Examples:

```lisp
(response-info (measure-response '(lpf :freq 1000 :q 0.707) :n 8192))
=> (:N 8192 :FFT-SIZE 8192 :PADDED NIL :SAMPLE-RATE 48000)
```

### response-magnitude-db

`(instance)`

Returns the magnitude of the RESPONSE R in dB, one double-float per bin
from DC to Nyquist (FFT-SIZE/2 + 1 of them).

Examples:

```lisp
(length (response-magnitude-db (measure-response '(lpf :freq 1000 :q 0.707) :n 8192)))
=> 4097
```

### response-phase

`(instance)`

Returns the unwrapped phase of the RESPONSE R in radians, one
double-float per bin from DC to Nyquist.

Examples:

```lisp
(aref (response-phase (measure-response '(lpf :freq 1000 :q 0.707) :n 8192)) 0)
=> 0.0d0
```

### response-sample-rate

`(instance)`

Returns the sample rate of the RESPONSE R, a double-float.

Examples:

```lisp
(response-sample-rate (measure-response '(lpf :freq 1000 :q 0.707) :n 8192))
=> 48000.0d0
```

### run-synthdef

`(lib &rest keys &key def frames inputs args events (start-offset 0) (block-size nil block-size-p) (ftz t) (seed 0) (sample-time 0) (simd t simd-p) (sample-rate *sample-rate* sample-rate-p))`

Runs synthdef DEF of LIB (an index; default: the one
OPEN-SYNTHDEF-LIBRARY's :HASH chose, or the only one) for FRAMES frames and returns its
outputs: a list of (simple-array double-float (FRAMES)), one per output
channel; the second value is the wall time of `ah_run` in nanoseconds (by
`ah_now_ns`). A new instance is made, prepared and started for each call.

LIB is a HARNESS-LIBRARY, or the name of a synthdef (a symbol): that one is
built with BUILD-SYNTHDEF's :SIMD SIMD (default T: SIMD code; NIL: every
channel scalar code) for BLOCK-SIZE (default *BLOCK-SIZE*, 64), opened at
SAMPLE-RATE (default *SAMPLE-RATE*, 48000), run and closed, so SIMD or scalar code is chosen per run.
With a library they are the library's: SIMD and SAMPLE-RATE are then
refused (HARNESS-ERROR), as they were chosen when it was built and opened.

INPUTS is a list of vectors, one per input channel, at least FRAMES long
(NIL: silence). ARGS is a plist of parameter names (keywords) and values,
passed to `start` (a single float as the double of its decimal, as PLAY
converts it: :q 0.707 gives 0.707d0; a vector for an array parameter, its
elements). EVENTS is a list of (position param value [frac]), VALUE as in
ARGS, position
in samples from the start of the run, below FRAMES (an event at or after
FRAMES signals HARNESS-ERROR), param a keyword, frac a real in [0, 1) (one that
rounds up to 1.0 as a single float is taken as the largest single below 1). START-OFFSET (a real;
its fractional part becomes the start frac) is when the instance starts: its
output is zero before. BLOCK-SIZE must be the one the library was built for;
any other signals HARNESS-ERROR before any foreign call.

SEED, an (unsigned-byte 64) (default 0; anything else is a TYPE-ERROR), is
the node's random seed, as PLAY's :SEED: random call K of the synthdef
draws the numbers of (WHITE-NOISE n :SEED (+ SEED K)).

SAMPLE-TIME, an integer from 0 to 2^62 (default 0; anything else is a
TYPE-ERROR), is the engine's sample counter at the first frame, what
(SAMPLE-TIME) reads there; START-OFFSET counts from it, so :SAMPLE-TIME 1000
:START-OFFSET 1/4 starts the node at sample 1000.25.

FTZ (default T) runs the synthdef with flush-to-zero, as the engine does
(arm64 FPCR.FZ; x86-64 FTZ and DAZ): subnormal results and inputs are zero. The
harness sets the mode for the duration of ah_start and ah_run and restores the
caller's, so SBCL's own mode never changes. With FTZ NIL the harness forces
flush-to-zero off for those calls, whatever the caller's mode, so subnormal
values appear. (The synthdef's `load` and `prepare` always run flushing, as
the engine's do, so with FTZ NIL the block values no start argument changes
are still the ones `load` computed, flushing, into the initial state image.)

Examples:

```lisp
(nami:defsynth doc-tone ((freq 440) (amp 1/4)) (out 0 (* amp (sin-osc freq))))
(run-synthdef 'doc-tone :frames 4 :args '(:freq 12000 :amp 1))
=> (#(0.0d0 1.0d0 1.2246467991473532d-16 -1.0d0))
(run-synthdef 'doc-tone :frames 4 :args '(:freq 12000) :start-offset 2)
=> (#(0.0d0 0.0d0 0.0d0 0.25d0))
(nami:defsynth doc-noise () (out 0 (white-noise)))
(equalp (run-synthdef 'doc-noise :frames 100 :seed 7) (list (white-noise 100 :seed 7)))
=> T
(nami:defsynth doc-since () (out 0 (list (sample-time) (node-elapsed :samples))))
(run-synthdef 'doc-since :frames 3 :sample-time 1000 :start-offset 1/4)
=> (#(1000.0d0 1001.0d0 1002.0d0) #(0.0d0 0.75d0 1.75d0))
```

### silence

`(n)`

Returns N zeros.

Examples:

```lisp
(silence 2)
=> #(0.0d0 0.0d0)
```

### simd-gain

`(spec &key (width 1) (frames 480000) (repeat 3))`

SPEC's cost (MEASURE-COST, FRAMES frames) for its test wrapper of WIDTH
lanes, built scalar (:simd nil: no SIMD at all) and with SIMD. SPEC is a ugen
spec without :simd, or a synthdef name (WIDTH 1 only). Each is measured
REPEAT times, alternating, and the fastest run kept. Returns a plist:
:SCALAR and :SIMD, each a MEASURE-COST plist, and :RATIO, scalar
:NS-PER-SAMPLE divided by SIMD :NS-PER-SAMPLE (above 1: SIMD is faster). The
cost is per frame of all WIDTH channels together, not per channel: a width-4
wrapper at 5.3 ns per frame takes 1.3 ns per channel-sample. Reported, not
judged: a ratio below 1 is a result too.

Examples:

```lisp
(loop for (key) on (simd-gain '(lpf :freq 1000) :frames 192000 :repeat 1) by #'cddr
      collect key)
=> (:SCALAR :SIMD :RATIO)
```

### snr

`(signal reference)`

Signal-to-noise ratio of SIGNAL against REFERENCE in dB: reference
energy over the energy of their difference (+infinity if identical).
Signals MEASUREMENT-ERROR for empty signals or signals of different lengths.

Examples:

```lisp
(format nil "~,2F" (snr #(1d0 1d0) #(1d0 1.1d0)))
=> "23.44"
(sb-ext:float-infinity-p (snr (dc 4 1) (dc 4 1)))
=> T
```

### special-values

`nil`

An alist of name -> 64-sample signal: :nan, :+inf, :-inf, :huge (1d300),
:tiny (least-positive-normalized-double-float).

Examples:

```lisp
(mapcar #'car (special-values))
=> (:NAN :+INF :-INF :HUGE :TINY)
```

### stable-p

`(signal &key (bound 1000000.0d0))`

Returns true if every sample of SIGNAL is finite and |x| <= BOUND, else
NIL.

Examples:

```lisp
(stable-p (dc 4 1))
=> T
(stable-p (cdr (assoc :nan (special-values))))
=> NIL
```

### start-synthdef-instance

`(inst &key args (start-offset 0) (seed 0) (sample-time 0))`

Runs `start` on INST with ARGS, START-OFFSET, SEED and SAMPLE-TIME, as
RUN-SYNTHDEF's, and returns INST. SAMPLE-TIME is the engine's sample counter at
the first frame INST renders, an integer from 0 to 2^62 (default 0; anything else
is a TYPE-ERROR); later calls of RENDER-SYNTHDEF-INSTANCE count on from there.

Examples:

```lisp
(nami:defsynth doc-tone ((freq 440) (amp 1/4)) (out 0 (* amp (sin-osc freq))))
(let ((lib (open-synthdef-library (nami:build-synthdef 'doc-tone :block-size 64)
                                  :block-size 64)))
  (unwind-protect (with-synthdef-instance (inst lib)
                    (eq inst (start-synthdef-instance inst :args '(:amp 1))))
    (close-synthdef-library lib)))
=> T
(nami:defsynth doc-clock () (out 0 (sample-time)))
(let ((lib (open-synthdef-library (nami:build-synthdef 'doc-clock :block-size 64)
                                  :block-size 64)))
  (unwind-protect (with-synthdef-instance (inst lib)
                    (start-synthdef-instance inst :sample-time 1000)
                    (list (render-synthdef-instance inst :frames 2)
                          (render-synthdef-instance inst :frames 2)))
    (close-synthdef-library lib)))
=> ((#(1000.0d0 1001.0d0)) (#(1002.0d0 1003.0d0)))
```

### state-equals-image-p

`(inst)`

Test-only: true when INST's state is its synthdef's initial state: its
bytes equal the initial state image (compiler-built synthdefs keep it at the
start of Shared), and every sample of its delay lines, which follow the state
and are not in the image, is 0.

Examples:

```lisp
(nami:defsynth doc-tone ((freq 440) (amp 1/4)) (out 0 (* amp (sin-osc freq))))
(let ((lib (open-synthdef-library (nami:build-synthdef 'doc-tone :block-size 64)
                                  :block-size 64)))
  (unwind-protect (with-synthdef-instance (inst lib)
                    (start-synthdef-instance inst)
                    (render-synthdef-instance inst :frames 8)
                    (state-equals-image-p inst))
    (close-synthdef-library lib)))
=> NIL
```

### step-signal

`(n &key (at 0))`

Returns N samples: zeros before sample AT, ones from AT on.

Examples:

```lisp
(step-signal 4 :at 2)
=> #(0.0d0 0.0d0 1.0d0 1.0d0)
```

### sweep-alias-energy

`(ugen-spec &key param input level (from 100) (to 10000) (seconds 2) (order 2) (frame 8192) (hop 2048) settle (sample-rate *sample-rate*))`

The energy of a ugen's output that is neither DC nor a harmonic of its
fundamental, while that sweeps exponentially from FROM to TO Hz over SECONDS,
in dB relative to the output's total energy without its DC offset (the energy
of the output less its mean): its aliasing, if it is otherwise clean. An offset
does not change the reading, except that a very large one raises a clean ugen's
floor by rounding (a sine reads about -108 dB on an offset of 1e9). UGEN-SPEC is (ugen-name . param-plist), as for UGEN-OUTPUT; channel 0 of
the output is measured. The sweep drives one of:
- PARAM (default :FREQ), the parameter that sets an oscillator's fundamental.
  The oscillator must add freq / sample-rate to its phase each sample; the
  phase may start anywhere;
- INPUT, an audio input of a processor such as a waveshaper, which gets a sine
  of amplitude LEVEL (default 1; only with INPUT). Its other audio inputs are
  silent.

The function makes the sweep itself, so the harmonics' phases are known, and
takes no signal. In each FRAME of samples, one every HOP and one at the end,
it fits DC and every harmonic by least squares and subtracts them. Harmonic k
stops at the sample where k times the fundamental reaches Nyquist; what an
oscillator folds back from there is left, and counts. ORDER is the order of the
polynomial in time that each harmonic's amplitude may follow within a frame, so
that a filter's changing gain is not read as aliasing. Every sample after SETTLE
counts once, however many frames cover it. A FRAME near the shortest allowed
reads low, by up to about 3 dB on a naive saw: with so few samples per unknown
the fit takes up some of the aliasing.

The first SETTLE seconds of the output (default: one FRAME, FRAME /
SAMPLE-RATE) count in nothing, so that a filter's start-up from silence is not
read as aliasing. The ugen runs from the start of the sweep all the same, so
what is measured starts above FROM: at 148 Hz for the default sweep. With
SETTLE 0 every sample counts.

The floor. A ugen whose gain or delay changes with frequency does not read as
clean even with no aliasing at all. At the defaults a sine reads about -79 dB
through a mean of two samples, -76 dB through ONEPOLE, -58 dB through LPF and
HPF and -54 dB through BPF (each at 1 kHz and its default q), and a band-limited
saw -61 dB through the mean and -69 dB through a one-pole at 1 kHz. A resonant
filter's floor is much higher: about -8.5 dB for LPF at q 10, -4.2 dB for BPF at
q 20. A reading at or below the floor of a comparable filter means nothing: the
aliasing may be far lower.
For the sines each step of ORDER lowers the floor by 18 dB or more, and for the
three SVF filters half the FRAME does by about 18 dB. The saw's hardly moves
above ORDER 2: the filter rings on after each harmonic stops at Nyquist, and
that is no harmonic.
A saw's harmonics end one after the other at Nyquist, at full strength until they
do, and in a fast sweep their amplitudes move much within a FRAME. So for a
band-limited saw or pulse the defaults read far too high. What a clean saw with
SAW's spectrum reads, swept from 400 Hz to 10 kHz with a HOP of half a FRAME or
less:

  seconds  order  frame  reading
  2        2      8192    -25 dB (the defaults)
  2        3      2048    -71 dB
  2        4      2048    -88 dB
  2        4      1536   -100 dB
  2        5      2048   -106 dB
  4        4      2048   -117 dB

SETTLE hardly matters once it covers SAW's 32 samples of start-up. At order 5 a
FRAME of 2048 allows no sweep from below about 283 Hz.
A delay reads as aliasing unless the ugen declares it as its :latency, which is
allowed for: a sine one sample late reads about -73 dB, 16 samples late about
-15 dB. Aliasing that falls on a harmonic, or that the fit can imitate, is
missed: a naive saw reads 0.02 dB low at ORDER 0 and 0.05 dB low at ORDER 3, and
a steady tone 0.1 dB low at the defaults.

The fit has 2 (ORDER + 1) unknowns per harmonic below Nyquist, and FRAME must
be at least twice their number. The default sweep takes a few seconds, most of
it at the low end: a higher FROM is much faster.

Signals MEASUREMENT-ERROR when both PARAM and INPUT are given, when UGEN-SPEC
gives PARAM a value, for a name the ugen does not have, for a sweep that does
not rise, reaches Nyquist, leaves PARAM's range or has less than one FRAME left
after SETTLE, for a FRAME too short for the harmonics, and for an output that is
silent, nothing but an offset, or not finite.

Examples:

```lisp
(> (sweep-alias-energy '(lf-saw) :from 1000) (sweep-alias-energy '(sin-osc) :from 1000))
=> T
(handler-case (sweep-alias-energy '(onepole :freq 1000) :input :in :to 24000)
  (measurement-error (c) (princ-to-string c)))
=> "sweep-alias-energy: :to 24000 Hz is not below Nyquist, 24000.0 Hz."
```

### synthdef-info-latency

`(instance)`

Returns the latency of the SYNTHDEF-INFO INFO, in samples.

Examples:

```lisp
(nami:defsynth doc-tone ((freq 440) (amp 1/4)) (out 0 (* amp (sin-osc freq))))
(let ((lib (open-synthdef-library (nami:build-synthdef 'doc-tone :block-size 64)
                                  :block-size 64)))
  (unwind-protect (synthdef-info-latency (aref (library-defs lib) 0))
    (close-synthdef-library lib)))
=> 0
```

### synthdef-info-name

`(instance)`

Returns the descriptor name of the SYNTHDEF-INFO INFO, a string: for a
compiler-built library, the synthdef's hash.

Examples:

```lisp
(nami:defsynth doc-tone ((freq 440) (amp 1/4)) (out 0 (* amp (sin-osc freq))))
(let ((lib (open-synthdef-library (nami:build-synthdef 'doc-tone :block-size 64)
                                  :block-size 64)))
  (unwind-protect (string= (synthdef-info-name (aref (library-defs lib) 0))
                     (nami:synthdef-hash 'doc-tone 64))
    (close-synthdef-library lib)))
=> T
```

### synthdef-info-num-in

`(instance)`

Returns the number of audio input channels of the SYNTHDEF-INFO INFO.

Examples:

```lisp
(nami:defsynth doc-tone ((freq 440) (amp 1/4)) (out 0 (* amp (sin-osc freq))))
(let ((lib (open-synthdef-library (nami:build-synthdef 'doc-tone :block-size 64)
                                  :block-size 64)))
  (unwind-protect (synthdef-info-num-in (aref (library-defs lib) 0))
    (close-synthdef-library lib)))
=> 0
```

### synthdef-info-num-out

`(instance)`

Returns the number of output channels of the SYNTHDEF-INFO INFO.

Examples:

```lisp
(nami:defsynth doc-tone ((freq 440) (amp 1/4)) (out 0 (* amp (sin-osc freq))))
(let ((lib (open-synthdef-library (nami:build-synthdef 'doc-tone :block-size 64)
                                  :block-size 64)))
  (unwind-protect (synthdef-info-num-out (aref (library-defs lib) 0))
    (close-synthdef-library lib)))
=> 1
```

### synthdef-info-params

`(instance)`

Returns the parameters of the SYNTHDEF-INFO INFO, a list of (name
default min max kind max-length), from the library's Param_Desc entries:
NAME a string, DEFAULT, MIN and MAX double-floats (MIN and MAX infinite for
a parameter without a range), KIND :f64, :int, :bool, :enum or :array (an
integer for a kind this harness does not know) and MAX-LENGTH an integer, 0
but for an array.

Examples:

```lisp
(nami:defsynth doc-tone ((freq 440) (amp 1/4)) (out 0 (* amp (sin-osc freq))))
(let ((lib (open-synthdef-library (nami:build-synthdef 'doc-tone :block-size 64)
                                  :block-size 64)))
  (unwind-protect (mapcar (lambda (p) (subseq p 0 2))
                     (synthdef-info-params (aref (library-defs lib) 0)))
    (close-synthdef-library lib)))
=> (("freq" 440.0d0) ("amp" 0.25d0))
```

### thd

`(signal sr f0 &key (harmonics 10))`

Total harmonic distortion of SIGNAL (fundamental F0 Hz, sample rate SR), in
dB relative to the fundamental: the energy of harmonics 2 to HARMONICS below
Nyquist, each summed over +-3 bins. Returns (values dB info), info a plist
:FFT-SIZE :PADDED.

Examples:

```lisp
(let ((x (map 'vector #'+ (bin-sine 4096 64) (bin-sine 4096 128 :amp 1/100))))
  (format nil "~,2F" (thd x 48000 750)))
=> "-40.00"
```

### thd+n

`(signal sr f0)`

Total harmonic distortion plus noise of SIGNAL, in dB relative to the
fundamental: what is left after a least-squares fit of DC and the fundamental
(FIT-HARMONIC-MODEL with one harmonic, f0 refined) is subtracted, over the
fitted fundamental's energy. Exact for any f0, on a bin or not. Fewer than 4
periods of F0, a fit that does not converge, or a fitted f0 more than 3 bins
from F0 signals MEASUREMENT-ERROR. Returns (values dB info), info a plist :F0
(fitted, Hz) :ITERATIONS :SAMPLES.

Examples:

```lisp
(let ((x (map 'vector #'+ (bin-sine 4096 64) (bin-sine 4096 100 :amp 1/1000))))
  (format nil "~,2F" (thd+n x 48000 750)))
=> "-60.00"
```

### ugen-output

`(ugen-spec frames &key (sample-rate *sample-rate*) inputs (seed 0))`

Channel 0 of UGEN-SPEC's test wrapper run for FRAMES frames at
SAMPLE-RATE. INPUTS gives the audio inputs in order (missing ones are
silence). UGEN-SPEC is (ugen-name . param-plist), e.g. (saw :freq 440).
SEED, an (unsigned-byte 64), is the node's random seed, as RUN-SYNTHDEF's.
Returns a (simple-array double-float (FRAMES)).

Examples:

```lisp
(ugen-output '(sin-osc :freq 12000) 4)
=> #(0.0d0 1.0d0 1.2246467991473532d-16 -1.0d0)
(ugen-output '(white-noise) 3 :seed 1)
=> #(0.40584366631770097d0 0.04087323987771385d0 0.148211400039445d0)
```

### ugen-spec

`(spec &optional (who (quote ugen-spec)))`

Parses the ugen spec SPEC, (ugen-name :param value ...), e.g. (lpf :freq
1000 :q 0.707): returns (values ugen-name plist simd literals), the values as
doubles (a single float as the double of the same decimal). The ugen is
matched by name. A literal input (DEFUGEN's :ONE-OF) is given like any other,
(my-shaper :mode :x4); it is no parameter, so it is not in PLIST but in
LITERALS, a plist too, with the value as :ONE-OF has it. One that SPEC does not
give has its default or, unlike in a call in a synth, where one without a
default is required, its first value. :SIMD T or NIL (default T) is not a
parameter: it chooses how the ugen's test wrapper is built (BUILD-SYNTHDEF's
:SIMD), so the measurements of the spec run SIMD or scalar code. The key is
reserved: an input named SIMD cannot be given through a spec. Signals
MEASUREMENT-ERROR if SPEC is malformed, names no ugen or gives a literal input
a value it does not take. Inside DEFTEST-UGEN, (lpf :freq 1000 :q 0.707)
written as a form evaluates to such a spec.

Examples:

```lisp
(ugen-spec '(lpf :freq 1000 :q 0.707))
=> LPF
(nth-value 1 (ugen-spec '(lpf :freq 1000 :q 0.707)))
=> (:FREQ 1000.0d0 :Q 0.707d0)
(nth-value 2 (ugen-spec '(lpf :freq 1000 :simd nil)))
=> NIL
(nami:defugen doc-shaper (x (mode :one-of (:soft :hard) :default :soft))
  (if (eq mode :soft) (/ x (+ 1 (abs x))) (max -1 (min 1 x))))
(nth-value 3 (ugen-spec '(doc-shaper :mode :hard)))
=> (:MODE :HARD)
(ugen-output '(doc-shaper :mode :hard) 2 :inputs (list (dc 2 3)))
=> #(1.0d0 1.0d0)
```

### white-noise

`(n &key (seed 1))`

Returns N samples in [-1, 1): (u >> 11) * 2^-53 * 2 - 1 from xoshiro256**
seeded through splitmix64 from SEED. The same SEED gives the same samples
on every platform.

Examples:

```lisp
(white-noise 3)
=> #(0.40584366631770097d0 0.04087323987771385d0 0.148211400039445d0)
(every (lambda (x) (<= -1 x 1)) (white-noise 1000 :seed 7))
=> T
```

### window

`(kind n)`

Returns a periodic analysis window of length N, a (simple-array
double-float (N)), by the engine's own code. KIND is a keyword or, for a
window with a parameter, a list (keyword parameter); the keyword alone takes
the default. At sample t, with x = t/N:

- :RECT is 1.
- :SINE is sin(pi x).
- :HANN is 0.5 - 0.5 cos(2 pi x).
- :HAMMING is 0.54 - 0.46 cos(2 pi x). (SuperCollider's ExtraWindows quark has
  0.53836 and 0.46164.)
- :BARTLETT, the triangle, is 1 - |2x - 1|.
- :BLACKMAN is 0.42 - 0.5 cos(2 pi x) + 0.08 cos(4 pi x).
- :BLACKMAN-HARRIS (4-term) is
  0.35875 - 0.48829 cos(2 pi x) + 0.14128 cos(4 pi x) - 0.01168 cos(6 pi x).
- :BLACKMAN-NUTTALL is
  0.3635819 - 0.4891775 cos(2 pi x) + 0.1365995 cos(4 pi x) - 0.0106411 cos(6 pi x).
- (:GAUSSIAN s), s above 0 and 2 by default, is exp(-z^2 / (2 s^2)) with
  z = 12 (x - 1/2): s is the standard deviation when half the window is 6, as in
  Csound's GEN20. The quark's parameter a is 6/s, so its default, 3, is s = 2.
- (:KAISER b), b from 0 to 700 and 3 pi by default, is
  I0(b sqrt(1 - (2x - 1)^2)) / I0(b), with I0 the modified Bessel function; b is
  beta, as in GEN20, and 0 is :RECT. The quark's parameter a is b/pi, so its
  default, 3, is b = 3 pi.
- (:SINC w), w above 0 and 1 by default, is sin(z)/z with z = pi w (2x - 1): the
  sinc function out to its w-th zero on each side, as in GEN20, negative in
  places when w is above 1. :SINC is the Lanczos window (the quark's lanczos).
- (:TUKEY a), a from 0 to 1 and 1/4 by default, is 1 with a raised-cosine taper
  of a/2 of the window at each end: 0 is :RECT and 1 is :HANN. The quark's
  parameter is the same a, 0.5 by default (its help has 0 and 1 the wrong way
  round).

Signals a HARNESS-ERROR for an unknown KIND, a parameter out of range or one
given to a window that takes none.

Examples:

```lisp
(window :rect 3)
=> #(1.0d0 1.0d0 1.0d0)
(window :hann 4)
=> #(0.0d0 0.49999999999999994d0 1.0d0 0.5000000000000001d0)
(window :bartlett 4)
=> #(0.0d0 0.5d0 1.0d0 0.5d0)
(window '(:tukey 0) 4)
=> #(1.0d0 1.0d0 1.0d0 1.0d0)
(equalp (window :kaiser 64) (window (list :kaiser (* 3 pi)) 64))
=> T
(let ((n 8)) (map 'list (lambda (kind) (aref (window kind n) (/ n 2)))
                  '((:gaussian 2) (:kaiser 6) (:sinc 3) (:tukey 1/2))))
=> (1.0d0 1.0d0 1.0d0 1.0d0)
```

### write-npy

`(path data)`

Writes DATA, one vector (shape (n,)) or a list of equal-length vectors
(shape (channels, n)), as NumPy .npy version 1.0, dtype <f8, C order, to
PATH, replacing any file there, and returns PATH. Signals HARNESS-ERROR when
the channels differ in length.

Examples:

```lisp
(let ((path (merge-pathnames "build/doc-example.npy" (nami:repository-root))))
  (write-npy path (list (dc 4 1) (dc 4 2)))
  (with-open-file (s path :element-type '(unsigned-byte 8))
    (file-length s)))
=> 192
```

### write-wav

`(path vectors sr &key (format :f64))`

Writes planar VECTORS (a vector or a list of equal-length vectors) as an
interleaved IEEE-float WAV (format tag 3), the engine's layout
(engine/core/wav.odin): 56-byte header with a fact chunk, then the samples.
FORMAT is :f64 or :f32 and SR the sample rate (an integer). Replaces any
file at PATH and returns PATH. Signals HARNESS-ERROR when the channels differ
in length.

Examples:

```lisp
(let ((path (merge-pathnames "build/doc-example.wav" (nami:repository-root))))
  (write-wav path (list (dc 4 1) (dc 4 2)) 48000 :format :f32)
  (with-open-file (s path :element-type '(unsigned-byte 8))
    (file-length s)))
=> 88
```

### zipper-noise

`(ugen-spec &key param from to (at 4800) (frames 48000) (cutoff 4000) (phase 0) (sample-rate *sample-rate*))`

The noise that a jump of a ugen's parameter adds, in dB relative to the input's
power: the clicks, or zipper noise, of a parameter that is not smoothed.
UGEN-SPEC is (ugen-name . param-plist), as for UGEN-OUTPUT, without PARAM; channel
0 of the output is measured. The ugen must have exactly one audio input, not
counting those with a :default, which are held at it.

It runs twice for FRAMES samples on a 1 kHz sine of amplitude 1. PARAM is FROM up
to sample AT. In one run it is TO from sample AT on. In the other it ramps there
over 4800 samples, linearly in the value sent: at sample AT + k, k from 0 to 4799,
it is FROM + (TO - FROM) (k + 1) / 4800. The reading is the energy above CUTOFF Hz
of the difference of the two outputs in the samples AT to AT + 4799, over the
energy of the sine in the same samples. A declared latency is allowed for: the
output's samples are taken that much later. Nothing after them counts, so FRAMES
only has to be at least AT + 4800.

How to read it. A bare gain that jumps from 0 to 1 reads -36 dB, and half the jump
6 dB less. Smoothed, the same gain reads (at 48 kHz):

  smoothing                              reading
  ONEPOLE at 10 Hz                        -91 dB
  the mean of the last 4800 values       -107 dB
  two ONEPOLEs at 10 Hz                  -144 dB
  the mean of 2400, twice                -157 dB

The first two still leave a corner in the gain at AT, though no jump. The reading
depends on FROM, TO and the ugen's other parameters, so test the jumps that will be
played. It is a comparison with the ramped run: a ugen that gives the same output
for both reads -300 dB or so, which says only that. With a CUTOFF near 1 kHz or
below it, the changing level of the sine counts too.

PHASE says where in its cycle the sine is at sample AT, in radians past its peak,
at every sample rate. At 0, the default, it is at its peak, because the click of a
gain is as high as the sine is when the gain jumps. At (/ pi 2) it crosses zero,
and the bare gain reads 16 dB less, -52 dB. A filter's worst moment may be
elsewhere: try several phases and take the highest reading.

The details. The difference is exactly 0 before AT, so its start in the segment
is real, and is not windowed. Its end may be cut off while it is still large,
which would add a click, so its last 960 samples are tapered: sample 3840 + j is
multiplied by 10 v^3 - 15 v^4 + 6 v^5 with v = 1 - (j + 1/2) / 960. A difference
that is still as large as the sine there reads -164 dB with the default CUTOFF at
48 kHz, -143 dB at 96 kHz and -122 dB at 192 kHz: a floor for such ugens. The 4800
samples are then padded with zeros to 8192, and the energy is the sum over the
spectrum's bins above CUTOFF of the squared magnitude over 8192, twice for each but
the one at Nyquist.
The parameter moves by events in both runs, one a sample, as SET-PARAM sends them.
Both runs have the same random seed.

Signals MEASUREMENT-ERROR for a PARAM that the ugen does not have, that is an
audio, literal or array input or several channels wide, or that UGEN-SPEC gives a
value; when FROM or TO is outside PARAM's range at SAMPLE-RATE, or both are the
same; when AT + 4800 is above FRAMES; for a CUTOFF not between 0 and Nyquist, a
PHASE that is not a finite number, a SAMPLE-RATE of 2000 or less, a ugen without
exactly one audio input, and an output that is not finite.

Examples:

```lisp
(nami:defugen doc-gain (in (gain :range (0 1) :default 1)) (* in gain))
(format nil "~,1F" (zipper-noise '(doc-gain) :param :gain :from 0 :to 1))
=> "-35.9"
(nami:defugen doc-smooth-gain (in (gain :range (0 1) :default 1)) (* in (onepole gain 10)))
(< (zipper-noise '(doc-smooth-gain) :param :gain :from 0 :to 1)
   (zipper-noise '(doc-gain) :param :gain :from 0 :to 1))
=> T
(handler-case (zipper-noise '(doc-gain) :param :gain :from 0 :to 2)
  (measurement-error (c) (princ-to-string c)))
=> "zipper-noise: :to 2 is outside the range of :GAIN of DOC-GAIN, 0.0 to 1.0."
```

## Macros

### define-contract-tests

`(&key (ugens :all) (seed 1) input-widths)`

Defines a Parachute test contract/<ugen> in the current package for each of
UGENS (a list of names, or :ALL for every ugen registered when the form is
expanded), running its contract checks in order: (1) latency, (2) bounded and
finite output, (3) block-size independence, (4) sample-rate independence of
the characteristic frequency, (5) SIMD vs scalar (the wrapper at widths 2, 3
(one pad lane) and 4, each lane with its own parameters and noise, built with
:simd t and :simd nil: bit-equal, and each lane bit-equal to a width-1 run
with its parameters, unless the ugen draws random numbers: each channel then
has a stream of its own), (6) determinism, (7) the :reference (see DEFUGEN):
over 8192 samples of white noise, with default parameters, all moved at sample
1000, no two to the same value, the compiled output has the bits of the
reference's; no tolerance, and a NaN or infinity on either side fails (only
the sign of a zero is not compared: a bus turns -0.0 into 0.0); a note says so
when an output channel is silent, or constant from sample 1000 on, (8) the
:output-range: with each of check 2's parameter draws, moved late in the run
to the next draw, every sample is within it, and a NaN is not. A check is
skipped, with a reason, for a ugen that declares nothing for it to check.
Parameters are drawn with SEED. Each failure's message names the check, the
ugen, the input signal, the parameters and the seed. UGENS is not evaluated.
Returns the number of tests defined.

An input declared :expand nil gets the channels its :width declares.
INPUT-WIDTHS, not evaluated, gives a width to those that declare none: a list
of (ugen-name :input width ...). An input with neither runs at one channel,
and the test prints a note that says so.

A ugen with literal inputs (:ONE-OF, see DEFUGEN) runs every check for each value
of each of them, the others at their defaults; one that has no default is at its
first value there. So a combination of two values that are not defaults is not
run. The messages name the values, as in "contract 2 (bounded) shaper (:mode
:x4)", and the :reference is given the value, as :ONE-OF has it, in the input's
place.

Every audio channel has noise of its own, seeded SEED, SEED + 1 and so on (in
(5) the lanes too, by other seeds, which the message gives).

Latency is measured with an impulse into each audio input (each channel of a
wide one) in turn. The onset is the first change it makes from a run without
it, counted from the impulse: the earliest of that with the other inputs
silent, that with them at 1, as a factor of a product may show only there, and
that with white noise in them (seeded 1, 2 and so on, by channel), as a gain
that only a changing input opens shows only there. They start a second, and
the declared latency, before the impulse. A path that needs one of them
delayed by more, or that is open in none of the three, does not show: its
input gets a note, if nothing else of it shows. The earliest onset each input
causes, and the earliest in each output channel, must never be before the
declared latency, with the default parameters, with every ranged one at its
minimum or with every one at its maximum, and must be the latency in one of
the three; a later one on a single path is a note. So a dry/wet mix whose dry
signal is not delayed fails, even if it is fully wet by default. An input's
own response, with the others silent, decides first: when that is early at
any of the three it fails, and when it is the declared latency at one, an
earlier onset with something in the other inputs, at any of the three, is a
note. The same holds for an output channel. Output that is not finite at the
minimum or the maximum is a note when the rest pass. So a limiter
passes whose inputs, each delayed by its look-ahead, share a gain that each
of them lowers at once. An input that reaches no output is a note; an output
channel that no input reaches fails if it is silent, and is a note if it has
a signal of its own. An input declared :ALIGN NIL (see DEFUGEN) is not
checked, which is a note too. That is for an input whose timing against the
others is part of the effect, such as a key, and wrong for one that also
carries the sound: delay compensation would leave the sound out of line.

Every check covers every output channel, and names the channel when the ugen
has several. For a ugen with several output channels or an input several
channels wide:
- a :cutoff or :center frequency is measured from every input channel to
  every output channel it reaches, with the other parameters at their
  defaults, so every path must have the :characteristic; a ugen with one that
  does not must omit it. A response 240 dB below the strongest is a note;
- with no input that expands, or random numbers, (5) also compares SIMD and
  scalar at width 1.

An array input is full, with all its :max elements, but in (2), (7) and (8).
In (7) there is a run from each of the lengths max, max - 1, 1 and 0, which
moves to the next at sample 1000, and with several array inputs one more with
lengths that differ; the reference is given a vector of the current elements.
In (2) and (8) the draws take these lengths, then random ones from 0 to max;
the special values of (2) sent through parameters meet full arrays. The
messages give the lengths, and forms that return the elements.

Examples:

```lisp
(define-contract-tests :ugens (onepole) :seed 7)
=> 1
(nami:defugen doc-spread ((x :expand nil)) (- x (mix x)))
(define-contract-tests :ugens (doc-spread) :input-widths ((doc-spread :x 5)))
=> 1
(nami:defugen doc-shape (x (mode :one-of (:plain :cubed) :default :plain))
  :reference (lambda (sample-rate)
               (declare (ignore sample-rate))
               (lambda (inputs)
                 (destructuring-bind (x mode) inputs
                   (if (eq mode :plain) x (* x x x)))))
  (if (eq mode :plain) x (* x x x)))
(define-contract-tests :ugens (doc-shape))
=> 1
```

### deftest-ugen

`(name &body body)`

Defines the Parachute test NAME in the current package, running BODY with
*SAMPLE-RATE* bound to 48000 and *BLOCK-SIZE* to 64. In BODY, a form whose
operator names a ugen, such as (lpf :freq 1000 :q 0.707), evaluates its
arguments and returns the ugen spec (lpf :freq 1000 :q 0.707), which the
measurement functions accept (see UGEN-SPEC); this shadows any function of
that name within BODY. Wrappers are built on demand. Returns the test's name.

Examples:

```lisp
(deftest-ugen doc-lpf-attenuates
  (parachute:true (< (magnitude-at (measure-response (lpf :freq 1000) :n 8192) 4000) -20)))
=> DOC-LPF-ATTENUATES
(parachute:status (parachute:test 'doc-lpf-attenuates :report 'parachute:quiet))
=> :PASSED
```

### with-synthdef-instance

`((var lib &rest keys) &body body)`

Runs BODY with VAR a NEW-SYNTHDEF-INSTANCE of LIB (KEYS are its keys),
freed after, and returns BODY's values.

Examples:

```lisp
(nami:defsynth doc-tone ((freq 440) (amp 1/4)) (out 0 (* amp (sin-osc freq))))
(let ((lib (open-synthdef-library (nami:build-synthdef 'doc-tone :block-size 64)
                                  :block-size 64)))
  (unwind-protect (with-synthdef-instance (inst lib)
                    (start-synthdef-instance inst :args '(:freq 12000))
                    (render-synthdef-instance inst :frames 2))
    (close-synthdef-library lib)))
=> (#(0.0d0 0.25d0))
```

## Generic functions

### harness-error-message

`(condition)`

Returns why the harness call failed, a string, from the HARNESS-ERROR C.

Examples:

```lisp
(harness-error-message (make-condition 'harness-error :message "refused"))
=> "refused"
```

### library-block-size

`(object)`

Returns the block size LIB was built for, as given to
OPEN-SYNTHDEF-LIBRARY.

Examples:

```lisp
(nami:defsynth doc-tone ((freq 440) (amp 1/4)) (out 0 (* amp (sin-osc freq))))
(let ((lib (open-synthdef-library (nami:build-synthdef 'doc-tone :block-size 64)
                                  :block-size 64)))
  (unwind-protect (library-block-size lib)
    (close-synthdef-library lib)))
=> 64
```

### library-defs

`(object)`

Returns the synthdefs of LIB, a vector of SYNTHDEF-INFO in descriptor
order; DEF arguments index it.

Examples:

```lisp
(nami:defsynth doc-tone ((freq 440) (amp 1/4)) (out 0 (* amp (sin-osc freq))))
(let ((lib (open-synthdef-library (nami:build-synthdef 'doc-tone :block-size 64)
                                  :block-size 64)))
  (unwind-protect (length (library-defs lib))
    (close-synthdef-library lib)))
=> 1
```

### library-sample-rate

`(object)`

Returns the sample rate LIB was opened at, as given to
OPEN-SYNTHDEF-LIBRARY.

Examples:

```lisp
(nami:defsynth doc-tone ((freq 440) (amp 1/4)) (out 0 (* amp (sin-osc freq))))
(let ((lib (open-synthdef-library (nami:build-synthdef 'doc-tone :block-size 64)
                                  :block-size 64)))
  (unwind-protect (library-sample-rate lib)
    (close-synthdef-library lib)))
=> 48000
```

### measurement-error-message

`(condition)`

Returns why the measurement cannot be made, a string, from the
MEASUREMENT-ERROR C.

Examples:

```lisp
(handler-case (ugen-spec '(no-such-ugen :freq 1))
  (measurement-error (c) (measurement-error-message c)))
=> "ugen-spec: no ugen named NO-SUCH-UGEN."
```

## Variables and symbol macros

### *block-size*

The block size test wrappers of ugens are built and run at by
measurements, and RUN-SYNTHDEF builds a synthdef given by name for.
DEFTEST-UGEN binds it to 64.

Examples:

```lisp
(let ((*block-size* 128))
  (getf (measure-cost '(onepole :freq 1000)) :blocks))
=> 3734
```

### *harness-library-path*

The harness library LOAD-HARNESS-LIBRARY loads, a pathname or namestring.
NIL means build/libnami_harness.<ext> under the repository.

Examples:

```lisp
(let ((*harness-library-path* "/nonexistent/libnami_harness.so"))
  (handler-case (load-harness-library)
    (harness-error (c) (harness-error-message c))))
=> "Nami harness library /nonexistent/libnami_harness.so not found (run `make harness`, or set *HARNESS-LIBRARY-PATH*)."
```

### *sample-rate*

The sample rate measurements of ugens run at unless given :SAMPLE-RATE,
and RUN-SYNTHDEF opens a synthdef given by name at. DEFTEST-UGEN binds it
to 48000.

Examples:

```lisp
(let ((*sample-rate* 96000))
  (response-sample-rate (measure-response '(onepole :freq 1000) :n 64)))
=> 96000.0d0
```

## Conditions

### harness-error

A harness call failed, or was refused before any foreign call.
HARNESS-ERROR-MESSAGE says why; the report is the message.

Examples:

```lisp
(handler-case (window '(:tukey 2) 4)
  (harness-error (c) (harness-error-message c)))
=> "window (:TUKEY 2): ah_window_fill: parameter 2 out of range"
```

### measurement-error

A measurement cannot be made: its input is too short, empty or
malformed, or an ASSERT-DB outside a test failed. MEASUREMENT-ERROR-MESSAGE
says why, naming the minimum where there is one; the report is the message.

Examples:

```lisp
(handler-case (dc-offset #())
  (measurement-error (c) (princ-to-string c)))
=> "dc-offset: empty signal: at least 1 sample is needed."
```

## Classes and types

### harness-library

A synthdef library opened in the harness by OPEN-SYNTHDEF-LIBRARY.
LIBRARY-SAMPLE-RATE, LIBRARY-BLOCK-SIZE and LIBRARY-DEFS read how it was
opened and its synthdefs. Close it with CLOSE-SYNTHDEF-LIBRARY.

Examples:

```lisp
(nami:defsynth doc-tone ((freq 440) (amp 1/4)) (out 0 (* amp (sin-osc freq))))
(let ((lib (open-synthdef-library (nami:build-synthdef 'doc-tone :block-size 64)
                                  :block-size 64)))
  (unwind-protect (typep lib 'harness-library)
    (close-synthdef-library lib)))
=> T
```

### response

A measured frequency response: the impulse response and its spectrum
(magnitude in dB and unwrapped phase in radians, per bin of an FFT-SIZE
transform at SAMPLE-RATE). INFO is a plist: :N :FFT-SIZE :PADDED :SAMPLE-RATE.
MEASURE-RESPONSE makes one; RESPONSE-IMPULSE-RESPONSE, -SAMPLE-RATE,
-FFT-SIZE, -MAGNITUDE-DB, -PHASE and -INFO read it.

Examples:

```lisp
(typep (measure-response '(lpf :freq 1000 :q 0.707) :n 8192) 'response)
=> T
```

### synthdef-info

One synthdef of a harness library, an element of LIBRARY-DEFS. NAME is the
descriptor name (for compiler-built libraries the hex content hash); PARAMS
is a list of (name default min max kind max-length) (see
SYNTHDEF-INFO-PARAMS); NUM-IN and NUM-OUT are its audio input and output
channels and LATENCY its latency in samples. Read
them with SYNTHDEF-INFO-NAME, -PARAMS, -NUM-IN, -NUM-OUT and -LATENCY.

Examples:

```lisp
(nami:defsynth doc-tone ((freq 440) (amp 1/4)) (out 0 (* amp (sin-osc freq))))
(let ((lib (open-synthdef-library (nami:build-synthdef 'doc-tone :block-size 64)
                                  :block-size 64)))
  (unwind-protect (typep (aref (library-defs lib) 0) 'synthdef-info)
    (close-synthdef-library lib)))
=> T
```

### synthdef-instance

An instance in the harness (ah_new), made by NEW-SYNTHDEF-INSTANCE:
prepared, not yet started. Start it with START-SYNTHDEF-INSTANCE, run it
with RENDER-SYNTHDEF-INSTANCE and free it with FREE-SYNTHDEF-INSTANCE (or
use WITH-SYNTHDEF-INSTANCE).

Examples:

```lisp
(nami:defsynth doc-tone ((freq 440) (amp 1/4)) (out 0 (* amp (sin-osc freq))))
(let ((lib (open-synthdef-library (nami:build-synthdef 'doc-tone :block-size 64)
                                  :block-size 64)))
  (unwind-protect (with-synthdef-instance (inst lib)
                    (typep inst 'synthdef-instance))
    (close-synthdef-library lib)))
=> T
```

---

Generated by lisp/tools/reference.lisp (`make docs`); do not edit.
