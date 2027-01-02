# nami-sound

Nami sound: offline audio editing, envelopes, analysis, and mastering.

## Functions

### add-change-hook

`(fn)`

Registers FN in *CHANGE-HOOKS* if not already present. FN is called as
(FUNCALL FN EVENT-TYPE SOUND &KEY DETAIL). Returns FN.

Examples:

```lisp
(let* ((*change-hooks* nil)
       (fn (lambda (ev s &key detail) (declare (ignore ev s detail)))))
  (add-change-hook fn)
  (length *change-hooks*))
=> 1
```

### add-label

`(sound name start &key (end start) (text ""))`

Returns a new SOUND version with a SOUND-LABEL spanning [START, END) attached.

Examples:

```lisp
(let ((s (add-label (make-sound-from-arrays (make-array 100 :initial-element 0.0))
                    :l (nami:samples 5) :text "click")))
  (length (sound-labels s)))
=> 1
```

### add-mark

`(sound name position &key text)`

Returns a new SOUND version with a named MARK at POSITION (seconds or NAMI:SAMPLES).

Examples:

```lisp
(let ((s (add-mark (make-sound-from-arrays (make-array 100 :initial-element 0.0))
                   :hit (nami:samples 12))))
  (length (sound-marks s)))
=> 1
```

### add-region

`(sound name start end &key channels text)`

Returns a new SOUND version with a named REGION [START, END) attached.
START and END may be seconds or (NAMI:SAMPLES n). CHANNELS, a list of channel
numbers, limits the region to those channels (default all); it follows them
through later edits.

Examples:

```lisp
(let* ((s (make-sound-from-arrays (make-array 100 :initial-element 0.0)))
       (s2 (add-region s :hit (nami:samples 10) (nami:samples 40))))
  (length (sound-regions s2)))
=> 1
```

### analyse

`(sound &key (size 2048) (hop nil hop-p) (window :hann) (format (sound-format sound)))`

Creates an immutable, lazy SPECTRAL (STFT) analysis of SOUND using FFT size
SIZE (power of two, default 2048), hop size HOP (default SIZE/4), analysis
window WINDOW (default :HANN, any window accepted by NAMI-ENGINE/MEASURE:WINDOW),
and storage FORMAT (:F32 or :F64, defaulting to SOUND's format).

Frames use full-overlap zero-padded boundaries so every sample in [0, FRAMES)
receives the complete WOLA overlap, including sounds shorter than SIZE. Signals
SOUND-ERROR if SIZE, HOP, WINDOW, or WOLA overlap is invalid.

Examples:

```lisp
(let* ((s (make-sound-from-arrays #(0.0d0 0.5d0 -0.5d0 0.25d0) :format :f64))
       (sp (analyse s :size 64 :hop 16 :window :hann)))
  (list (spectral-fft-size sp) (spectral-hop sp) (spectral-bin-count sp)))
=> (64 16 33)
```

### apply-synth

`(sound synthdef &key args (tail 0) region (crossfade *default-crossfade*) (block-size 64) (simd t))`

Runs the Nami ugen or synthdef named SYNTHDEF over SOUND (or REGION) offline
through the engine measurement harness (NAMI-ENGINE/MEASURE). Aligns the output
by the synthdef's declared latency (SYNTHDEF-INFO-LATENCY) and extends the
result by TAIL seconds (or NAMI:SAMPLES) for reverb/filter decay.

When SYNTHDEF is a ugen (such as LPF or a user DEFUGEN), it is wrapped with
NAMI:UGEN-TEST-SYNTHDEF. When SYNTHDEF is mono-in/mono-out and SOUND has
multiple channels, each channel is processed independently. Evaluated lazily
as :WHOLE-BUFFER.

Examples (engine):

```lisp
(nami:defugen sound-doc-gain (in (gain :range (0 4) :default 1)) (* gain in))
(let* ((s (make-sound-from-arrays #(1.0d0 1.0d0 1.0d0 1.0d0) :sample-rate 48000 :format :f64))
       (out (apply-synth s 'sound-doc-gain :args '(:gain 1/4))))
  (aref (aref (sound-samples out) 0) 0))
=> 0.25d0
```

### apply-to-region

`(sound region-spec fn &key (crossfade *default-crossfade*))`

Applies FN (a function taking a SOUND and returning a SOUND) to the region
specified by REGION-SPEC on SOUND, splicing the processed result back into SOUND
with a raised-cosine crossfade of CROSSFADE seconds (or NAMI:SAMPLES; default
*DEFAULT-CROSSFADE* = 10 ms; 0 for no crossfade). When REGION-SPEC is NIL,
applies FN to the whole SOUND.

Whatever FN does counts as one edit. A file loop survives if it's whole in the
result, even if a step in FN cut into it; otherwise it's dropped with one
warning. Edit grouping is dynamic per thread, so steps run in another thread
inside FN settle early as separate edits.

Examples:

```lisp
(let* ((s (make-sound-from-arrays #(1.0d0 1.0d0 1.0d0 1.0d0) :format :f64))
       (s2 (apply-to-region s (list (nami:samples 1) (nami:samples 3))
                            (lambda (sub)
                              (declare (ignore sub))
                              (make-sound-from-arrays #(0.0d0 0.0d0) :format :f64))
                            :crossfade 0)))
  (aref (sound-samples s2) 0))
=> #(1.0d0 0.0d0 0.0d0 1.0d0)
```

### audition

`(sound &key region loop)`

Plays SOUND (or REGION) for interactive auditioning.
On macOS (until engine plan 3c's buffers exist), renders to a temporary WAV
and plays it via /usr/bin/afplay. LOOP may be NIL (play once), a positive
integer (play that many times), or T (loop until interrupted).
On other platforms, signals SOUND-ERROR with a WRITE-WAV restart that writes
a WAV file to a supplied path and returns that path.

Examples:

```lisp
(let* ((s (make-sound-from-arrays #(0.0d0 0.25d0) :format :f64))
       (tmp (merge-pathnames "nami-sound-doc-audition.wav" (uiop:temporary-directory))))
  (unwind-protect
       (let ((*audition-platform* :other))
         (handler-bind ((sound-error (lambda (c) (write-wav tmp c))))
           (and (probe-file (audition s)) t)))
    (when (probe-file tmp) (delete-file tmp))))
=> T
```

### average-spectrum

`(input &key (duration nil) (weights nil) (silence-db -60.0d0) (phase :coherent) (seed 20261220) (channel-link t) (fft-size nil fft-size-p) (hop nil hop-p) (window :hann window-p) region (crossfade *default-crossfade*))`

Averages the spectrum of INPUT over time (or across a list of inputs) into a
single steady sound or SPECTRAL of length DURATION (defaulting to INPUT's
duration, or the first input's duration when INPUT is a list).

INPUT may be a single SOUND, a single SPECTRAL, a non-empty list of SOUNDs
(sharing sample rate and channel count), or a non-empty list of SPECTRALs
(sharing sample rate, channel count, FFT size, hop, and window). Optional
:WEIGHTS is a list of non-negative reals matching the number of inputs (default
equal weight per input, normalized to sum to 1).

By default, frames quieter than :SILENCE-DB (default -60.0 dB, finite real <= 0)
relative to each input's peak frame power are skipped so pauses and trailing
silence do not lower the averaged level. Pass :SILENCE-DB NIL to include every
frame. A completely silent input in a list still counts towards :WEIGHTS (for
example, a tone averaged equally with silence comes out 3 dB lower).

Resynthesis reuses FREEZE-SPECTRUM's phase handling (:PHASE :COHERENT default
or :RANDOM, :SEED, :CHANNEL-LINK T default) with centered-window mainlobe phase
alignment so tonal partials stay steady without inter-bin beating, hop-rate
pulsing, or audible loops, while noisy/percussive bands stay diffuse. Averaged
bass and narrow low-frequency bands waver naturally like stationary Gaussian
noise of the same spectrum. If two notes fall into the same frequency bin
(either at different times in one sound or across pooled inputs), the resulting
bin's pitch is the power-weighted mean of their tracked instantaneous
frequencies, which leans up to about 0.5 Hz towards the bin's centre because
in-bin windowed power weights notes nearer the bin centre slightly higher.
Note that tones in sounds shorter than about 0.5 s (at the default 85 ms
:FFT-SIZE) read low in single-frequency peak level due to boundary-frame
window truncation (total RMS stays accurate). Averaging a whole spoken
recording turns it into voice-shaped noise, and moving bass or melodic notes
blend into a slow swell; for a steady pitched drone, average a single held
vowel or sustained note using :REGION.

When INPUT is a SOUND (or list of SOUNDs), :FFT-SIZE defaults to the power of
two nearest 85 ms (2048 at 22.05 kHz, 4096 at 44.1/48 kHz, 8192 at 96 kHz) with
:HOP FFT-SIZE/4. Streaming analysis uses O(N) time and O(FFT-SIZE) working
memory; SPECTRAL-FRAME is O(1) closed-form and resynthesis streams piece by
piece (:LOCAL).

Whole-sound averaging drops regions, marks, labels, exactness, and emits one
warning for dropped loops. Inside :REGION (single SOUND input only), prefix
annotations stay in place, suffix annotations shift by the length change,
interior annotations are dropped, straddling regions/labels split at the region,
and any loop touching the region drops with one warning.

Examples (engine):

```lisp
(let* ((s (make-silence 0.1d0 :sample-rate 48000 :format :f64))
       (a (average-spectrum s :duration 0.25d0 :fft-size 64 :hop 16)))
  (list (soundp a) (sound-frames a)))
=> (T 12000)
```

### await-sound

`(future &key timeout)`

Waits for SOUND-FUTURE to finish (up to TIMEOUT seconds, or forever when NIL).
Returns the computed value on success, signals SOUND-CANCELLED if cancelled,
signals the worker's condition on failure, or signals SOUND-ERROR on timeout.

Examples:

```lisp
(let* ((s (make-sound-from-arrays #(0.25 0.5)))
       (f (eval-async s)))
  (length (aref (await-sound f) 0)))
=> 2
```

### blur-spectrum

`(input duration &key (channel-link t) (seed 20261220) (fft-size nil fft-size-p) (hop nil hop-p) (window :hann window-p) region (crossfade *default-crossfade*))`

Blurs INPUT in time over DURATION (any time spec accepted by TIME->FRAMES)
by averaging RMS magnitudes and power-weighted instantaneous frequencies across
a causal sliding window of STFT frames. Looks backwards only, so its result
arrives late by about half the blur time.

Steady tonal partials carry their tracked frequency forward (keeping exact pitch
in decaying tails and 0 dB steady-tone level), while transients and noise bins
smoothly transition to deterministic seeded random phases (from :SEED, default
20261220) so hits smear cleanly without hop-rate repetition and noise stays
free of steady tones.

When INPUT is a SOUND, :FFT-SIZE defaults to the power of two nearest 85 ms
(2048 at 22.05 kHz, 4096 at 44.1/48 kHz, 8192 at 96 kHz) with :HOP FFT-SIZE/4;
at 44.1/48 kHz use :FFT-SIZE 8192 for close steady notes (about 23-33 Hz apart,
which can otherwise turn to noise) and for single notes up to about 60 Hz.

Polymorphic: accepts a SOUND (returning a lazy SOUND, optionally scoped by
:REGION with :CROSSFADE) or a SPECTRAL (returning a lazy SPECTRAL; :REGION,
:FFT-SIZE, :HOP, and :WINDOW signal SOUND-ERROR on SPECTRAL input).
:CHANNEL-LINK T (default) shares tonality detection, frequency advance, and
blurred inter-channel phase differences across channels.

Regions, marks, labels, and loops stay in place (or remain dropped if upstream
was frozen). PCM exactness is dropped.

Examples (engine):

```lisp
(let* ((s (make-sound-from-arrays #(0.5d0 -0.5d0 0.25d0 -0.25d0) :sample-rate 48000 :format :f64))
       (b (blur-spectrum s 0.05d0 :fft-size 64 :hop 16)))
  (list (soundp b) (sound-frames b)))
=> (T 4)
```

### cache-stats

`nil`

Returns a property list describing the LRU audio cache state:
:ENTRIES, :BYTES, :BUDGET-BYTES, :HITS, :MISSES, and :EVICTIONS.

Examples:

```lisp
(let ((st (cache-stats)))
  (and (integerp (getf st :entries)) (integerp (getf st :bytes))))
=> T
```

### cancel-future

`(future)`

Requests cancellation of SOUND-FUTURE. Returns T if cancellation was
requested on an unfinished future, or NIL if FUTURE had already finished.

Examples:

```lisp
(let* ((s (make-sound-from-arrays #(0.0 0.5)))
       (f (eval-async s)))
  (await-sound f)
  (cancel-future f))
=> NIL
```

### clear-cache

`nil`

Empties the LRU audio chunk cache and resets its counters. Returns NIL.

Examples:

```lisp
(progn (clear-cache) (getf (cache-stats) :entries))
=> 0
```

### compare-sounds

`(a b)`

Compares two SOUND versions A and B and returns a property list describing
their structural and sample differences: :SAME-RATE-P, :SAME-CHANNELS-P,
:SAME-FRAMES-P, :FRAMES-DIFF, :MAX-ABS-DIFF, and :RMS-DIFF. Sample diffs are
computed over the overlapping prefix when rates and channel counts match, or
NIL otherwise.

Examples:

```lisp
(let* ((s1 (make-sound-from-arrays #(0.0 0.5 -0.5)))
       (s2 (make-sound-from-arrays #(0.0 0.5 -0.5))))
  (getf (compare-sounds s1 s2) :max-abs-diff))
=> 0.0d0
```

### compute-spectrogram

`(input &key (scale :db) (floor-db -120.0d0) (channel nil) (columns nil) (format :f32) (fft-size nil fft-size-p) (hop nil hop-p) (window :hann window-p) region)`

Synchronously computes a coherent window-gain calibrated spectrogram of INPUT
(a SOUND or SPECTRAL) and returns a property list:
  (:DATA :FRAMES :STFT-FRAMES :BINS :CHANNELS :CHANNEL :RATE :FFT-SIZE :HOP
   :WINDOW :BIN-HZ :TIMES :FREQS :SCALE :FLOOR-DB :FORMAT :DURATION).

Calibration: every interior bin magnitude is scaled by 2 / sum(window) and DC /
Nyquist by 1 / sum(window), so a 0 dBFS on-bin sinusoid reads 0.0 dBFS in :DB
mode (1.0 in :LINEAR and :POWER) regardless of :FFT-SIZE or :WINDOW.

Options:
- :SCALE (:DB default, :LINEAR, or :POWER).
- :FLOOR-DB (default -120.0 dB, finite real) clamps values in :DB mode.
- :CHANNEL (default NIL = all channels, or integer channel index in [0, NCH)).
  Takes precedence over any channel filter on :REGION (for example, :CHANNEL 1
  with a :REGION limited to channels 0 and 2 returns channel 1). When :REGION
  selects a channel subset and :CHANNEL is NIL, :CHANNELS reports the returned
  channel count while :CHANNEL remains NIL (the plist does not list which
  original channel indices were selected). :DATA is always a SIMPLE-VECTOR of
  length :CHANNELS where each element is a
  2D (SIMPLE-ARRAY <SINGLE-FLOAT|DOUBLE-FLOAT> (:FRAMES :BINS)) matrix.
- :COLUMNS (default NIL = all STFT frames, or positive integer) downsamples
  time columns by max-pooling across STFT frames so short transients and hits
  remain visible at low zoom levels.
- :FORMAT (:F32 default or :F64) selects the storage element type of :DATA.
- :REGION (SOUND input only) restricts analysis to the resolved region slice.
- :FFT-SIZE (default power of two nearest 43 ms on SOUND), :HOP (default
  FFT-SIZE/4), and :WINDOW (default :HANN) apply to SOUND input only and signal
  SOUND-ERROR on SPECTRAL input.

Memory safety: when :COLUMNS is NIL and the resulting :DATA matrices would
exceed *CACHE-BUDGET-MB*, signals SOUND-ERROR with a suggested :COLUMNS value
that fits within the budget.

Examples (engine):

```lisp
(let* ((s (make-sound-from-arrays #(0.5d0 -0.5d0 0.5d0 -0.5d0) :sample-rate 48000 :format :f64))
       (sg (compute-spectrogram s :fft-size 64 :hop 16)))
  (list (getf sg :bins) (getf sg :channels) (getf sg :scale)))
=> (33 1 :DB)
```

### copy

`(sound region-spec)`

Extracts REGION-SPEC (a span, SELECTION, REGION, or region name) from SOUND
as a new SOUND version.

Examples:

```lisp
(let* ((s (add-region (make-sound-from-arrays #(1.0d0 2.0d0 3.0d0 4.0d0) :format :f64)
                      :mid (nami:samples 1) (nami:samples 3))))
  (aref (sound-samples (copy s :mid)) 0))
=> #(2.0d0 3.0d0)
```

### cross-synthesise

`(carrier modulator &key (amount 1.0d0) (dynamics 0.0d0) (order nil) (length :min) (fft-size nil fft-size-p) (hop nil hop-p) (window :hann window-p) region (crossfade *default-crossfade*))`

Shapes CARRIER's spectral fine structure (pitch, harmonics, texture, and
phases) with MODULATOR's smooth spectral envelope extracted via the shared
True Envelope estimator. CROSS-SYNTHESISE reshapes CARRIER and never adds
MODULATOR's own sound; it brings out quiet, brief notes in the carrier. It
suits sustained, bright carriers with low notes and a speaking or singing
modulator. Drums work poorly on either side: to hear both sounds together, use
MIX (or MORPH-SPECTRUM).

CARRIER and MODULATOR must either both be SOUNDs (sharing sample rate and
channel count; returns a lazy SOUND) or both be SPECTRALs (sharing sample rate,
channel count, FFT size, hop, and window; returns a lazy SPECTRAL). When inputs
differ in length, :LENGTH :MIN (default) uses their overlapping prefix and
:LENGTH :MAX zero-pads the shorter input.

:AMOUNT (default 1.0) controls the blend from dry CARRIER (0) to full
cross-synthesis (1). It accepts a real number in [0, 1], an ENVELOPE (x-axis in
seconds, levels in [0, 1]), or a pure 1-argument function (or symbol naming one)
taking time in seconds and returning a real in [0, 1]. Any out-of-range or
non-finite value signals SOUND-ERROR. Because an amount function may run in any
order, more than once, and on any thread, it must be pure.

:DYNAMICS (default 0.0, real in [0, 1]) sets the exponent on CARRIER's own
relative dynamics (R_c / R_c_active_rms)^DYNAMICS: 0 follows MODULATOR's level
only, 0.5 keeps the square root of CARRIER's dynamics, and 1 keeps CARRIER's
full dynamics alongside MODULATOR's. Values outside [0, 1] or non-finite signal
SOUND-ERROR. No limiting is applied; high :DYNAMICS with percussive material
can produce peaks above 0 dBFS, so normalise or limit before writing an integer
file.

At static :AMOUNT 0, MODULATOR is never read and CARRIER is returned unmodified
over the output span (note that :LENGTH :MIN may shorten CARRIER when MODULATOR
is shorter). Carrier silence is judged relative to CARRIER's own peak level, so
attenuating CARRIER does not alter the result at :AMOUNT 1. Optional :ORDER
overrides the automatic pitch-following cepstral order (positive integer >= 4).

When inputs are SOUNDs, :FFT-SIZE defaults to the power of two nearest 43 ms
with :HOP FFT-SIZE/4. A time-domain onset gain (~10 ms short window compared
against the 2*FFT-SIZE overlap-add window, flat at exact 1.0 until the short
window drops more than 15 dB below the overlap-add window) suppresses STFT
pre-echo on the wet signal while keeping held low notes (such as 41 Hz
sawtooth, real bass, kick, and >=5% duty pulses), steady voices, and attacks
untouched; very narrow low-pitched pulses (<=2% duty at ~41 Hz) may still
trigger the gate between spikes. Dry/wet blending runs in the time domain so
:AMOUNT below 1 never gates the dry carrier. SPECTRAL-to-SPECTRAL chains do
not apply this time-domain onset gain; use :FFT-SIZE 1024 (with :HOP 256) when
tighter onsets are needed inside a spectral chain.

Optional :REGION (SOUND inputs only) applies cross-synthesis to the region of
CARRIER aligned with the prefix of MODULATOR, preserving the region's length
and signalling SOUND-ERROR if MODULATOR is shorter than the region. Annotations
(regions, marks, labels, and surviving loops) are carried from both inputs as
separate layers (like MIX), including at static :AMOUNT 0.

Examples (engine):

```lisp
(let* ((a (make-silence 0.05d0 :sample-rate 48000 :format :f64))
       (b (make-silence 0.05d0 :sample-rate 48000 :format :f64))
       (c (cross-synthesise a b :fft-size 64 :hop 16)))
  (list (soundp c) (sound-frames c)))
=> (T 2400)
(let* ((a (make-sound-from-arrays #(0.5d0 -0.5d0 0.25d0 -0.25d0) :sample-rate 48000 :format :f64))
       (b (make-silence (nami:samples 4) :sample-rate 48000 :format :f64))
       (c (cross-synthesise a b :amount 0.0d0 :fft-size 64 :hop 16)))
  (getf (compare-sounds a c) :max-abs-diff))
=> 0.0d0
```

### cut

`(sound start end)`

Returns a new SOUND with the span [START, END) removed from SOUND.
Regions before START stay fixed, regions spanning [START, END) shorten, and
regions after END shift earlier. A file loop that's cut into is dropped with a
warning.

Examples:

```lisp
(let ((s (make-sound-from-arrays #(10.0d0 20.0d0 30.0d0 40.0d0) :format :f64)))
  (aref (sound-samples (cut s (nami:samples 1) (nami:samples 3))) 0))
=> #(10.0d0 40.0d0)
```

### detect-onsets

`(sound &key (fft-size 1024) (hop 256) (window :hann) (threshold 1.5d0) (min-gap 0.05d0) (flux-floor 0.01d0) (min-relative 0.05d0) (local-window 8) region)`

Detects note/transient onsets in SOUND (or REGION) using half-wave rectified
spectral flux computed with the engine's own FFT and window functions through
the harness (NAMI-ENGINE/MEASURE:FFT-REAL and WINDOW). Returns a list of exact
integer onset frame positions.

Examples (engine):

```lisp
(let* ((sr 48000)
       (arr (make-array 24000 :element-type 'double-float :initial-element 0.0d0)))
  (loop for i from 4800 below 6000 do (setf (aref arr i) (* 0.8d0 (sin (* 0.1d0 i)))))
  (plusp (length (detect-onsets (make-sound-from-arrays arr :sample-rate sr :format :f64)))))
=> T
```

### detect-silence

`(sound &key (threshold-db -50.0d0) (min-duration 0.1d0))`

Detects spans of silence in SOUND where all channels stay below
THRESHOLD-DB (default -50 dBFS) for at least MIN-DURATION (seconds or
NAMI:SAMPLES). Returns a list of (START-FRAME END-FRAME) pairs.

Examples:

```lisp
(let ((arr (make-array 100 :element-type 'double-float :initial-element 0.0d0)))
  (loop for i from 30 below 60 do (setf (aref arr i) 0.5d0))
  (detect-silence (make-sound-from-arrays arr :sample-rate 1000 :format :f64)
                  :min-duration (nami:samples 10)))
=> ((0 30) (60 100))
```

### dither

`(sound &key (method :tpdf) (bits 16) (seed 20261220))`

Applies dithering to SOUND for target bit depth BITS (default 16).
METHOD must be :TPDF (default), :NOISE-SHAPED (5th-order F-weighted error
feedback), or :NONE (explicitly opts out of dithering for BITS-bit writes and
records :DITHER :NONE in the version history and SOUND-METADATA). :TPDF and
:NOISE-SHAPED mark the version as exact at BITS; :NONE records a depth-specific
opt-out at BITS (so writing at a higher depth still dithers unless already
exact). Exactness and the opt-out both survive any edit that doesn't change
sample values, such as TRIM, REVERSE-SOUND, JOIN-SOUNDS with another exact
sound, annotation edits, and TO-STEREO of a mono sound. Silence is exact at
every depth.

Examples:

```lisp
(let ((s (make-sound-from-arrays #(0.0d0 0.5d0) :format :f64)))
  (sound-frames (dither s :method :tpdf :bits 16)))
=> 2
```

### dither-noise-shaped

`(sound &key (bits 16) (seed 20261220))`

Returns a new SOUND version with deterministic 5th-order F-weighted
psychoacoustic noise-shaped dither applied for quantisation to BITS-bit signed
PCM (8, 16, 24, or 32). Pushes quantisation noise energy out of the sensitive
midband toward high frequencies, and marks the version as exact at BITS so
WRITE-SOUND at that depth skips re-dithering.

Examples:

```lisp
(let* ((s (make-sound-from-arrays #(0.0d0 0.25d0 -0.25d0) :format :f64))
       (d (dither-noise-shaped s :bits 16)))
  (list (sound-frames d) (second (member :method (sound-operation d)))))
=> (3 :NOISE-SHAPED)
```

### dither-tpdf

`(sound &key (bits 16) (seed 20261220))`

Returns a new SOUND version with deterministic TPDF dither applied for
quantisation to BITS-bit signed PCM (8, 16, 24, or 32). Evaluated lazily
piece by piece; results are identical regardless of chunk size.

Examples:

```lisp
(let* ((s (make-sound-from-arrays #(0.0d0 0.25d0 -0.25d0) :format :f64))
       (d (dither-tpdf s :bits 16)))
  (list (sound-frames d) (first (sound-operation d))))
=> (3 :DITHER)
```

### edit-spectrum

`(input fn &key (stateful nil) (fft-size nil fft-size-p) (hop nil hop-p) (window :hann window-p) region (crossfade *default-crossfade*))`

Applies user callback FN in-place to every STFT frame and channel of INPUT.

Two modes:
- Stateless (default, :STATEFUL NIL): pass a pure 3-argument function
  (LAMBDA (MAGS PHASES INFO) ...) when each frame depends only on its own
  bins and INFO. MAGS and PHASES are mutable
  (SIMPLE-ARRAY DOUBLE-FLOAT (BIN-COUNT)) vectors reused across frames (so copy
  them with e.g. COPY-SEQ if a callback retains a previous frame instead of
  keeping the vector reference), and INFO is the plist
  (:FRAME :TIME :CHANNEL :CHANNELS :RATE :FFT-SIZE :HOP :BIN-HZ :FRAME-COUNT).
  Without :STATEFUL T, FN may run on another thread, in any frame order, and
  more than once for the same frame (under :LOCAL chunked resynthesis or cache
  eviction).
- Stateful (:STATEFUL T): pass a 0-argument maker function
  (LAMBDA () (LET ((STATE ...)) (LAMBDA (MAGS PHASES INFO) ...)))
  when the edit carries state from earlier frames (such as an exponential
  spectral tail or moving smoother). The maker is called once at frame 0 for
  each sequential run so every run starts with fresh, isolated state — retries
  after errors or cancellation, repeated reads, and concurrent threads never
  corrupt each other, and streaming memory stays O(FFT-SIZE).
  IMPORTANT: allocate mutable state INSIDE the maker, not outside it; creating
  shared mutable state outside the maker breaks replay, retries, and thread
  safety. Also keep one state slot per channel indexed by (GETF INFO :CHANNEL),
  because the frame function is called once per channel on each frame — sharing
  one buffer across channels leaks one channel's state into the other. On a
  SPECTRAL object, random-access SPECTRAL-FRAME replays from frame 0 with a
  fresh maker call on cache misses.

A mismatch between FN and :STATEFUL (e.g. a 3-argument function with
:STATEFUL T, or a 0-argument maker without :STATEFUL T) signals SOUND-ERROR.

After the frame function returns, negative magnitudes are clamped to 0.0d0,
any NaN or +-Inf in MAGS or PHASES signals SOUND-ERROR, and the DC/Nyquist
zero-imaginary invariant (phase 0 or pi) is enforced. Errors signalled by FN
propagate cleanly without poisoning the cache.

When INPUT is a SOUND, :FFT-SIZE defaults to the power of two nearest 43 ms
(1024 at 22.05 kHz, 2048 at 44.1/48 kHz, 4096 at 96 kHz) with :HOP FFT-SIZE/4.
Polymorphic: accepts a SOUND (returning a lazy SOUND, optionally scoped by
:REGION with :CROSSFADE) or a SPECTRAL (returning a lazy SPECTRAL; :REGION,
:FFT-SIZE, :HOP, and :WINDOW signal SOUND-ERROR on SPECTRAL input). Regions,
marks, labels, and loops stay in place (or remain dropped if upstream was
synthetic). PCM exactness is dropped.

Examples (engine):

```lisp
;; Stateless (default): pure 3-argument (mags phases info) function
(let* ((s (make-sound-from-arrays #(0.5d0 -0.5d0 0.25d0 -0.25d0) :sample-rate 48000 :format :f64))
       (e (edit-spectrum s (lambda (mags phases info)
                             (declare (ignore phases info))
                             (dotimes (k (length mags))
                               (setf (aref mags k) (* 0.5d0 (aref mags k)))))
                         :fft-size 64 :hop 16)))
  (list (soundp e) (sound-frames e)))
=> (T 4)

;; Stateful (:stateful t): 0-argument maker with per-channel state
(let* ((s (make-sound-from-arrays #(0.5d0 -0.5d0 0.25d0 -0.25d0) :sample-rate 48000 :format :f64))
       (e (edit-spectrum s (lambda ()
                             (let ((prev nil))
                               (lambda (mags phases info)
                                 (declare (ignore phases))
                                 (unless prev
                                   (setf prev (make-array (getf info :channels) :initial-element nil)))
                                 (let* ((c (getf info :channel))
                                        (pm (aref prev c)))
                                   (if pm
                                       (dotimes (k (length mags))
                                         (let ((v (max (aref mags k) (* 0.8d0 (aref pm k)))))
                                           (setf (aref mags k) v (aref pm k) v)))
                                       (setf (aref prev c) (copy-seq mags)))))))
                         :stateful t :fft-size 64 :hop 16)))
  (list (soundp e) (sound-frames e)))
=> (T 4)
```

### envelope-at

`(env time)`

Evaluates ENVELOPE at TIME seconds (double-float), clamping outside [0, duration].

Examples:

```lisp
(envelope-at (make-envelope '(0 1 0) '(0.5 0.5)) 0.25d0)
=> 0.5d0
```

### envelope-curves

`(instance)`

Returns the vector of per-segment curve descriptors of ENVELOPE.

Examples:

```lisp
(envelope-curves (make-envelope '(0 1 0) '(0.5 0.5) :curves :cosine))
=> #(:COSINE :COSINE)
```

### envelope-duration

`(env)`

Returns the total duration of ENVELOPE in seconds as a double-float.

Examples:

```lisp
(envelope-duration (make-envelope '(0 1 0) '(0.25 0.75)))
=> 1.0d0
```

### envelope-levels

`(instance)`

Returns the vector of breakpoint levels of ENVELOPE.

Examples:

```lisp
(envelope-levels (make-envelope '(0 1 0) '(0.5 0.5)))
=> #(0.0d0 1.0d0 0.0d0)
```

### envelope-p

`(object)`

Returns T if OBJECT is an ENVELOPE, else NIL.

Examples:

```lisp
(envelope-p (make-envelope '(0 1) '(1)))
=> T
```

### envelope-times

`(instance)`

Returns the vector of segment durations (in seconds) of ENVELOPE.

Examples:

```lisp
(envelope-times (make-envelope '(0 1 0) '(0.25 0.75)))
=> #(0.25d0 0.75d0)
```

### eval-async

`(sound &key (start 0) end)`

Starts background evaluation of SOUND over [START, END) and returns a
SOUND-FUTURE. Use AWAIT-SOUND to get the channel arrays, FUTURE-PROGRESS to
inspect progress, and CANCEL-FUTURE to cancel.

Examples:

```lisp
(let* ((s (make-sound-from-arrays #(0.25 0.75) :format :f64))
       (f (eval-async s)))
  (aref (await-sound f) 0))
=> #(0.25d0 0.75d0)
```

### export-audacity-labels

`(sound path &key (include :all))`

Exports SOUND's regions, marks, and/or labels to PATH in Audacity
tab-separated format (start_sec<TAB>end_sec<TAB>text) and returns PATH.
INCLUDE may be :ALL (default), :REGIONS, :MARKS, or :LABELS.

Examples:

```lisp
(let* ((tmp (merge-pathnames "nami-sound-doc-export-labels.txt" (uiop:temporary-directory)))
       (s (add-region (make-sound-from-arrays (make-array 48000 :initial-element 0.0) :sample-rate 48000)
                      "intro" 0 1/2)))
  (unwind-protect
       (progn
         (export-audacity-labels s tmp :include :regions)
         (and (probe-file tmp) t))
    (when (probe-file tmp) (delete-file tmp))))
=> T
```

### extract-envelope

`(sound &key (follower :rms) (window 0.02d0) (hop 0.01d0) (attack 0.005d0) (release 0.05d0))`

Extracts an amplitude ENVELOPE from SOUND. FOLLOWER may be :RMS (default),
:PEAK, or :AR (attack/release follower). WINDOW, HOP, ATTACK, and RELEASE are
in seconds (or NAMI:SAMPLES).

Examples:

```lisp
(let* ((s (make-sound-from-arrays (make-array 4800 :element-type 'double-float :initial-element 0.5d0)
                                  :sample-rate 48000 :format :f64))
       (e (extract-envelope s :follower :peak :window 0.01d0 :hop 0.01d0)))
  (envelope-at e 0.05d0))
=> 0.5d0
```

### fade

`(sound &key (in 0) (out 0) (curve :cosine) region (crossfade 0))`

Applies a fade-in of IN and/or fade-out of OUT (seconds or NAMI:SAMPLES)
to SOUND (or REGION) using CURVE (:LINEAR, :COSINE, :EXP, :LOG, :EQUAL-POWER,
or a numeric curvature).

Examples:

```lisp
(let* ((s (make-sound-from-arrays #(1.0d0 1.0d0 1.0d0 1.0d0) :format :f64))
       (f (fade s :in (nami:samples 2) :curve :linear)))
  (aref (aref (sound-samples f) 0) 0))
=> 0.0d0
```

### fade-in

`(sound duration &key (curve :cosine) region (crossfade 0))`

Applies a fade-in of DURATION (seconds or NAMI:SAMPLES) to SOUND (or REGION).

Examples:

```lisp
(let* ((s (make-sound-from-arrays #(1.0d0 1.0d0 1.0d0 1.0d0) :format :f64))
       (f (fade-in s (nami:samples 4) :curve :linear)))
  (aref (aref (sound-samples f) 0) 0))
=> 0.0d0
```

### fade-out

`(sound duration &key (curve :cosine) region (crossfade 0))`

Applies a fade-out of DURATION (seconds or NAMI:SAMPLES) to SOUND (or REGION).

Examples:

```lisp
(let* ((s (make-sound-from-arrays #(1.0d0 1.0d0 1.0d0 1.0d0) :format :f64))
       (f (fade-out s (nami:samples 4) :curve :linear)))
  (aref (aref (sound-samples f) 0) 3))
=> 0.0d0
```

### filter-spectrum

`(input shape &key (unit :linear) (interp :log) (time-varying nil) (fft-size nil fft-size-p) (hop nil hop-p) (window :hann window-p) region (crossfade *default-crossfade*))`

Shapes the magnitude spectrum of INPUT by a zero-phase frequency response
SHAPE while leaving phases untouched (preserving stereo imaging).

SHAPE may be given in three forms:
- A non-empty breakpoint list '((FREQ GAIN) ...) with non-decreasing
  frequencies in Hz (clamped flat outside the endpoints). :INTERP :LOG
  (default) interpolates along log-frequency (falling back to linear on
  segments starting at 0 Hz, giving exact dB/octave slopes in :UNIT :DB);
  :INTERP :LINEAR interpolates linearly in Hz.
- A NAMI-SOUND:ENVELOPE whose x-axis is frequency in Hz directly (evaluated
  via ENVELOPE-AT at each bin frequency).
- A function of (FREQ-HZ) returning the gain at FREQ-HZ, or with
  :TIME-VARYING T a function of (FREQ-HZ TIME-SEC) evaluated per STFT frame
  at the frame-centre time in seconds (within the sound or :REGION).

:UNIT is :LINEAR (default; gains must be finite and >= 0) or :DB (finite
decibels; <= -120 dB maps to 0.0). Non-finite gains (NaN/Inf) or negative
linear gains signal SOUND-ERROR.

When INPUT is a SOUND, :FFT-SIZE defaults to the power of two nearest 43 ms
(1024 at 22.05 kHz, 2048 at 44.1/48 kHz, 4096 at 96 kHz) with :HOP FFT-SIZE/4,
giving ~23 Hz bin spacing at 48 kHz while keeping circular time spread modest.
Steep edges spread hits symmetrically (pre- and post-ringing) across the STFT
frame and can wrap around the frame boundary. At the default 43 ms size
(2048 at 48 kHz), transitions at least ~200 Hz wide (about 8-10 bins; roughly
<= 48 dB/oct above 2 kHz or <= 24 dB/oct around 500 Hz) keep circular
wrap-around below -60 dB and -40 dB pre-ringing under ~4 ms. Brick-wall steps
spread to +-21 ms at -60 dB (-50 dB wrap-around) and narrow < 100 Hz notches
or bandpasses wrap across the frame (-17 to -29 dB); use a larger :FFT-SIZE or
wider transitions on percussive material.

Polymorphic: accepts a SOUND (returning a lazy piece-by-piece :LOCAL SOUND,
optionally scoped by :REGION with :CROSSFADE) or a SPECTRAL (returning a lazy
SPECTRAL; :REGION, :FFT-SIZE, :HOP, and :WINDOW signal SOUND-ERROR on SPECTRAL
input). Regions, marks, labels, and loops stay in place (or remain dropped if
upstream was synthetic). PCM exactness is dropped.

Examples (engine):

```lisp
(let* ((s (make-sound-from-arrays #(0.5d0 -0.5d0 0.25d0 -0.25d0) :sample-rate 48000 :format :f64))
       (f (filter-spectrum s '((0 1.0) (24000 1.0)) :fft-size 64 :hop 16)))
  (list (soundp f) (sound-frames f)))
=> (T 4)
```

### find-label

`(sound name)`

Returns the first SOUND-LABEL named NAME in SOUND, or NIL if not found.

Examples:

```lisp
(let ((s (add-label (make-sound-from-arrays (make-array 100 :initial-element 0.0))
                    :l (nami:samples 10) :end (nami:samples 30) :text "part")))
  (label-text (find-label s :l)))
=> "part"
```

### find-mark

`(sound name)`

Returns the first MARK named NAME in SOUND, or NIL if not found.

Examples:

```lisp
(let* ((s (add-mark (make-sound-from-arrays (make-array 100 :initial-element 0.0))
                    :m (nami:samples 25))))
  (mark-position (find-mark s :m)))
=> 25
```

### find-region

`(sound name)`

Returns the unique REGION named NAME in SOUND, or NIL if none matches.
If more than one region shares NAME (e.g. after JOIN-SOUNDS or REPEAT), signals
INVALID-REGION naming all matching spans, with a USE-FIRST restart that returns
the earliest match in start-frame order. Inspect (SOUND-REGIONS SOUND) to access
all occurrences directly.

Examples:

```lisp
(let* ((s (make-sound-from-arrays (make-array 100 :initial-element 0.0)))
       (s2 (add-region s :a (nami:samples 10) (nami:samples 50))))
  (region-end (find-region s2 :a)))
=> 50
```

### find-snapshot

`(sound name)`

Searches SOUND's history for the most recent version tagged NAME by SNAPSHOT.
Returns that SOUND version, or NIL if not found.

Examples:

```lisp
(let* ((s0 (make-sound-from-arrays #(0 1)))
       (s1 (snapshot s0 :base))
       (s2 (snapshot s1 :next)))
  (eq (find-snapshot s2 :base) s1))
=> T
```

### find-sound

`(name)`

Returns the SOUND registered under NAME, or NIL if not registered.

Examples:

```lisp
(progn
  (defsound :doc-find-ex (make-sound-from-arrays #(0 1)))
  (prog1 (soundp (find-sound :doc-find-ex))
    (remove-sound :doc-find-ex)))
=> T
```

### frames->seconds

`(frames sample-rate)`

Converts integer FRAMES at SAMPLE-RATE (Hz) to exact rational seconds.

Examples:

```lisp
(frames->seconds 24000 48000)
=> 1/2
```

### freeze-spectrum

`(input &key (at 0) (duration nil) (span 0) (phase :coherent) (seed 20261220) (channel-link t) (fft-size nil fft-size-p) (hop nil hop-p) (window :hann window-p) region (crossfade *default-crossfade*))`

Freezes the spectrum of INPUT at time AT (any time spec accepted by
TIME->FRAMES, default 0; relative to the start of the region when :REGION is
given) for DURATION (defaults to INPUT's duration).
:SPAN (default 0) optionally averages RMS magnitudes and tracked frequencies
over a small time span around AT.

To avoid zero-padded boundary frames (which attenuate level and skew tracked
frequencies), capture clamps to the first/last fully filled STFT frame. At the
default :FFT-SIZE 4096 and :HOP 1024 (48 kHz), :AT 0 captures about 64 ms in
(skipping the first ~21 ms; the end behaves the same way). Pass a smaller
:FFT-SIZE to capture closer to the start or end.

:PHASE selects how synthesis phases evolve:
- :COHERENT (default) — ties each tonal peak's mainlobe to the peak's tracked
  instantaneous frequency while preserving starting phase differences (steady
  envelope and exact pitch without inter-bin beating), and smoothly blends
  non-tonal/noisy bins to seeded random phases (from :SEED) so noise stays
  diffuse without ringing;
- :RANDOM — assigns deterministic uniform random phases from :SEED (SplitMix64)
  across all bins for a diffuse texture.
:CHANNEL-LINK T (default) preserves inter-channel phase differences across
channels in both :COHERENT and :RANDOM modes.

When INPUT is a SOUND, :FFT-SIZE defaults to the power of two nearest 85 ms
(2048 at 22.05 kHz, 4096 at 44.1/48 kHz, 8192 at 96 kHz) with :HOP FFT-SIZE/4;
at 44.1/48 kHz use :FFT-SIZE 8192 for close steady notes (about 23-33 Hz apart,
which can otherwise turn to noise) and for single notes up to about 60 Hz.

Polymorphic: accepts a SOUND (returning a lazy SOUND, optionally scoped by
:REGION with :CROSSFADE) or a SPECTRAL (returning a lazy SPECTRAL with
O(1) closed-form SPECTRAL-FRAME; :REGION, :FFT-SIZE, :HOP, and :WINDOW signal
SOUND-ERROR on SPECTRAL input).

Whole-sound freeze drops regions, marks, labels, exactness, and emits one
warning for dropped loops. Inside :REGION, prefix annotations stay in place,
suffix annotations shift by the length change, interior annotations are dropped,
straddling regions/labels split at the frozen region, and any loop touching the
frozen region drops with one warning.

Examples (engine):

```lisp
(let* ((s (make-silence 0.1d0 :sample-rate 48000 :format :f64))
       (f (freeze-spectrum s :at 0.02d0 :duration 0.25d0 :fft-size 64 :hop 16)))
  (list (soundp f) (sound-frames f)))
=> (T 12000)
```

### future-progress

`(future)`

Returns the progress of SOUND-FUTURE as a double-float in [0.0d0, 1.0d0].

Examples:

```lisp
(let* ((s (make-sound-from-arrays #(0.0 0.5)))
       (f (eval-async s)))
  (await-sound f)
  (future-progress f))
=> 1.0d0
```

### gain

`(sound amount &key (unit :db) region (crossfade *default-crossfade*))`

Scales SOUND (or REGION) by AMOUNT. UNIT is :DB (default) or :LINEAR.

Examples:

```lisp
(let ((s (make-sound-from-arrays #(0.5d0 -0.5d0) :format :f64)))
  (aref (sound-samples (gain s 2.0d0 :unit :linear)) 0))
=> #(1.0d0 -1.0d0)
```

### gate-spectrum

`(input threshold &key (mode :db) (floor -18.0d0) (knee 6.0d0) (release 0.06d0) (freq-smooth 2) (channel-link t) (fft-size nil fft-size-p) (hop nil hop-p) (window :hann window-p) region (crossfade *default-crossfade*))`

Attenuates quiet STFT bins below THRESHOLD (in dB) while leaving louder bins
and all phases untouched (zero-phase, preserving stereo imaging).

Bin levels are calibrated by coherent window gain (a 0 dBFS full-scale sinusoid
reads 0 dBFS regardless of :FFT-SIZE or :WINDOW):
- :MODE :DB (default) compares each bin directly against THRESHOLD in dBFS
  (finite real in [-1000, 1000]).
- :MODE :RELATIVE compares each bin against (frame-peak-dBFS + THRESHOLD), so
  negative values (e.g. -24) keep bins within 24 dB of each frame's loudest bin.

Musical-noise (ringing) and tail-breakup protections:
- :FLOOR (default -18 dB, finite real in [-1000, 0]) controls how much hiss or
  room noise remains in pauses: an even low bed masks stray noise peaks instead
  of exposing them against silence. Lowering :FLOOR cuts pauses deeper but
  brings back stray-peak ringing (trade-off: -12 dB is gentler, -24 dB is
  quieter, -80 or <= -120 dB gives deep/hard silence; <= -120 dB maps to exact
  0.0; 0 dB leaves the signal unchanged).
- :KNEE (default 6 dB, finite real in [0, 1000]) applies a C1-smooth quadratic
  soft knee over [THRESHOLD - KNEE/2, THRESHOLD + KNEE/2] on the detector level,
  joining 0 dB above the knee to a smooth downward-expansion slope (24 / KNEE
  dB/dB, i.e. 4 dB/dB at default 6 dB, -3 dB when the detector is at THRESHOLD)
  down to :FLOOR. :KNEE 0 selects a hard binary gate.
- :FREQ-SMOOTH (default 2, non-negative integer, clamped to bin-count - 1)
  applies a triangular-weighted power average over +-FREQ-SMOOTH bins on the
  detector before thresholding to suppress isolated single-bin noise spikes.
  Because this averages a tone's power with its quieter neighbouring bins, at
  the defaults a steady tone exactly at THRESHOLD loses about 15 dB (about
  5.8 dB with :FREQ-SMOOTH 0), reaches -3 dB about 4 dB above THRESHOLD, and
  passes untouched from about 8 dB above THRESHOLD.
- Steadier detector (asymmetric power EMA when :RELEASE > 0: 45 ms while opening
  so stray hiss peaks do not ring, 15 ms while closing so beating partials stay
  smooth while hiss tails after words settle quickly), blending smoothly to
  instantaneous power over [THRESHOLD .. THRESHOLD + 4 dB] so hits and onsets
  open immediately. Very quiet hits only a few dB above THRESHOLD after silence
  can still be softened on their attack while opening steadying blends out.
- :RELEASE (default 0.060 s, must be >= 0) applies exponential linear-gain decay
  when bins close so noise does not chatter and reverb tails or piano fades
  stay smooth. For noisy speech with crisp pauses and consonants, pass
  :RELEASE 0.03. Opening is immediate (no attack lag, relying on WOLA window
  overlap) so quiet hits after silence keep their attack.
- :CHANNEL-LINK T (default) uses the maximum detector power across channels and
  applies one shared gain curve so stereo ILD/ITD stay locked and hard-panned
  sources read the same dBFS level as mono.

When INPUT is a SOUND, :FFT-SIZE defaults to the power of two nearest 43 ms
(1024 at 22.05 kHz, 2048 at 44.1/48 kHz, 4096 at 96 kHz) with :HOP FFT-SIZE/4.
Computes piece by piece (:LOCAL) using cached 64-frame checkpoints when upstream
supports random frame access; keep *CACHE-BUDGET-MB* large enough to hold at
least one 64-frame block (about 0.5 MB at default :FFT-SIZE 2048 in :F32; the
default 256 MB is ample even at :FFT-SIZE 262144), or every frame misses the
cache and replays its block from frame 0, making evaluation very slow.
Polymorphic: accepts a SOUND (optionally scoped by
:REGION with :CROSSFADE) or a SPECTRAL (returning a lazy SPECTRAL; :REGION,
:FFT-SIZE, :HOP, and :WINDOW signal SOUND-ERROR on SPECTRAL input). Regions,
marks, labels, and loops stay in place (or remain dropped if upstream was
synthetic). PCM exactness is dropped.

Examples (engine):

```lisp
(let* ((s (make-sound-from-arrays #(0.5d0 -0.5d0 0.25d0 -0.25d0) :sample-rate 48000 :format :f64))
       (g (gate-spectrum s -40.0d0 :fft-size 64 :hop 16)))
  (list (soundp g) (sound-frames g)))
=> (T 4)
```

### history

`(sound)`

Returns the list of SOUND versions from the root version to SOUND, oldest first.

Examples:

```lisp
(let* ((s0 (make-sound-from-arrays #(0 1)))
       (s1 (snapshot s0 :v1)))
  (length (history s1)))
=> 2
```

### import-audacity-labels

`(sound path)`

Imports an Audacity tab-separated label file (start<TAB>end<TAB>text in
seconds) from PATH and returns a new SOUND version with the imported regions,
marks, and labels attached.

Examples:

```lisp
(let* ((tmp (merge-pathnames "nami-sound-doc-labels.txt" (uiop:temporary-directory)))
       (s (make-sound-from-arrays (make-array 48000 :initial-element 0.0) :sample-rate 48000)))
  (unwind-protect
       (progn
         (with-open-file (out tmp :direction :output :if-exists :supersede)
           (format out "0.100000~C0.500000~Cverse~%" #\Tab #\Tab))
         (let ((s2 (import-audacity-labels s tmp)))
           (region-name (first (sound-regions s2)))))
    (when (probe-file tmp) (delete-file tmp))))
=> "verse"
```

### impose-envelope

`(sound env &key region (crossfade *default-crossfade*))`

Multiplies SOUND (or REGION) sample-by-sample by ENVELOPE evaluated at each
frame's time in seconds. Evaluated lazily as :LOCAL.

Examples:

```lisp
(let* ((s (make-sound-from-arrays (make-array 1000 :element-type 'double-float :initial-element 1.0d0)
                                  :sample-rate 1000 :format :f64))
       (e (make-envelope '(0 1) '(1)))
       (res (impose-envelope s e)))
  (aref (aref (sound-samples res) 0) 500))
=> 0.5d0
```

### insert

`(sound other at)`

Inserts SOUND OTHER into SOUND at time or sample position AT, shifting
everything at or after AT later by (SOUND-FRAMES OTHER).

Examples:

```lisp
(let ((a (make-sound-from-arrays #(1.0d0 2.0d0) :format :f64))
      (b (make-sound-from-arrays #(9.0d0) :format :f64)))
  (aref (sound-samples (insert a b (nami:samples 1))) 0))
=> #(1.0d0 9.0d0 2.0d0)
```

### iterate

`(sound count &key (delay nil) (gain-decay 1.0d0) (jitter 0) (seed 20261220))`

CDP-style iterate: repeats SOUND COUNT times with onset spacing DELAY
(seconds or NAMI:SAMPLES; defaults to SOUND's length), per-iteration linear
amplitude multiplier GAIN-DECAY (default 1.0), and optional deterministic
onset JITTER (max random shift in seconds or NAMI:SAMPLES). The copies are
added together, so the regions of each are tracked separately (compare REPEAT).
With the default spacing, gain and jitter it's the same as REPEAT.

Examples:

```lisp
(let ((s (make-sound-from-arrays #(1.0d0 1.0d0) :format :f64)))
  (aref (sound-samples (iterate s 3 :gain-decay 0.5d0)) 0))
=> #(1.0d0 1.0d0 0.5d0 0.5d0 0.25d0 0.25d0)
```

### join-sounds

`(sounds &key (crossfade 0))`

Concatenates a non-empty list of compatible SOUNDS in order. When CROSSFADE
is 0 (default), joins cleanly in a single step; when positive, uses
overlapping raised-cosine crossfades of CROSSFADE seconds.

Examples:

```lisp
(let ((a (make-sound-from-arrays #(1.0d0 2.0d0) :format :f64))
      (b (make-sound-from-arrays #(3.0d0 4.0d0) :format :f64)))
  (aref (sound-samples (join-sounds (list a b))) 0))
=> #(1.0d0 2.0d0 3.0d0 4.0d0)
```

### label-end

`(instance)`

Returns the end frame (integer) of LABEL.

Examples:

```lisp
(label-end (make-label :a 10 :end 20))
=> 20
```

### label-name

`(instance)`

Returns the name of LABEL.

Examples:

```lisp
(label-name (make-label :a 0))
=> :A
```

### label-p

`(object)`

Returns T if OBJECT is a LABEL, else NIL.

Examples:

```lisp
(label-p (make-label :l 0 :text "hi"))
=> T
```

### label-start

`(instance)`

Returns the start frame (integer) of LABEL.

Examples:

```lisp
(label-start (make-label :a 10 :end 20))
=> 10
```

### label-text

`(instance)`

Returns the text string of LABEL.

Examples:

```lisp
(label-text (make-label :a 10 :text "downbeat"))
=> "downbeat"
```

### limit-true-peak

`(sound &key (ceiling -1.0d0) (lookahead 0.005d0) (release 0.05d0) region (crossfade *default-crossfade*))`

Applies a stereo/multi-channel linked look-ahead brickwall limiter to SOUND
(or REGION) using the maximum of an 8x 32-tap Kaiser-windowed sinc detector and
the standard 4x 16-tap BS.1770 true-peak detector (the same filter used by
TRUE-PEAK). Keeps BS.1770 4x true-peak within CEILING (dBTP, default -1.0); an
ideal reconstruction can still go up to about 0.4 dB over on material with
strong high frequencies (more for full-band noise), so a ceiling such as
-1 dBTP leaves sensible headroom. LOOKAHEAD (default 5 ms) and RELEASE (default
50 ms) may be seconds or NAMI:SAMPLES. Signals below CEILING pass unchanged
(gain 1.0). Evaluated as :ANALYSE-LOCAL; exactness is dropped.

Examples:

```lisp
(let* ((s (make-silence 0.05d0 :sample-rate 48000 :format :f64))
       (l (limit-true-peak s :ceiling -1.0d0)))
  (aref (aref (sound-samples l) 0) 0))
=> 0.0d0
```

### list-sounds

`nil`

Returns a list of all currently registered named sound keys.

Examples:

```lisp
(listp (list-sounds))
=> T
```

### load-rubberband-library

`nil`

Loads librubberband lazily and resolves its C symbols, returning the loaded
path or soname string. Thread-safe. Respects *LIBRUBBERBAND-PATH* when non-NIL;
otherwise searches standard platform paths. Signals NATIVE-LIBRARY-NOT-FOUND
with a USE-LIBRARY-PATH restart if librubberband cannot be loaded.

Examples:

```lisp
(stringp (load-rubberband-library))
=> T
```

### load-samplerate-library

`nil`

Loads libsamplerate lazily and resolves its C symbols, returning the loaded
path or soname string. Thread-safe. Respects *LIBSAMPLERATE-PATH* when non-NIL;
otherwise searches standard platform paths. Signals NATIVE-LIBRARY-NOT-FOUND
with a USE-LIBRARY-PATH restart if libsamplerate cannot be loaded.

Examples:

```lisp
(stringp (load-samplerate-library))
=> T
```

### load-sndfile-library

`nil`

Loads libsndfile lazily and resolves its C symbols, returning the loaded
path or soname string. Thread-safe. Respects *LIBSNDFILE-PATH* when non-NIL;
otherwise searches standard platform paths. Signals NATIVE-LIBRARY-NOT-FOUND
with a USE-LIBRARY-PATH restart if libsndfile cannot be loaded.

Examples:

```lisp
(stringp (load-sndfile-library))
=> T
```

### loop-sound

`(sound duration)`

Loops SOUND to exact DURATION (seconds or NAMI:SAMPLES).

Examples:

```lisp
(let ((s (make-sound-from-arrays #(1.0d0 2.0d0 3.0d0) :format :f64)))
  (aref (sound-samples (loop-sound s (nami:samples 5))) 0))
=> #(1.0d0 2.0d0 3.0d0 1.0d0 2.0d0)
```

### loudness

`(sound &key region)`

Computes EBU R128 / ITU-R BS.1770-4 loudness metrics for SOUND (or REGION).
Returns a property list with keys:
- :INTEGRATED     — gated integrated loudness in LUFS, or NIL if shorter than
                    400 ms or all blocks fall below the -70 LUFS absolute gate;
- :MOMENTARY-MAX  — maximum 400 ms momentary loudness in LUFS, or NIL;
- :SHORT-TERM-MAX — maximum 3 s short-term loudness in LUFS, or NIL if shorter
                    than 3 s or silent;
- :MOMENTARY      — vector of 400 ms momentary loudness values (100 ms hop,
                    NIL for silent blocks);
- :SHORT-TERM     — vector of 3 s short-term loudness values (100 ms hop,
                    NIL for silent blocks);
- :TRUE-PEAK      — 4x oversampled true peak in dBTP, or NIL if silent/empty;
- :LRA            — loudness range in LU (EBU Tech 3342), or NIL.

Examples:

```lisp
(getf (loudness (make-silence 1.0d0 :sample-rate 48000 :format :f64)) :integrated)
=> NIL
```

### make-envelope

`(levels times &key (curves :linear))`

Constructs an ENVELOPE from LEVELS (sequence of N+1 reals), TIMES (sequence
of N non-negative durations in seconds), and CURVES (a single curve descriptor
or sequence of N curve descriptors; default :LINEAR).

Examples:

```lisp
(envelope-at (make-envelope '(0 1 0) '(1 1)) 0.5d0)
=> 0.5d0
```

### make-label

`(name start &key (end start) (text ""))`

Constructs a LABEL from integer frame START to END (default START) with TEXT.

Examples:

```lisp
(label-text (make-label :p 100 :text "drop"))
=> "drop"
```

### make-mark

`(name position &key text)`

Constructs a named MARK at integer frame POSITION.

Examples:

```lisp
(mark-position (make-mark :onset 440))
=> 440
```

### make-region

`(name start end &key channels text)`

Constructs a named REGION over integer frames [START, END).

Examples:

```lisp
(region-name (make-region :chorus 100 200))
=> :CHORUS
```

### make-selection

`(start end &key channels)`

Constructs a SELECTION over integer frames [START, END) with optional CHANNELS.
Signals INVALID-REGION if START > END or any index is negative.

Examples:

```lisp
(selection-end (make-selection 100 500 :channels '(0 1)))
=> 500
```

### make-silence

`(duration &key (sample-rate 48000) (channels 1) (format :f32))`

Creates a lazy root SOUND of silence lasting DURATION (seconds or NAMI:SAMPLES).

Examples:

```lisp
(let ((s (make-silence (nami:samples 4) :sample-rate 48000 :format :f64)))
  (aref (sound-samples s) 0))
=> #(0.0d0 0.0d0 0.0d0 0.0d0)
```

### make-sound-from-arrays

`(channels &key (sample-rate 48000) (format :f32) metadata regions marks labels)`

Creates an immutable root SOUND from CHANNELS. CHANNELS may be a single
1D sequence (mono) or a non-empty list of equal-length 1D sequences (one per
channel). Data is copied into :F32 (default) or :F64 storage so later mutation
of the caller's arrays does not affect the sound.

Examples:

```lisp
(let ((s (make-sound-from-arrays (list #(0.0 0.5) #(0.5 0.0)) :sample-rate 48000)))
  (list (sound-channels s) (sound-frames s) (sound-rate s)))
=> (2 2 48000)
```

### mark-name

`(instance)`

Returns the name of MARK.

Examples:

```lisp
(mark-name (make-mark :hit 10))
=> :HIT
```

### mark-p

`(object)`

Returns T if OBJECT is a MARK, else NIL.

Examples:

```lisp
(mark-p (make-mark :m 0))
=> T
```

### mark-position

`(instance)`

Returns the integer frame position of MARK.

Examples:

```lisp
(mark-position (make-mark :hit 10))
=> 10
```

### mark-text

`(instance)`

Returns the optional text of MARK, or NIL.

Examples:

```lisp
(mark-text (make-mark :hit 10 :text "kick"))
=> "kick"
```

### merge-channels

`(sounds)`

Combines a non-empty list of SOUNDS (with equal sample rate and frame count)
into a single multi-channel SOUND by stacking their channels in order. Regions
of each sound stay on the channels they came from; a region that is the same on
several channels, as after SPLIT-CHANNELS, becomes one again. Marks, labels and
loops of every sound are kept.

Examples:

```lisp
(let ((l (make-sound-from-arrays #(1.0d0 2.0d0) :format :f64))
      (r (make-sound-from-arrays #(3.0d0 4.0d0) :format :f64)))
  (sound-channels (merge-channels (list l r))))
=> 2
```

### mix

`(sounds &key gains)`

Mixes a non-empty list of compatible SOUNDS by summing their samples (length
is the maximum of the inputs). Optional GAINS is a list of linear scale factors
(one per sound, default 1.0). The regions of each sound are tracked separately.

Examples:

```lisp
(let ((a (make-sound-from-arrays #(0.25d0 0.5d0) :format :f64))
      (b (make-sound-from-arrays #(0.5d0 -0.25d0) :format :f64)))
  (aref (sound-samples (mix (list a b))) 0))
=> #(0.75d0 0.25d0)
```

### normalize-loudness

`(sound &key (target-lufs -23.0d0) region (crossfade *default-crossfade*))`

Loudness-normalises SOUND (or REGION) so its EBU R128 integrated loudness
equals TARGET-LUFS (default -23.0 LUFS). Sounds whose integrated loudness is
undefined (silent, shorter than 400 ms, or below the -70 LUFS absolute gate)
are left unchanged. Evaluated as :ANALYSE-LOCAL.

Examples:

```lisp
(let* ((s (make-silence 1.0d0 :sample-rate 48000 :format :f64))
       (n (normalize-loudness s :target-lufs -14.0d0)))
  (aref (aref (sound-samples n) 0) 0))
=> 0.0d0
```

### normalize-peak

`(sound &key (target-db 0.0d0) region (crossfade *default-crossfade*))`

Peak-normalises SOUND (or REGION) so its maximum absolute sample equals
TARGET-DB (default 0.0 dBFS). Silent sounds are left unchanged. Evaluated as
:ANALYSE-LOCAL (one cached scan, then piecewise pull).

Examples:

```lisp
(let ((s (make-sound-from-arrays #(0.25d0 -0.5d0) :format :f64)))
  (aref (sound-samples (normalize-peak s :target-db 0.0d0)) 0))
=> #(0.5d0 -1.0d0)
```

### normalize-rms

`(sound &key (target-db -18.0d0) region (crossfade *default-crossfade*))`

RMS-normalises SOUND (or REGION) so its overall RMS (relative to 1.0)
equals TARGET-DB (default -18.0 dBFS). Silent sounds are left unchanged.
Evaluated as :ANALYSE-LOCAL.

Examples:

```lisp
(let* ((s (make-sound-from-arrays #(0.5d0 0.5d0 0.5d0 0.5d0) :format :f64))
       (n (normalize-rms s :target-db 0.0d0)))
  (aref (sound-samples n) 0))
=> #(1.0d0 1.0d0 1.0d0 1.0d0)
```

### overlay

`(base other &key (at 0) (gain 1.0d0))`

Overlays OTHER (scaled by linear GAIN, default 1.0) onto BASE starting at
time or sample offset AT, extending the output length if needed. Regions of
OTHER are tracked separately and never join those of BASE, even if both are the
same sound (compare REPEAT).

Examples:

```lisp
(let ((a (make-sound-from-arrays #(1.0d0 1.0d0 1.0d0) :format :f64))
      (b (make-sound-from-arrays #(0.5d0 0.5d0) :format :f64)))
  (aref (sound-samples (overlay a b :at (nami:samples 1))) 0))
=> #(1.0d0 1.5d0 1.5d0)
```

### pan

`(sound position &key region (crossfade *default-crossfade*))`

Equal-power panning of SOUND to stereo. POSITION is a real in [-1, 1]
(-1 hard left, 0 centre, +1 hard right). For mono input, outputs stereo; for
stereo input, applies equal-power balance; for >2 channels, downmixes to stereo
first. Supports :REGION when input is already stereo.

Examples:

```lisp
(let* ((m (make-sound-from-arrays #(1.0d0 1.0d0) :format :f64))
       (left (pan m -1.0d0)))
  (list (sound-channels left) (round (aref (aref (sound-samples left) 0) 0))
        (round (aref (aref (sound-samples left) 1) 0))))
=> (2 1 0)
```

### paste

`(sound other at &key (crossfade 0))`

Pastes OTHER over SOUND starting at AT (overwriting frames [AT, AT+M) and
extending SOUND if AT+M exceeds its length). Optional CROSSFADE (seconds or
NAMI:SAMPLES, default 0) crossfades at the paste edges.

Examples:

```lisp
(let ((a (make-sound-from-arrays #(1.0d0 2.0d0 3.0d0 4.0d0) :format :f64))
      (b (make-sound-from-arrays #(8.0d0 9.0d0) :format :f64)))
  (aref (sound-samples (paste a b (nami:samples 1))) 0))
=> #(1.0d0 8.0d0 9.0d0 4.0d0)
```

### peak-overview

`(sound &key (bins 512) levels region)`

Computes min/max peak overviews of SOUND (or REGION) for waveform display.
When LEVELS is NIL, returns a single overview plist (:BINS :FRAMES :FRAMES-PER-BIN
:MIN :MAX) with BINS buckets. When LEVELS is a list of bin counts (e.g. '(64 256 1024)),
returns a list of overviews at each zoom level.

Examples:

```lisp
(let* ((s (make-sound-from-arrays #(0.0d0 1.0d0 -0.5d0 0.25d0) :format :f64))
       (ov (peak-overview s :bins 2)))
  (list (getf ov :bins) (aref (aref (getf ov :max) 0) 0) (aref (aref (getf ov :min) 0) 1)))
=> (2 1.0d0 -0.5d0)
```

### pitch-shift

`(sound amount &key (unit :semitones) (method :rubberband) (formants :shift formants-p) (grain-size 0.05d0 grain-size-p) (jitter 0.01d0 jitter-p) (block-size 0.015d0 block-size-p) (seed 20261220 seed-p) (fft-size nil fft-size-p) (hop nil hop-p) (window :hann window-p) (phase-locking :identity phase-locking-p) (transient-reset nil transient-reset-p) (channel-link t channel-link-p) region (crossfade *default-crossfade*))`

Shifts the pitch of SOUND (or REGION) by AMOUNT in UNIT (:SEMITONES default,
:CENTS, or :RATIO) without changing duration, returning a new lazy SOUND
version. METHOD selects the algorithm:
- :RUBBERBAND (default) — offline two-pass R3 Finer with R2 Faster fallback
  (:FORMANTS :SHIFT or :KEEP);
- :PHASE-VOCODER — Nami's phase vocoder time-stretch followed by libsamplerate
  :BEST resampling back to exact duration (:FORMANTS :SHIFT or :KEEP;
  :FFT-SIZE scales with sample rate, defaulting to the power of two nearest
  85 ms for :FORMANTS :SHIFT [2048 at 22.05 kHz, 4096 at 44.1/48 kHz, 8192 at
  96 kHz] and nearest 43 ms for :FORMANTS :KEEP [1024 at 22.05 kHz, 2048 at
  44.1/48 kHz, 4096 at 96 kHz]; use 2048 for voice and percussion, 4096 for
  bass and notes below about 100 Hz — including :FFT-SIZE 4096 with :FORMANTS
  :KEEP for bass — and a larger :FFT-SIZE for notes below about 50 Hz;
  :HOP defaults to FFT-SIZE/4 and scales down below -12 semitones to keep input
  hop <= FFT-SIZE/2 when :HOP is omitted; :WINDOW default :HANN,
  :PHASE-LOCKING :IDENTITY or :NONE, :TRANSIENT-RESET default NIL, T for
  percussive auto-detection (can miss drum hits too, such as kicks and full-kit
  hits, as well as soft or tonal attacks), or a list of hit times in the
  original sound (with :REGION too; hits outside the region are ignored so all
  of a sound's marks can be passed), :CHANNEL-LINK T or NIL).
  Without a hit-time list (:TRANSIENT-RESET NIL), a hit's loudest point can
  land off time because input steps round to the STFT hop grid (measured across
  12 positions: -44 to +55 ms at -24 semitones, -12 to +24 ms at -12 semitones,
  and 0 to +10 ms at -5 semitones); an explicit hit-time list keeps error around
  0.5 ms.
  Shifting up anti-aliases cleanly via sinc resampling without foldback.
  Shifting down rolls off smoothly over the top 15% below Nyquist*ratio instead
  of leaving a brick-wall silence cliff (and does not refill above the cutoff
  from the original). With :FORMANTS :KEEP, the shifted sound is filtered by the
  ratio of original to shifted pitch-following Röbel & Rodet (2005) true
  envelopes (with smooth peak-gap bridging across wide polyphonic chasms, 20 ms
  gain smoothing that releases on attacks and note leaps, oversampled period
  estimation at <= 32 kHz so bright 8 and 16 kHz tones track cleanly,
  per-channel envelopes blended by spectral similarity under :CHANNEL-LINK T so
  different high notes on L and R stay balanced (alike stereo shares one joint
  envelope, while dense unlike stereo estimates per-channel envelopes and takes
  about 1.6x as long), envelope level held below the lowest partial after
  smoothing, and never mixing original audio back in).
  Formant correction fades out locally per bin for sparse partials spaced
  700-1000 Hz apart so high notes behave like :SHIFT even while a lower note
  plays underneath and equal-level high dyads keep both notes. :FORMANTS :KEEP
  can still be up to about 8 dB too loud around 400-700 Hz on tones whose lowest
  partial is the strongest, and on dense polyphonic chords where a low note's
  upper harmonics come within 16 dB of a simultaneous high note the high note
  can still lose level; it suits single voices and solo instruments, while for
  dense chords, full mixes, or piano at large shifts :METHOD :RUBBERBAND is
  recommended. A shift of 0 returns the input almost unchanged.
- :GRANULAR — deterministic overlapping Hann grains (:GRAIN-SIZE, :JITTER, :SEED);
- :OLA — plain overlap-add with no phase alignment (:GRAIN-SIZE);
- :DROP-REPEAT — block drop/repeat stretch + zero-order resample (:BLOCK-SIZE);
- :ZERO-ORDER — zero-order pitch shift with no interpolation (:BLOCK-SIZE).

Supplying an option that does not apply to the chosen METHOD signals SOUND-ERROR.
Duration, regions, marks, labels, and loops stay in place. Exactness is dropped.

Examples:

```lisp
(let* ((s (make-silence 0.1d0 :sample-rate 48000 :format :f64))
       (ps (pitch-shift s 7 :unit :semitones)))
  (sound-frames ps))
=> 4800
```

Examples (engine):

```lisp
(let* ((s (make-silence 0.1d0 :sample-rate 48000 :format :f64))
       (ps (pitch-shift s 7 :method :phase-vocoder :formants :keep)))
  (sound-frames ps))
=> 4800
```

### read-file-info

`(path)`

Inspects the header of audio file PATH via libsndfile without decoding its
audio samples. Returns a property list with :FRAMES, :SAMPLE-RATE, :CHANNELS,
:CONTAINER (:WAV, :BWF, :RF64, :AIFF, :FLAC, :OGG, :MP3), :SUBTYPE,
:SEEKABLE-P, and :METADATA (including :BWF, :MARKERS, and :LOOPS when present).

Examples:

```lisp
(let* ((tmp (merge-pathnames "nami-sound-doc-info.wav" (uiop:temporary-directory)))
       (s (make-sound-from-arrays #(0.0 0.5 -0.5 0.0) :sample-rate 48000)))
  (unwind-protect
       (progn
         (write-sound s tmp :bit-depth :f32)
         (getf (read-file-info tmp) :frames))
    (when (probe-file tmp) (delete-file tmp))))
=> 4
```

### read-sound

`(path &key (format :f32))`

Opens audio file PATH (WAV, BWF, RF64, AIFF, FLAC, Ogg, or MP3) and returns
a lazy root SOUND. Audio samples are not loaded into memory until pulled;
requests seek and read only the needed chunks through libsndfile. Records the
file's mtime and size and signals SOUND-IO-ERROR if the file changes on disk.
Imports BWF broadcast info (:BWF), smpl loops (:LOOPS), and cue markers
(as SOUND-MARKS and SOUND-REGIONS).

Examples:

```lisp
(let* ((tmp (merge-pathnames "nami-sound-doc-read.wav" (uiop:temporary-directory)))
       (s (make-sound-from-arrays #(0.0 0.5 -0.5 0.0) :sample-rate 48000 :format :f64)))
  (unwind-protect
       (progn
         (write-sound s tmp :bit-depth :f64)
         (sound-frames (read-sound tmp :format :f64)))
    (when (probe-file tmp) (delete-file tmp))))
=> 4
```

### region-channels

`(instance)`

Returns the channel list of REGION, or NIL for all channels. COPY puts the channels of its
result in the order of this list.

Examples:

```lisp
(region-channels (make-region :intro 0 10 :channels '(1)))
=> (1)
(let ((s (make-sound-from-arrays '(#(0.1d0) #(0.2d0) #(0.3d0)) :format :f64)))
  (map 'list (lambda (channel) (aref channel 0))
       (sound-samples (copy s (make-region :swapped 0 1 :channels '(2 0))))))
=> (0.3d0 0.1d0)
```

### region-end

`(instance)`

Returns the end frame (integer) of REGION.

Examples:

```lisp
(region-end (make-region :intro 50 100))
=> 100
```

### region-name

`(instance)`

Returns the name (symbol or string) of REGION.

Examples:

```lisp
(region-name (make-region :intro 0 100))
=> :INTRO
```

### region-p

`(object)`

Returns T if OBJECT is a REGION, else NIL.

Examples:

```lisp
(region-p (make-region :a 0 10))
=> T
```

### region-start

`(instance)`

Returns the start frame (integer) of REGION.

Examples:

```lisp
(region-start (make-region :intro 50 100))
=> 50
```

### region-text

`(instance)`

Returns the optional descriptive text of REGION, or NIL.

Examples:

```lisp
(region-text (make-region :intro 0 10 :text "opening"))
=> "opening"
```

### regions-from-markers

`(sound)`

Converts file cue/BWF markers in (SOUND-METADATA SOUND) into regions, marks,
and labels on a new SOUND version. Idempotent: annotations already present on
SOUND (e.g. imported by READ-SOUND) are not duplicated.

Examples:

```lisp
(let* ((s (make-sound-from-arrays (make-array 100 :initial-element 0.0)
                                  :metadata '(:markers ((:position 20 :name "m1")))))
       (s2 (regions-from-markers s)))
  (mark-position (first (sound-marks s2))))
=> 20
```

### regions-from-onsets

`(sound &key (fft-size 1024) (hop 256) (window :hann) (threshold 1.5d0) (min-gap 0.05d0) (flux-floor 0.01d0) (min-relative 0.05d0) (prefix "onset-"))`

Runs DETECT-ONSETS on SOUND and returns a new SOUND version with a mark at
each detected onset and regions spanning consecutive onsets.

Examples (engine):

```lisp
(let* ((sr 48000)
       (arr (make-array 24000 :element-type 'double-float :initial-element 0.0d0)))
  (loop for i from 4800 below 6000 do (setf (aref arr i) (* 0.8d0 (sin (* 0.1d0 i)))))
  (plusp (length (sound-regions (regions-from-onsets (make-sound-from-arrays arr :sample-rate sr :format :f64))))))
=> T
```

### regions-from-silence

`(sound &key (threshold-db -50.0d0) (min-silence 0.1d0) (min-region 0.05d0) (prefix "region-"))`

Detects non-silent segments separated by silences below THRESHOLD-DB lasting
at least MIN-SILENCE seconds, keeping segments at least MIN-REGION seconds long.
Returns a new SOUND version with those regions attached.

Examples:

```lisp
(let* ((arr (make-array 4800 :element-type 'double-float :initial-element 0.0d0)))
  (loop for i from 500 below 1500 do (setf (aref arr i) 0.5d0))
  (loop for i from 3000 below 4000 do (setf (aref arr i) 0.5d0))
  (let* ((s (make-sound-from-arrays arr :sample-rate 48000 :format :f64))
         (s2 (regions-from-silence s :min-silence 0.01d0 :min-region 0.01d0)))
    (length (sound-regions s2))))
=> 2
```

### register-sound

`(name source &key (format :f32) loader)`

Registers a named sound under NAME (symbol or string) and returns the SOUND.
SOURCE may be an existing SOUND, or a pathname/namestring. When SOURCE is a
file path, the file is loaded once and cached by path, modification time, and
FORMAT; calling REGISTER-SOUND again with an unchanged file returns the cached
SOUND without reloading. LOADER, if supplied, is called as (LOADER PATH :FORMAT FORMAT).

Examples:

```lisp
(let ((s (make-sound-from-arrays #(0.0 1.0))))
  (prog1 (eq (register-sound :doc-ex-sound s) s)
    (remove-sound :doc-ex-sound)))
=> T
```

### remix

`(sound matrix)`

Remixes SOUND's channels through MATRIX (a non-empty list of output-channel
rows, each a list of linear weights of length (SOUND-CHANNELS SOUND)).

Examples:

```lisp
(let* ((st (make-sound-from-arrays (list #(1.0d0 0.0d0) #(0.0d0 1.0d0)) :format :f64))
       (swapped (remix st '((0 1) (1 0)))))
  (aref (sound-samples swapped) 0))
=> #(0.0d0 1.0d0)
```

### remove-change-hook

`(fn)`

Removes FN from *CHANGE-HOOKS*. Returns T if FN was present, else NIL.

Examples:

```lisp
(let* ((*change-hooks* nil)
       (fn (lambda (ev s &key detail) (declare (ignore ev s detail)))))
  (add-change-hook fn)
  (list (remove-change-hook fn) (length *change-hooks*)))
=> (T 0)
```

### remove-label

`(sound name)`

Returns a new SOUND version with all labels named NAME removed.

Examples:

```lisp
(let* ((s (add-label (make-sound-from-arrays (make-array 100 :initial-element 0.0))
                     :l (nami:samples 5) :text "x"))
       (s2 (remove-label s :l)))
  (length (sound-labels s2)))
=> 0
```

### remove-mark

`(sound name)`

Returns a new SOUND version with all marks named NAME removed.

Examples:

```lisp
(let* ((s (add-mark (make-sound-from-arrays (make-array 100 :initial-element 0.0))
                    :m (nami:samples 10)))
       (s2 (remove-mark s :m)))
  (length (sound-marks s2)))
=> 0
```

### remove-region

`(sound name)`

Returns a new SOUND version with all regions named NAME removed.

Examples:

```lisp
(let* ((s (add-region (make-sound-from-arrays (make-array 100 :initial-element 0.0))
                      :a (nami:samples 0) (nami:samples 10)))
       (s2 (remove-region s :a)))
  (length (sound-regions s2)))
=> 0
```

### remove-sound

`(name)`

Removes NAME from the named-sound registry. Returns T if it was present, else NIL.

Examples:

```lisp
(progn
  (defsound :doc-rm-ex (make-sound-from-arrays #(0 1)))
  (remove-sound :doc-rm-ex))
=> T
```

### render-sound

`(thunk &key (duration 1) (sample-rate 48000) (block-size 64) (format :f32))`

Renders an offline engine graph by calling THUNK inside NAMI:RENDER-OFFLINE
for DURATION seconds (or NAMI:SAMPLES), loads the rendered audio into an
immutable SOUND, removes the temporary file, and returns the SOUND.

Examples (engine):

```lisp
(nami:defsynth sound-doc-osc ((freq 440) (amp 1/4)) (out 0 (* amp (sin-osc freq))))
(let ((s (render-sound (lambda ()
                         (let ((n (nami:play 'sound-doc-osc :at 0)))
                           (nami:free n :at 1/10)))
                       :duration 1/10 :sample-rate 48000)))
  (list (sound-frames s) (sound-channels s)))
=> (4800 2)
```

### repeat

`(sound count)`

Repeats SOUND COUNT times (a non-negative integer). Each copy keeps its own
regions. The copies are one after another in a single sound, so a cut from
inside one copy to a later position in the next leaves one region; copies made
by OVERLAY, MIX or ITERATE stay separate.

Examples:

```lisp
(let ((s (make-sound-from-arrays #(1.0d0 2.0d0) :format :f64)))
  (aref (sound-samples (repeat s 3)) 0))
=> #(1.0d0 2.0d0 1.0d0 2.0d0 1.0d0 2.0d0)
```

### resample

`(sound target-rate &key (method :best))`

Converts SOUND to TARGET-RATE Hz, returning a new lazy SOUND version.
METHOD chooses the algorithm:
- :BEST (default), :MEDIUM, :FASTEST — libsamplerate sinc converters;
- :LINEAR — pure-Lisp linear interpolation (no anti-aliasing);
- :DROP or :ZERO-ORDER — pure-Lisp zero-order hold / sample dropping (aliased).

Regions, marks, labels, loops, and BWF :TIME-REFERENCE scale with the rate
change. The algorithm used is recorded under :RESAMPLE-ALGORITHM in
SOUND-METADATA and in SOUND-OPERATION. Exactness is dropped.

Examples:

```lisp
(let* ((s (make-silence 0.1d0 :sample-rate 48000 :format :f64))
       (r (resample s 44100 :method :linear)))
  (list (sound-rate r) (sound-frames r)))
=> (44100 4410)
```

### resolve-region

`(sound region-spec)`

Resolves REGION-SPEC against SOUND and returns (VALUES START-FRAME END-FRAME CHANNELS).
REGION-SPEC may be:
- NIL (the whole sound);
- a SELECTION or REGION struct;
- a 2-element list (START END) where each element is seconds or (NAMI:SAMPLES n);
- a symbol or string naming a region in (SOUND-REGIONS SOUND). If more than
  one region shares that name, signals INVALID-REGION (naming the matches) with
  a USE-FIRST restart; pass a REGION struct directly to target a specific
  occurrence.
Signals INVALID-REGION with a USE-VALUE restart if invalid or not found.

Examples:

```lisp
(let ((s (make-sound-from-arrays (make-array 48000 :initial-element 0.0) :sample-rate 48000)))
  (multiple-value-list (resolve-region s '(0 1/2))))
=> (0 24000 NIL)
```

### resynthesise

`(spec)`

Rebuilds a lazy SOUND from SPECTRAL object SPEC by symmetric weighted
overlap-add (WOLA) using the engine's IFFT and windows. Unmodified spectra
reconstruct the original sound within floating-point precision (including empty
and short sounds).

Regions, marks, labels, and loops follow SPEC's segment map (in place for
ANALYSE and in-place transforms; dropped with one loop warning after
FREEZE-SPECTRUM). PCM exactness is dropped.

Examples (engine):

```lisp
(let* ((s (make-sound-from-arrays #(0.25d0 -0.5d0 0.75d0 -0.25d0) :format :f64))
       (r (resynthesise (analyse s :size 64 :hop 16 :window :hann))))
  (< (getf (compare-sounds s r) :max-abs-diff) 1.0d-12))
=> T
```

### reverse-sound

`(sound &key region (crossfade *default-crossfade*))`

Reverses SOUND (or REGION when supplied, spliced with CROSSFADE).

Examples:

```lisp
(let ((s (make-sound-from-arrays #(1.0d0 2.0d0 3.0d0) :format :f64)))
  (aref (sound-samples (reverse-sound s)) 0))
=> #(3.0d0 2.0d0 1.0d0)
```

### rubberband-engine-version

`nil`

Returns the Rubber Band engine keyword used by the loaded librubberband:
:R3 (Finer) when supported (Rubber Band 3.0+), or :R2 (Faster) fallback.
Note: on macOS, R2's first stretch in a process can differ slightly from later
ones; R3 repeats exactly.

Examples:

```lisp
(member (rubberband-engine-version) '(:r3 :r2))
=> (:R3 :R2)
```

### samplerate-version

`nil`

Returns the version string reported by the loaded libsamplerate library
(e.g. "libsamplerate-0.2.2 ...").

Examples:

```lisp
(stringp (samplerate-version))
=> T
```

### selection-channels

`(instance)`

Returns the channel index list of SELECTION, or NIL for all channels.

Examples:

```lisp
(selection-channels (make-selection 0 10 :channels '(0)))
=> (0)
```

### selection-end

`(instance)`

Returns the end frame (integer) of SELECTION.

Examples:

```lisp
(selection-end (make-selection 10 20))
=> 20
```

### selection-p

`(object)`

Returns T if OBJECT is a SELECTION, else NIL.

Examples:

```lisp
(selection-p (make-selection 0 100))
=> T
```

### selection-start

`(instance)`

Returns the start frame (integer) of SELECTION.

Examples:

```lisp
(selection-start (make-selection 10 20))
=> 10
```

### shift-spectrum

`(input hz &key (fft-size 2048 fft-size-p) (hop nil hop-p) (window :hann window-p) region (crossfade *default-crossfade*))`

Shifts all frequencies of INPUT linearly by HZ Hz (positive shifts up,
negative shifts down, producing an inharmonic frequency shift rather than a
musical pitch transposition). Uses analytic-signal STFT modulation with exact
global sample-index phase so fractional and sub-1-Hz shifts stay phase-continuous
across frames without bin-quantization artifacts.

Content pushed below 0 Hz (when HZ < 0) or above Nyquist (when HZ > 0) is
smoothly attenuated to silence over a 2-bin boundary taper before modulation so
it does not fold back (alias) into the audible band. A shift of 0 Hz returns
the input unchanged; shifting up and then down by the same amount restores all
content that was not pushed out of range.

Needs no earlier frames: when applied to a SOUND, ANALYSE, FREEZE-SPECTRUM, or
another SHIFT-SPECTRUM, resynthesis runs piece by piece as a :LOCAL chunked
sound. Polymorphic: accepts a SOUND (returning a lazy SOUND, optionally scoped
by :REGION with :CROSSFADE) or a SPECTRAL (returning a lazy SPECTRAL; :REGION,
:FFT-SIZE, :HOP, and :WINDOW signal SOUND-ERROR on SPECTRAL input).

Regions, marks, labels, and loops stay in place (or remain dropped if upstream
was frozen). PCM exactness is dropped.

Examples (engine):

```lisp
(let* ((s (make-silence 0.1d0 :sample-rate 48000 :format :f64))
       (sh (shift-spectrum s 85.0d0 :fft-size 64 :hop 16)))
  (list (soundp sh) (sound-frames sh)))
=> (T 4800)
```

### snapshot

`(sound name)`

Returns a new immutable SOUND version tagged with NAME (a symbol or string),
with SOUND as its parent. Creating the snapshot does not copy or render audio;
when pulled, the snapshot caches its own chunks under the LRU budget.

Examples:

```lisp
(let* ((s0 (make-sound-from-arrays #(0 1)))
       (s1 (snapshot s0 :before-edit)))
  (list (sound-snapshot-name s1) (eq (sound-parent s1) s0)))
=> (:BEFORE-EDIT T)
```

### sndfile-supported-formats

`nil`

Returns a list of format keywords supported by the loaded libsndfile build
among :WAV, :BWF, :RF64, :AIFF, :FLAC, :OGG, and :MP3.

Examples:

```lisp
(and (member :wav (sndfile-supported-formats)) t)
=> T
```

### sndfile-version

`nil`

Returns the version string reported by the loaded libsndfile library
(e.g. "libsndfile-1.2.2").

Examples:

```lisp
(and (search "libsndfile" (sndfile-version)) t)
=> T
```

### sound-channels

`(instance)`

Returns the number of audio channels in SOUND (a positive integer).

Examples:

```lisp
(sound-channels (make-sound-from-arrays (list #(0 1) #(1 0))))
=> 2
```

### sound-duration

`(sound)`

Returns the exact duration of SOUND in seconds as a rational number.

Examples:

```lisp
(sound-duration (make-sound-from-arrays (make-array 24000 :initial-element 0) :sample-rate 48000))
=> 1/2
```

### sound-format

`(instance)`

Returns the storage format of SOUND, either :F32 (default) or :F64.

Examples:

```lisp
(sound-format (make-sound-from-arrays #(0 1) :format :f64))
=> :F64
```

### sound-frames

`(instance)`

Returns the number of sample frames in SOUND (a non-negative integer).

Examples:

```lisp
(sound-frames (make-sound-from-arrays #(0 0.5 0 -0.5)))
=> 4
```

### sound-future-cancelled-p

`(future)`

Returns T if SOUND-FUTURE was cancelled, else NIL.

Examples:

```lisp
(let* ((s (make-sound-from-arrays #(0.0 0.5)))
       (f (eval-async s)))
  (await-sound f)
  (sound-future-cancelled-p f))
=> NIL
```

### sound-future-done-p

`(future)`

Returns T if SOUND-FUTURE has finished (fulfilled, failed, or cancelled), else NIL.

Examples:

```lisp
(let* ((s (make-sound-from-arrays #(0.0 0.5)))
       (f (eval-async s)))
  (await-sound f)
  (sound-future-done-p f))
=> T
```

### sound-future-p

`(object)`

Returns T if OBJECT is a SOUND-FUTURE, else NIL.

Examples:

```lisp
(sound-future-p 42)
=> NIL
```

### sound-labels

`(instance)`

Returns the list of labels attached to SOUND.

Examples:

```lisp
(sound-labels (make-sound-from-arrays #(0 1)))
=> NIL
```

### sound-marks

`(instance)`

Returns the list of marks attached to SOUND.

Examples:

```lisp
(sound-marks (make-sound-from-arrays #(0 1)))
=> NIL
```

### sound-metadata

`(instance)`

Returns the metadata property list of SOUND (file metadata, markers, etc.).

Examples:

```lisp
(sound-metadata (make-sound-from-arrays #(0 1) :metadata '(:title "tone")))
=> (:TITLE "tone")
```

### sound-operation

`(instance)`

Returns the operation descriptor (a list or keyword) that produced SOUND.

Examples:

```lisp
(sound-operation (make-sound-from-arrays #(0 1)))
=> (:SOURCE :ARRAY)
```

### sound-parent

`(instance)`

Returns the parent SOUND version that produced SOUND, or NIL for a root sound.

Examples:

```lisp
(sound-parent (make-sound-from-arrays #(0 1)))
=> NIL
```

### sound-rate

`(instance)`

Returns the sample rate of SOUND in Hz (a positive integer).

Examples:

```lisp
(sound-rate (make-sound-from-arrays #(0 0) :sample-rate 44100))
=> 44100
```

### sound-regions

`(instance)`

Returns the list of regions attached to SOUND.

Examples:

```lisp
(sound-regions (make-sound-from-arrays #(0 1)))
=> NIL
```

### sound-samples

`(sound &key (start 0) end)`

Evaluates SOUND over [START, END) and returns a vector of channel arrays
of type (SIMPLE-ARRAY DOUBLE-FLOAT (*)). START and END may be seconds (real)
or (NAMI:SAMPLES n); END defaults to the end of SOUND.

Examples:

```lisp
(let ((s (make-sound-from-arrays #(0.0 0.5 -0.5 1.0) :format :f64)))
  (aref (sound-samples s :start (nami:samples 1) :end (nami:samples 3)) 0))
=> #(0.5d0 -0.5d0)
```

### sound-snapshot-name

`(instance)`

Returns the snapshot name of SOUND if created by SNAPSHOT, else NIL.

Examples:

```lisp
(sound-snapshot-name (snapshot (make-sound-from-arrays #(0 1)) :orig))
=> :ORIG
```

### soundp

`(object)`

Returns T if OBJECT is a SOUND, else NIL.

Examples:

```lisp
(list (soundp (make-sound-from-arrays #(0 1))) (soundp 42))
=> (T NIL)
```

### spectral-audio-frames

`(instance)`

Returns the audio length in sample frames that RESYNTHESISE produces for SPECTRAL.

Examples:

```lisp
(spectral-audio-frames (analyse (make-sound-from-arrays #(0 1 2 3)) :size 64 :hop 16))
=> 4
```

### spectral-bin-count

`(instance)`

Returns the number of frequency bins (1 + FFT-SIZE / 2) in each frame of SPECTRAL.

Examples:

```lisp
(spectral-bin-count (analyse (make-sound-from-arrays #(0 1)) :size 256 :hop 64))
=> 129
```

### spectral-channels

`(instance)`

Returns the number of audio channels of SPECTRAL.

Examples:

```lisp
(spectral-channels (analyse (make-sound-from-arrays (list #(0 1) #(1 0))) :size 64 :hop 16))
=> 2
```

### spectral-duration

`(spec)`

Returns the exact duration in seconds (a rational) that RESYNTHESISE produces for SPEC.

Examples:

```lisp
(spectral-duration (analyse (make-silence (nami:samples 24000) :sample-rate 48000) :size 64 :hop 16))
=> 1/2
```

### spectral-fft-size

`(instance)`

Returns the FFT size (power of two) of SPECTRAL.

Examples:

```lisp
(spectral-fft-size (analyse (make-sound-from-arrays #(0 1)) :size 512 :hop 128))
=> 512
```

### spectral-format

`(instance)`

Returns the storage format (:F32 or :F64) of SPECTRAL.

Examples:

```lisp
(spectral-format (analyse (make-sound-from-arrays #(0 1) :format :f64) :size 64 :hop 16))
=> :F64
```

### spectral-frame

`(spec channel frame-index)`

Returns (VALUES MAGNITUDES PHASES) for CHANNEL and STFT FRAME-INDEX of SPEC.
Each returned array is a fresh (SIMPLE-ARRAY DOUBLE-FLOAT (BIN-COUNT)) with
strictly real DC and Nyquist phases (0 or pi). Computed frame blocks are cached
in *AUDIO-CACHE* under *CACHE-BUDGET-MB*.

Examples (engine):

```lisp
(let* ((s (make-sound-from-arrays #(1.0d0 0.0d0 0.0d0 0.0d0) :format :f64))
       (sp (analyse s :size 64 :hop 16)))
  (multiple-value-bind (mags phases) (spectral-frame sp 0 0)
    (list (length mags) (length phases))))
=> (33 33)
```

### spectral-frame-count

`(instance)`

Returns the number of STFT frames in SPECTRAL.

Examples:

```lisp
(spectral-frame-count (analyse (make-sound-from-arrays #(0 1 2 3)) :size 64 :hop 16))
=> 4
```

### spectral-hop

`(instance)`

Returns the analysis/synthesis hop size in samples of SPECTRAL.

Examples:

```lisp
(spectral-hop (analyse (make-sound-from-arrays #(0 1)) :size 512 :hop 128))
=> 128
```

### spectral-operation

`(instance)`

Returns the operation descriptor list that produced SPECTRAL.

Examples:

```lisp
(first (spectral-operation (analyse (make-sound-from-arrays #(0 1)) :size 64 :hop 16)))
=> :ANALYSE
```

### spectral-parent

`(instance)`

Returns the parent SPECTRAL object that produced SPECTRAL, or NIL for ANALYSE.

Examples:

```lisp
(spectral-parent (analyse (make-sound-from-arrays #(0 1)) :size 64 :hop 16))
=> NIL
```

### spectral-rate

`(instance)`

Returns the sample rate in Hz of SPECTRAL.

Examples:

```lisp
(spectral-rate (analyse (make-sound-from-arrays #(0 1) :sample-rate 44100) :size 64 :hop 16))
=> 44100
```

### spectral-window

`(instance)`

Returns the window specification of SPECTRAL (keyword or (keyword parameter)).

Examples:

```lisp
(spectral-window (analyse (make-sound-from-arrays #(0 1)) :size 64 :hop 16 :window :hamming))
=> :HAMMING
```

### spectralp

`(object)`

Returns T if OBJECT is a SPECTRAL object, else NIL.

Examples:

```lisp
(list (spectralp (analyse (make-sound-from-arrays #(0 1)) :size 64 :hop 16)) (spectralp 42))
=> (T NIL)
```

### splice

`(a b &key (crossfade *default-crossfade*))`

Joins sounds A and B with an overlapping raised-cosine crossfade of
CROSSFADE seconds (or NAMI:SAMPLES; default *DEFAULT-CROSSFADE* = 10 ms).
Total length is (+ (SOUND-FRAMES A) (SOUND-FRAMES B) (- xf)).

Examples:

```lisp
(let ((a (make-sound-from-arrays #(1.0d0 1.0d0) :format :f64))
      (b (make-sound-from-arrays #(2.0d0 2.0d0) :format :f64)))
  (aref (sound-samples (splice a b :crossfade 0)) 0))
=> #(1.0d0 1.0d0 2.0d0 2.0d0)
```

### split-channels

`(sound)`

Splits SOUND into a list of mono SOUNDs, one per channel, evaluated lazily.
Each has the regions that are on its channel.

Examples:

```lisp
(let ((st (make-sound-from-arrays (list #(1.0d0 2.0d0) #(3.0d0 4.0d0)) :format :f64)))
  (mapcar (lambda (s) (aref (sound-samples s) 0)) (split-channels st)))
=> (#(1.0d0 2.0d0) #(3.0d0 4.0d0))
```

### stat

`(sound &key region (clip-threshold 1.0d0) (max-clip-positions 1000))`

Computes SoX-style statistics for SOUND (or REGION) in a chunked pass.
Returns a property list containing:
:FRAMES, :DURATION, :RATE, :CHANNELS, :PEAK, :PEAK-DB, :MIN, :MAX, :RMS,
:RMS-DB, :DC-OFFSET, :CREST-FACTOR, :CREST-DB, :CLIPPING-COUNT,
:CLIPPING-POSITIONS, and :PER-CHANNEL.

Examples:

```lisp
(let* ((s (make-sound-from-arrays #(0.5d0 -0.5d0 0.5d0 -0.5d0) :format :f64))
       (st (stat s)))
  (list (getf st :peak) (getf st :rms) (getf st :dc-offset) (getf st :clipping-count)))
=> (0.5d0 0.5d0 0.0d0 0)
```

### time->frames

`(time sample-rate &key (allow-negative nil))`

Converts TIME to an exact integer frame count at SAMPLE-RATE (Hz).
TIME may be a real number of seconds (rounded to the nearest frame using
rational arithmetic) or a NAMI:SAMPLES value. Signals SOUND-ERROR with a
USE-VALUE restart on invalid or disallowed negative values.

Examples:

```lisp
(time->frames 1/2 48000)
=> 24000
(time->frames (nami:samples 123) 48000)
=> 123
```

### time-stretch

`(sound ratio &key (method :rubberband) (grain-size 0.05d0 grain-size-p) (jitter 0.01d0 jitter-p) (block-size 0.015d0 block-size-p) (seed 20261220 seed-p) (fft-size nil fft-size-p) (min-fft-size 512 min-fft-size-p) (max-fft-size 65536 max-fft-size-p) (hop nil hop-p) (window :hann window-p) (phase-locking :identity phase-locking-p) (transient-reset nil transient-reset-p) (channel-link t channel-link-p) region (crossfade *default-crossfade*))`

Changes the duration of SOUND (or REGION) by RATIO without changing pitch,
returning a new lazy SOUND version. RATIO > 1 lengthens; 0 < RATIO < 1 shortens.
METHOD selects the algorithm:
- :RUBBERBAND (default) — offline two-pass R3 Finer with R2 Faster fallback
  (R3 repeats exactly; on macOS, R2's first stretch in a process can differ
  slightly from later ones);
- :PHASE-VOCODER — streaming STFT phase vocoder using the engine's FFT/IFFT and
  windows (:FFT-SIZE defaults to the power of two nearest 43 ms — 1024 at
  22.05 kHz, 2048 at 44.1/48 kHz, 4096 at 96 kHz; use 2048 for voice and
  percussion, 4096 for bass and notes below about 100 Hz, and a larger
  :FFT-SIZE for notes below about 50 Hz; :HOP defaults to FFT-SIZE/4 when
  RATIO >= 0.5 and scales to round(RATIO * FFT-SIZE/2) when RATIO < 0.5 so
  input steps stay <= FFT-SIZE/2 and short hits are not skipped; :WINDOW default
  :HANN, :PHASE-LOCKING :IDENTITY [default] or :NONE, :TRANSIENT-RESET NIL
  [default], T, or a list of hit times, :CHANNEL-LINK T [default] or NIL).
  Hop limits: :PHASE-LOCKING :NONE requires HOP <= FFT-SIZE/4; :IDENTITY allows
  up to FFT-SIZE/2, though hops above FFT-SIZE/4 degrade moving pitches (glides
  and vibrato); :RECT at HOP = FFT-SIZE is refused. An explicit :HOP is always
  honoured even when HOP/RATIO >= FFT-SIZE (which can attenuate or skip short
  hits); for crisp heavy shortening, :METHOD :RUBBERBAND is recommended. With
  :PHASE-LOCKING :NONE, steady tones can lose level (e.g. ~6 dB at 2x) across
  abrupt starts or onsets because unlocked adjacent bins drift out of phase;
  :IDENTITY avoids this.
  Timing (:TRANSIENT-RESET):
  - NIL (default): straight stretch.
  - T: automatic multi-band SuperFlux detection (85 ms Hann window, hits closer
    than about 60 ms are not separated). Meant for drums and percussion, though
    it can miss drum hits too (e.g. kicks and full-kit hits), miss hits near
    the start, weaken hits in the first 20 ms, place hits late on bass and
    keys, and miss soft or tonal attacks. Pass an explicit hit-time list when
    every hit matters.
  - A list of hit times in the original sound (any time unit accepted by
    TIME->FRAMES, e.g. seconds or NAMI:SAMPLES): passed straight to the time
    map with no detection. With :REGION, times still refer to the original
    sound and hits outside the region are ignored so all of a sound's marks
    can be passed. Bad or out-of-range times (for the original sound) signal
    SOUND-ERROR.
  Detected or supplied hits run through short 1:1 zones so hits land on time while
  audio between hits may shift by up to |RATIO - 1| times the zone length; zones
  shrink or drop so local stretch/compression never exceeds 2.5x the requested
  RATIO. Regions, marks, labels, and loops always follow the straight scaled map.
  Stereo: :CHANNEL-LINK T preserves inter-channel phase differences across
  channels but pulls detuned channels toward each other; :CHANNEL-LINK NIL
  avoids this while still sharing one transient time map so channels do not
  drift apart;
- :PAULSTRETCH — large-window extreme stretcher with deterministic SplitMix64
  random phases and incoherent-RMS WOLA (:FFT-SIZE default 16384, :WINDOW
  default :HANN, :SEED default 20261220, :CHANNEL-LINK T [default, preserves
  input IPD] or NIL [decorrelates channels]);
- :NESSSTRETCH — multi-resolution octave-band stretcher combining parallel
  powers-of-two FFT bands from :MIN-FFT-SIZE (default 512, top octave) up to
  :MAX-FFT-SIZE (default 65536, bottom band down to DC) with power-complementary
  sin/cos crossovers (:WINDOW default :HANN, :SEED default 20261220,
  :CHANNEL-LINK T or NIL), preserving sharp high-frequency timing while
  resolving closely spaced low partials;
- :GRANULAR — deterministic overlapping Hann grains (:GRAIN-SIZE, :JITTER, :SEED);
- :OLA — plain overlap-add with no phase alignment (:GRAIN-SIZE);
- :DROP-REPEAT — drops or repeats whole blocks (:BLOCK-SIZE, default 15 ms);
- :ZERO-ORDER — zero-order sample drop/repeat with no interpolation.

Supplying an option that does not apply to the chosen METHOD signals SOUND-ERROR.
Regions, marks, labels, and loops scale with the length change; regions
straddling a :REGION-scoped stretch continue across its boundaries. Exactness
is dropped.

Examples:

```lisp
(let* ((s (make-silence 0.1d0 :sample-rate 48000 :format :f64))
       (st (time-stretch s 1.5d0)))
  (sound-frames st))
=> 7200
```

Examples (engine):

```lisp
(let* ((s (add-mark (make-silence 0.2d0 :sample-rate 48000 :format :f64)
                    :hit 0.05d0))
       (hits (mapcar (lambda (m) (nami:samples (mark-position m)))
                     (sound-marks s)))
       (st (time-stretch s 1.5d0 :method :phase-vocoder :transient-reset hits)))
  (sound-frames st))
=> 14400
```

### to-mono

`(sound &key (method :average))`

Converts SOUND to a 1-channel mono SOUND. METHOD may be :AVERAGE (default,
equal-weight mean of channels), :SUM, :LEFT (channel 0), or :RIGHT (channel 1).

Examples:

```lisp
(let ((st (make-sound-from-arrays (list #(1.0d0 0.0d0) #(0.0d0 1.0d0)) :format :f64)))
  (aref (sound-samples (to-mono st)) 0))
=> #(0.5d0 0.5d0)
```

### to-stereo

`(sound)`

Converts SOUND to a 2-channel stereo SOUND: duplicates mono to both channels,
returns stereo unchanged, or folds >2 channels evenly into left/right.

Examples:

```lisp
(let ((m (make-sound-from-arrays #(0.5d0 -0.5d0) :format :f64)))
  (sound-channels (to-stereo m)))
=> 2
```

### trace-partials

`(input count &key (lo 0.0d0) (hi nil) (floor nil) (hysteresis 3.0d0) (attack 0.02d0) (release 0.04d0) (channel-link t) (fft-size nil fft-size-p) (hop nil hop-p) (window :hann window-p) region (crossfade *default-crossfade*))`

Retains only the COUNT strongest tracked spectral partials in each STFT frame
while zeroing all other bins and keeping phases untouched (zero-phase, preserving
stereo imaging). COUNT must be a positive integer (clamped internally to at most
half the bin count).

In most musical signals the strongest partials are the lowest ones (fundamentals
and lower harmonics); use :LO and :HI (in Hz) to restrict tracking to a higher
register or narrower band. Tracing many partials on noisy speech consonants or
broadband cymbals can sound watery because narrow peaks are picked out of noise.

Peak detection, tracking, and anti-flicker protections:
- Parabolic log-magnitude peak detection (excluding DC and Nyquist) with full
  monotonic mainlobe masking captures each partial's complete window mainlobe,
  eliminating hop-rate amplitude beating on off-bin sinusoids. To guarantee
  clean rejection of DC and Nyquist boundary edges, bin 1 and the bin below
  Nyquist (~12 Hz from DC/Nyquist at the default frame size) can flicker on
  cosine-phased frames. With :BLACKMAN-HARRIS, a raw step-edged pure DC or
  Nyquist offset still leaks slightly at a sound's zero-padded start and end
  frames (~0.018 peak from a 0.8 DC offset) because the truncated 4-term window
  creates a small step-response sidelobe peak at bin 4 (and N/2-4); :HANN and
  :BLACKMAN reject pure DC and Nyquist to exact 0.0. Partials closer than about 4 bins (~47 Hz at the default
  4096/48 kHz size) overlap in the mainlobe and cannot be followed separately; a
  higher COUNT helps keep close or colliding partials from fighting over one slot.
- :LO (default 0 Hz, finite real in [0, 1e9] Hz) and :HI (default NIL = Nyquist,
  finite real in (:LO, 1e9] Hz) filter partials by their parabolic measured
  frequency in [LO, HI] Hz.
- :FLOOR (default NIL = no floor, or finite real in [-1000, 1000] dBFS) ignores
  peaks weaker than :FLOOR using coherent window-gain calibration (a 0 dBFS
  sinusoid reads 0 dBFS regardless of :FFT-SIZE or :WINDOW; note that :RECT and
  :TUKEY read off-bin :FLOOR levels less accurately than smooth bell windows).
- :HYSTERESIS (default 3.0 dB, finite real in [0, 1000]) gives established
  tracked partials a bounded incumbency bonus with unified amplitude-EMA
  strength (20 ms rise / 12 ms fall) across active, releasing, and silent
  waiting tracks. Incumbency builds over ~60 ms from 0 on new partials, coasts
  for up to 2 missed frames across partial crossings, drops immediately when a
  sounding partial loses its slot, and drains against any rival staying at least
  1.5 dB louder (min(1.5, 0.5 * :HYSTERESIS) dB) so a clearly louder rival wins
  within ~80 ms. A rival less than 1.5 dB louder may be kept waiting.
- :ATTACK (default 0.020 s, finite real in [0, 1e6]) and :RELEASE (default
  0.040 s, finite real in [0, 1e6]) apply smooth exponential birth and death
  ramps when partials enter or leave.
- :CHANNEL-LINK T (default) tracks partials from the maximum calibrated magnitude
  across channels and applies one shared mask so stereo ILD/ITD stay locked and
  hard-panned sources match mono identically.

When INPUT is a SOUND, :FFT-SIZE defaults to the power of two nearest 85 ms
(2048 at 22.05 kHz, 4096 at 44.1/48 kHz, 8192 at 96 kHz) with :HOP FFT-SIZE/4
for high frequency resolution on low notes and close chords. Computes piece by
piece (:LOCAL) using cached 64-frame checkpoints when upstream supports random
frame access; keep *CACHE-BUDGET-MB* large enough to hold at least one 64-frame
block (about 1 MB at default :FFT-SIZE 4096 in :F32; the default 256 MB is ample
even at :FFT-SIZE 262144), or every frame misses the cache and replays its block
from frame 0, making evaluation very slow. Polymorphic: accepts a SOUND (optionally scoped by :REGION with
:CROSSFADE) or a SPECTRAL (returning a lazy SPECTRAL; :REGION, :FFT-SIZE, :HOP,
and :WINDOW signal SOUND-ERROR on SPECTRAL input). Regions, marks, labels, and
loops stay in place (or remain dropped if upstream was synthetic). PCM exactness
is dropped.

Examples (engine):

```lisp
(let* ((s (make-sound-from-arrays #(0.5d0 -0.5d0 0.25d0 -0.25d0) :sample-rate 48000 :format :f64))
       (tr (trace-partials s 4 :fft-size 64 :hop 16)))
  (list (soundp tr) (sound-frames tr)))
=> (T 4)
```

### trim

`(sound start end)`

Returns a new SOUND containing only the span [START, END) of SOUND.
START and END may be seconds or (NAMI:SAMPLES n). Regions, marks, and labels
follow their audio.

Examples:

```lisp
(let ((s (make-sound-from-arrays #(10.0d0 20.0d0 30.0d0 40.0d0) :format :f64)))
  (aref (sound-samples (trim s (nami:samples 1) (nami:samples 3))) 0))
=> #(20.0d0 30.0d0)
```

### trim-silence

`(sound &key (threshold-db -50.0d0) (start t) (end t))`

Trims leading (when START is true) and/or trailing (when END is true)
silence below THRESHOLD-DB from SOUND. Regions follow via TRIM.

Examples:

```lisp
(let ((arr (make-array 10 :element-type 'double-float :initial-element 0.0d0)))
  (setf (aref arr 3) 0.5d0 (aref arr 6) 0.5d0)
  (sound-frames (trim-silence (make-sound-from-arrays arr :format :f64))))
=> 4
```

### true-peak

`(sound &key region)`

Computes the 4x oversampled true peak of SOUND (or REGION) using a 64-tap
Kaiser-windowed sinc polyphase FIR filter. Returns two values: the true peak in
dBTP (or NIL for silent/empty audio) and the linear true peak (0.0d0 for
silent/empty audio).

Examples:

```lisp
(multiple-value-bind (db lin)
    (true-peak (make-silence (nami:samples 100) :sample-rate 48000 :format :f64))
  (list db lin))
=> (NIL 0.0d0)
```

### truncate-silence

`(sound &key (threshold-db -50.0d0) (min-duration 0.2d0) (keep 0.05d0))`

Shortens any silent span below THRESHOLD-DB lasting longer than MIN-DURATION
down to KEEP (seconds or NAMI:SAMPLES). Regions follow their audio.

Examples:

```lisp
(let ((arr (make-array 100 :element-type 'double-float :initial-element 0.0d0)))
  (loop for i from 0 below 20 do (setf (aref arr i) 0.5d0))
  (loop for i from 80 below 100 do (setf (aref arr i) 0.5d0))
  (sound-frames (truncate-silence (make-sound-from-arrays arr :sample-rate 1000 :format :f64)
                                  :min-duration (nami:samples 20)
                                  :keep (nami:samples 10))))
=> 50
```

### undo

`(sound &optional (steps 1))`

Returns the ancestor version STEPS back from SOUND (default 1). Signals
SOUND-ERROR with a USE-VALUE restart if SOUND has fewer than STEPS ancestors.

Examples:

```lisp
(let* ((s0 (make-sound-from-arrays #(0 1)))
       (s1 (snapshot s0 :v1)))
  (eq (undo s1) s0))
=> T
```

### unload-rubberband-library

`nil`

Unloads librubberband if currently loaded and clears cached foreign pointers.
Safe to call when not loaded. Returns NIL.

Examples:

```lisp
(progn (unload-rubberband-library) (stringp (load-rubberband-library)))
=> T
```

### unload-samplerate-library

`nil`

Unloads libsamplerate if currently loaded and clears cached foreign pointers.
Safe to call when not loaded. Returns NIL.

Examples:

```lisp
(progn (unload-samplerate-library) (stringp (load-samplerate-library)))
=> T
```

### unload-sndfile-library

`nil`

Unloads libsndfile if currently loaded and clears cached foreign pointers.
Safe to call when not loaded. Returns NIL.

Examples:

```lisp
(progn (unload-sndfile-library) (stringp (load-sndfile-library)))
=> T
```

### use-first

`(&optional condition)`

Invokes the active USE-FIRST restart, used when FIND-REGION or RESOLVE-REGION
signals INVALID-REGION because a region name matches more than one region.

Examples:

```lisp
(handler-bind ((invalid-region (lambda (c) (use-first c))))
  (restart-case (error 'invalid-region :region-spec :verse :message "ambiguous")
    (use-first () :first-match)))
=> :FIRST-MATCH
```

### use-library-path

`(path &optional condition)`

Invokes the active USE-LIBRARY-PATH restart with PATH (a pathname or
namestring), typically from a handler for NATIVE-LIBRARY-NOT-FOUND.

Examples:

```lisp
(handler-bind ((sound-error (lambda (c) (use-library-path "/opt/lib/libsndfile.dylib" c))))
  (restart-case (error 'sound-error :message "missing")
    (use-library-path (p) p)))
=> "/opt/lib/libsndfile.dylib"
```

### varispeed

`(sound ratio &key (method :resample) region (crossfade *default-crossfade*))`

Changes both playback speed and pitch of SOUND (or REGION) together by RATIO
(like tape speed), keeping SOUND-RATE unchanged. RATIO > 1 speeds up and raises
pitch (length scales by 1/RATIO); 0 < RATIO < 1 slows down and lowers pitch.
METHOD selects the algorithm:
- :RESAMPLE (default) — libsamplerate best-quality sinc (clean, anti-aliased);
- :TAPE — cheap linear interpolation with aliasing;
- :ZERO-ORDER — zero-order hold with no interpolation at all.

Regions, marks, labels, and loops scale with the length change; regions
straddling a :REGION-scoped varispeed continue across its boundaries. Exactness
is dropped.

Examples:

```lisp
(let* ((s (make-silence 0.1d0 :sample-rate 48000 :format :f64))
       (v (varispeed s 2.0d0 :method :tape)))
  (list (sound-rate v) (sound-frames v)))
=> (48000 2400)
```

### warp-envelope

`(env &key (scale 1.0d0) (offset 0.0d0) invert (exaggerate 1.0d0) (smooth 0) (time-scale 1.0d0))`

Returns a new transformed ENVELOPE:
- INVERT (boolean): reflects levels around (max 1.0 max-level).
- EXAGGERATE (positive real): raises normalised levels to power EXAGGERATE.
- SMOOTH (non-negative integer): moving-average radius over breakpoints.
- SCALE / OFFSET: linear amplitude scaling and offset.
- TIME-SCALE (positive real): scales all segment durations.

Examples:

```lisp
(envelope-levels (warp-envelope (make-envelope '(0 0.5 1) '(1 1)) :invert t))
=> #(1.0d0 0.5d0 0.0d0)
```

### write-sound

`(sound path &key format bit-depth (seed 20261220) metadata (report-clipping t))`

Writes SOUND to PATH (WAV, BWF, RF64, AIFF, or FLAC) via libsndfile and
returns PATH. FORMAT defaults from PATH's extension; BIT-DEPTH defaults to
:F32 for WAV/RF64 and :PCM24 for FLAC/BWF/AIFF.

Writes to a temporary file in the same directory as the resolved target (following
symlinks), fsyncs it, verifies the frame count and the last frame, and atomically
renames it over the target on success, keeping the original file's mode. If
anything fails, the original stays as it was. Refuses read-only targets.
Overwriting a sound's own source file completes safely without corrupting the
output; call READ-SOUND again afterwards to read the updated file (earlier
uncached versions referencing the old file will signal SOUND-IO-ERROR).

Writing at an integer PCM depth (:PCM8, :PCM16, :PCM24, :PCM32) applies TPDF
dither unless SOUND is already exact at or below that depth (which includes a
version produced by DITHER-TPDF, or a PCM file only trimmed/remapped), or was
explicitly opted out at that target depth via (DITHER s :METHOD :NONE :BITS n).
Integer PCM outputs disable libsndfile's double normalisation
(SFC_SET_NORM_DOUBLE) and write exact signed integer code values.
On WAV/BWF, writes BWF bext chunks, cue markers (marks, WAV regions via
cue+ltxt, labels, names/text via LIST/adtl labl/note), and smpl loops; warns if
a non-WAV format drops annotations or loops, or if >100 cue entries or >16
loops are truncated. Signals CLIPPING-WARNING if any sample exceeds [-1.0, 1.0]
when REPORT-CLIPPING is true.

Examples:

```lisp
(let* ((tmp (merge-pathnames "nami-sound-doc-write.wav" (uiop:temporary-directory)))
       (s (make-sound-from-arrays #(0.0 0.25 -0.25) :sample-rate 48000)))
  (unwind-protect
       (progn
         (write-sound s tmp :bit-depth :pcm16)
         (and (probe-file tmp) t))
    (when (probe-file tmp) (delete-file tmp))))
=> T
```

### write-wav

`(path &optional condition)`

Invokes the active WRITE-WAV restart with PATH (a pathname or namestring),
used by AUDITION on non-macOS platforms to write a WAV file instead of playing
audio.

Examples:

```lisp
(handler-bind ((sound-error (lambda (c) (write-wav "/tmp/out.wav" c))))
  (restart-case (error 'sound-error :message "no player")
    (write-wav (p) p)))
=> "/tmp/out.wav"
```

### zigzag

`(sound times &key (crossfade 0))`

CDP-style zigzag extension: walks through SOUND along the list of time
positions TIMES (seconds or NAMI:SAMPLES, at least 2 points), reading forward
when T_i < T_{i+1} and reversed when T_i > T_{i+1}. Optional CROSSFADE blends
the turning points.

Examples:

```lisp
(let ((s (make-sound-from-arrays #(0.0d0 1.0d0 2.0d0 3.0d0) :format :f64)))
  (aref (sound-samples (zigzag s (list (nami:samples 0) (nami:samples 3) (nami:samples 1)))) 0))
=> #(0.0d0 1.0d0 2.0d0 2.0d0 1.0d0)
```

## Macros

### defsound

`(name source &key (format :f32) loader)`

Defines or refreshes a named sound NAME from SOURCE (a SOUND or file path).
Re-evaluating DEFSOUND with an unchanged file returns the cached SOUND without
reloading.

Examples:

```lisp
(prog1 (soundp (defsound :doc-macro-sound (make-sound-from-arrays #(0 1))))
  (remove-sound :doc-macro-sound))
=> T
```

## Generic functions

### clipping-warning-count

`(condition)`

Returns the number of clipped samples reported by CLIPPING-WARNING C.

Examples:

```lisp
(clipping-warning-count (make-condition 'clipping-warning :count 12 :peak 1.5d0))
=> 12
```

### clipping-warning-peak

`(condition)`

Returns the peak absolute sample amplitude reported by CLIPPING-WARNING C.

Examples:

```lisp
(clipping-warning-peak (make-condition 'clipping-warning :count 1 :peak 1.25d0))
=> 1.25d0
```

### invalid-region-spec

`(condition)`

Returns the offending region specification from INVALID-REGION condition C.

Examples:

```lisp
(invalid-region-spec (make-condition 'invalid-region :region-spec :missing))
=> :MISSING
```

### native-library-install-hint

`(condition)`

Returns the platform-specific installation hint string for the missing library in C.

Examples:

```lisp
(native-library-install-hint (make-condition 'native-library-not-found :library-name "x" :install-hint "brew install x"))
=> "brew install x"
```

### native-library-name

`(condition)`

Returns the logical name of the missing native library in C.

Examples:

```lisp
(native-library-name (make-condition 'native-library-not-found :library-name "libsndfile"))
=> "libsndfile"
```

### native-library-searched

`(condition)`

Returns the list of paths or sonames tried when loading the library in C.

Examples:

```lisp
(native-library-searched (make-condition 'native-library-not-found :library-name "x" :searched '("a" "b")))
=> ("a" "b")
```

### sound-error-message

`(condition)`

Returns the error message string from SOUND-ERROR condition C.

Examples:

```lisp
(sound-error-message (make-condition 'sound-error :message "oops"))
=> "oops"
```

### sound-io-path

`(condition)`

Returns the file path associated with SOUND-IO-ERROR condition C, or NIL.

Examples:

```lisp
(sound-io-path (make-condition 'sound-io-error :path "a.wav" :message "failed"))
=> "a.wav"
```

### unsupported-format-name

`(condition)`

Returns the unsupported format designator from UNSUPPORTED-FORMAT condition C.

Examples:

```lisp
(unsupported-format-name (make-condition 'unsupported-format :format-name :wma))
=> :WMA
```

## Variables and symbol macros

### *audition-command-runner*

Optional hook (LAMBDA (COMMAND-LIST) ...) used by AUDITION instead of
UIOP:RUN-PROGRAM, so tests can verify the exact afplay invocation without
opening an audio device.

Examples:

```lisp
(let ((ran nil))
  (let ((*audition-command-runner* (lambda (cmd) (setf ran cmd)))
        (*audition-platform* :darwin))
    (audition (make-sound-from-arrays #(0.0d0 0.5d0) :format :f64))
    (string= (first ran) "/usr/bin/afplay")))
=> T
```

### *audition-platform*

Current platform keyword for AUDITION (:DARWIN on macOS, :OTHER elsewhere).
Bindable in tests to exercise both macOS afplay and non-macOS restart paths.

Examples:

```lisp
(and (member *audition-platform* '(:darwin :other)) t)
=> T
```

### *cache-budget-mb*

Maximum memory budget in megabytes for the LRU audio chunk cache.
Default is 256 MB. Setting a smaller value evicts least-recently-used entries
on the next cache write.

Examples:

```lisp
(plusp *cache-budget-mb*)
=> T
```

### *change-hooks*

List of functions called when a sound version, snapshot, region, or named
sound changes. Each hook is called as (FUNCALL HOOK EVENT-TYPE SOUND &KEY DETAIL).

Examples:

```lisp
(listp *change-hooks*)
=> T
```

### *chunk-frames*

Default chunk size in frames for piecewise lazy evaluation and caching.

Examples:

```lisp
(plusp *chunk-frames*)
=> T
```

### *default-crossfade*

Default raised-cosine crossfade duration in seconds (10 ms) at region splice
edges. Pass :CROSSFADE 0 to disable crossfading.

Examples:

```lisp
(= *default-crossfade* 0.01d0)
=> T
```

### *librubberband-path*

Explicit path or soname for librubberband loaded by LOAD-RUBBERBAND-LIBRARY.
When NIL, standard platform locations are searched (/opt/homebrew/lib and
/usr/local/lib on macOS; librubberband.so.2 on Linux).

Examples:

```lisp
(let ((*librubberband-path* "/nonexistent/librubberband.dylib"))
  (handler-case (load-rubberband-library)
    (native-library-not-found (c) (native-library-name c))))
=> "librubberband"
```

### *libsamplerate-path*

Explicit path or soname for libsamplerate loaded by LOAD-SAMPLERATE-LIBRARY.
When NIL, standard platform locations are searched (/opt/homebrew/lib and
/usr/local/lib on macOS; libsamplerate.so.0 on Linux).

Examples:

```lisp
(let ((*libsamplerate-path* "/nonexistent/libsamplerate.dylib"))
  (handler-case (load-samplerate-library)
    (native-library-not-found (c) (native-library-name c))))
=> "libsamplerate"
```

### *libsndfile-path*

Explicit path or soname for libsndfile loaded by LOAD-SNDFILE-LIBRARY.
When NIL, standard platform locations are searched (/opt/homebrew/lib and
/usr/local/lib on macOS; libsndfile.so.1 on Linux).

Examples:

```lisp
(let ((*libsndfile-path* "/nonexistent/libsndfile.dylib"))
  (handler-case (load-sndfile-library)
    (native-library-not-found (c) (native-library-name c))))
=> "libsndfile"
```

## Conditions

### clipping-warning

Signalled when samples exceed [-1.0, 1.0] during write or conversion,
so precision loss or clipping is never silent.

Examples:

```lisp
(clipping-warning-count (make-condition 'clipping-warning :count 3 :peak 1.25d0))
=> 3
```

### invalid-region

Signalled when a region, span, or selection is malformed or out of bounds.

Examples:

```lisp
(invalid-region-spec (make-condition 'invalid-region :region-spec '(5 2) :message "start > end"))
=> (5 2)
```

### native-library-not-found

Signalled when a required native shared library (such as libsndfile)
cannot be loaded. Readers: NATIVE-LIBRARY-NAME, NATIVE-LIBRARY-SEARCHED,
and NATIVE-LIBRARY-INSTALL-HINT. Loaders establish a USE-LIBRARY-PATH restart.

Examples:

```lisp
(let ((c (make-condition 'native-library-not-found
                         :library-name "libsndfile"
                         :searched '("/no/such.dylib")
                         :install-hint "Install libsndfile.")))
  (native-library-name c))
=> "libsndfile"
```

### sound-cancelled

Signalled by AWAIT-SOUND when a background SOUND-FUTURE was cancelled
via CANCEL-FUTURE before completion.

Examples:

```lisp
(sound-error-message (make-condition 'sound-cancelled))
=> "Sound operation was cancelled."
```

### sound-error

Base condition for all errors signalled by NAMI-SOUND.
SOUND-ERROR-MESSAGE returns the human-readable description.

Examples:

```lisp
(handler-case (error 'sound-error :message "bad audio")
  (sound-error (c) (sound-error-message c)))
=> "bad audio"
```

### sound-io-error

Signalled when reading or writing an audio file fails.

Examples:

```lisp
(sound-io-path (make-condition 'sound-io-error :path "foo.wav" :message "not found"))
=> "foo.wav"
```

### unsupported-format

Signalled when an audio format or codec is not supported by the
loaded libsndfile build or by the requested operation.

Examples:

```lisp
(unsupported-format-name (make-condition 'unsupported-format :format-name :wma))
=> :WMA
```

## Classes and types

### envelope

A breakpoint envelope represented by LEVELS (N+1 reals), TIMES (N segment
durations in seconds), and CURVES (N curve descriptors: :LINEAR, :COSINE,
:EXP, :LOG, :STEP, or numeric curvature).

Examples:

```lisp
(let ((e (make-envelope '(0 1 0) '(0.5 0.5))))
  (list (envelope-p e) (envelope-duration e)))
=> (T 1.0d0)
```

### label

A named label attached to a SOUND, spanning [START, END) (point label when
START = END) with descriptive TEXT.

Examples:

```lisp
(let ((l (make-label :note 100 :end 200 :text "A4")))
  (list (label-name l) (label-start l) (label-end l) (label-text l)))
=> (:NOTE 100 200 "A4")
```

### mark

A named single-frame position stored with a SOUND.

Examples:

```lisp
(let ((m (make-mark :hit 1200 :text "snare")))
  (list (mark-name m) (mark-position m)))
=> (:HIT 1200)
```

### region

A named frame span [START, END) stored with a SOUND, with optional CHANNELS and TEXT.

Examples:

```lisp
(let ((r (make-region :verse 0 48000 :text "Verse 1")))
  (list (region-name r) (region-start r) (region-end r)))
=> (:VERSE 0 48000)
```

### selection

A frame span [START, END) with optional CHANNELS list (NIL means all channels).

Examples:

```lisp
(let ((sel (make-selection 0 48000)))
  (list (selection-start sel) (selection-end sel)))
=> (0 48000)
```

### sound

An immutable version of an audio sound. Each operation returns a new SOUND
whose SOUND-PARENT is the input version; nothing is mutated in place.

Examples:

```lisp
(soundp (make-sound-from-arrays #(0.0d0 0.5d0 -0.5d0)))
=> T
```

### sound-future

A background evaluation handle supporting progress reporting (FUTURE-PROGRESS),
cancellation (CANCEL-FUTURE), and blocking wait (AWAIT-SOUND).

Examples:

```lisp
(let* ((s (make-sound-from-arrays #(0.0 0.5 1.0)))
       (f (eval-async s)))
  (prog1 (sound-future-p f)
    (await-sound f)))
=> T
```

### spectral

An immutable, lazy spectral (STFT) representation of a SOUND.
Frames are streamed on demand through the engine's FFT/IFFT and windows rather
than materialising the entire spectrogram in memory.

Examples:

```lisp
(let* ((s (make-sound-from-arrays #(0.0d0 0.5d0 -0.5d0 0.25d0) :format :f64))
       (sp (analyse s :size 64 :hop 16)))
  (list (spectralp sp) (spectral-fft-size sp) (spectral-bin-count sp)))
=> (T 64 33)
```

---

Generated by lisp/tools/reference.lisp; do not edit.
