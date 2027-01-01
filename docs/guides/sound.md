# Guide: Offline Sound Editing, Envelopes and Analysis (`nami-sound`)

`nami-sound` is Nami's Common Lisp library for interactive offline sound
editing, regions, envelopes, analysis, and stream processing through the engine
harness. Every operation is non-destructive and lazy: it returns a new
immutable sound version, shares audio through a pull-based chunk cache, and
keeps earlier versions intact for undo and comparison.

Every runnable Lisp block in this guide is executed as part of
`lisp/sound/test.sh engine`.

## Setup

Build the engine, client library, and measurement harness from the repository
root (and ensure `libsndfile` is installed):

    make engine client harness

Load `nami-sound` from SBCL:

```lisp no-run
(asdf:load-asd (merge-pathnames "lisp/nami-engine.asd" (uiop:getcwd)))
(asdf:load-asd (merge-pathnames "lisp/sound/nami-sound.asd" (uiop:getcwd)))
(asdf:load-system :nami-sound)
```

`nami-sound` has no symbol clashes with `common-lisp`, `nami`, or
`nami-patterns`, so a session package can use them together:

```lisp
(defpackage #:sound-guide
  (:use #:cl #:nami #:nami-sound))
```

```lisp
(in-package #:sound-guide)
```

## Sounds, versions and history

You can build a root sound from arrays, read one lazily from disk with
`read-sound`, or render one from the engine with `render-sound`. Exact sample
positions use `(samples n)` (from `nami`), and times in seconds are plain
reals.

```lisp
(defparameter *sr* 48000)
(defparameter *tone*
  (let ((arr (make-array 24000 :element-type 'double-float)))
    (dotimes (i 24000)
      (setf (aref arr i) (* 0.4d0 (sin (/ (* 2.0d0 pi 440.0d0 i) *sr*)))))
    (make-sound-from-arrays arr :sample-rate *sr* :format :f64)))
```

Check its properties:

```lisp
(list (sound-frames *tone*) (sound-rate *tone*) (sound-channels *tone*) (sound-duration *tone*))
=> (24000 48000 1 1/2)
```

Every edit returns a new version. `snapshot` names a point in the chain,
`history` lists every version from root to current, `undo` steps back, and
`compare-sounds` measures the difference between any two versions:

```lisp
(defparameter *v1* (snapshot (gain *tone* -6.0d0) :quieter))
(defparameter *v2* (fade *v1* :in 0.05d0 :out 0.05d0 :curve :cosine))
(list (length (history *v2*))
      (eq (find-snapshot *v2* :quieter) *v1*)
      (eq (undo *v2*) *v1*))
=> (4 T T)
```

```lisp
(getf (compare-sounds *tone* *tone*) :max-abs-diff)
=> 0.0d0
```

## Reading, writing and `defsound`

`write-sound` supports WAV, BWF, RF64, AIFF, and FLAC. Writing at a lower bit
depth applies TPDF dither unless the version is already exact at that depth
(which includes a version produced by `dither`); to truncate deliberately, use
`(dither s :method :none :bits n)`. A version stays exact, and keeps that choice,
through any edit that doesn't change sample values: cutting, joining, reversing,
annotating, copying a mono channel to stereo. Silence is exact at every depth.
Clipping is reported on write.
`read-sound` opens WAV, BWF, RF64, AIFF, FLAC, Ogg, and MP3 lazily via
`libsndfile` seeking without loading large files whole.

```lisp
(defparameter *wav-path* (merge-pathnames "nami-sound-guide.wav" (uiop:temporary-directory)))
(write-sound *v2* *wav-path* :bit-depth :pcm24)
(defparameter *reloaded* (read-sound *wav-path* :format :f64))
(sound-frames *reloaded*)
=> 24000
```

`defsound` caches a file by path and modification time so re-evaluating it does
not reload unchanged files:

```lisp
(defsound :guide-tone *wav-path* :format :f64)
(eq (find-sound :guide-tone) (register-sound :guide-tone *wav-path* :format :f64))
=> T
```

```lisp
(remove-sound :guide-tone)
(when (probe-file *wav-path*) (delete-file *wav-path*))
```

## Regions, marks, labels and editing

Attach named regions and marks to a sound, and they follow later edits:

```lisp
(defparameter *annotated*
  (add-mark (add-region *tone* :middle 0.1d0 0.3d0) :hit 0.2d0))
```

Trimming `[0.05, 0.45)` shifts the region and mark by `-0.05` s (`-2400` frames):

```lisp
(defparameter *trimmed* (trim *annotated* 0.05d0 0.45d0))
(list (region-start (find-region *trimmed* :middle))
      (region-end (find-region *trimmed* :middle))
      (mark-position (find-mark *trimmed* :hit)))
=> (2400 12000 7200)
```

A region goes on for as long as its audio moves on in the same direction, so a
cut inside a region only shortens it. Where the audio jumps back, a new region
starts. `repeat` therefore gives one region for each copy:

```lisp
(defun spans (sound)
  (mapcar (lambda (r) (list (region-start r) (region-end r))) (sound-regions sound)))
(defparameter *phrase* (add-region (trim *tone* (samples 0) (samples 1000)) :phrase (samples 0) (samples 1000)))
(spans (repeat *phrase* 2))
=> ((0 1000) (1000 2000))
```

`overlay`, `mix` and `iterate` add sounds together instead of placing them one
after another, so each added copy is tracked on its own and never joins the
original. You can hear no difference when the copies are end to end, but a cut
across them shows it. Here the cut takes frames 400 to 1600, from the first copy
into the second. After `repeat`, the audio moves on from frame 399 of the phrase
to frame 600, so one region covers it. After `overlay`, there are still two:

```lisp
(spans (cut (repeat *phrase* 2) (samples 400) (samples 1600)))
=> ((0 800))
```

```lisp
(spans (cut (overlay *phrase* *phrase* :at (samples 1000)) (samples 400) (samples 1600)))
=> ((0 400) (400 800))
```

Once a name occurs more than once, using it signals `invalid-region` and lists
the matches. The `use-first` restart takes the earliest; to choose another, pass
the region itself:

```lisp
(region-start (handler-bind ((invalid-region #'use-first))
                (find-region (repeat *phrase* 2) :phrase)))
=> 0
```

```lisp
(sound-frames (copy (repeat *phrase* 2) (second (sound-regions (repeat *phrase* 2)))))
=> 1000
```

A region limited to some channels (`:channels` in `add-region`) follows those
channels through `split-channels`, `merge-channels` and `remix`.

A file loop survives if the result holds it whole and continuous from one copy;
otherwise it's dropped with one warning. If a later edit puts the parts of a cut
loop back together, the loop comes back.

Any operation accepts `:region` (a name, span, or selection) and splices the
processed result back with a 10 ms raised-cosine crossfade by default
(`:crossfade 0` disables it):

```lisp
(defparameter *rev-mid* (reverse-sound *annotated* :region :middle :crossfade 0.01d0))
(sound-frames *rev-mid*)
=> 24000
```

Editing and channel operations compose lazily:

```lisp
(defparameter *stereo-phrase*
  (join-sounds (list (pan *v2* -0.7d0)
                     (pan (reverse-sound *v2*) 0.7d0))
               :crossfade 0.02d0))
(sound-channels *stereo-phrase*)
=> 2
```

## Levels, silence and envelopes

```lisp
(defparameter *normed* (normalize-peak *v2* :target-db -3.0d0))
(< (abs (- (getf (stat *normed*) :peak-db) -3.0d0)) 1.0d-6)
=> T
```

Breakpoint envelopes store `(levels times curves)`. You can construct one by
hand, extract one from an existing sound, warp it, and impose it onto another:

```lisp
(defparameter *env* (make-envelope '(0 1 0.2 1 0) '(0.1 0.15 0.1 0.15) :curves :cosine))
(defparameter *shaped* (impose-envelope *tone* (warp-envelope *env* :exaggerate 1.5d0)))
(sound-frames *shaped*)
=> 24000
```

## Analysis: `stat`, `peak-overview` and `detect-onsets`

`stat` reports peak, RMS, DC offset, crest factor, and clipping; `peak-overview`
computes multi-zoom min/max envelopes; `detect-onsets` uses the engine's FFT and
windows through the harness:

```lisp
(length (peak-overview *shaped* :levels '(32 128 512)))
=> 3
```

```lisp
(let ((bursts (make-array 48000 :element-type 'double-float :initial-element 0.0d0)))
  (dolist (t0 '(4800 24000))
    (dotimes (k 4800)
      (setf (aref bursts (+ t0 k))
            (* 0.8d0 (exp (/ (- (float k 1.0d0)) 1200.0d0))
               (sin (/ (* 2.0d0 pi 997.0d0 k) *sr*))))))
  (length (detect-onsets (make-sound-from-arrays bursts :sample-rate *sr* :format :f64))))
=> 2
```

## Mastering: loudness, true-peak limiting and noise-shaped dither

`loudness` measures EBU R128 integrated loudness (LUFS), momentary and
short-term series, loudness range (LRA), and 4× oversampled true peak (dBTP).
`normalize-loudness` targets integrated loudness, `limit-true-peak` applies a
look-ahead true-peak limiter (8× oversampled detection), and `dither` supports
5th-order F-weighted noise shaping (`:method :noise-shaped`) alongside TPDF:

```lisp
(defparameter *master*
  (dither
    (limit-true-peak
      (normalize-loudness *v2* :target-lufs -14.0d0)
      :ceiling -1.0d0)
    :bits 16 :method :noise-shaped))
(<= (true-peak *master*) -0.95d0)
=> T
```

## Sample-rate conversion, varispeed, time-stretch and pitch-shift

`resample` converts sample rate using `libsamplerate` (`:best`, `:medium`,
`:fastest`) or pure-Lisp crude modes (`:linear`, `:drop` / `:zero-order`),
scaling annotations and BWF time references automatically. `varispeed` changes
speed and pitch together (`:resample`, `:tape`, `:zero-order`):

```lisp
(sound-rate (resample *v2* 44100 :method :best))
=> 44100
```

```lisp
(sound-frames (varispeed *v2* 2.0d0 :method :tape))
=> 12000
```

`time-stretch` and `pitch-shift` decouple duration and pitch via `librubberband`
(the default `:rubberband`, with `:formants :keep` to preserve vocal/timbral
resonances or `:formants :shift` to scale them with pitch), Nami's own spectral
stretchers (`:phase-vocoder`, `:paulstretch`, `:nessstretch` for `time-stretch`;
`:phase-vocoder` for `pitch-shift`), and characterful lo-fi methods (`:granular`,
`:ola`, `:drop-repeat`, `:zero-order`):

```lisp
(sound-frames (time-stretch *v2* 1.5d0 :method :rubberband))
=> 36000
```

```lisp
(let ((st (time-stretch *v2* 1.5d0 :method :phase-vocoder)))
  (list (sound-frames st) (> (getf (stat st) :peak) 0.0d0)))
=> (36000 T)
```

```lisp
(sound-frames (pitch-shift *v2* 7 :unit :semitones :formants :keep))
=> 24000
```

```lisp
(let ((ps (pitch-shift *v2* 7 :method :phase-vocoder :formants :keep)))
  (list (sound-frames ps) (> (getf (stat ps) :peak) 0.0d0)))
=> (24000 T)
```

### Choosing a method and frame size

`:rubberband` stays the default for both `time-stretch` and `pitch-shift`.
**Rubber Band is the better choice** for general-purpose transparent stretching
and pitch shifting, for **piano and full mixes** (especially with `:formants
:keep` at large shifts, where `:phase-vocoder` can sound weak or ring on
decaying polyphonic notes), and for **crisp heavy shortening** below `0.5x`.

When you choose Nami's spectral methods (`:phase-vocoder`, `:paulstretch`,
`:nessstretch`), frame sizes scale with the sample rate (the values below are
for 44.1/48 kHz; halve at 22.05 kHz, double at 96 kHz):

| Material / goal | Recommended method & settings | Notes |
|---|---|---|
| **Drums & percussion** | `:rubberband`, or `:phase-vocoder` (`:fft-size 2048` default) with `:transient-reset t` or explicit hit times | Wrap `detect-onsets` frames with `(mapcar #'samples (detect-onsets s))` (on drums `detect-onsets` is ~1.3–2.7 ms off) or convert marks with `(mapcar (lambda (m) (samples (mark-position m))) (sound-marks s))`; `:transient-reset t` can miss drum hits too (kicks, full-kit hits) as well as soft or early hits. |
| **Voice** | `:rubberband`, or `:phase-vocoder` (`2048` default for both `time-stretch` and `pitch-shift :formants :keep`) | `2048` (~43 ms) keeps consonants clear while pitch-following true envelopes preserve vowel formants. |
| **Bass & notes below ~100 Hz** | `:rubberband`, or `:phase-vocoder` with `:fft-size 4096` | `pitch-shift :formants :shift` defaults to `4096` (~85 ms); pass `:fft-size 4096` explicitly for `time-stretch` and `pitch-shift :formants :keep` on bass. Notes below ~50 Hz need a larger `:fft-size`. |
| **Piano & decaying chords** | **`:rubberband` is better** for pitch shifting; for `time-stretch`, `:rubberband` or `:phase-vocoder :fft-size 4096` with `:transient-reset nil` | `:phase-vocoder :formants :keep` can thin or ring on decaying polyphonic chords. |
| **Full mixes** | **`:rubberband` is better** (above all for `pitch-shift :formants :keep` at large shifts); for `time-stretch`, `:rubberband` or `:phase-vocoder` (`2048`–`4096`, `:transient-reset nil`) | With `:channel-link t` (default), stereo image stays stable; `:channel-link nil` avoids pulling detuned stereo channels together. |
| **Very large stretches (20x–200x)** | `:paulstretch` (`:fft-size 16384`) for smooth ambient washes; `:nessstretch` (`:min-fft-size 512 :max-fft-size 65536`) to keep sharp high timing alongside separated low partials | Both stream piece by piece (`:local`), so pulling a 1 s slice from a 200x stretch computes only the requested range. |
| **Heavy shortening (< 0.5x)** | **`:rubberband` is better** for crisp attacks; `:phase-vocoder` automatically reduces its default hop below `0.5x` so short hits are not skipped | An explicit `:hop` overrides the adaptive hop. |

Pass explicit hit times from `detect-onsets` or `sound-marks` by converting frame indices with `samples` and marks with `mark-position` (with `:region`, hit times still refer to the original sound and hits outside the region are ignored):

```lisp
(let* ((hits-from-onsets (mapcar #'samples (detect-onsets *v2* :fft-size 1024 :hop 256)))
       (hits-from-marks (mapcar (lambda (m) (samples (mark-position m)))
                                (sound-marks *annotated*)))
       (st-o (time-stretch *v2* 1.5d0 :method :phase-vocoder :transient-reset hits-from-onsets))
       (st-m (time-stretch *annotated* 1.5d0 :method :phase-vocoder
                           :transient-reset hits-from-marks :region '(0.1d0 0.4d0))))
  (list (sound-frames st-o)
        (> (getf (stat st-o) :peak) 0.0d0)
        (> (getf (stat st-m) :peak) 0.0d0)))
=> (36000 T T)
```

```lisp
(let ((ps (time-stretch *v2* 20.0d0 :method :paulstretch :fft-size 2048 :seed 1))
      (ns (time-stretch *v2* 20.0d0 :method :nessstretch
                        :min-fft-size 256 :max-fft-size 2048 :seed 1)))
  (list (sound-frames ps)
        (sound-frames ns)
        (> (getf (stat (trim ps 0 0.25d0)) :peak) 0.0d0)
        (> (getf (stat (trim ns 0 0.25d0)) :peak) 0.0d0)))
=> (480000 480000 T T)
```

## Spectral processing (`analyse`, `blur-spectrum`, `freeze-spectrum`, `shift-spectrum`, `filter-spectrum`, `gate-spectrum`, `trace-partials`, `average-spectrum`, `edit-spectrum`, `compute-spectrogram`)

`analyse` returns an immutable, lazy `spectral` object that streams STFT frames
on demand through the engine harness rather than holding the full spectrogram
in memory. `resynthesise` rebuilds a `sound` by symmetric WOLA with exact
reconstruction when unchanged. `spectral-frame` reads any frame's magnitude and
phase arrays (`(values mag phase)`), caching 64-frame blocks under the LRU
budget.

All spectral transforms (`blur-spectrum`, `freeze-spectrum`, `shift-spectrum`,
`filter-spectrum`, `gate-spectrum`, `trace-partials`, `average-spectrum`,
`edit-spectrum`) are polymorphic: pass a `sound` to get a lazy `sound` (with
`:region` and `:crossfade`), or pass a `spectral` object to chain operations
without intermediate IFFT/FFT round-trips. `blur-spectrum`, `freeze-spectrum`,
`trace-partials`, and `average-spectrum` default to an 85 ms `:fft-size`
(`4096` at 44.1/48 kHz; use `:fft-size 8192` for close notes about 23–33 Hz
apart and for single notes up to about 60 Hz). `shift-spectrum`,
`filter-spectrum`, `gate-spectrum`, `edit-spectrum`, and `compute-spectrogram`
default to 43 ms (`2048` at 44.1/48 kHz). `shift-spectrum` runs piece by piece
(`:local`), linearly shifting all frequencies in Hz (inharmonic shift) and
muting content pushed past 0 Hz or Nyquist.

```lisp
(defparameter *spec* (analyse *v2* :size 1024 :hop 256))
(let ((rebuilt (resynthesise *spec*)))
  (list (spectralp *spec*)
        (spectral-fft-size *spec*)
        (sound-frames rebuilt)
        (< (getf (compare-sounds *v2* rebuilt) :max-abs-diff) 1.0d-12)))
=> (T 1024 24000 T)
```

```lisp
(defparameter *spec-chain*
  (resynthesise
    (shift-spectrum
      (blur-spectrum *spec* 0.04d0)
      50.0d0)))
(list (sound-frames *spec-chain*) (> (getf (stat *spec-chain*) :peak) 0.0d0))
=> (24000 T)
```

`freeze-spectrum` holds a moment (`:at`, relative to the region when `:region`
is given) for `:duration` (carrying tonal partials' phases coherently by
default, or `:phase :random` with a `:seed`). To avoid zero-padded boundary
frames, capture clamps to the first/last full STFT frame — at the default
`:fft-size 4096`, `:at 0` captures about 64 ms in (pass a smaller `:fft-size`
to get closer to the start or end). Because frozen audio no longer maps back to
source timeline positions, `freeze-spectrum` drops regions, marks, and labels
and emits one warning when dropping loops; `blur-spectrum` and `shift-spectrum`
keep annotations in place:

```lisp
(let ((fr (freeze-spectrum *v2* :at 0.25d0 :duration 0.4d0 :fft-size 1024 :hop 256)))
  (list (sound-frames fr) (> (getf (stat fr) :peak) 0.0d0)))
=> (19200 T)
```

### Spectral filtering (`filter-spectrum`)

`filter-spectrum` multiplies each STFT frame's magnitudes by a zero-phase
frequency response while leaving phases untouched (preserving stereo imaging)
and streams piece by piece (`:local`). The shape can be a breakpoint list
`'((freq gain) ...)` (`:interp :log` default or `:linear`, `:unit :linear`
default or `:db` where `<= -120 dB` maps to `0.0`), a `nami-sound:envelope`
whose x-axis is frequency in Hz directly, or a function `(freq)` — or
`(freq time)` with `:time-varying t`.

At the default 43 ms frame size (`2048` at 48 kHz), transitions at least
`~200 Hz` wide (about 8–10 bins; roughly `<= 48 dB/oct` above 2 kHz or
`<= 24 dB/oct` around 500 Hz) keep circular wrap-around below `-60 dB` and
pre-ringing under `~4 ms`; brick-wall steps and narrow `< 100 Hz` notches ring
and wrap across the frame on percussive hits.

```lisp
(let* ((lp (filter-spectrum *v2* '((0 0.0) (600 0.0) (1200 -24.0))
                            :unit :db :fft-size 1024 :hop 256))
       (sw (filter-spectrum *v2* (lambda (f tm)
                                   (if (< f (+ 300.0d0 (* 1200.0d0 tm))) 1.0d0 0.25d0))
                            :time-varying t :fft-size 1024 :hop 256)))
  (list (sound-frames lp) (sound-frames sw)
        (> (getf (stat lp) :peak) 0.0d0)
        (> (getf (stat sw) :peak) 0.0d0)))
=> (24000 24000 T T)
```

### Spectral gating (`gate-spectrum`)

`gate-spectrum` attenuates quiet STFT bins below a coherent window-gain
calibrated threshold (`:mode :db` dBFS default, or `:mode :relative` relative
to each frame's peak bin) with phases untouched and 64-frame checkpoints for
piece-by-piece (`:local`) streaming. Defaults (`:floor -18.0d0`, `:knee 6.0d0`,
`:release 0.060d0`, `:freq-smooth 2`, `:channel-link t`, plus asymmetric
`45/15 ms` detector steadying with fast attack opening) keep pauses smooth
without stray-peak musical-noise ringing or breaking up reverb tails; pass
`:release 0.03` for noisy speech with crisper pauses and consonants. Because
`:freq-smooth 2` averages a tone's power with its quieter neighbouring bins on
the detector, at the defaults a steady tone at `threshold` loses about `15 dB`
(about `5.8 dB` with `:freq-smooth 0`), reaches `-3 dB` about `4 dB` above
`threshold`, and passes untouched from about `8 dB` above `threshold`. Keep
`*cache-budget-mb*` large enough to hold at least one 64-frame checkpoint block
(about `0.5 MB` at default `:fft-size 2048` in `:f32`; the default `256 MB` is
ample even at `:fft-size 262144`), or every frame misses the cache and replays
its block from frame 0.

```lisp
(let ((gated (gate-spectrum *v2* -30.0d0 :floor -18.0d0 :fft-size 1024 :hop 256)))
  (list (sound-frames gated) (> (getf (stat gated) :peak) 0.0d0)))
=> (24000 T)
```

### Tracking the strongest partials (`trace-partials`)

`trace-partials` keeps only the `count` strongest tracked spectral peaks per
frame (capturing each partial's full monotonic window mainlobe with parabolic
frequency estimation, `:hysteresis 3.0d0` dB incumbency, and smooth `:attack` /
`:release` birth and death ramps) and zeroes everything else. In most musical
sounds the strongest partials are the lowest ones; pass `:lo` and `:hi` (in Hz)
to focus on a higher register, and `:floor` (dBFS) to ignore quiet background
peaks. With `:blackman-harris`, a raw un-faded DC or Nyquist offset leaks
slightly at a sound's zero-padded edges (`~0.018` peak from `0.8` DC); `:hann`
and `:blackman` reject pure DC and Nyquist to `0.0`. Like `gate-spectrum`,
`trace-partials` caches 64-frame checkpoint blocks in `*cache-budget-mb*` (about
`1 MB` at default `:fft-size 4096` in `:f32`); keep `*cache-budget-mb*` large
enough for at least one block or evaluation becomes very slow.

```lisp
(let ((tr (trace-partials *v2* 2 :lo 100.0d0 :hi 2000.0d0 :fft-size 1024 :hop 256)))
  (list (sound-frames tr) (> (getf (stat tr) :peak) 0.0d0)))
=> (24000 T)
```

### Averaging a spectrum (`average-spectrum`)

`average-spectrum` collapses a sound (or a `:weights`-weighted list of sounds or
`spectral` objects) into one steady sound of `:duration`, skipping frames more
than 60 dB below each input's peak by default (`:silence-db -60.0d0`; pass
`:silence-db nil` to include silence). A completely silent sound in a list still
counts towards `:weights` (a tone averaged equally with silence comes out
`3 dB` lower). It reuses `freeze-spectrum`'s phase
handling and `:synthetic` provenance.

Keep four physical properties in mind:
- Averaged bass and narrow low-frequency bands waver naturally like stationary
  Gaussian noise of the same spectrum.
- If two notes fall in the same FFT bin, their combined pitch is the in-bin
  power-weighted mean of their tracked frequencies, which leans up to about
  `0.5 Hz` towards the bin's centre.
- At the default 85 ms `:fft-size`, tones in sounds shorter than about `0.5 s`
  read low in single-frequency peak level because of boundary-frame window
  truncation (total RMS stays accurate).
- Averaging a whole spoken recording turns it into voice-shaped noise, and
  moving bass or melodic lines blend into a slow swell; for a steady pitched
  drone, average a single held vowel or sustained note with `:region`.

```lisp
(let ((avg (average-spectrum *v2* :duration 0.25d0 :fft-size 1024 :hop 256)))
  (list (sound-frames avg) (> (getf (stat avg) :peak) 0.0d0)))
=> (12000 T)
```

### Custom frame edits (`edit-spectrum`)

`edit-spectrum` runs your own function on every STFT frame and channel in-place,
clamping negative magnitudes to `0.0d0`, rejecting `NaN`/`±Inf` with
`sound-error`, and enforcing real DC/Nyquist phases. Choose between its two
forms depending on whether a frame depends only on itself or on earlier frames:

- **Stateless (default, `:stateful nil`):** pass a pure 3-argument function
  `(lambda (mags phases info) ...)`. Use this whenever each frame depends only
  on its own bins and `info` (gains, combs, phase shifts, robotization). It
  streams piece by piece (`:local`), so your function may run **on another
  thread**, **in any frame order**, and **more than once** for the same frame
  (under chunk overlap or cache eviction).
- **Stateful (`:stateful t`):** pass a **0-argument maker function**
  `(lambda () (let ((state ...)) (lambda (mags phases info) ...)))`. Use this
  when the edit carries state from earlier frames (decay tails, smoothers,
  trackers). It takes a maker so every sequential run from frame 0 gets fresh,
  isolated state without storing every frame in memory: repeated reads, retries
  after an error or cancellation, and concurrent threads never interfere with
  each other. Your maker and frame function may still run **more than once**
  and **on another thread** (for instance when read twice or under
  `eval-async`), and random-access `spectral-frame` on a `spectral` object
  replays from frame 0 on cache misses.

> **Common mistakes:**
> - Never allocate mutable state *outside* the maker
>   (`(let ((prev nil)) (edit-spectrum s (lambda () (lambda ...)) :stateful t))`).
>   Putting `prev` outside shares one mutated buffer across replays, retries, and
>   threads; always allocate state inside `(lambda () (let ((prev nil)) ...))`.
> - Keep one state slot per channel indexed by `(getf info :channel)`: the frame
>   function is called once per channel on each frame, so sharing a single `prev`
>   across channels leaks one channel's tail into the other on stereo sounds.
> - Copy `mags` or `phases` (for example `(copy-seq mags)`) if your callback
>   keeps a previous frame: the same arrays are reused on every frame, so storing
>   the vector directly silently overwrites your saved state.

Passing a 3-argument function with `:stateful t`, or a 0-argument maker without
`:stateful t`, signals `sound-error` telling you which form to use.

```lisp
;; Stateless (default): pure 3-argument (mags phases info) function
(let ((comb (edit-spectrum *v2*
                           (lambda (mags phases info)
                             (declare (ignore phases))
                             (let ((df (getf info :bin-hz)))
                               (dotimes (k (length mags))
                                 (let ((g (* 0.5d0 (+ 1.0d0 (cos (* 2.0d0 pi (/ (* k df) 220.0d0)))))))
                                   (setf (aref mags k) (* (aref mags k) g g))))))
                           :fft-size 1024 :hop 256)))
  (list (sound-frames comb) (> (getf (stat comb) :peak) 0.0d0)))
=> (24000 T)
```

```lisp
;; Stateful (:stateful t): 0-argument maker with per-channel state inside
(let ((tail (edit-spectrum *v2*
                           (lambda ()
                             (let ((prev nil))
                               (lambda (mags phases info)
                                 (declare (ignore phases))
                                 (unless prev
                                   (setf prev (make-array (getf info :channels) :initial-element nil)))
                                 (let* ((c (getf info :channel))
                                        (pm (aref prev c)))
                                   (if pm
                                       (dotimes (k (length mags))
                                         (let ((v (max (aref mags k) (* 0.85d0 (aref pm k)))))
                                           (setf (aref mags k) v (aref pm k) v)))
                                       (setf (aref prev c) (copy-seq mags)))))))
                           :stateful t :fft-size 1024 :hop 256)))
  (list (sound-frames tail) (> (getf (stat tail) :peak) 0.0d0)))
=> (24000 T)
```

### Computing a spectrogram (`compute-spectrogram`)

`compute-spectrogram` synchronously analyses a `sound` (optionally sliced by
`:region`) or a `spectral` chain into a coherent window-gain calibrated
spectrogram plist (`:data`, `:frames`, `:stft-frames`, `:bins`, `:channels`,
`:times`, `:freqs`, `:scale`, `:format`, etc.). `:scale` defaults to `:db`
(clamped at `:floor-db -120.0d0`; `:linear` and `:power` are also supported),
and `:columns` downsamples time frames by max-pooling so short transients stay
visible at low zoom. When `:columns` is omitted and the full matrix would
exceed `*cache-budget-mb*`, `compute-spectrogram` signals `sound-error` with a
suggested `:columns` count that fits within the budget. Passing `:channel`
overrides any channel filter on `:region`; when `:region` selects a subset of
channels with `:channel nil`, `:channels` gives the returned count while
`:channel` remains `nil`.

```lisp
(let ((sg (compute-spectrogram *v2* :columns 32 :fft-size 1024 :hop 256)))
  (list (getf sg :frames) (getf sg :bins) (getf sg :channels) (getf sg :scale)))
=> (32 513 1 :DB)
```

## Stream processes and auditioning

`apply-synth` runs any Nami ugen or synthdef offline through the harness,
aligning declared latency and extending by `:tail`. `render-sound` renders an
engine score offline via `nami:render-offline`:

```lisp
(defugen guide-onepole (in (coeff :range (0 99/100) :default 1/2))
  (state (y1 0))
  (let ((y (+ (* (- 1 coeff) in) (* coeff y1))))
    (setf y1 y)
    y))
(defparameter *filtered*
  (apply-synth *v2* 'guide-onepole :args '(:coeff 4/5) :tail 0.1d0))
(sound-frames *filtered*)
=> 28800
```

On macOS (until engine plan 3c's buffers exist), `audition` renders to a
temporary WAV and plays it via `/usr/bin/afplay`. On other platforms, it
signals `sound-error` with a `write-wav` restart:

```lisp no-run
(audition *filtered*)
```
