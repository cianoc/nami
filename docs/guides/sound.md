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
resonances or `:formants :shift` to scale them with pitch), and also provide
characterful lo-fi methods (`:granular`, `:ola`, `:drop-repeat`, `:zero-order`):

```lisp
(sound-frames (time-stretch *v2* 1.5d0 :method :rubberband))
=> 36000
```

```lisp
(sound-frames (pitch-shift *v2* 7 :unit :semitones :formants :keep))
=> 24000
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
