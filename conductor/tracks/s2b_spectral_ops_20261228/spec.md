# Specification: S2b — Spectral Envelope, Filtering, Gating, Tracing, Averaging, Editing & Spectrogram

**Branch:** `sound-s2b` (cut from `upstream/main` `4ffdc6e`).
**Tier:** Medium (9 tasks). Independent fresh-Gemini reviews run by Cian as separate sessions after Tasks 1, 4, and 5 (the reviewer reports directly to Cian in its own words; this session never edits or summarises its report). One whole-branch Claude review at the end.
**Dates:** S2b target **Jan 3**; S2c (two-sound ops: `cross-synthesise`, `morph-spectrum`, multi-source provenance) target **Jan 8**.
**Authoritative design:** `docs/superpowers/specs/2026-12-05-sound-design.md` (approved S2b/S2c text lands in Task 9).
**Off-limits files:** `engine/`, `harness/`, `lisp/src/`, `lisp/measure/`, `lisp/sound/src/segments.lisp`, `lisp/sound/tests/reference-model-tests.lisp`, `lisp/sound/tests/stress.lisp`.

---

## Approved Rulings & Constraints (Confirmed by Cian 2026-12-28)

1. **Split & repairs:** S2b covers one-sound ops + shared spectral envelope overhaul + `blur-spectrum` memory fix + `eval.lisp` stacked progress fix; S2c covers two-sound ops (`cross-synthesise`, `morph-spectrum`) and multi-source spectral provenance.
2. **Task 1 (the envelope) — incremental, one step per commit:**
   - Each step is its own commit, measured alone on all 6 faults and on real voice, bass, and piano, plus runtime (`:keep` may take at most **1.5×** current time).
   - Keep a step **only if it helps and harms nothing**.
   - Approved limits and existing voice tests stay untouched; if a step breaks one, report it to Cian instead of changing the test.
   - Order of steps:
     - **1a.** Leap release, pitch floor at 8 and 16 kHz, and separate channels for linked stereo (does not need the new envelope).
     - **1b.** Holding the level below the lowest partial before smoothing.
     - **1c.** Bridging the gaps between partials.
     - **1d.** The ERB scale, **only** if 1b and 1c aren't enough.
     - **1e.** The local fade, replacing the global 700–1000 Hz switch.
   - Listening files in `~/Projects/nami-s2b-listening/01-envelope/`: current S2a baseline, final version, and any step where unsure, beside Rubber Band.
3. **`filter-spectrum`:**
   - Accepts a breakpoint list `'((freq gain) ...)` (`:interp :log` default or `:linear`), a 1-arg function `(freq -> gain)` (or 2-arg `(freq time -> gain)` with `:time-varying t`), or a `nami-sound:envelope` whose x-axis is **Hz directly**.
   - `:unit :linear` (default, `>= 0`) or `:unit :db` (`<= -120` → `0.0`).
   - Measure hit time-spread and frame wrap-around on a hit with a steep edge, and state in the docstring how steep is safe at the default frame size (`nearest-pow2(43 ms)`).
4. **`gate-spectrum`:**
   - Coherent window-gain dBFS calibration (`:mode :db` or `:relative`), `:floor -18.0d0`, `:knee 6.0d0`, `:release 0.060d0` (`:release 0.03` documented for noisy speech), `:freq-smooth 2`, asymmetric detector power steadying (`45 ms` while opening, `15 ms` while closing, with `[T .. T + 4 dB]` fast-open blend for attacks), `:channel-link t`, default `nearest-pow2(43 ms)`. (`:attack` removed after ablation; asymmetric `45/15 ms` steadying + `:floor -18.0d0` + `:freq-smooth 2` landed after listening checks eliminated stray-peak ringing, voice echo, and piano beating-fade modulation.)
   - Must test a **quiet hit after silence** and a **reverb tail**, as well as noise (an attack that opens late loses the hit).
5. **`trace-partials`:**
   - Parabolic peak + full monotonic mainlobe masking, frequency-matched tracking with `:hysteresis 3.0d0` dB, smooth `:attack 0.020d0` / `:release 0.040d0` birth/death ramps, `:lo 0.0d0`, `:hi nil`, `:floor nil`, `:channel-link t`, default `nearest-pow2(85 ms)`.
   - Docstring explicitly notes that the strongest partials are usually the lowest ones and that `:lo` and `:hi` help focus on higher registers.
6. **`average-spectrum`:**
   - Accepts one sound/`spectral` (with `:region` on sound) or a list of sounds/`spectral`s (with `:weights`, default equal weight per input), producing one steady sound/`spectral` (`:synthetic` provenance, `$O(1)$` `spectral-frame`, `:local` resynthesis, default `nearest-pow2(85 ms)`).
   - **Ignores silent frames by default** (below about `−60 dB` from the sound's peak) so pauses do not lower the averaged level (configurable threshold/opt-out).
   - Docstring explains what pitch results if two notes in the same bin are averaged (power-weighted mean of their tracked frequencies).
7. **`edit-spectrum`:**
   - Without `:stateful t` (default), `fn` is a pure 3-arg function `(mags phases info)` where `info` is `(:frame :time :channel :channels :rate :fft-size :hop :bin-hz :frame-count)`.
   - With `:stateful t`, `fn` is a 0-arg maker `() -> (lambda (mags phases info) ...)` called once at frame 0 for each sequential run so every run starts with fresh, isolated state without retaining frame buffers outside `*cache-budget-mb*`. A mismatch between `fn` and `:stateful` signals `sound-error` stating what to pass instead.
   - Clamps negative magnitudes to `0.0d0`; signals `sound-error` on `NaN` and `±Inf`; enforces DC/Nyquist real invariant.
   - Docstring, reference, and guide document both forms side by side, when to use each, why `:stateful t` takes a maker, the mistake of allocating state outside the maker, that `fn` may run more than once and on another thread (and in any order without `:stateful t`), and that random access (`spectral-frame`) on a `:stateful t` `spectral` replays from frame 0. Default `nearest-pow2(43 ms)`.
8. **`compute-spectrogram`:**
   - Plain synchronous function returning a plist (like `peak-overview`); **no `:async`, `:progress-fn`, or `:cancel-check-fn`**.
   - Coherent window-gain calibrated (`:scale :db` default, `:linear`, `:power`; `:floor-db -120.0d0`; `:channel nil`; `:columns nil`; `:format :f32`; `:region` on sound; default `nearest-pow2(43 ms)`).
   - **Refuses a result larger than `*cache-budget-mb*`** unless `:columns` is given, signalling `sound-error` with a suggested `:columns` value that fits the budget.
9. **Testing, mutation & listening standards:**
   - Every operation tested on **low notes (30–100 Hz), a chord, a hit, noise, a glide, a voice-like sound, and fading notes** against independent answers.
   - Reports list every test by `file:line` and show it failing on broken code. New measured limits go to Cian before locking in.
   - Real-recording listening files trimmed of silence in `~/Projects/nami-s2b-listening/` using `~/Projects/nami-s2a-rig`.
   - All algorithms written cleanly from scratch under **GPL-3.0-or-later** from published descriptions; no external code copied.

---

## Exported Symbols (S2b)
`filter-spectrum`, `gate-spectrum`, `trace-partials`, `average-spectrum`, `edit-spectrum`, `compute-spectrogram`.

---

## Approved Design Text (Landing in Task 9)

In `docs/superpowers/specs/2026-12-05-sound-design.md`:
- Line 126:
  > - Spectral transformations (`blur-spectrum`, `freeze-spectrum`, `shift-spectrum`, `filter-spectrum`, `gate-spectrum`, `trace-partials`, `average-spectrum`, `edit-spectrum`) accept either a `spectral` object (returning a new lazy `spectral` so chains fuse without intermediate IFFT/FFT round-trips) or a `sound` (returning a lazy `sound` with `:region` and `:crossfade`). `compute-spectrogram` analyses a `sound` (or `:region`) or `spectral` into calibrated spectrogram frames (optionally downsampled to zoom columns).
- Line 129:
  > - Annotations follow the existing segment maps: in-place spectral ops (`blur-spectrum`, `shift-spectrum`, `filter-spectrum`, `gate-spectrum`, `trace-partials`, `edit-spectrum`) keep regions, marks, labels and loops in place; spectral stretches scale them; `freeze-spectrum` and `average-spectrum` drop regions, marks and labels and drop loops with one warning. All spectral ops drop PCM exactness.
- Plan sequence table splits S2b into S2b (one-sound ops + envelope + repairs) and S2c (two-sound `cross-synthesise`, `morph-spectrum`, multi-source provenance).
