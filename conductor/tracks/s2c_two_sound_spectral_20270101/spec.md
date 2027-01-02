# Specification: S2c — Two-Sound Spectral Operations & Multi-Source Provenance

**Branch:** `sound-s2c` (cut from `upstream/main` `7749144`, with `#38` merged).
**Tier:** Medium (7 tasks: Task 3 split into 3a prototype + 3b full build). Independent fresh-Gemini reviews run by Cian after Tasks 2 and 3b (reviewer reports directly to Cian in its own words); Cian listening stops after Tasks 2, 3a, and 3b. One whole-branch Claude review at the end.
**Target date:** **Jan 8**.
**Authoritative design:** `docs/superpowers/specs/2026-12-05-sound-design.md` (approved S2c text lands in Task 5).
**Off-limits files:** `engine/`, `harness/`, `lisp/src/`, `lisp/measure/`, `lisp/sound/src/segments.lisp`, `lisp/sound/tests/reference-model-tests.lisp`, `lisp/sound/tests/stress.lisp`. No changes to any S1, S2a, or S2b sound, default, or approved limit.

---

## Approved Rulings & Constraints (Confirmed by Cian 2027-01-01)

### Shared Rules (Both Operations)
1. **Input compatibility:**
   - **Sample rate:** Refuse mismatch (`sound-error`, suggest `resample`).
   - **Channel count:** Refuse all mismatches (`sound-error`, suggest `to-stereo`/`to-mono`), uniform with `mix`/`overlay`/`average-spectrum`.
   - **Length:** Accept differing lengths. Default `:length :min` (overlap only); `:length :max` zero-pads the shorter input like `mix`.
   - **FFT size, hop, window:** For two `spectral` inputs, refuse any mismatch (`sound-error`). For two `sound` inputs, analyse both with the same STFT params.
   - **Mixed `sound` + `spectral`:** Refuse (`sound-error`). Two `sound`s return a lazy `sound`; two `spectral`s return a lazy `spectral`.
   - **Storage format:** Promote output to `:f64` if either input is `:f64`, else `:f32`.
2. **`:region` (on `sound` inputs only):**
   - Applies to the first input via `apply-to-region` (with `:crossfade`), aligning the second sound from frame 0.
   - **The result keeps the region's length.** If the second sound is shorter than the region, signal `sound-error`.
3. **`:amount` validation (in `[0, 1]`):**
   - Accepts a finite real scalar in `[0, 1]`, a `nami-sound:envelope` (x-axis in seconds, evaluated at frame centre time; all breakpoint levels validated in `[0, 1]` eagerly and evaluated values checked), or a 1-arg function `(time-sec -> amount)`.
   - A static amount outside `[0, 1]` or `NaN`/`±Inf` signals `sound-error`; so does an out-of-range or `NaN`/`±Inf` value returned from an envelope or function.
   - Document that an amount function **must be pure**, because it may run in any order, more than once, and on any thread.
4. **Multi-source spectral provenance (no edits to `segments.lisp`):**
   - Generalise `spectral`'s single `map-kind` to a list of provenance layers `((sound frames) ...)` plus `dropped-sources` (ancestors whose annotations were dropped by upstream `freeze-spectrum` or `average-spectrum`).
   - `analyse` produces `((s len))`; all 6 in-place S2a/S2b ops (`blur`, `shift`, `filter`, `gate`, `trace`, `edit`) carry `provenance` and `dropped-sources` unchanged; `freeze` and `average` clear `provenance` and record input sources in `dropped-sources`.
   - `cross-synthesise` and `morph-spectrum` concatenate both inputs' provenance layers clipped to `out-frames` (even at static `:amount` of `0` or `1`, matching `mix`) and union `dropped-sources`.
   - `resynthesise` turns non-empty layers into multi-layer `(%segment src 0 len 0)` (`:kept nil`), and emits one `%lose-loop` warning per whole loop of any `dropped-sources` ancestor not already in the map.
5. **Laziness, progress, cancel, memory & threads:**
   - Construction validates only; no audio pulled until read.
   - Static `amount = 0` omits the 2nd input from `progress-deps` and never reads it (and static `amount = 1` in `morph-spectrum` omits the 1st). `:length :min` clips `progress-deps` so unused tails of a longer lazy input are never evaluated.
   - Reuse S2b's `progress-deps` + `precompute-fn` in `%spectral-collect-deps-and-precomputes`; ensure `eval.lisp` `:local` collector also visits `progress-deps` if a `:local` resynthesis combines live + synthetic layers.
   - 64-frame checkpoints for stateful `spectral-frame` access; fresh per-run workspace inside `:stream-maker` (thread-safe); cancel/progress checks every 4 frames.

### `cross-synthesise`
- **Signature:** `(cross-synthesise carrier modulator &key (amount 1.0d0) (dynamics 0.0d0) (order nil) (length :min) fft-size hop (window :hann) region (crossfade *default-crossfade*))`.
- `carrier` gives fine structure and phases; `modulator` gives the smooth spectral envelope via `spectral-envelope.lisp` (`%spectral-envelope-extract-log`, default pitch-following order, optional `:order` override; default `fft-size = nearest-pow2(43 ms)`, `hop = size/4`). Whitening uses the carrier envelope with a 36 dB regularisation floor (no boost cap); carrier-support level matching and the S2c modulator envelope ceiling cap use 1D gap-closing (`%cross-gap-close-log!`) scaled to each input's partial spacing (`spectral-envelope.lisp` untouched).
- **`:dynamics` (default `0.0`, real in `[0, 1]`):** Exponent on carrier's own relative dynamics `(R_c / R_c_active_rms)^dynamics` (A = `0`, C = `0.5`, B = `1`; Cian chose `0` as default). Refuse values outside `[0, 1]` or non-finite (`sound-error`). No limiting applied; document that high `:dynamics` with percussive material can exceed `0 dBFS` so normalise or limit before writing an integer file.
- **Carrier silence relative to carrier's own level:** Judge carrier silence relative to the carrier's peak frame RMS (not fixed `-60/-80 dBFS`), via a fast cached precompute pass (`precompute-fn`). Turning the carrier down must not change the result at `amount = 1`.
  - *Cost:* One $O(N)$ streaming scan over the carrier's active span (`[0, out-frames)`), cached once per spectral version ($O(\text{nch}\cdot\text{chunk})$ memory; time-domain Parseval scan ~0.5–0.7% of total time when `carrier` is `:analyse`, ~10% on derived `spectral`; skipped completely when static `amount = 0`).
- **Time-domain wet onset gain & dry/wet blend (`sound` inputs only):** For `sound` inputs, a chunk-invariant downward-only C1 onset gain (`10 ms` Hann short window vs `2 * fft-size` OLA-scale Hann window; flat exact `1.0` until `r_fast / r_ola < -15 dB`, falling smoothly over `10 dB` to exact `r_fast / r_ola`) suppresses STFT pre-echo on the wet signal while keeping held low notes (41/55 Hz sawtooth, >=5% duty pulse, real bass, kick) and steady voices (80–250 Hz) at exact `1.0` (very narrow <=2% duty pulses at ~41 Hz may still trigger the gate between spikes; accepted and documented). Dry/wet blending runs in the time domain so `:amount < 1` never gates the dry carrier. `spectral`-to-`spectral` chains do not apply this gain (`:fft-size 1024` is the choice there).
- **Static `amount = 0`:** Returns `carrier` unmodified (exact bit-identical for `sound` inputs) over the output span without reading `modulator` (note in docs that `:length :min` may shorten `carrier` when `modulator` is shorter).
- **Guidance (docstring & guide):** `cross-synthesise` reshapes the carrier and never adds the modulator's own sound; it brings out quiet, brief notes in the carrier. It suits sustained, bright carriers with low notes and a speaking or singing modulator. Drums work poorly on either side: use `mix` (or `morph-spectrum`) to hear both sounds together.

### `morph-spectrum`
- **Partial matching:**
  - When both sounds have a clear pitch, match **harmonic $n$ with harmonic $n$** (so harmonic tones at 220 Hz and 330 Hz at `0.5` give only multiples of $\sqrt{220 \cdot 330} \approx 269.44\text{ Hz}$, not 660↔660 out of tune).
  - Otherwise match only **close partials** (limit about 2–3 semitones) and fade the rest.
  - Switch between harmonic and close-partial rules smoothly without flicker.
  - Test: harmonic tones at 220 & 330 Hz at `0.5` give only multiples of `269.4 Hz`; also an octave, and a small interval.
- **Residual (non-partial energy):** Keeps its own phases — add the two residuals with level correction so `0.5` does not dip. **No random phases** (which smeared drums in `blur-spectrum`). Test a click and a drum hit.
- **Endpoints & sweeps (no phase nudge near 1.0):**
  - Static `amount = 0` or `1` passes A or B verbatim (exact reconstruction within floating-point precision).
  - In a time-varying sweep, **no phase nudge near 1.0** (2% is 34 cents, audible): a matched partial keeps its accumulated phase offset when it reaches `1.0`, and partials that start at `1.0` take B's phase. Only a static `0` or `1` is exact. Document this clearly and test that arrival at `1.0` has no click, dip, or pitch error.
- **Task 3 split:**
  - **Task 3a:** Prototype on a scratch branch (`sound-s2c-morph-proto`), producing listening files for held notes, voice with synth, piano with strings, and voice with drums at both `2048` and `4096` next to a plain bin-by-bin blend. Stop for Cian's listening.
  - **Task 3b:** Full build of what Cian chooses on `sound-s2c`. If the glide fails on chords or drums after one revision, those fall back to the plain blend.

### Listening & Testing Standards
- **Real recordings** in `~/Projects/nami-s2c-listening/` (not committed), trimmed of silence: real voice, full drums, piano, Apple Loops on this Mac for synth pad and strings, stereo, plus at least one real pair of held notes alongside synthesised held notes.
- Independent known-answer tests across all 7 signal classes (30–100 Hz low notes, chords, hits/clicks, noise, glides, voice-like, fading notes), random chains, concurrency, unread-input spies, and $\ge 4$ planted faults per op reported by `file:line`.
- Propose all new measured limits to Cian before asserting them.
- All algorithms written cleanly from scratch under **GPL-3.0-or-later**.

---

## Exported Symbols (S2c)
`cross-synthesise`, `morph-spectrum`.

---

## Approved Design Text (Landing in Task 5)

In `docs/superpowers/specs/2026-12-05-sound-design.md`:
- **Line 126 addition:**
  > Two-sound spectral transformations (`cross-synthesise`, `morph-spectrum`) likewise accept either two `sound`s (returning a lazy `sound`, with `:region` and `:crossfade` on the first sound) or two `spectral`s with matching sample rate, channels, FFT size, hop and window (returning a lazy `spectral`).
- **Line 129 replacement:**
  > Annotations follow the existing segment maps: in-place spectral ops (`blur-spectrum`, `shift-spectrum`, `filter-spectrum`, `gate-spectrum`, `trace-partials`, `edit-spectrum`) keep their input's provenance layers in place; two-sound spectral ops (`cross-synthesise`, `morph-spectrum`) carry separate provenance layers from both inputs over the output span (like `mix`, including at a static amount of 0 or 1, so regions, marks and labels from both sounds stay separate, duplicate names follow the standing `invalid-region` / `use-first` rule, and any loop cut off or lost in a synthetic input drops with one warning); spectral stretches scale them; `freeze-spectrum` and `average-spectrum` drop regions, marks and labels and drop loops with one warning. All spectral ops drop PCM exactness.
