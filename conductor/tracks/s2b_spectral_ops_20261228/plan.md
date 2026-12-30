# Plan: S2b — Spectral Envelope, Filtering, Gating, Tracing, Averaging, Editing & Spectrogram

Approved with changes by Cian on 2026-12-28. **Medium tier** on branch `sound-s2b` (from `upstream/main` `4ffdc6e`). Dates: **S2b Jan 3**, **S2c Jan 8**.

> **Approved Rulings Summary (see `spec.md` for full details):**
> - **Task 1 (envelope):** One step per commit (`1a → 1b → 1c → [1d if needed] → 1e`), each measured alone on all 6 faults, voice/bass/piano, and runtime (`<= 1.5×` current `:keep` time). Keep only steps that help and harm nothing; never weaken approved limits or voice tests. Listening files in `~/Projects/nami-s2b-listening/01-envelope/` (current, final, any unsure step, beside Rubber Band). Stop after Task 1's listening files, report, and review prompt; while Cian listens, proceed with Tasks 2 and 3.
> - **`filter-spectrum`:** Breakpoints, fn (`:time-varying t` for 2-arg), or `envelope` (x-axis = Hz directly). Measure hit spread/wrap on steep edge and document safe steepness at default size.
> - **`gate-spectrum`:** Must test quiet hit after silence and reverb tail as well as noise.
> - **`trace-partials`:** Docstring notes strongest partials are usually lowest and `:lo`/`:hi` help.
> - **`average-spectrum`:** One sound or weighted list → steady sound; ignores silent frames `< −60 dB` from peak by default; docstring explains resulting pitch when two notes fall in the same bin.
> - **`edit-spectrum`:** Clamps `< 0` to `0`, signals `sound-error` on NaN/Inf; docstring warns callback may run on another thread, in any order, and more than once per frame unless `:stateful t`.
> - **`compute-spectrogram`:** Plain synchronous function returning plist (no `:async`, `:progress-fn`, `:cancel-check-fn`); refuses results larger than `*cache-budget-mb*` unless `:columns` is given, suggesting a number.
> - **Independent reviews (Tasks 1, 4, 5):** Run by Cian in a separate fresh Gemini session using the prompt below; reviewer reports directly to Cian in its own words (never edited/summarised here). Final whole-branch Claude review in Task 9.

---

## Independent Fresh-Gemini Review Prompt (Given to Cian After Tasks 1, 4, and 5)

```
You are an independent adversarial reviewer in a fresh session inspecting Task <N> (<task-name>) on branch sound-s2b of nami (/Users/cianoconnor/Projects/nami-gemini). You did not write this code. Read AGENTS.md, conductor/tracks/s2b_spectral_ops_20261228/spec.md, conductor/tracks/s2b_spectral_ops_20261228/plan.md, and the commits/files for Task <N>. Do not edit engine/, harness/, lisp/src/, lisp/measure/, segments.lisp, reference-model-tests.lisp, or stress.lisp.

Try to break the implementation and check whether the tests catch real faults:
1. Edge-case & DSP audit: probe 30–100 Hz low notes, dense/equal-level chords, near-boundary/quiet/interior hits, white/pink noise, reverb tails, glides & note leaps, voice-like formants, fading notes, linked vs unlinked stereo (including different notes L/R), 8/16/44.1/48/96 kHz rates, empty/short sounds (0, 1, 7, 513 frames), :region splices, spectral chains, concurrent chunk reads, cancellation, memory & runtime scaling. Look for silent level shifts, musical noise, rank flicker, hop-rate beating, NaN/Inf/DC-Nyquist leaks, and cache poisoning.
2. Plant your own faults: temporarily plant at least 4 distinct, realistic faults of your own choosing in the new code, run the test suite to verify each is caught by a specific test (file:line), then revert your temporary edits (git status clean). Flag any fault the tests miss.
3. Contract & spec audit: verify off-limits files are untouched, docstrings/examples/options/errors match spec.md, and no external code was copied.
4. Report directly to Cian in your own words: blockers (with minimal reproducers and file:line), non-blocking concerns, planted-fault table (fault -> caught/missed + file:line), and verdict (PASS or FAIL).
```

---

## Tasks

- [x] **Task 1 (`L`): Shared spectral envelope & `:formants :keep` overhaul [Cian fresh-Gemini review + listening check]**
  - [x] Measure S2a baseline across all 6 faults, existing voice/formant tests, real voice/bass/piano, and `:keep` runtime; save baseline & Rubber Band listening WAVs in `~/Projects/nami-s2b-listening/01-envelope/`.
  - [x] **Step 1a (`b3ca151`):** Leap release (4-frame coarse 16-band spectral change), pitch floor fix at 8 & 16 kHz (4×/2× oversampled autocorrelation + removed `lag >= 16` floor), and per-channel envelopes with spectral-similarity-weighted gain linking for `:channel-link t`. KEPT.
  - [x] **Step 1b (tested & reverted; confirmed left out by listening check):** Holding level flat below lowest partial before smoothing cut Fault 1 (+7.58 → +4.42 dB) but broke approved `443.1 Hz +7st` voice RMSE (2.67 → 4.44 > 4.0 dB) and `glide +7st` (−3.87 dB > ±2.5 dB); made no audible difference on real recordings and is not to be pursued.
  - [x] **Step 1c (`a181f18`):** Smooth resolution-aware peak-gap bridging (`1.45..2.00 × nfft/order`) before smoothing. KEPT.
  - [x] **Step 1d (tested & reverted):** 512-pt ERB-warped True Envelope broke 10/16 voice formant tests (4.41–8.96 dB), regressed Faults 2 & 3, and broke `glide +7st`; reverted.
  - [x] **Step 1e (`73e0243`):** Per-bin local sparsity fade (700–1000 Hz, −16 dB neighbour threshold) replacing global pitch switch. KEPT.
  - [x] Extract clean shared envelope API (`lisp/sound/src/spectral-envelope.lisp`) ready for S2c `cross-synthesise`; add independent tests for all 6 faults + 7 signal classes (leaving existing approved limits and voice tests untouched); run planted-fault mutation checks; write final listening files in `~/Projects/nami-s2b-listening/01-envelope/`.
  - [x] **STOP:** Report all step-by-step numbers, timing, `file:line` tests & mutations, listening file paths, and give Cian the Task 1 review prompt.

- [x] **Task 2 (`S`): `blur-spectrum` memory & `eval.lisp` stacked progress repairs** *(can run while Cian listens to Task 1)*
  - [x] Cap `blur-spectrum` ring buffers to `(min w-frames (max 1 mcount))` and skip allocating IPD rings/sums for mono, unlinked stereo, and channel 0; verify `0.1 s` blurred `600 s` uses `< 1 MB` and bit-identical output.
  - [x] Fix stacked progress jumps in `eval.lisp` (`%pull-whole-buffer` / `pull-frames`) across `whole-on-whole`, `whole-on-local`, `local-on-whole`, and `whole-on-file` chains.

- [x] **Task 3 (`M`): `filter-spectrum`** *(can run while Cian listens to Task 1)*
  - [x] Implement `filter-spectrum` (`shape` = breakpoint list, 1-arg / `:time-varying t` 2-arg fn, or `envelope` in Hz; `:unit :linear`/`:db`; `:interp :log`/`:linear`; default `nearest-pow2(43 ms)`; piece-by-piece `:local` via `:frame-fn`).
  - [x] Measure hit spread & frame wrap-around on steep edge and document safe steepness at default size in docstring.
  - [x] Test all 7 signal classes + `:region` + `spectral` chains + random-chain property tests + mutation checks; listening files in `~/Projects/nami-s2b-listening/02-filter/`.

- [x] **Task 4 (`M`): `gate-spectrum` [Cian fresh-Gemini review]**
  - [x] Implement `gate-spectrum` (coherent dBFS calibration, `:mode :db`/`:relative`, `:floor -18.0d0`, `:knee 6.0d0`, `:release 0.060d0` [`:release 0.03` documented for noisy speech], `:freq-smooth 2`, asymmetric `45 ms` open / `15 ms` close detector power steadying with `[T .. T + 4 dB]` fast-open blend, `:channel-link t`, default `nearest-pow2(43 ms)`, `:local` + 64-frame checkpoints; `:attack` removed after ablation showed 0.0 dB anti-chirp gain and −0.4 to −0.6 dB hit loss vs instant opening + WOLA overlap).
  - [x] Test all 7 signal classes **plus quiet hit after silence and reverb tail** + musical-noise ablations vs hard gate + checkpoints + random-chain tests + mutation checks; listening files in `~/Projects/nami-s2b-listening/03-gate/`.

- [x] **Task 5 (`L`): `trace-partials` [Cian fresh-Gemini review]**
  - [x] Implement `trace-partials` (parabolic peak + full monotonic mainlobe masking, frequency-matched tracking with `:hysteresis`, `:attack`/`:release` birth/death ramps, `:lo`/`:hi`, `:floor`, `:channel-link t`, default `nearest-pow2(85 ms)`, 64-frame checkpoints). Docstring notes strongest partials are usually lowest and `:lo`/`:hi` help.
  - [x] Test all 7 signal classes + zero hop-rate beating + zero rank-N flicker + checkpoints + random-chain tests + mutation checks; listening files in `~/Projects/nami-s2b-listening/04-trace/`.

- [x] **Task 6 (`M`): `average-spectrum`**
  - [x] Implement `average-spectrum` (single sound/`spectral` or weighted list → one steady sound/`spectral`; ignores silent frames `< −60 dB` from peak by default; $O(N)$ streaming, $O(1)$ `spectral-frame`, `:local` resynthesis, `:synthetic` provenance, default `nearest-pow2(85 ms)`). Docstring explains resulting pitch when two notes share a bin.
  - [x] Test all 7 signal classes + silence-skip check + multi-sound weighted pool + reference-model `:synthetic` & straddling-region tests + random-chain tests + mutation checks; listening files in `~/Projects/nami-s2b-listening/05-average/`.

- [ ] **Task 7 (`M`): `edit-spectrum`**
  - [ ] Implement `edit-spectrum` (`(fn mags phases info)` in-place; clamp `< 0` to `0.0d0`, `sound-error` on NaN/Inf, DC/Nyquist real; `:stateful nil` `:local` vs `:stateful t` sequential; default `nearest-pow2(43 ms)`). Docstring warns about thread/order/repeat calls unless `:stateful t`.
  - [ ] Test all 7 signal classes + concurrency + `:stateful t` + NaN/Inf/negative + random-chain tests + mutation checks; listening files in `~/Projects/nami-s2b-listening/06-edit/`.

- [ ] **Task 8 (`M`): `compute-spectrogram`**
  - [ ] Implement plain synchronous `compute-spectrogram` returning plist (no `:async`/`:progress-fn`/`:cancel-check-fn`), coherent window-gain calibrated (`:scale :db`/`:linear`/`:power`, `:floor-db`, `:channel`, `:columns` max-pooled, `:format :f32`/`:f64`, `:region` slice-only, default `nearest-pow2(43 ms)`). Refuse results exceeding `*cache-budget-mb*` unless `:columns` is given, suggesting a `:columns` number.
  - [ ] Test all 7 signal classes + exact dBFS calibration + Welch PSD + budget refusal error + `spectral` chains + mutation checks.

- [ ] **Task 9 (`S`): Integration, scaling, docs, Linux VM check, CI & whole-branch Claude review**
  - [ ] End-to-end `eval-async` progress/cancel & scaling tests across all S2b ops and stacked chains; verify `~/Projects/nami-s2b-listening/`.
  - [ ] Regenerate `docs/reference/nami-sound.md`, update `docs/guides/sound.md`, apply approved `docs/superpowers/specs/2026-12-05-sound-design.md` text, update `docs/roadmap-patterns.md` & `roadmap.md`.
  - [ ] Full macOS pass, `nami-linux` VM check, push & open PR for whole-branch Claude review.
