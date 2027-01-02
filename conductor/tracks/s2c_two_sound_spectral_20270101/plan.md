# Plan: S2c — Two-Sound Spectral Operations & Multi-Source Provenance

Approved with changes by Cian on 2027-01-01. **Medium tier** on branch `sound-s2c` (from `upstream/main` `7749144`, `#38` merged). Target: **Jan 8**.

> **Key Approved Rulings (see `spec.md` for full details):**
> - **Both ops:** Refuse sample-rate, channel-count, `spectral` FFT/hop/window, and `sound`+`spectral` mismatches; accept differing lengths (`:length :min` default, `:max` zero-pads); `:region` keeps region's length and signals `sound-error` if 2nd sound is shorter; `:amount` validates `[0, 1]` and finite on static, envelope, and function values (fn must be pure); annotations kept from both inputs even at static `amount` 0 or 1.
> - **`cross-synthesise`:** `(cross-synthesise carrier modulator ...)` with `:dynamics 0.0` default (`[0, 1]` exponent, no limiting), gap-closing carrier support & modulator ceiling cap, carrier silence judged relative to peak level, 10 ms / 15 dB time-domain wet onset gain & dry/wet blend on `sound` inputs only (`spectral` chains stay purely spectral; `:fft-size 1024` is the choice there), no `:whiten`, exact static `:amount 0` bypass, and docs noting `:length :min` may shorten carrier at `amount = 0` and that drums work poorly on either side.
> - **`morph-spectrum`:** Harmonic $n \leftrightarrow n$ matching when both have clear pitch (220 & 330 Hz at 0.5 → multiples of 269.4 Hz), else close partials (~2–3 st) with smooth flicker-free switching; residuals keep their own phases (added with level correction at 0.5, no random phases); no phase nudge near 1.0 (only static 0/1 is exact).
> - **Task 3 split:** 3a prototype on scratch branch with 2048 & 4096 + plain bin blend → stop for Cian's listening; 3b full build of chosen approach (fallback to plain blend on chords/drums if glide fails after one revision).
> - **Independent checks:** Fresh-Gemini reviews after Tasks 2 and 3b; Cian listening stops after Tasks 2, 3a, and 3b; whole-branch Claude review in Task 6.

---

## Independent Fresh-Gemini Review Prompt (Tasks 2 and 3b)

```
You are an independent adversarial reviewer in a fresh session inspecting Task <N> (<task-name>) on branch sound-s2c of nami (/Users/cianoconnor/Projects/nami-gemini). You did not write this code. Read AGENTS.md, conductor/tracks/s2c_two_sound_spectral_20270101/spec.md, conductor/tracks/s2c_two_sound_spectral_20270101/plan.md, and the commits/files for Task <N>. Do not edit engine/, harness/, lisp/src/, lisp/measure/, segments.lisp, reference-model-tests.lisp, or stress.lisp.

Try to break the implementation and check whether the tests catch real faults:
1. Edge-case & DSP audit: probe 30–100 Hz low notes, harmonic intervals (220+330 Hz, octave, small interval), dense/equal-level chords, clicks & drum hits, white/pink noise, glides, voice-like formants, fading notes, carrier scaled down by -20/-40 dB, static 0/1 vs sweep arrival, linked vs unlinked stereo, 8/16/44.1/48/96 kHz rates, empty/short sounds, :region length & short-2nd-sound errors, out-of-range/NaN :amount, unread-input laziness, spectral chains, concurrent reads, cancellation, and memory scaling.
2. Plant your own faults: temporarily plant at least 4 distinct, realistic faults of your own choosing in the new code, run the test suite to verify each is caught by a specific test (file:line), then revert your temporary edits (git status clean). Flag any fault the tests miss.
3. Contract & spec audit: verify off-limits files are untouched, docstrings/examples/options/errors match spec.md, and no external code was copied.
4. Report directly to Cian in your own words: blockers (with minimal reproducers and file:line), non-blocking concerns, planted-fault table (fault -> caught/missed + file:line), and verdict (PASS or FAIL).
```

---

## Tasks

- [x] **Task 1 (`M`): Multi-source spectral provenance & shared validators** *(no sound or timing changes)*
  - [x] Capture bit-identical baseline output on seeded random S2a & S2b spectral chains on `upstream/main` (`7749144`).
  - [x] Generalise `spectral` provenance in `spectral-core.lisp` to `provenance` layers `((sound frames) ...)` + `dropped-sources`; update all S2a/S2b spectral ops (`spectral-ops.lisp`, `spectral-s2b.lisp`) to carry them; update `resynthesise` (`%spectral->segment-map` + `%lose-loop` for dropped synthetic ancestors) and `%spectral-collect-deps-and-precomputes` (clipped frame deps); ensure `eval.lisp` `:local` collector also visits `progress-deps` when present.
  - [x] Add shared two-sound compatibility, `:length`, `:region` (keeping region length, signalling `sound-error` when 2nd sound is shorter), and `:amount` validators (scalar, `envelope`, pure 1-arg fn; out-of-range/NaN/Inf → `sound-error`) in `spectral-s2c.lisp` (wired into `nami-sound.asd`).
  - [x] Add `lisp/sound/tests/s2c-segment-map-tests.lisp` covering multi-source provenance (regions, marks, labels, loops, duplicate names, chains through S2a/S2b ops, clipped `progress-deps`, dropped synthetic ancestors) and validator edge cases.
  - [x] Verify all existing tests pass and random S2a/S2b chains are **bit-identical** to `upstream/main`. **STOP and report.**

- [x] **Task 2 (`L`): `cross-synthesise` + listening check** *(sound changes; approved by Cian)*
  - [x] Implement `cross-synthesise` using `spectral-envelope.lisp` (`%spectral-envelope-extract-log`), relative carrier silence via cached `precompute-fn` peak-RMS scan, gap-closing carrier support & modulator ceiling cap, regularised whitening (no boost cap), `:dynamics 0.0` default, 10 ms / 15 dB time-domain wet onset gain & dry/wet blend (`sound` inputs only), exact static `amount = 0` bypass, 64-frame checkpoints.
  - [x] Listening checks in `~/Projects/nami-s2c-listening/01-cross-synthesise/` (A/B/C dynamics, carrier check, window-size study, `02-final-candidates/`, `:whiten` check dropped).
  - [x] Independent known-answer tests across all 7 signal classes, flutter (locked `<= 0.5 dB` span / `<= 0.1 dB/frame`), low-modulator onset immunity, carrier scale invariance, silence/bypass, chunk-size invariance, concurrency, and 5/5 planted faults caught; all limits approved by Cian.
  - [x] Reference docs regenerated and Task 2 committed & pushed before Task 3a.

- [ ] **Task 3a (`M`): `morph-spectrum` prototype on scratch branch** *(sound changes; **Cian listening stop**)*
  - [ ] On scratch branch `sound-s2c-morph-proto`, prototype harmonic-matched ($n \leftrightarrow n$) + close-partial ($\sim 2\text{--}3$ st) + phase-preserving residual morph alongside a plain bin-by-bin blend.
  - [ ] Render listening files in `~/Projects/nami-s2c-listening/02-morph-proto/` for held notes (real + synthesised), voice+synth, piano+strings, and voice+drums at both `2048` and `4096`, beside the plain bin blend.
  - [ ] **STOP:** Report measurements and listening paths; wait for Cian's choice before Task 3b.

- [ ] **Task 3b (`L`): `morph-spectrum` full build & tests** *(sound changes; **fresh-Gemini review + Cian listening check**)*
  - [ ] Implement chosen `morph-spectrum` cleanly on `sound-s2c` (fallback chords/drums to plain blend if glide fails after one revision; no phase nudge near 1.0; static 0/1 exact; 64-frame checkpoints; stereo IPD).
  - [ ] Independent known-answer tests: 220+330 Hz at 0.5 → multiples of 269.4 Hz, octave, small interval, click & drum hit residual phase/level, sweep arrival (no click/dip/pitch error), all 7 signal classes, random chains, planted faults; propose measured limits to Cian; write final listening files in `~/Projects/nami-s2c-listening/02-morph-spectrum/`.
  - [ ] **STOP:** Report numbers, listening paths, and fresh-Gemini review prompt.

- [ ] **Task 4 (`M`): Stacked chains, concurrency, laziness & scaling** *(checks timing & memory; no sound changes)*
  - [ ] End-to-end two-sound chains with S2a/S2b ops, `eval-async` monotonic progress/cancel, unread-input spies (static 0/1 & `:length :min` tails), 4-thread concurrency, memory & runtime scaling.

- [ ] **Task 5 (`S`): Docs, reference, approved design text & roadmaps** *(no sound or timing changes)*
  - [ ] Docstrings & executable examples (noting `:length :min` shortening at `amount = 0`, pure `:amount` fn, static-only exactness for `morph-spectrum`); regenerate `docs/reference/nami-sound.md`; update `docs/guides/sound.md`, `docs/superpowers/specs/2026-12-05-sound-design.md`, `docs/roadmap-patterns.md`, and `roadmap.md`.

- [ ] **Task 6 (`S`): Full verification, Linux VM check, PR & whole-branch Claude review** *(no sound or timing changes; **whole-branch Claude review**)*
  - [ ] Full macOS test pass, `nami-linux` VM check, push `sound-s2c` & open PR for whole-branch Claude review.
