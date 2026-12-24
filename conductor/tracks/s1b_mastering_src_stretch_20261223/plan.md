# Plan: S1b — Sound: Mastering Basics, SRC, Stretch & Pitch

Approved by Cian on 2026-12-23. **Medium tier**: direct TDD implementation, **Claude per-task review on Task 1**, listening checks with Cian after Tasks 4, 5, and 8, Linux VM check in `nami-linux`, CI, and one whole-branch Claude review at the end.

## Phase 1: Time-Scaled Segment Maps

- [x] Task 1: Time-scaled segment maps & reference model
  - [x] Write failing unit & property tests in `segment-map-tests.lisp` and `reference-model-tests.lisp` (reference model computing `x(u)` directly with no shared helpers).
  - [x] Implement scaled segments (`%scaled-segment`), rational span steps, center-based rounding, source-coverage loop wholeness, BWF `:time-reference` scaling, and `kept-p = nil` enforcement in `segments.lisp` and `annotations.lisp`.
  - [x] Mutation-check all new code paths; run full suite; draft exact spec wording for `docs/superpowers/specs/2026-12-05-sound-design.md`.
  - [x] **Claude per-task review** + Cian confirmation of spec wording.

## Phase 2: Mastering Basics (R128, Limiter, Noise-Shaped Dither)

- [x] Task 2: EBU R128 loudness, 4× true-peak & `normalize-loudness`
  - [x] Write failing tests (including 44.1 kHz & 48 kHz K-weighting, EBU Tech 3341 gating/momentary/short-term, `fs/4` true-peak, silent/too-short audio returning `nil` / unchanged, `:region`).
  - [x] Implement `loudness`, `true-peak`, `normalize-loudness`.
  - [x] Measure numbers and propose final bounds to Cian before adding measured assertions.
- [ ] Task 3: True-peak look-ahead limiter (`limit-true-peak`)
  - [ ] Write failing tests (true-peak compliance on hot transients & `fs/4` peaks, transparency 3 dB below ceiling, stereo linking, `:region`, exactness dropped).
  - [ ] Implement `limit-true-peak`.
  - [ ] Measure numbers and propose final bounds to Cian.
- [ ] Task 4: Noise-shaped dither
  - [ ] Write failing tests (`dither :method :noise-shaped`, `dither-noise-shaped`, determinism, `:exact-bits` / `write-sound` skip-dither, in-band noise vs TPDF).
  - [ ] Implement noise-shaped dither in `dither.lisp`.
  - [ ] Measure in-band noise vs TPDF and propose final bounds to Cian.
  - [ ] **Listening check 1 (wait for Cian):** loudness, limiter, 8-bit TPDF vs noise-shaped dither.

## Phase 3: Sample-Rate Conversion & Varispeed

- [ ] Task 5: `libsamplerate` CFFI loader & `resample` (+ crude methods)
  - [ ] Write failing tests (lazy loader, `*libsamplerate-path*`, `use-library-path` restart, `:best`/`:medium`/`:fastest`/`:linear`/`:drop`/`:zero-order`, metadata algorithm recording, BWF `:time-reference` scaling, random-chain property test additions).
  - [ ] Implement `ffi-samplerate.lisp` and `resample`; add `libsamplerate0` to `.github/workflows/sound.yml`.
  - [ ] Measure passband flatness, SNR, stopband aliasing (`:best` vs `:drop`) and propose final bounds to Cian.
  - [ ] **Listening check 2 (wait for Cian):** SRC `:best` vs `:drop`.
- [ ] Task 6: `varispeed`
  - [ ] Write failing tests (`:resample`, `:tape`, `:zero-order`, `:region`, random-chain property test additions).
  - [ ] Implement `varispeed`.

## Phase 4: Length, Pitch & Characterful Methods

- [ ] Task 7: `librubberband` CFFI loader & Rubber Band `time-stretch` / `pitch-shift`
  - [ ] Run `brew install rubberband` locally.
  - [ ] Write failing tests (lazy loader, `*librubberband-path*`, R3/R2 engine recorded in metadata, `:semitones`/`:cents`/`:ratio`, `:formants :keep`, `:region`, random-chain property test additions).
  - [ ] Implement `ffi-rubberband.lisp`, `time-stretch`, `pitch-shift`; add `librubberband2` to `.github/workflows/sound.yml`.
  - [ ] Measure length & pitch accuracy and propose final bounds to Cian.
- [ ] Task 8: Characterful bad stretch/pitch methods
  - [ ] Write failing tests (`:granular`, `:ola`, `:drop-repeat`, `:zero-order`, determinism, `:region`, random-chain property test additions).
  - [ ] Implement bad methods.
  - [ ] **Listening check 3 (wait for Cian):** Rubber Band stretch/pitch, varispeed, and bad methods.

## Phase 5: Futures, Property Tests & Gate

- [ ] Task 9: `sound-future` long-run integration & mixed S1a+S1b property tests
  - [ ] Write failing tests for cooperative progress reporting, mid-run cancellation & cache consistency via `eval-async` (including `:region`), mixed S1a+S1b random chains in `reference-model-tests.lisp`, and ratio speed checks.
  - [ ] Wire progress & cancellation callbacks into S1b evaluators.
- [ ] Task 10: Documentation, guide, Linux VM check & PR prep
  - [ ] Audit docstrings & runnable examples for all new exports; regenerate `docs/reference/nami-sound.md`; update `docs/guides/sound.md`.
  - [ ] Full macOS pass (`lisp/sound/test.sh`, `engine`, `docs`, `lisp/patterns/test.sh`), `nami-linux` OrbStack VM check (`libsndfile1`, `libsamplerate0`, `librubberband2`), CI green, push & open PR for Claude whole-branch review.
