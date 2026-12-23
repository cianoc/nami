# Spec: S1b — Sound: Mastering Basics, SRC, Stretch & Pitch

Approved by Cian on 2026-12-23. **Medium tier** (written plan, direct TDD implementation, **Claude per-task review on Task 1 [time-scaled segment maps & reference model]**, listening checks with Cian after Tasks 4, 5, and 8, Linux VM check in `nami-linux`, CI, and one whole-branch Claude review at the end). Branch `sound-s1b` off `upstream/main` (`aeeb15c`).

## 1. Rulings & Standing Rules

- **Time-scaled segment maps:** exact rational scale `L_out / L_in`, center-based rounding, `kept-p = nil` (exactness and `:dither :none` never kept across time-scaled or DSP ops). BWF `:time-reference` scales on sample-rate change.
- **Loops:** scale under `resample`, `time-stretch`, and `varispeed` when whole under the source-coverage rule (spans cover `[0, orig-length)` continuously without gaps and output length ≥ 1); stay in place under `pitch-shift`; otherwise dropped with one warning.
- **Reference model independence:** the reference model computes each output frame's source position directly from `x(u)` without using the fast code's interval formulas or sharing helpers with `src/`.
- **Lazy evaluation & futures:** long operations stay lazy and return `sound` versions; cooperative progress reporting and cancellation go through `eval-async` / `sound-future` (no `:async` keyword).
- **Rubber Band engine:** R3 (`Finer`) when supported, with R2 (`Faster`) fallback; engine used is recorded in version metadata.
- **Silent / too-short audio:** `loudness` returns `nil` for undefined measurements; `normalize-loudness` leaves such sounds unchanged.
- **Cross-platform measured tests:** Rubber Band and SRC tests assert measured properties, never bit-exact output (library versions differ between Homebrew and Ubuntu).
- **K-weighting sample rates:** tested at 44.1 kHz as well as 48 kHz.
- **Process:** TDD; every fix/feature has a test shown failing when the code is broken; every report names tests by `file:line`; every task adding a time-changing operation adds it to the random-chain property test in that task; measured numbers are measured first and approved by Cian before adding assertions; speed tests are ratios only.

## 2. Spec Amendment (`docs/superpowers/specs/2026-12-05-sound-design.md`)

Approved in principle; exact wording presented in Task 1's report for Cian's confirmation and landed in the same PR.

## 3. Scope

1. **Time-scaled segment maps & reference model** (`segments.lisp`, `annotations.lisp`, `reference-model-tests.lisp`, `segment-map-tests.lisp`).
2. **EBU R128 loudness & 4× true-peak + loudness normalisation** (`loudness`, `true-peak`, `normalize-loudness`; K-weighting at 48 kHz & arbitrary rates including 44.1 kHz; momentary 400 ms, short-term 3 s, gated integrated loudness; 4× ITU-R BS.1770-4 polyphase FIR true-peak; `:region` support).
3. **True-peak look-ahead limiter** (`limit-true-peak`, `:analyse-local`, 4× linked-channel peak detection, look-ahead gain curve, transparent 3 dB below ceiling, `:region` support).
4. **Noise-shaped dither** (`dither :method :noise-shaped` / `dither-noise-shaped`, deterministic error-feedback psychoacoustic shaping, marks `:exact-bits bits`).
5. **Sample-rate conversion (`resample`)** via `libsamplerate` CFFI loader (`*libsamplerate-path*`, Homebrew/Linux sonames, `:best` default, `:medium`, `:fastest`, plus pure-Lisp `:linear` and `:drop`/`:zero-order`; algorithm recorded in operation & metadata; CI `libsamplerate0`).
6. **`varispeed`** (`:resample` default, `:tape`, `:zero-order`, `:region` support).
7. **Rubber Band offline `time-stretch` & `pitch-shift`** via `librubberband` CFFI loader (`*librubberband-path*`, Homebrew/Linux sonames, R3 with R2 fallback recorded in metadata, `:unit` `:semitones`/`:cents`/`:ratio`, `:formants :keep`, `:region` support; CI `librubberband2`).
8. **Characterful bad methods** (`:granular`, `:ola`, `:drop-repeat`, `:zero-order` on `time-stretch`/`pitch-shift`; `:tape` on `varispeed`; deterministic, `:region` support).
9. **`sound-future` long-run integration & mixed S1a+S1b property tests** (cooperative progress/cancellation via `eval-async` including `:region` runs; random mixed chains against the reference model; ratio speed tests).
10. **Documentation, guide, Linux VM check & PR prep** (docstrings + examples, `docs/reference/nami-sound.md`, `docs/guides/sound.md`, macOS + `nami-linux` + CI).
