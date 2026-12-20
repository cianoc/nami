# Plan: S1a — Sound Core: Versions, I/O, Regions, Editing, Envelopes, Analysis & Audition

Approved by Cian on 2026-12-20. **Medium tier**: direct implementation with TDD, **per-task reviews on Task 3 (lazy evaluator) and Task 5 (region tracking)**, listening checks with Cian after Tasks 6 and 9, Linux check in `nami-linux`, CI, and one whole-branch Claude review at the end.

## Phase 1: Spec, Scaffolding & Core Model

- [x] Task 1: Spec/roadmap updates, system scaffolding, conditions & `libsndfile` loader
  - [x] Update `docs/superpowers/specs/2026-12-05-sound-design.md` (macOS `afplay`-only auditioning + write-a-WAV restart elsewhere; `(beats n)` arrives with engine plan 5; S1a/S1b split), `docs/roadmap-patterns.md`, and `roadmap.md` (re-date client rows after S1b).
  - [x] Write failing Parachute tests for condition hierarchy & restarts, lazy `libsndfile` discovery/error handling, and a package-conflict test defining a package using `cl`, `nami`, `nami-patterns`, and `nami-sound` together with no conflicts (plus checking against `nami-play` and `nami-scales`).
  - [x] Create `lisp/sound/nami-sound.asd`, `package.lisp`, `conditions.lisp`, `ffi-sndfile.lisp`, `lisp/sound/test.sh`, and `.github/workflows/sound.yml`.
  - [x] Verify `lisp/sound/test.sh`.

- [x] Task 2: Versions, metadata, history, change hooks, `defsound` & time units
  - [x] Write failing tests for immutable `sound` versions, metadata, `undo`, `history`, `snapshot`, version comparison, change-notification hooks, `defsound` (path + mtime cache, re-evaluable without reload), and time conversion (seconds and `nami:samples` only).
  - [x] Implement `time.lisp`, `version.lisp`, `registry.lisp`.
  - [x] Verify `lisp/sound/test.sh`.

- [~] Task 3: Pull-based lazy evaluator, position maps, thread-safe LRU cache & `sound-future`
  - [ ] Write failing tests for all 4 operation kinds (local, analyse-then-local, remapping with explicit position maps, whole-buffer), piecewise pull verification (editing the end of a long sound does not recompute the start), f64 processing with f32/f64 storage, LRU cache eviction under `*cache-budget-mb*` (default 256 MB), and `sound-future` (`await-sound`, `future-progress`, `cancel-future`).
  - [ ] Write property tests: pulling any span gives the exact slice of the whole result across random operation chains and random spans; results are identical across chunk sizes and with a tiny cache budget forcing eviction.
  - [ ] Write thread-safety tests: concurrent cache/evaluator access under `sound-future`, and mid-run cancellation leaving the cache consistent.
  - [ ] Implement `cache.lisp`, `futures.lisp`, `eval.lisp`.
  - [ ] Verify `lisp/sound/test.sh`.
  - [ ] **Per-task review** (lazy evaluator, position maps, cache eviction, and thread safety / cancellation consistency).

## Phase 2: I/O, Regions, Editing, Channels & Envelopes

- [ ] Task 4: `libsndfile` I/O (lazy seeking, formats, metadata/markers) & TPDF dither
  - [ ] Write failing tests for reading/writing WAV, BWF, RF64, AIFF, FLAC; reading Ogg and MP3; lazy seeking without loading whole files; metadata & `cue`/`smpl`/BWF markers; clipping reporting; mandatory TPDF dither on bit-depth reduction.
  - [ ] Measure 16-bit TPDF dither on a -60 dBFS (RMS relative to 1.0) 997 Hz sine (averaged spectrum harmonic check + wideband noise RMS) and propose final assertion bounds to Cian before committing them.
  - [ ] Implement `dither.lisp`, `io.lisp`.
  - [ ] Verify `lisp/sound/test.sh`.

- [ ] Task 5: Selections, regions, marks, labels & region-scoped splicing
  - [ ] Write failing tests for selections, hand-created and silence-based regions, file-marker import, Audacity label import/export, marks & labels (`sound-regions`, `sound-marks`, `sound-labels`), position-map-driven region tracking on simple remaps (shift, slice, reverse, concatenate), and `:region` splicing with 10 ms raised-cosine crossfade (`:crossfade 0` disables).
  - [ ] Implement `regions.lisp`, `splice.lisp`.
  - [ ] Verify `lisp/sound/test.sh`.
  - [ ] **Per-task review** (position-map region tracking and edge-case boundary math).

- [ ] Task 6: Editing & channel operations
  - [ ] Write failing tests for `trim`, `cut`, `copy`, `paste`, `insert`, `splice`, `join-sounds` (with crossfades), `mix`/`overlay`, `repeat`, `loop-sound`, `reverse-sound`, `zigzag`, `iterate`, and `split-channels`, `merge-channels`, `remix`, `pan`, `to-mono`, `to-stereo`.
  - [ ] Add a "regions follow this edit" test for every editing operation, plus a property test verifying that regions after a random chain of edits match where the samples actually went.
  - [ ] Implement `edit.lisp`, `channels.lisp`.
  - [ ] Verify `lisp/sound/test.sh`.
  - [ ] **Listening check (wait for Cian):** provide exact SBCL command exercising splice/join crossfade, `reverse-sound`, `pan`, `zigzag`/`iterate`, and region-scoped edit; wait for Cian's confirmation before Task 7.

- [ ] Task 7: Basic levels, fades, silence & envelopes
  - [ ] Write failing tests for `gain`, peak & RMS normalisation, fades with curve shapes, silence detection/trimming/truncation, breakpoint envelope struct `(levels times curves)`, `extract-envelope` (peak/RMS/AR), `impose-envelope`, and `warp-envelope` (scale, invert, exaggerate, smooth).
  - [ ] Implement `levels.lisp`, `envelopes.lisp`.
  - [ ] Verify `lisp/sound/test.sh`.

## Phase 3: Analysis, Stream Processes, Audition & Gate

- [ ] Task 8: Analysis (`stat`, peak overviews & spectral-flux onsets)
  - [ ] Write failing tests for `stat` (peak, RMS, DC offset, crest factor, clipping count/locations), multi-zoom peak overviews, and spectral-flux `onset-detect` via `nami-engine/measure:fft-real` and `window`.
  - [ ] Measure `stat` and `onset-detect` accuracy on synthetic non-bin-centred sine/DC and click-train signals; propose final assertion bounds to Cian before committing them.
  - [ ] Implement `analysis.lisp`.
  - [ ] Verify `lisp/sound/test.sh` and `lisp/sound/test.sh engine`.

- [ ] Task 9: Stream processes (`apply-synth`, `render-sound`) & auditioning (`afplay` / restart)
  - [ ] Write failing tests for `apply-synth` (latency alignment via `synthdef-info-latency`, `:tail`, `:region`), `render-sound` (via `nami:render-offline`), and `audition` (stubbed `afplay` command on macOS, condition + `write-wav` restart on non-macOS, `:region`, `:loop`, no audio played in tests).
  - [ ] Implement `stream.lisp`, `audition.lisp`.
  - [ ] Verify `lisp/sound/test.sh` and `lisp/sound/test.sh engine`.
  - [ ] **Listening check (wait for Cian):** provide exact SBCL command exercising fades, peak/RMS normalisation, imposed envelope, `apply-synth` filter + tail, and `audition`; wait for Cian's confirmation before Task 10.

- [ ] Task 10: Documentation, guide, Linux VM check & PR prep
  - [ ] Audit docstrings and runnable examples for every exported symbol; generate `docs/reference/nami-sound.md` (`lisp/sound/test.sh docs`).
  - [ ] Write `docs/guides/sound.md` with runnable examples wired into the test suite.
  - [ ] Full macOS pass (`lisp/sound/test.sh`, `lisp/sound/test.sh engine`, `lisp/sound/test.sh docs`, `lisp/patterns/test.sh`).
  - [ ] Run Linux check in `nami-linux` OrbStack VM (installing `libsndfile1` if needed) on a fresh clone of `sound-s1a`.
  - [ ] Push `sound-s1a` and prepare PR description for Claude whole-branch review.
