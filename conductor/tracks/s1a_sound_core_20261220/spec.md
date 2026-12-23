# Spec: S1a — Sound Core: Versions, I/O, Regions, Editing, Envelopes, Analysis & Audition

Approved by Cian on 2026-12-20. **Medium tier** (written plan, direct implementation with TDD, **per-task reviews on Task 3 [lazy evaluator] and Task 5 [region tracking]**, listening checks with Cian after Tasks 6 and 9, Linux check in `nami-linux`, CI, and one whole-branch Claude review at the end). Branch `sound-s1a` off `upstream/main` (`6c6d7d3`).

## 1. Spec & Roadmap Amendments (same PR)

- [`docs/superpowers/specs/2026-12-05-sound-design.md`](../../../docs/superpowers/specs/2026-12-05-sound-design.md):
  - **Auditioning** (and decision #5): macOS built-in `afplay` only until engine plan 3c's buffers exist; on other platforms, `audition` signals a clear error with a restart that writes a WAV file and returns its path.
  - **Time units**: use seconds and `nami:samples` only; `(beats n)` arrives with engine plan 5.
  - **Plan sequence**: record the split of S1 into **S1a** (core model, I/O + TPDF dither, regions, editing, channels, basic levels/fades, envelopes, analysis, stream processes, auditioning) and **S1b** (EBU R128 loudness, true-peak look-ahead limiter, noise-shaped dither, sample-rate conversion via `libsamplerate` + crude methods, and length/pitch changes via Rubber Band + bad methods).
- [`docs/roadmap-patterns.md`](../../../docs/roadmap-patterns.md) and [`roadmap.md`](../../../roadmap.md):
  - Record the S1a / S1b split and re-date the client rows after S1b.

## 2. System Scaffolding, Conditions & Native Library Loading

- New ASDF system `nami-sound` (and `nami-sound/tests`, `nami-sound/engine-tests`) in `lisp/sound/nami-sound.asd`, licence `GPL-3.0-or-later`.
- Never edits engine files; read-only use of `nami` and `nami-engine/measure`.
- **Zero symbol clashes:** `nami-sound` exports must not clash with `cl`, `nami`, `nami-patterns`, `nami-play`, or `nami-scales`. Task 1 includes a package-conflict test defining a package that `:use`s `cl`, `nami`, `nami-patterns`, and `nami-sound` together (plus programmatic conflict checks against `nami-play` and `nami-scales`).
- Offline error rules: signal typed conditions (`sound-error`, `native-library-not-found`, `unsupported-format`, `invalid-region`, `clipping-warning`, etc.) with useful restarts (`use-value`, `use-library-path`, `write-wav`, `continue`, etc.).
- Lazy CFFI loader for `libsndfile` (never touches dynamic loader at ASDF load time; `:dont-save` / image save-hook):
  1. `*libsndfile-path*` override if set.
  2. macOS: `/opt/homebrew/lib/libsndfile.dylib`, `/usr/local/lib/libsndfile.dylib`, `libsndfile.dylib`.
  3. Linux: `libsndfile.so.1`, `libsndfile.so`.
- Runner `lisp/sound/test.sh` (with `engine` and `docs` modes, SBCL version guard matching `tools/sbcl-version`) and dedicated CI workflow `.github/workflows/sound.yml`.

## 3. Versions, Metadata, History & Named Sounds

- Immutable `sound` versions holding: parent version, operation + parameters, metadata (sample rate, channels, length in frames, storage format `:f32` or `:f64`, file metadata such as BWF fields, loop points, markers, tempo), regions/marks/labels, and cache handle.
- Root versions from a file, from arrays, or from a render.
- History: `(undo s)`, `(history s)`, `(snapshot s name)`, version comparison.
- Change-notification hook called when versions, selections, or regions change.
- Named sounds: `(defsound name path ...)` loads each file once (keyed by path + modification time) and is re-evaluable without reloading.
- Exact positions: sample positions are integers; time arguments accept seconds (real) or `(nami:samples n)`. No `beats` time unit in `nami-sound`.

## 4. Pull-Based Lazy Evaluator, LRU Cache & Futures

- Four declared operation kinds:
  1. **Local** (gain, fades, pan, channel ops, stream processes): pull only the requested frame range.
  2. **Analyse-then-local** (peak/RMS normalisation, DC removal): one cached analysis pass, then piecewise pull.
  3. **Remapping** (`reverse-sound`, `trim`, `cut`, `paste`, `insert`, `splice`, `join-sounds`, `repeat`, `loop-sound`, `zigzag`, `iterate`): pulled piecewise straight from their segment map (below).
  4. **Whole-buffer**: compute whole result once on first request. Whole-buffer results that exceed the cache budget are held by their version, outside the chunk cache, and freed with it.
- Every operation declares a segment map: for each span of its output, the source (or sources, for mixes), the start position, the direction, the channels, and whether sample values are unchanged. Regions, marks, labels, loops and exactness are all derived from it by one function.
- Internal processing is `double-float` (`f64`); storage is `single-float` (`f32`) by default, `f64` when requested (`:format :f64`).
- Thread-safe LRU cache with adjustable MB budget (`*cache-budget-mb*`, default `256` MB); analyses (kind 2) are retained per version while cached sample chunks evict LRU.
- `sound-future` for long operations: background thread via `bordeaux-threads`, with `await-sound`, `future-progress`, and `cancel-future`. Concurrent evaluation and mid-run cancellation must leave the cache consistent. Do **not** export a second `await` (avoids clashing with `nami:await`).
- Property tests: pulling any span gives the exact slice of the whole result across random operation chains and random spans; results are identical across chunk sizes and with a tiny cache budget that forces eviction.

## 5. File I/O (`libsndfile`) & TPDF Dither

- Read/write WAV, BWF, RF64, AIFF, FLAC; read Ogg and MP3 via `libsndfile` CFFI.
- Large file roots read on demand through `libsndfile` seeking (never load whole file eagerly).
- Read/write metadata and markers (BWF, AIFF, `cue`/`smpl` chunks where supported).
- Format and bit-depth selection on write (`:pcm16`, `:pcm24`, `:f32`, `:f64`, etc.).
- Writing at a lower bit depth applies TPDF dither unless the version is already exact at that depth, which includes a version produced by `dither`. To truncate deliberately, use `(dither s :method :none)`; the choice is recorded in the version history. Exactness, and the `:none` choice, survive any edit that doesn't change sample values, such as plain channel duplication. Silence is exact at every depth. Report clipping on write.
- Measured-number check (measure first, propose final bounds to Cian before adding): 16-bit TPDF dither on a -60 dBFS (RMS relative to `1.0`) 997 Hz sine — no harmonic of 997 Hz rises above the noise floor in a long averaged spectrum, and wideband noise RMS is near theoretical `-96.3 dBFS`.

## 6. Selections, Regions, Marks & Labels

- Selections: `(start end)` span in seconds or `(nami:samples n)` + optional channel list.
- Regions: named spans stored with the sound (hand-created, silence-based, onset-based, file markers, Audacity label import/export).
- Marks (single positions) and labels (named marks or regions with text), accessed via `sound-regions`, `sound-marks`, `sound-labels`.
- Regions follow edits through segment maps: cutting inside a region shortens it; a region appears more than once only where its audio does (a repeat, a loop, a joined copy). A region continues while its source position moves on in the same direction, including over a cut; a backward jump starts a new one. Each overlapping copy made by a mix is tracked separately. A region limited to some channels follows those channels. Task 5 builds the propagation rule and tests it on simple remaps; Task 6 tests every editing operation plus a property test verifying that regions after a random chain of edits match where the samples went.
- A file loop survives if the result holds it whole and continuous from one copy, even if an earlier step cut it; otherwise it is dropped with one warning. Everything a region function does counts as one edit.
- Naming a region that occurs more than once signals `invalid-region`, listing the matches, with a `use-first` restart that takes the earliest. Pass a region or a span to choose another.
- Every operation accepts `:region` (span or region name) and splices the result back with a raised-cosine edge crossfade (`10 ms` default; `:crossfade 0` disables).

## 7. Editing, Channels, Basic Levels & Envelopes

- **Editing:** `trim`, `cut`, `copy`, `paste`, `insert`, `splice`, `join-sounds` (with crossfades), `mix`/`overlay` at offset, `repeat`, `loop-sound`, `reverse-sound`, `zigzag`, `iterate`.
- **Channels:** `split-channels`, `merge-channels`, `remix` (matrix), `pan`, `to-mono`, `to-stereo`.
- **Basic levels & silence:** `gain`, `normalize-peak`, `normalize-rms`, `fade-in`, `fade-out`, `fade` (with curve shapes), `make-silence`, `detect-silence`, `trim-silence`, `truncate-silence`.
- **Envelopes:** plain `(levels times curves)` breakpoint struct; `extract-envelope` (choice of follower: peak/RMS/AR), `impose-envelope`, `warp-envelope` (scale, invert, exaggerate, smooth).

## 8. Analysis, Stream Processes & Auditioning

- **Analysis:** `stat` (peak, RMS, DC offset, crest factor, clipping count/positions), multi-zoom peak overviews, spectral-flux onset detection using `nami-engine/measure:fft-real` and `window` through the harness (parameters exposed, returns marks/regions). Measure `stat` and `onset-detect` accuracy first and propose final assertions to Cian before adding.
- **Stream processes:**
  - `apply-synth`: runs a synthdef over a sound or region via `nami-engine/measure`, aligning declared latency (`synthdef-info-latency`) and extending by `:tail` seconds.
  - `render-sound`: renders a synth graph offline via `nami:render-offline` and returns a `sound`.
- **Auditioning:**
  - `(audition s :region ... :loop ...)`: on macOS, renders to a temporary WAV and plays via `/usr/bin/afplay`; tested with a command stub (never plays audio in CI).
  - On non-macOS platforms, signals a clear condition with a `write-wav` restart that writes a WAV file and returns its path.

## 9. Documentation & Verification

- Every exported symbol has a docstring stating what it does, its arguments, return value, and at least one runnable example.
- Generated reference doc `docs/reference/nami-sound.md` checked for freshness in CI.
- User guide `docs/guides/sound.md` with runnable examples tested by `nami-sound/tests` / `nami-sound/engine-tests`.
- Listening checks with Cian after Task 6 and Task 9.
- Full macOS pass, `nami-linux` OrbStack VM check (with `libsndfile1`), CI green, and Claude whole-branch review.
