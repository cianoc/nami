# Implementation Plan: P2b — Timelines

**Track:** `p2b_timelines_20261215` | **Branch:** `patterns-p2b-timelines` | **Tier:** Medium
**Workflow:** Follow `AGENTS.md` and `conductor/workflow.md` (TDD per task; targeted tests while working; full suite before each task commit; fresh-context review after each task in Phases 2 and 3; `test.sh docs` & `test.sh bench` + Linux check + CI + Claude whole-branch review at end).

---

## Phase 1: Spec Alignment, P2b Core Decisions & Timeline API Gate

### Task 1: Spec & design updates + Swing time warp (`swing-warp`, `swing-unwarp`, `swing-by`)
- [x] Task: Spec & design updates + Swing time warp (`swing-warp`, `swing-unwarp`, `swing-by`) (`4dd1daf`)
  - [x] Apply approved Swing wording to `docs/spec.md` and approved P2b wording (`:over`, 0-based cycles / 1-based bars & beats, Swing pointer/examples, session seed/salt, `:pitch-env` note) to `docs/superpowers/specs/2026-12-05-patterns-design.md`.
  - [x] Write failing tests in `lisp/patterns/tests/transform-tests.lisp` for `swing-warp`, `swing-unwarp`, and updated `swing-by`:
    - `(swing-by 1/3 4 (fast 2 (seq 60 62 64 67)))` → 60 over `[0, 2/3)`, 62 over `[2/3, 1)` (4-beat cycle);
    - note spanning both halves of a subdivision;
    - query windows cutting a subdivision part-way match whole-subdivision query (split consistency);
    - amounts `0`, `1/3`, `1/2`; negative time; patterned `amount`; invalid amounts (`< 0`, `>= 1`, float → `bad-span`/`time-not-rational`).
  - [x] Implement `swing-warp`, `swing-unwarp`, and warp-based `swing-by` in `lisp/patterns/src/transform.lisp`, exporting `swing-warp` and `swing-unwarp` with docstrings/examples (documenting difference from Tidal's `swingBy`).
  - [x] Run `lisp/patterns/test.sh` and commit (`feat(patterns): swing time warp and P2b spec wording`).

### Task 2: `:over` on cycle-dividing functions + 0-based cycle docstrings
- [x] Task: `:over` on cycle-dividing functions + 0-based cycle docstrings (`4510f2e`)
  - [x] Write failing tests in `lisp/patterns/tests/transform-tests.lisp` and `lisp/patterns/tests/length-tests.lisp` for:
    - `:over` on `rev`, `linger`, `iter`, `iter-back`, `chunk`, `palindrome` (endless patterns, phrases with default span, phrases with `:over` splitting in place keeping length, non-multiple `:over` on phrase → `pattern-error`, invalid `:over` → `bad-span`/`time-not-rational`);
    - phrase default span length `n * L` for `iter`, `iter-back`, `chunk` (`2 * L` for `palindrome`), with `iter`/`iter-back` wrapping within `[0, L)`;
    - split consistency and zero-width queries across all six functions.
  - [x] Implement `:over` and updated phrase behaviour in `lisp/patterns/src/transform.lisp`.
  - [x] Update docstrings of every cycle-counting export (`cycle-of`, `cycle-start`, `cycle-end`, `map-cycles`, `cycle-number`, `cat`, `every-n`, `when-cycle`, `whenmod`, `some-cycles-by`, `iter`, `iter-back`, `chunk`, `palindrome`) to state cycles count from 0.
  - [x] Run `lisp/patterns/test.sh` and commit (`feat(patterns): :over on cycle-dividing functions and 0-based cycle docs`).

### Task 3: Context `:salt` & Session Seed (`nami-patterns` + `nami-play`)
- [x] Task: Context `:salt` & Session Seed (`nami-patterns` + `nami-play`) (`13972e8`)
  - [x] Write failing tests in `lisp/patterns/tests/random-tests.lisp`, `lisp/patterns/tests/generator-tests.lisp`, and `lisp/patterns/play/tests/players-tests.lisp` / `notes-tests.lisp`:
    - `context-salt` default 0, non-integer → `pattern-error`;
    - `salt = 0` keeps all existing random outputs identical;
    - player salt 1 + fn salt 0 differs from player salt 0 + fn salt 1;
    - two players with same seed & equal salts match; different salts differ; fn `:salt` still separates streams within one player; generators (`walk`, `markov`, `unfold`) respect `context-salt`;
    - `session-seed` defaults to 0 (and reads mocked `server-seed` when present); `new-session-seed` returns u64, logs `session seed: N`, updates default `:seed` for `play-pattern` and `render-pattern`; explicit `:seed` still wins.
  - [x] Implement `context-salt` in `src/time.lisp`, salt mixing in `src/random.lisp`, and cache-key/hash updates in `src/generators.lisp`.
  - [x] Implement `session-seed`, `new-session-seed`, default `:seed`, and `:salt` in `nami-play` (`play/package.lisp`, `play/api.lisp`, `play/render.lisp`).
  - [x] Run `lisp/patterns/test.sh` and commit (`feat(patterns,play): player :salt and session seed`).

### Task 3b: Timeline API & Design-Doc Wording Approval Gate (before Phase 2)
- [x] Task: Propose timeline API and design-doc wording to Cian and wait for approval before Task 4
  - [x] Present the proposed timeline API (names, signatures, and semantics for meters, talas, timelines, lanes, loops, `ctx`, `with-swing`, `derive-timeline`, and how `seq`/`cat`/`steps` divide a bar whose length changes, e.g. 4/4 then 7/8) together with any design-doc wording.
  - [x] Obtain Cian's approval before starting Phase 2 (Task 4).
  - Approved rulings (2026-12-15):
    1. Stretch-to-fit is default (`seq` divides each bar; `cat` scales child bar to target bar); `(with-cycle p (beats n))` keeps fixed `n`-beat grid across meter changes (guide shows both on 4/4 -> 7/8).
    2. Queries capture one immutable `timeline-snapshot` (never the live handle); test mid-query mutation cannot mix versions.
    3. Remove `locate` and `timeline-position` from timeline (keep `set-loop`, `timeline-loop`, `elapsed->position`, `position->next-elapsed`).
    4. `pitch-env-at` includes mode (from `:mode` lane if set, else extracted from `:scale` lane when `:scale` holds a `nami-scales:mode`).
    5. Rename `(ctx lane)` to `(lane name &key default)`.

- [x] Task: Phase 1 Verification & Checkpoint (run `lisp/patterns/test.sh`, `test.sh docs`, `test.sh bench`; confirm benchmark targets hold).

---

## Phase 2: Meters, Talas, Timelines & Lanes
*(Fresh-context review via subagent/orchestrator after each task before moving on.)*

### Task 4: Meters, additive groupings, talas and nadai
- [x] Task: Meters, additive groupings, talas and nadai (`7f83583`)
  - [x] Write failing tests in `lisp/patterns/tests/meter-tests.lisp`:
    - `make-meter` / `meter` for `4/4`, `6/8` (3 beats), `7/8` (7/2 beats) with `'(2 2 3)`, custom beat unit;
    - all 35 Suladi Sapta Talas via `(tala family jati)` (verifying bar lengths & anga counts), plus `:adi` (`4+2+2`), `:rupaka`, `:misra-chapu` (`3+2+2`), `:khanda-chapu`, `:tisra-chapu`, `:sankeerna-chapu`;
    - `meter-anga-at` returning 1-based anga index, 1-based beat-in-anga, and anga kind (including fractional beats like `3/2`);
    - `nadai-subdivision` for `:tisra` (3), `:chatusra` (4), `:khanda` (5), `:misra` (7), `:sankeerna` (9), positive integers, invalid values;
    - `meter-metric-weight` strong/medium/weak weights derived from grouping.
  - [x] Create `lisp/patterns/src/meter.lisp`, wire into `nami-patterns.asd` and `src/package.lisp`, with full docstrings/examples.
  - [x] Run `lisp/patterns/test.sh`, commit (`feat(patterns): meters, additive groupings, talas and nadai`), and run a fresh-context review before Task 5.

### Task 5: Timelines, bar positions, meter map & tempo map
- [x] Task: Timelines, bar positions, meter map & tempo map (`5a00e49`)
  - [x] Write failing tests in `lisp/patterns/tests/timeline-tests.lisp`:
    - `(bar 5)` = `(bar 5 1)` downbeat, `(bar 5 3/2)` = "the and of 1" (and document this in `bar`'s docstring with that example), `(beats 5)` exact rational, invalid bar/beat → `bad-span`/`time-not-rational`;
    - fresh timeline defaults (4/4, 120 bpm, no swing, no loop);
    - meter map changes at bar boundaries (`4/4` → `7/8` at bar 3 → `3/4` at bar 5), mid-bar meter change → `pattern-error`;
    - exact `bar->beat`, `bar-at`, `beat-in-bar` (1-based), `bar-fraction`, `meter-at`, `anga-at`, including negative beats;
    - tempo map: held changes (`beat->seconds`/`seconds->beat` exact rationals, round-trip exact), linear ramp & exponential ramp (analytical round-trip within `1d-12`), named curves (`:sine`, `:smoothstep`), `tempo-at`;
    - `nami-play:transport` continues passing all `transport-tests` via generic `beat->seconds` / `seconds->beat`.
  - [x] Add `timeline-error` condition in `src/conditions.lisp`; create `lisp/patterns/src/timeline.lisp` with immutable copy-on-write snapshot, meter map, tempo map, and generic `beat->seconds` / `seconds->beat`; update `lisp/patterns/play/transport.lisp` to define methods on the shared generic functions.
  - [x] Run `lisp/patterns/test.sh`, commit (`feat(patterns): timelines, bar positions, meter and tempo maps`), and run a fresh-context review before Task 6.

### Task 6: Generalized lanes & derived timelines
- [x] Task: Generalized lanes & derived timelines (`d41b2d3`)
  - [x] Write failing tests in `lisp/patterns/tests/lane-tests.lisp`:
    - `timeline-set`, `timeline-remove`, `timeline-clear`, `lane-at` for `:held`, `:ramp` (`:linear`, `:exp`, `:sine`, `:smoothstep`, numeric curve), `:computed` (pure fn; returning a function → `fields-error`), `:pattern` (queried at position);
    - built-in lanes (`:harmony`, `:scale`, `:nadai`, `:swing`, `:meter`, `:tempo`) and arbitrary user lanes (`:kick-sample`, etc.);
    - missing `:harmony` / `:scale` / unset user lane signals `timeline-error` naming timeline, lane, bar and beat; `:default` overrides;
    - derived timelines (`derive-timeline` / `make-timeline :parent :ratio`): inherit parent lanes, local override shadows without mutating parent, ratio scales beats (e.g. 3/2 polyrhythm), `convert-position` across derived and independent timelines.
  - [x] Create `lisp/patterns/src/lanes.lisp`, wire into `nami-patterns.asd` and `src/package.lisp`.
  - [x] Run `lisp/patterns/test.sh`, commit (`feat(patterns): timeline lanes and derived timelines`), and run a fresh-context review before Phase 3.

- [x] Task: Phase 2 Verification & Checkpoint (run `lisp/patterns/test.sh`; verify all existing `nami-play` tests still pass).

---

## Phase 3: Loops, Swing Hierarchy, Standard Lanes, Context Integration & Docs
*(Fresh-context review via subagent/orchestrator after each task before moving on.)*

### Task 7a: Loops, `locate`, and 4-level swing resolution
- [x] Task: Loops, `locate`, and 4-level swing resolution (`4ec804a`)
  - [x] Write failing tests in `lisp/patterns/tests/timeline-features-tests.lisp` for:
    - `set-loop` (`(set-loop tl 4)` → bars 1–4; `(set-loop tl (bar 5) (bar 9))`; `nil` clears), `timeline-loop`, `elapsed->position` (elapsed vs wrapping position & pass count), `position->next-elapsed`;
    - 4-level swing resolution (`resolve-swing`, `swing-at`, `with-swing`): pattern → player (`:player-swing`) → timeline part → timeline overall, `(:scale factor)` chaining, and per-entry `:every` subdivision. (Note: `resolve-swing` implements all 4 levels including `:player-swing`; wiring `:swing` into `play-pattern`/`render-pattern` arrives in **P2c**.)
  - [x] Implement loops and 4-level swing resolution in `lisp/patterns/src/lanes.lisp` (`locate` and `timeline-position` removed per Task 3b ruling #3).
  - [x] Run `lisp/patterns/test.sh`, commit (`feat(patterns): loops and 4-level swing resolution`), and run a fresh-context review before Task 7b.

### Task 7b: Suggested standard lanes & `pitch-env-at` / `resolve-pitch-at`
- [x] Task: Suggested standard lanes & `pitch-env-at` / `resolve-pitch-at` (`f5a7cae`)
  - [x] Write failing tests in `lisp/patterns/tests/timeline-features-tests.lisp` for:
    - standard lanes: `:section`, `:intensity`, `:metric-weight` (default from meter grouping + override), `:groove` (`apply-groove` microtiming + velocity), `:density`, `:transpose`, `:register`, `:cue` (pure data, never invokes action on query), `:key-signature` (explicit + derived from diatonic `:scale` + `nil` for non-diatonic);
    - `pitch-env-at` and `resolve-pitch-at` (resolving `:note`, `degree`, `chord-tone`, `ratio-pitch` against `:scale`/`:mode`/`:harmony`/`:transpose`, signalling missing `:mode`/`:harmony` with no hidden C major default).
  - [x] Implement standard lane helpers and `pitch-env-at`/`resolve-pitch-at` in `lisp/patterns/src/lanes.lisp`.
  - [x] Run `lisp/patterns/test.sh`, commit (`feat(patterns): standard lanes and timeline pitch resolution`), and run a fresh-context review before Task 8.

### Task 8: Context & pattern integration (`context-timeline`, cycle choice, `(lane name)`)
- [x] Task: Context & pattern integration (`context-timeline`, cycle choice, `(lane name)`) (`b51a2d9`, review fix `856cd01`)
  - [x] Write failing tests in `lisp/patterns/tests/context-timeline-tests.lisp`:
    - `make-context :timeline tl` defaults `:cycle` to `:bar`; no timeline defaults `:cycle` to `4`;
    - `with-cycle` accepting `:bar`, `(beats n)` / rational, `:free`; `with-timeline`;
    - `seq`, `steps`, `euclid`, `cat`, `rev`, `iter`, `cycle-number`, signals (`saw`, `sine`) across meter changes (e.g. bar 1 = 4/4, bar 2 = 7/8: 4 steps take 4 beats in bar 1 and 7/2 beats in bar 2; `cat` fits child cycles cleanly into variable-length bars; fixed-grid `(with-cycle p (beats 4))` stays on 4-beat grid);
    - `unfold`/`counter`/`walk` cache invalidation when timeline meter/lanes change, plus distinct timelines with same `:name` and version, and mid-query snapshot isolation;
    - `(lane :harmony)`, `(lane :intensity)`, `(lane :kick-sample)` as continuous patterns sampled with `!>` / `segment` / `pmap`; error when queried without a timeline.
  - [x] Update `src/time.lisp`, `src/pattern.lisp`, `src/sequence.lisp`, `src/generators.lisp`, and add `lane` / `with-timeline` in `src/lanes.lisp`.
  - [x] Add a bytes-per-event benchmark case with a timeline (a meter change and a few lanes) in `lisp/patterns/bench/bench.lisp`; report the measured number to Cian and propose a limit (do not add an assertion on the measured number until Cian approves it).
  - [x] Run `lisp/patterns/test.sh` and `lisp/patterns/test.sh bench` (confirm zero regression on default no-timeline hot path), commit (`feat(patterns): timeline context, bar cycles and lane queries`), and run a fresh-context review before Task 9.

### Task 9: Documentation, guide, reference docs & platform verification
- [x] Task: Documentation, guide, reference docs & platform verification (`1b50e97`)
  - [x] Audit docstrings & runnable `Examples:` on every new/updated export in `nami-patterns` and `nami-play`.
  - [x] Write `docs/guides/timelines.md` with runnable examples covering timelines, 1-based bars/beats vs 0-based cycles, meters/talas/nadai, tempo ramps, swing warp & levels, lanes, derived timelines, loops, harmony/pitch resolution, `:over`, and session seed/`:salt`; wire into `lisp/patterns/tests/doc-tests.lisp`.
  - [x] Update `lisp/patterns/README.md` with timeline summary and guide link.
  - [x] Regenerate `docs/reference/nami-patterns.md` and `docs/reference/nami-play.md` with `lisp/patterns/test.sh docs` and verify zero subsequent diff.
  - [x] Run full checks on macOS: `lisp/patterns/test.sh`, `make engine client && lisp/patterns/test.sh engine`, `lisp/patterns/test.sh docs`, `lisp/patterns/test.sh bench`.
  - [x] Commit (`docs(patterns): timelines guide and regenerated reference docs`).
  - [x] Run Linux check (`tools/linux-check.sh` + `lisp/patterns/test.sh` + `lisp/patterns/test.sh engine` in OrbStack `nami-linux`) and push `patterns-p2b-timelines` for CI + Claude whole-branch review.

- [x] Task: Phase 3 Verification & Final Gate (macOS + Linux + CI + Claude whole-branch review).
