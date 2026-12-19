# Plan: P2d — Player: Timelines, Lanes, Swing, Loops & Cues

Approved by Cian on 2026-12-19. **Full tier**: fresh agent per task, per-task review after every task, live/audio checks with Cian after Tasks 3, 4a, 4b, and 5, and one whole-branch Claude review at the end.

## Phase 1: Spec & Core Pattern Support

- [ ] Task 1: Spec amendments
  - [ ] Update `docs/superpowers/specs/2026-12-05-patterns-design.md`: remove P2a `:pitch-env` spec note; add P2d amendment (4-level swing exact-unwarp combination rule, `land-on :sam` anchor & `:from-start t` conflict, `:quant`, ahead-of-time `:cue` handlers, live tempo/loop re-anchoring, and derived-child error containment).
  - [ ] Per-task review.

- [ ] Task 2: Query context, exact single-warp 4-level swing, `land-on :sam`, and `cues-in :pass` (`nami-patterns`)
  - [ ] Write failing Parachute tests: 4-level swing + no-double-warp tests for `fast`, `slow`, `shift`, `rotate`, `rotate-each`, `zoom`, `linger`, `stack`, `pmap`, merges, `pflatmap` (including dynamically built `with-swing`), `join` (including dynamically built `with-swing`); `check-query-properties` on mixed stacks; `land-on :sam` (`:end` and `:last-onset`, meter changes, `eduppu :unit :nadai`); `cues-in :pass`.
  - [ ] Implement in `time.lisp`, `lanes.lisp`, `align.lisp`, `pattern.lisp`, `sequence.lisp`, `transform.lisp`, `combine.lisp`, `join.lisp`.
  - [ ] Verify `lisp/patterns/test.sh` and `lisp/patterns/test.sh bench`.
  - [ ] Per-task review (specifically checking dynamic `pflatmap` and `join` with `with-swing`).

## Phase 2: Offline & Live Player Integration

- [ ] Task 3: Replace `:pitch-env` with timelines in `event-notes` and offline `render-pattern` (`nami-play`)
  - [ ] Write failing tests: `event-notes` (pitch-env & timeline snapshot), offline `render-pattern` with `:timeline` (meter changes, tempo maps & ramps, loops, pitch resolution at onset/pass), `:swing`, `:part`, `:timeline` + explicit `:bpm` → `play-error`, cues never running offline, `:pitch-env` removal.
  - [ ] Implement loop-aware timeline transport and update `notes.lisp`, `players.lisp`, `render.lisp`, `api.lisp`, `pitch-tests.lisp`.
  - [ ] Verify `lisp/patterns/test.sh` and `lisp/patterns/test.sh engine`.
  - [ ] Per-task review.
  - [ ] Audio check (wait for Cian): give Cian a `render-pattern` command (swing + tempo ramp) and what to listen for; wait for result before Task 4a.

- [ ] Task 4a: Live scheduler multi-timeline clock, `:quant`, tempo ramps/live edits, and live loops (`nami-play`)
  - [ ] Write failing recording-backend tests: multiple independent & derived timelines, `:quant` (`:bar` across meter changes, `(beats n)`, `nil`), live tempo ramps, live `:tempo` and `:loop` edits landing inside an already-scheduled window (no jumps, duplicate notes, or dropped bars), live loops (per-pass & `:repeat-each-pass`), stalls across timelines.
  - [ ] Implement multi-timeline scheduler clock & loop-aware live rendering in `scheduler.lisp`, `players.lisp`, `api.lisp`.
  - [ ] Verify `lisp/patterns/test.sh` and `lisp/patterns/test.sh engine`.
  - [ ] Per-task review.
  - [ ] Live check (wait for Cian): give Cian exact REPL commands and what to listen for (quant, loops, tempo ramps); wait for result before Task 4b.

- [ ] Task 4b: Live swing, live `land-on :sam`, and derived-child error containment (`nami-play`)
  - [ ] Write failing recording-backend tests: live 4-level `:swing` (with `:part` and inner `with-swing`, no double-warp), live `land-on :sam` (`:end` & `:last-onset`, `:from-start :default` vs explicit `:from-start t` → `play-error`), and parent `:meter` edit breaking a derived child's `(bar n beat)` entry (player skipped for window, rate-limited log naming child timeline and entry, other players continue, clean recovery).
  - [ ] Implement in `api.lisp`, `players.lisp`, `scheduler.lisp`.
  - [ ] Verify `lisp/patterns/test.sh` and `lisp/patterns/test.sh engine`.
  - [ ] Per-task review.
  - [ ] Live check (wait for Cian): give Cian exact REPL commands and what to listen for (live swing); wait for result before Task 5.

- [ ] Task 5: Live `:cue` handler registry and once-per-window firing (`nami-play`)
  - [ ] Write failing tests: `register-cue-handler` / `unregister-cue-handler` / `cue-handler`, once-per-window firing with multiple players on one timeline, loop passes, stall skipping, error containment & rate-limited logging, unregistered action warning, cue starting a player at the cue's exact beat position (not window time), never firing offline.
  - [ ] Implement cue registry, beat-targeted swap scheduling for cue-started players, and window cue dispatch in `play/` (exporting new symbols in `package.lisp`).
  - [ ] Verify `lisp/patterns/test.sh` and `lisp/patterns/test.sh engine`.
  - [ ] Per-task review.
  - [ ] Live check (wait for Cian): give Cian exact REPL commands and what to listen for (cues); wait for result before Task 6.

## Phase 3: Documentation, Verification & Gate

- [ ] Task 6: Guides, docstrings, and reference docs
  - [ ] Update `docs/guides/scales-and-pitch.md` (`:pitch-env` → `:timeline`).
  - [ ] Add a "Playing with timelines, swing and cues" section (including ahead-of-time cue scheduling by beat position) to `docs/guides/timelines.md`, exercised by `nami-play/engine-tests:guide-examples`.
  - [ ] Audit all new/changed docstrings and runnable examples; regenerate `docs/reference/*.md` (`lisp/patterns/test.sh docs`).
  - [ ] Full macOS pass (`test.sh`, `test.sh engine`, `test.sh bench`, `test.sh docs`).
  - [ ] Per-task review.

- [ ] Task 7: Linux VM gate and PR prep
  - [ ] Run full `nami-linux` OrbStack VM check on a fresh clone of `patterns-p2d`.
  - [ ] Note where `server-seed` (engine plan 3b2) plugs in; push branch and prepare PR description for Claude whole-branch review.
