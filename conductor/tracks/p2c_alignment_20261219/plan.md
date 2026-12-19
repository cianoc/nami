# Plan: P2c — Alignment, Bracket Modifiers & Timeline Internals

**Tier:** Medium (per-task reviews after Tasks 5, 6, and 7). **Branch:** `patterns-p2c` off `upstream/main`.

## Phase 1: Specs & Roadmap
- [x] Task 1: Add 2026-12-19 spec amendments to `docs/superpowers/specs/2026-12-05-patterns-design.md` (alignment operators, stored-as-written lane/loop entries, derived `:meter`/`:tempo` snapshot merge) and `docs/superpowers/specs/2026-12-11-nami-syntax-design.md` (bracket modifiers), and update `docs/roadmap-patterns.md` for the P2c/P2d split (`126be60`)

## Phase 2: Alignment Operators
- [x] Task 2: Implement `land-on` (fixed `(bar n [beat])` and `(beats b)` targets, `:align :end | :last-onset`, drops phrase length) and `eduppu` (`:unit :beats | :nadai` using nadai at the sam being offset from) with TDD tests and runnable docstring examples (`0d1eac2`)
- [x] Task 3: Implement `tihai` (`:gap`, `:repeats`, `:total-length` with agreement check, `:target`, default `:align :last-onset`) and `korvai` (`purvanga`, `uttaranga`, `:target`, `:align`) with TDD tests and runnable docstring examples (`b7512d6`)

## Phase 3: Bracket Modifiers
- [x] Task 4: Implement bracket modifiers inside `{ }` and `#{ }` in `lisp/patterns/syntax/syntax.lisp` (`*`, `/`, `?`/`?p`, `(k n [r])` without whitespace, `!n`, `@w` with `reader-error` in `#{ }`, rational `1/2` and `*foo*`/`set!` preservation, left-to-right chaining, `*read-suppress*` safety) with TDD tests and updated readtable docstring examples (`76a2002`)

## Phase 4: Timeline Internals & Query Optimisation
- [x] Task 5: Store timeline lane entries and loop bounds as written (`bar-pos` or beats) so later `:meter` changes keep `(bar n)` positions, merge derived timeline `:meter`/`:tempo` entries over the parent's map when taking a `timeline-snapshot`, resolve a derived timeline's as-written entries against its merged meter/tempo map (with tests), and update any P2b test asserting the old behaviour to assert the new rule (noting it in the commit message) — **per-task review after Task 5** (`ec2920e`)
- [x] Task 6: Optimise the timeline query path (`bar-index->beats`, `snap-beats->bar-info`, `map-cycles` under `:cycle :bar`, `lane-at`, `sample-pattern-at`, `evict-stale-timeline-runs`) aiming for `<= 1800` bytes/event on `measure-timeline`; verify behaviour-neutrality by comparing query results against `upstream/main` across a broad set of cases (endless patterns, phrases, `:over`, meter/tempo changes, loops, swing) and report the case count and measured bytes/event to Cian before updating any benchmark assertion — **per-task review after Task 6** (`3d4aa36`)

## Phase 5: Carry-overs, Cleanups & Verification
- [x] Task 7: Fix cross-bar `rotate`/`zoom` wholes via cycle-coordinate mapping so all pieces agree and only the first is an onset (covered by `check-query-properties`), run `check-query-properties` on `swing-by` and `with-swing` (including no `:every`), add integer `rotate` across meter change tests, rename internal `swap-beat` to `swap-beats` in `players.lisp`/`scheduler.lisp`, and change `"that beat"` to `"that point"` at `measure.lisp:228` — **per-task review after Task 7** (`c1d7508`)
- [x] Task 8: Update `docs/guides/timelines.md`, regenerate `docs/reference/*.md`, run full macOS suites (`lisp/patterns/test.sh`, `lisp/patterns/test.sh engine`, `lisp/patterns/test.sh bench`), run `nami-linux` VM check on a fresh clone, push branch, and open PR with the Linux check's last lines
