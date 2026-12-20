# Spec: P2c — Alignment, Bracket Modifiers & Timeline Internals

Approved by Cian on 2026-12-19. **Medium tier**, with per-task reviews on Tasks 5 (timeline internals), 6 (query optimisation), and 7 (`rotate`/`zoom` cross-bar fix). Branch `patterns-p2c` off `upstream/main` (`a091def`).

*(Split from the original P2c scope: player integration with timelines, lanes, swing and cues moves to **P2d**, Full tier, after P2c merges.)*

## 1. Spec & Roadmap Amendments (same PR)

- `docs/superpowers/specs/2026-12-05-patterns-design.md`:
  - Add dated amendment (`2026-12-19`) for alignment operators (`land-on`, `eduppu`, `tihai`, `korvai`), noting `:sam` on `land-on` is deferred to P2d.
  - Update the Timelines section: lane entries and loops are stored as written (bar or beat) so later `:meter` changes keep `(bar n)` positions; derived timelines merge local `:meter`/`:tempo` entries over the parent's map at snapshot time.
- `docs/superpowers/specs/2026-12-11-nami-syntax-design.md`:
  - Add dated amendment (`2026-12-19`) specifying the full bracket-modifier rules inside `{ }` and `#{ }`.
- `docs/roadmap-patterns.md`:
  - Split the P2c row into **P2c** (alignment, bracket modifiers, timeline internals & carry-overs) and **P2d** (player extended to timelines, lanes, swing & cues, live and offline).

## 2. Alignment Operators (`nami-patterns`)

### `land-on (target phrase &key (align :end))`
- Places a finite `phrase` (must have a `phrase-length`, else `pattern-error`) so it lands on `target`, which is either a `(bar n [beat])` (`bar-pos`) or `(beats b)` (exact rational).
- `bar-pos` targets resolve at query time against the query context's timeline (signalling `timeline-error` / `pattern-error` if no timeline is present). `:sam` is deferred to P2d (needs the player's swap point).
- `:align`:
  - `:end` (default): phrase end (`phrase-length`) lands on `target` (phrase starts at `target - L`).
  - `:last-onset`: the onset (`event-whole-start`) of the phrase's last event lands on `target` (signals `pattern-error` if the phrase has no discrete events in `[0, L)`).
- Drops phrase length on the returned pattern (it is now placed at an absolute position, so `play-pattern :from-start :default` will not shift it away).

### `eduppu (offset pattern &key (unit :beats))`
- Shifts `pattern` relative to sam by `offset` (exact rational; positive = *anagata* / after sam, negative = *atita* / before sam; float signals `time-not-rational`).
- `:unit`:
  - `:beats` (default): `offset` is in beats.
  - `:nadai`: `offset` is in nadai subdivisions, using the nadai in force at the sam being offset from (resolved from the context's timeline; docstring states this explicitly).

### `tihai (pala &key gap (repeats 3) total-length target (align :last-onset))`
- Repeats finite phrase `pala` (length `L`) `repeats` times (positive integer, default 3) with silence gap `gap` (non-negative rational, default `0` when neither `:gap` nor `:total-length` is given) between repetitions.
- If `:total-length` is given without `:gap`, solves `gap = (total-length - repeats*L) / (repeats - 1)` (signals `bad-span` if negative, or `pattern-error` if `repeats < 2`).
- Giving both `:gap` and `:total-length` is a `pattern-error` unless `repeats*L + (repeats - 1)*gap = total-length`.
- Without `:target`, returns a finite phrase of length `repeats*L + (repeats - 1)*gap`.
- With `:target`, lands the result using `land-on` with `:align` (defaulting to `:last-onset`).

### `korvai (purvanga uttaranga &key target (align :last-onset))`
- Concatenates finite phrases `purvanga` and `uttaranga` with `then`.
- Without `:target`, returns the combined phrase; with `:target`, lands it via `land-on` using `:align` (default `:last-onset`).

## 3. Bracket Modifiers (`nami-syntax`)

Inside `{ }` and `#{ }`, modifiers attach with **no whitespace** to atoms (keywords, symbols, numbers, `_`) and compound forms (`{...}`, `#{...}`, `[...]`, `(...)`, `#f(...)`):

| Modifier | Expansion | Notes |
|---|---|---|
| `*r` | `(nami-patterns:fast r elem)` | `r` is a positive rational |
| `/r` | `(nami-patterns:slow r elem)` | `r` is a positive rational; `1/2` stays a rational literal (`/` only modifies non-integer LHS) |
| `?` / `?p` | `(nami-patterns:degrade-by p elem)` | bare `?` defaults `p` to `1/2`; `p` is a rational in `[0, 1]` |
| `(k n)` / `(k n r)` | `(nami-patterns:combine (lambda (a b) (declare (ignore a)) b) (nami-patterns:euclid k n :rotate r) elem :structure :left)` | only when `(` follows with **no whitespace**; no comma; `r` defaults to `0` |
| `!n` | repeats `elem` `n` times in the enclosing `{ }` / `#{ }` | `n` is a positive integer |
| `@w` | weight `w` in `(nami-patterns:timecat w1 e1 ...)` | `w` is a positive rational; unweighted siblings default to `1`; `@w` inside `#{ }` signals `reader-error` |

- **Lisp token safety:** `*foo*` (earmuffs) and `set!` are unaffected because `*`, `/`, `@` require a positive rational immediately after and `!` requires a positive integer immediately after.
- **Chaining:** Pattern modifiers (`*`, `/`, `?`, `(k n [r])`) wrap **left-to-right** (e.g., `:bd*2?` → `(degrade-by 1/2 (fast 2 :bd))`), then `!n` repeats the resulting element, and `@w` weights it in `{ }`.
- **`*read-suppress*`:** Skips cleanly without looking up `nami-patterns` symbols or signalling errors.

## 4. Timeline Internals & Query Optimisation

### Stored-as-written entries & derived `:meter`/`:tempo` merge
- Store non-`:meter` lane entries and loop bounds as written (`bar-pos` or rational beats) rather than resolving `(bar n)` to beats at `timeline-set` / `set-loop` time, so a later `:meter` change automatically moves `(bar n)` entries and loops to their new bar positions.
- When `timeline-snapshot` is taken for a derived timeline, merge the child's local `:meter` and `:tempo` entries over the parent's entries (scaled by ratio) and pre-build `meter-segments` and `tempo-segments` once on the snapshot. Later parent `:meter`/`:tempo` changes reach the child automatically, and `effective-meter-segments` no longer conses per query.
- Resolve a derived timeline's as-written entries against its merged meter and tempo map (the parent's, with the child's local changes over it), and test that case. Where a P2b test asserted the old behaviour (positions moving after a meter change), update it to assert the new rule and note it in the commit message (do not delete it).

### Query path optimisation & P2b review follow-ups
- Fix `sample-pattern-at` (`lanes.lisp`) to reuse the active snapshot cleanly without taking a new snapshot per subquery or over-allocating contexts.
- Ensure `timeline-snapshot` / query-time snapshot lookup uses the timeline handle's stored ID without unnecessary locking.
- Fix `evict-stale-timeline-runs` (`generators.lisp`) so concurrent snapshots/versions of the same timeline do not thrash each other's cached runs.
- Optimise `bar-index->beats`, `snap-beats->bar-info`, `map-cycles` (`:cycle :bar`), and `lane-at` / `eval-lane-entries`, aiming for `measure-timeline <= 1800` bytes/event.
- **Behaviour neutrality:** Compare query results against `upstream/main` across a broad set of cases (endless patterns, phrases, `:over`, meter and tempo changes, loops, swing) and report the number of cases compared.
- **Benchmark gate:** Report the measured `measure-timeline` bytes/event to Cian before updating the assertion in `lisp/patterns/tests/bench-tests.lisp`.

## 5. Carry-overs from PR #18 & #19 + Light Odds and Ends

- **Cross-bar pieces under `rotate` / `zoom`:** Compute every piece's `whole` through the same cycle-coordinate map so all pieces of a cross-bar source event agree on `whole` and only the first piece has `event-onset-p` true. Cover with `check-query-properties`.
- **Swing property tests:** Run `check-query-properties` (split-invariance + whole-completeness) on `swing-by` and `with-swing`, including a swing setting with no `:every`.
- **Integer `rotate` across meter change:** Add a test for `(rotate 1 p)` (and negative integer) across a meter change.
- **Light cleanups:**
  - Rename internal `swap-beat` symbols/slots/accessors in `lisp/patterns/play/players.lisp` and `lisp/patterns/play/scheduler.lisp` to `swap-beats` (per the beat/beats rule).
  - Change `"that beat"` to `"that point"` at `lisp/patterns/play/measure/measure.lisp:228`.

## 6. Verification & Gate

- Every new or changed exported symbol has a docstring with runnable examples; regenerate `docs/reference/*.md` with `lisp/patterns/test.sh docs`.
- Update `docs/guides/timelines.md` (and syntax docs) with runnable examples.
- Full macOS pass (`lisp/patterns/test.sh`, `lisp/patterns/test.sh engine`, `lisp/patterns/test.sh bench`).
- Full `nami-linux` OrbStack VM check on a fresh clone of `patterns-p2c`.
- Claude whole-branch review before Cian merges.
