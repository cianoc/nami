# Track Specification: P2b — Timelines

**Track ID:** `p2b_timelines_20261215`
**Branch:** `patterns-p2b-timelines`
**Process Tier:** Medium (per `AGENTS.md`)
**Authoritative Sources:**
- `docs/superpowers/specs/2026-12-05-patterns-design.md`
- `docs/superpowers/specs/2026-12-15-p2b-decisions.md`
- `docs/roadmap-patterns.md` (P2b row)
- `docs/spec.md` (Swing wording)

## Overview

Implement P2b (timelines) across `nami-patterns` (no engine dependency) and the
session-seed / player-`:salt` additions in `nami-play`:

1. **P2b core amendments** from `2026-12-15-p2b-decisions.md`:
   - Approved Swing wording in `docs/spec.md` and `docs/superpowers/specs/2026-12-05-patterns-design.md`.
   - Exact time-warping swing (`swing-warp`, `swing-unwarp`) and updated `swing-by`.
   - `:over` on `rev`, `linger`, `iter`, `iter-back`, `chunk`, `palindrome` (for
     both endless patterns and phrases), plus 0-based cycle numbering in docstrings.
   - Player `:salt` in `context` and random hashing; `session-seed` and
     `new-session-seed` in `nami-play` (falling back to 0 until engine plan 3b2).
2. **Meters, additive groupings, talas and nadai:**
   - General meters `n/d` with additive groupings, beat-unit support, named
     talas (full 35 Suladi Sapta Talas + Chapu talas) with angas, 1-based
     beat-in-bar and anga queries, default metric weights, and nadai (gati).
3. **Timelines, lanes, derived timelines and loops:**
   - Timelines as named lanes with held, ramped (linear, exponential, named
     curves), computed (pure function, non-function result), and patterned entries.
   - Built-in lanes (`:meter`, `:tempo`, `:swing`, `:nadai`, `:harmony`,
     `:scale`, `:mode`, `:loop`), user lanes (`timeline-set`, `lane-at`, `(lane name)`),
     and suggested standard lanes (`:section`, `:intensity`, `:metric-weight`,
     `:groove`, `:density`, `:transpose`, `:register`, `:cue`, `:key-signature`).
   - Exact bar/beat conversions (1-based bars and 1-based beats-in-bar), tempo
     map integration (`beat->seconds` / `seconds->beat`, unified as generic
     functions across `timeline` and `nami-play:transport`), derived timelines
     with lane inheritance and speed ratios, cross-timeline position conversion.
   - Loops (`[bar a, bar b)`, default `n`-bar loop = bars 1..n), `elapsed->position`
     (elapsed beats vs wrapping position and pass count), and `position->next-elapsed`.
     (`locate` / `timeline-position` belong to player P2c / engine transport plan 5.)
   - 4-level swing resolution (pattern → player → timeline part → timeline
     overall, with `(:scale f)` and per-entry subdivision).
   - Timeline-based pitch resolution (`pitch-env-at`, `resolve-pitch-at`) with
     no hidden musical defaults.
4. **Context & pattern integration:**
   - `context-timeline`, cycle choice (`:bar`, fixed `(beats n)`, `:free`),
     variable-length bar cycles in `map-cycles`/`cat`/`unfold`/signals,
     `with-timeline`, and `(lane name &key default)`. Queries capture an immutable
     `timeline-snapshot` so a query never sees mid-query mutations.

## Process & Review Gates

- **Task 3b (before Phase 2):** Present the proposed timeline API (names,
  signatures, and semantics for meters, talas, timelines, lanes, loops, `ctx`,
  `with-swing`, `derive-timeline`, and how `seq`/`cat`/`steps` divide a bar
  whose length changes, e.g. 4/4 then 7/8) together with the design-doc wording
  for Cian's approval before starting Task 4.
- **Per-task reviews in Phases 2 and 3:** Review each task with a fresh context
  (subagent/orchestrator) before moving on to the next task.
- **End-of-branch review:** One Claude whole-branch review before merging.

## Approved Design-Doc Additions (for `2026-12-05-patterns-design.md`)

1. **Numbering of cycles, bars and beats-in-bar** (under *Beats, bars and cycles* and *Timelines → Queries*):
   > Cycles are numbered from 0, as in Tidal (`cycle-number`, `every-n`, `whenmod`, `when-cycle`, `chunk`, `iter`). Bars and beats within a bar are numbered from 1, matching DAWs and notation: `(bar 5 1)` is the downbeat of bar 5, `(bar 5 3/2)` is "the and of 1", and sam is beat 1 of a tala. Absolute beat positions start at 0, so `(bar 1 1)` is beat 0. When a pattern's cycle is the bar, cycle `c` is bar `c + 1` (following meter changes, so each cycle takes its bar's length); with a fixed cycle length (`:cycle (beats n)`), cycles count fixed `n`-beat spans from beat 0 independently of bar boundaries.

2. **Swing amounts and examples** (under *Timelines → Swing*):
   > Replace `:swing 0.6` and `'(:drums 0.6 :bass 0.3)` with `:swing 1/3` and `'(:drums 1/3 :bass 1/6)` and note: "In `nami-patterns`, swing amounts are exact rationals $0 \le s < 1$, so warped beat positions remain exact rationals."

3. **Session seed and player `:salt`** (under *Live use*):
   > `play-pattern` and `render-pattern` default `:seed` to the session seed — the engine's global seed when a server is booted, and `0` otherwise (an explicit `:seed` still wins) — and accept an integer `:salt` (default `0`) carried in the query context and mixed independently into every random function's own salt. Players sharing a seed share random choices unless separated by a different `:seed` or `:salt`; player names never affect randomness. `(new-session-seed)` draws a fresh 64-bit random seed from `(make-random-state t)`, sets it for both the engine (when booted) and patterns, logs `session seed: N`, and returns `N`. *(Spec note, P2b: `server-seed` and `set-random-seed` arrive with engine plan 3b2; until then `nami-play` falls back to `0` and its own `*session-seed*`.)*

4. **Interim `:pitch-env` spec note** (under *Pitch and scales*):
   > Change `P2b replaces it with the timeline.` to `P2b adds timeline-based pitch resolution (pitch-env-at); P2c extends the player to timelines and replaces :pitch-env.`

## Engine Track Request (for engine plan 3b2)

Client track will not edit any engine files. For session seed integration once 3b2 lands, `nami-play` needs the engine client (`lisp/src/`, package `nami`) to export:
1. `(server-seed &optional (server *server*)) → (unsigned-byte 64)` — returns the current global random seed of `server` (from `(boot :seed n)`, default `0`, updated by `set-random-seed`).
2. `(set-random-seed n &key (server *server*)) → n` — sets the global random seed on `server` (u64) and updates what `server-seed` returns.

Until 3b2 lands, `nami-play` checks at runtime whether `nami:server-seed` / `nami:set-random-seed` are fbound when `engine:*server*` is booted, and falls back to its own `*session-seed*` (default `0`).

## Functional Requirements

### FR1: Swing Warp & Unit
- `swing-warp` and `swing-unwarp` implement exact rational piecewise-linear time
  warping within each subdivision `sub`: `[0, sub/2)` maps to `[0, (1+s)/2 * sub)`
  and `[sub/2, sub)` maps to `[(1+s)/2 * sub, sub)` for exact rational `0 <= s < 1`.
- Both start and end of every event's whole and part pass through the warp (no
  gaps after onbeats, no overlaps after offbeats).
- `swing-by` uses this warp and unit, supports patterned `amount` (sampled per
  subdivision), preserves split consistency on partial-subdivision queries, and
  documents the unit difference from Tidal's `swingBy`.

### FR2: `:over` on Cycle-Dividing Functions & 0-Based Cycle Docs
- `rev`, `linger`, `iter`, `iter-back`, `chunk`, and `palindrome` accept `:over n`
  (positive rational beats; float → `time-not-rational`, `<= 0` → `bad-span`).
- On endless patterns, `:over n` operates on `n`-beat spans from beat 0.
- On phrases of length `L`:
  - With `:over n`, `L` must be a whole multiple of `n` (else `pattern-error`);
    splits the phrase in place and keeps length `L`.
  - Without `:over`, `rev` and `linger` transform `[0, L)` keeping length `L`;
    `iter`, `iter-back`, `chunk` and `palindrome` play once per step yielding a
    phrase of length `n * L` (`2 * L` for `palindrome`), with `iter`/`iter-back`
    rotations wrapping within `[0, L)`.
- Every exported symbol that counts cycles states in its docstring that cycles
  are numbered from 0.

### FR3: Session Seed & Player `:salt`
- `context` gains integer slot `salt` (default 0, reader `context-salt`).
- All random sources (`rand`, `irand`, `choose`, `perlin`, `degrade-by`,
  `undegrade-by`, `sometimes-by` family, `some-cycles-by`, `unfold`/`walk`/`markov`)
  mix nonzero `context-salt` via an independent `hash-step`, leaving `salt = 0`
  bit-identical to existing outputs and ensuring `(player-salt 1, fn-salt 0)`
  differs from `(player-salt 0, fn-salt 1)`.
- `nami-play` exports `session-seed` and `new-session-seed`:
  - `session-seed` reads `nami:server-seed` when booted and fbound (3b2), else
    `*session-seed*` (default 0).
  - `new-session-seed` picks a fresh u64 seed via `(make-random-state t)`, sets
    `*session-seed*` and (when booted & fbound) calls `nami:set-random-seed`,
    logs `session seed: N`, and returns `N`.
  - `play-pattern` and `render-pattern` default `:seed` to `(session-seed)` and
    accept integer `:salt` (default 0).

### FR4: Meters, Additive Groupings, Talas & Nadai
- `meter` struct with numerator, denominator, additive grouping, optional anga
  kinds and name; bar length `n * ((1/d) / beat-unit)` (`n * 4/d` for default
  quarter-note beat).
- Full 35 Suladi Sapta Talas `(tala family jati)` plus named shortcuts (`:adi`,
  `:rupaka`, `:misra-chapu`, `:khanda-chapu`, `:tisra-chapu`, `:sankeerna-chapu`).
- `meter-anga-at` returns 1-based anga index, 1-based beat-in-anga, and anga kind.
- `nadai-subdivision` maps `:tisra` (3), `:chatusra` (4), `:khanda` (5),
  `:misra` (7), `:sankeerna` (9), or positive integer.
- `meter-metric-weight` derives default strong/medium/weak weights from grouping.

### FR5: Timelines, Bar Positions, Meter Map & Tempo Map
- `(bar n &optional (beat 1))` with 1-based `n >= 1` and 1-based rational
  `beat >= 1`; docstring includes `(bar 5 1)` and `(bar 5 3/2)` ("the and of 1").
- `(beats n)` validates and returns exact rational `n`.
- Fresh timeline defaults: 4/4 meter, 120 bpm tempo, quarter-note beat unit, no
  swing, no loop; no default harmony or scale.
- Meter changes take effect only on bar boundaries (mid-bar signals `pattern-error`).
- Queries: `bar->beat`, `bar-at`, `beat-in-bar` (1-based), `bar-fraction`
  (`[0, 1)`), `meter-at`, `tempo-at`, `anga-at`, `beat->seconds`, `seconds->beat`.
- `beat->seconds` and `seconds->beat` are generic functions in `nami-patterns`,
  with `nami-play` providing methods on `transport` and re-exporting them.
- Exact rational `beat->seconds`/`seconds->beat` for piecewise-constant tempos;
  `double-float` analytical integrals across linear/exponential ramps and
  quadrature+bisection across other named curves.

### FR6: Lanes & Derived Timelines
- `timeline-set`, `timeline-remove`, `timeline-clear`, `lane-at` supporting four
  entry kinds: `:held` (default), `:ramp` (numeric; `:linear`, `:exp`, `:sine`,
  `:smoothstep`, or numeric curve), `:computed` (pure function `(tl beat pass)`
  whose result is checked via `check-value`), and `:pattern` (queried at beat).
- Immutable copy-on-write state snapshot inside `timeline` with monotonic
  `version` counter for thread-safe lock-free reads and generator cache safety.
- Derived timelines (`make-timeline :parent ... :ratio ...` / `derive-timeline`)
  inherit parent lanes unless overridden and scale time by exact rational ratio.
- `convert-position` maps a position on one timeline to the exact corresponding
  beat on another.
- Missing `:harmony` or `:scale` (or unset user lane without `:default`) signals
  `timeline-error` (subclass of `pattern-error`) naming timeline, lane, bar and beat.

### FR7: Loops, `locate`, Swing Hierarchy, Standard Lanes & Pitch Resolution
- **7a (Loops, `locate`, 4-level swing resolution):**
  - `set-loop` (`[bar a, bar b)`, `(set-loop tl n)` → bars 1..n, `nil` clears),
    `timeline-loop`, `locate`, `timeline-position`, `elapsed->position`,
    `position->next-elapsed`.
  - 4-level swing resolution (`resolve-swing`, `swing-at`, `with-swing`):
    pattern → player → timeline part → timeline overall, with `(:scale factor)`
    and per-entry `:every` subdivision. `resolve-swing` implements all 4 levels
    (including `:player-swing`), while wiring `:swing` (and `:timeline`) into
    `play-pattern` / `render-pattern` arrives in **P2c**.
- **7b (Standard lanes & timeline pitch resolution):**
  - Standard lane helpers: `section-at`, `intensity-at`, `metric-weight-at`
    (defaults from meter grouping, overridable), `groove` (`make-groove`,
    `groove-at`, `apply-groove`), `density-at`, `transpose-at`, `register-at`,
    `cue` (`make-cue`, `cue-at`, `cues-in` — pure data only, never executes
    actions), `key-signature-at` (explicit or derived from diatonic `:scale`,
    else `nil`).
  - `pitch-env-at` and `resolve-pitch-at` resolving symbolic pitches against the
    timeline's `:scale`, `:harmony`, and `:transpose` at a position.

### FR8: Context & Pattern Integration
- `context` gains `timeline` slot (default `nil`, reader `context-timeline`).
- `context-cycle` accepts `:bar` (default when `:timeline` is supplied), positive
  rational / `(beats n)` (default `4` when no timeline), or `:free`.
- `cycle-of`, `cycle-start`, `cycle-end`, `map-cycles` follow the timeline's
  meter map when `cycle` is `:bar` (cycle `c` = bar `c + 1`).
- `cat` scales child cycle `m` into target bar `n` when bar lengths differ.
- `unfold` keys cached runs on `(seed, salt, cycle, loop, timeline, version)`,
  staying deterministic on both sides when a timeline snapshot is replaced
  partway through.
- `with-timeline` binds a timeline in context; `(ctx lane &key default)` returns
  a continuous pattern reading `lane` from the context's timeline.
- Benchmark: add a bytes-per-event benchmark case with a timeline (a meter
  change and a few lanes) in `lisp/patterns/bench/bench.lisp`, report the
  measured number, and propose a limit to Cian before adding any assertion.

## Non-Functional Requirements & Constraints
- **No engine files edited:** `engine/`, `client/`, `harness/`, `lisp/src/`,
  `lisp/measure/`, `lisp/tests/`, `lisp/nami-engine.asd`, `Makefile`, `tools/`.
- **Exact rational time** end to end for all beat positions and spans.
- **No hidden musical defaults** (no silent C major or default octave).
- **Events remain plain data** (never contain functions).
- **Garbage benchmark** (`test.sh bench`): ≤ 1300 bytes/event (1/8-beat window),
  ≤ 950 bytes/event (1-beat window), ≤ 32 bytes/pitch; timeline benchmark number
  reported and limit proposed for approval.
- **Documentation:** every exported symbol has a docstring with runnable
  `Examples:`; `docs/reference/{nami-patterns,nami-play}.md` regenerated and
  fresh; `docs/guides/timelines.md` with runnable examples tested in CI.
- **Platform verification:** macOS, Linux check, CI green, one Claude
  whole-branch review before merge.

## Out of Scope (Deferred to P2c / P5)
- Alignment operators (`land-on`, eduppu offsets, tihai/korvai) → **P2c**.
- Bracket modifiers inside `{ }` / `#{ }` → **P2c**.
- Extending `nami-play`'s live/offline player to timelines, lanes, `:swing`, and
  live cue execution (replacing `:pitch-env` with `:timeline`) → **P2c**.
- Engine clock/loop-region integration and sample-accurate beat scheduling → **P5**.
- `within :over` → deferred until first needed (per decisions file).

## Acceptance Criteria
1. All Parachute suites (`nami-scales`, `nami-patterns`, `nami-patterns/doc-tests`,
   `nami-play`, `nami-syntax`) and `test.sh engine` pass on macOS and Linux.
2. `test.sh docs` leaves zero git diff in `docs/reference/`.
3. `test.sh bench` meets the agreed allocation limits.
4. Every decision in `2026-12-15-p2b-decisions.md` and every item in P2b's
   `roadmap-patterns.md` row has targeted unit tests and runnable doc examples.
