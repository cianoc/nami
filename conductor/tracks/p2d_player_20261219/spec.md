# Spec: P2d — Player: Timelines, Lanes, Swing, Loops & Cues

Approved by Cian on 2026-12-19. **Full tier** (written plan, fresh agent per task, per-task review after each task, and one whole-branch Claude review at the end). Branch `patterns-p2d` off `upstream/main` (`897d4dd`).

## 1. Spec Amendments (same PR)

Update `docs/superpowers/specs/2026-12-05-patterns-design.md`:
- Remove the P2a `:pitch-env` spec note.
- Add a dated amendment specifying:
  - **4-level swing combination rule:** Levels combine least-to-most specific: (4) timeline overall (`:default` if `:swing` holds a part plist, else the lane value) → (3) timeline part (from `with-swing :part` or player `:part`) → (2) player `:swing` (carried in query context) → (1) pattern `(with-swing ...)`. At each non-nil level: a rational `s` (`0 <= s < 1`) or `(:amount s [:every sub])` replaces amount (and `every` if given); `(:scale k [:every sub])` (`k >= 0`) multiplies amount by `k` (error if `>= 1`) and replaces `every` if given; `(:every sub)` replaces `every` only. Final `every` defaults to `1` beat when `amount > 0`. Each event is warped **exactly once** by running the query span backwards through `swing-unwarp` (never a widened window that is clipped, and no outer `with-swing` wrapper).
  - **`land-on :sam`:** Places a finite phrase so it lands on the first sam (bar beat 1) on the context's timeline: with `:align :end`, the first sam `>= start + phrase-length`; with `:align :last-onset`, the first sam `>= start + last-onset-offset`, where `start` is the swap point live and `0` offline. Drops phrase length so `:from-start :default` resolves to `nil`; an explicit `:from-start t` with `land-on :sam` signals `play-error` explaining the conflict.
  - **Live `:quant` (`:bar` default, `(beats n)`, `nil`), live `:cue` handler dispatch (ahead-of-time at window processing, scheduling by the cue's beat position; never offline), live tempo/loop re-anchoring, and derived-child snapshot error containment.**

## 2. Query Context, Exact Single-Warp Swing, `land-on :sam` & `cues-in :pass` (`nami-patterns`)

- Add read-only `:swing` (default `nil`), `:part` (default `nil`), and `:swap-beats` (default `0`) slots to `context` (`make-context`, `context-with`), with zero overhead when unused.
- **Single-warp 4-level swing:**
  - The outer warp runs the exact query span backwards through `swing-unwarp` and warps emitted events with `swing-warp` — never a widened window that is clipped.
  - `with-swing` resolves all 4 levels (using `context-swing`, `context-part`, and `context-timeline`) and marks the pattern as already warped.
  - The "already warped" marking survives `fast`, `slow`, `shift`, `rotate`, `rotate-each`, `zoom`, `linger`, `stack` (including mixed stacks where unwarped branches get exact `swing-unwarp` and warped branches do not), `pmap`, merges (`combine`, `merge-patterns`, `!>` etc.), `pflatmap`, and `join` (including patterns built dynamically during a query by `pflatmap` and `join` containing a `with-swing`).
  - Tests for every listed combinator proving no double-warping, plus `check-query-properties` on mixed stacks.
- **`land-on :sam`:**
  - `:align :end` → first sam `>= context-swap-beats + phrase-length`.
  - `:align :last-onset` → first sam `>= context-swap-beats + last-onset-offset`.
  - Signals `pattern-error` if no timeline is in context; `eduppu :unit :nadai` over `(land-on :sam ...)` reads the nadai at the resolved sam.
  - Retains a marker in `pattern-meta` so `play-pattern` detects explicit `:from-start t` and signals `play-error`.
- **`cues-in`:** accepts `:pass` (default `0`) and threads it into `snap-cues-in` for `:computed` cues.

## 3. Replace `:pitch-env` & Offline `render-pattern` (`nami-play`)

- Remove `:pitch-env` from `play-pattern`, `play-on`, `render-pattern`, `player`, `publish-player`, and `render-segments`.
- `event-notes (event transport &optional pitch-env-or-timeline &key (pass 0))`: accepts a `nami-scales:pitch-env`, a `timeline` / `timeline-snapshot` (resolving at `(event-whole-start event)` and `pass`), or `nil`. Unresolvable pitches still signal `bad-event` with `use-value` restart and rate-limited log key.
- Loop-aware timeline transport (`elapsed->seconds` / `seconds->elapsed` with origin offset): tempo maps, tempo ramps, and repeating tempo/meter maps inside loops.
- `render-pattern`: removes `:pitch-env`; adds `:timeline`, `:swing`, `:part`. Passing both `:timeline` and an explicit `:bpm` signals `play-error`. Omitting `:timeline` uses an implicit 4/4 timeline at `bpm` (default `120`). Splits `[0, beats)` across loop passes, resolves pitches at wrapped position and pass, computes exact WAV duration `(elapsed->seconds snap beats) + tail`, never runs cues, and preserves offline restarts (`use-value`, `skip-event`, `abort`).

## 4. Live Scheduler, Multi-Timeline Clock, `:quant`, Swing, Loops & Error Containment (`nami-play`)

- Scheduler manages a default timeline (preserving `pattern-tempo` / `(setf pattern-tempo)`, `late-count`, and stall skipping) plus any active user timelines anchored to the scheduler's engine-seconds origin.
- Live `:tempo` / `:loop` edits: future edits apply cleanly with no discontinuity; edits at or before the current horizon (including edits landing inside an already-scheduled window) re-anchor smoothly at `(horizon-beats, horizon-seconds)` with no jumps, duplicate notes, or dropped bars.
- `play-pattern` / `play-on`: accept `:timeline`, `:quant` (`:bar` default, `(beats n)` positive rational, or `nil`), `:swing`, `:part`; remove `:pitch-env`.
  - Trial queries one bar of the timeline from the swap point (handling loops).
  - Multiple players run concurrently on independent and derived timelines.
  - Live loops wrap elapsed beats into `[ls, le)` with incrementing `pass` (supporting `:repeat-each-pass` and per-pass variation).
  - Explicit `:from-start t` with a `land-on :sam` pattern signals `play-error` explaining the conflict.
  - Snapshot refresh errors (e.g., a parent `:meter` edit pushing a derived child's `(bar n beat)` entry past its bar) are contained per player: skip that player for the window, log rate-limited naming the child timeline and offending entry, and keep all other players going.

## 5. Live `:cue` Registry & Dispatch (`nami-play`)

- Thread-safe registry: `(register-cue-handler action fn)`, `(unregister-cue-handler action)`, `(cue-handler action)`.
- Each timeline's cues in `[from, to)` fire **once per window** (even with multiple players on that timeline, across loop passes, never on stalls, never offline), with the same `contained-error` containment and rate-limited logging as player queries. Unregistered actions log a rate-limited warning and continue.
- Handlers run when their window is processed (ahead of time) and receive `(cue timeline beats pass)`; they must schedule by `beats` (e.g., starting a player at that exact cue beat, or sending timestamped OSC). Support scheduling a player swap at an explicit beat so a cue starting a player starts it at the cue's position, not at window time. Document this clearly in the docstring and guide.

## 6. Constraints & Docs

- Engine files off limits; session seed keeps the P2b fallback (noting where `server-seed` from engine plan 3b2 plugs in).
- Agents never open a real audio device; Cian runs live/audio checks after Tasks 3, 4a, 4b, and 5 and reports results before the next task starts.
- Update `docs/guides/scales-and-pitch.md` (`:pitch-env` → `:timeline`), add a runnable guide section on playing with timelines, swing and cues, update all docstrings with runnable examples, and regenerate `docs/reference/*.md`.
