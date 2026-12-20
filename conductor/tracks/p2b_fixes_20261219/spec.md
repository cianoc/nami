# Spec: P2b-fixes

Follow-up fixes and tidy-ups from Claude's whole-branch review of P2b (#15).

## Scope
- **Important 1:** Constant-amount `swing-by` and `with-swing` warp each end of an event's whole in the cycle/subdivision that end falls in (so held notes across meter or swing changes keep a single consistent whole and never run past the barline).
- **Important 2:** `timeline-set` of `:meter` or `:tempo` on a derived timeline builds the base lane from the parent's full map scaled by `ratio` before applying the local change; `convert-position` respects local `:tempo` overrides.
- **Minor 3–6:**
  - `with-timeline` preserves an explicit numeric outer cycle (e.g. `with-cycle 4 ...`).
  - Gaps in a patterned `swing-by` amount default to `0` (straight), not silence.
  - `:pattern` lanes inherit the caller's `:seed` and `:salt`.
  - `resolve-pitch-at` with missing `:harmony`/`:mode`/`:scale` signals `timeline-error` naming timeline, lane, bar, and beat.
- **Tidy-ups 7–13:**
  - Use `snapshot-with-lanes` everywhere instead of the 10-argument constructor.
  - Store immutable `id` on `timeline` handle; read without locking.
  - Use `eql` in `convert-position`.
  - Export `mode-root-note` from `nami-scales` and use it in `key-signature-at`.
  - Put pattern argument last in `with-cycle` (`(with-cycle (beats n) p)`), with approved `2026-12-19` amendment in `docs/superpowers/specs/2026-12-05-patterns-design.md`.
  - Replace hardcoded repo path in `conductor/workflow.md` with a variable.
  - Remove duplicate `lisp/patterns/sbcl-version` and read `tools/sbcl-version`.
