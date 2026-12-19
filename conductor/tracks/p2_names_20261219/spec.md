# Spec: P2-names

Approved by Cian on 2026-12-19. Medium tier. Branch `patterns-p2-names` off `upstream/main`.

## 1. Spec Amendments (same PR)

- Add a dated amendment `(2026-12-19)` to `docs/superpowers/specs/2026-12-05-patterns-design.md` covering all renames, removals, `rotate-each`, `linger`, `rotate`, and `zoom`.
- Update `docs/superpowers/specs/2026-12-15-p2b-decisions.md` where it names `iter`, `iter-back`, and `ply` (and note `rotate` and `zoom` taking `:over`).

## 2. Renames & Removals

Old names are removed, not aliased. Every caller, docstring, guide, test, and generated reference doc is updated.

- `pure` → `per-cycle` (rename internal helper `per-cycle` in `transform.lisp` to `choose-per-cycle`)
- `ply` → `ratchet` (`slice` stays reserved for sample slicing)
- `bind` → `pflatmap`
- `iter` → `rotate-each`
- Remove `fastcat` (use `seq`)
- Remove `iter-back` (use `rotate-each` with negative `n`)

## 3. Changes

### `rotate-each (n p &key over)`
- `n` is a nonzero integer or a pattern of nonzero integers (`0` signals `pattern-error`).
- Negative `n` rotates backwards (replacing `iter-back`).
- Keeps `:over` and P2b phrase behaviour (phrase without `:over` yields length `|n|·L`; phrase with `:over` divides `L` and keeps length `L`; pattern `n` drops phrase length via `pflatmap :mode :inner`).

### `linger (fraction p &key over)`
- `fraction` is a nonzero rational or a pattern of nonzero rationals (`0` signals `bad-span`; float signals `time-not-rational`; pattern drops phrase length via `pflatmap :mode :inner`).
- For `|n| <= 1`, every case behaves identically to before (including `:over` dividing phrase length `L`).
- For `|n| > 1` with `m = ⌈|n|⌉`:
  - **Endless, no `:over`:** spans of `m` cycles; cycle-aware prefix/suffix (`⌊|n|⌋` whole cycles at their own lengths plus `(|n| - ⌊|n|⌋)` of the next/previous cycle) repeated to fill the `m`-cycle span.
  - **Endless, `:over`:** spans of `m · over` beats repeating the first/last `|n| · over` beats.
  - **Phrase of length `L`, no `:over`:** phrase of length `m · L` playing the first `n` phrase-lengths wrapping within `[0, L)` repeated to fill `[0, m · L)` (negative `n` takes from the end in the same way).
  - **Phrase of length `L`, `:over`:** groups `m` `:over`-beat spans in place keeping length `L`; a short final group is clipped to `L`, so `:over` does not have to divide `L` (must still be a positive rational).

## 4. New Functions

### `rotate (amount p &key over)`
- Shifts every cycle by `amount`, a fraction of a cycle (rational or pattern of rationals; negative allowed; float signals `time-not-rational`), in the same direction as `rotate-each`.
- Follows bar lengths when meter changes.
- Supports `:over` and phrases (wraps within `[0, L)` or each `:over` span keeping length `L`; pattern `amount` drops length via `pflatmap :mode :inner`).

### `zoom (s e p &key over)`
- Tidal's meaning: plays `[s, e)` of each cycle stretched to fill the cycle.
- `s` and `e` are rationals or patterns of rationals with `s < e`; only `s >= e` signals `bad-span` (floats signal `time-not-rational`).
- On endless patterns without `:over`, `[s, e)` may reach into neighbouring cycles, measured cycle-aware at their own lengths (like `linger`).
- On endless patterns with `:over`, `[s, e)` is measured in `over`-beat units relative to each `over`-beat span.
- On a phrase of length `L` without `:over`, read positions wrap within `[0, L)` and length stays `L`.
- On a phrase of length `L` with `:over` (divisor of `L`), each `over`-beat span zooms in place with read positions wrapping within that span, keeping length `L`.
- Patterned `s` or `e` drops phrase length via `pflatmap :mode :inner`.

## 5. Testing, Docs & Verification

- Every new, changed, or renamed exported symbol has a docstring with runnable examples.
- Shared reusable property test helper in `lisp/patterns/tests/helpers.lisp` checks:
  1. Split-invariance (whole query equals defragmented split queries, plus zero-width query consistency).
  2. Whole-completeness (after defragmenting, every event whose whole lies inside `[a, b)` has `part = whole`).
- Run the shared helper for `rotate`, `rotate-each`, `linger`, and `zoom` (endless and phrase, with and without `:over`, across a meter change).
- Per-task review after Task 4 (`linger`) and Task 6 (`zoom`).
- Regenerate `docs/reference/*.md`, pass `lisp/patterns/test.sh` (and `engine`), pass `nami-linux` VM check, and open PR with the Linux check's last lines.
