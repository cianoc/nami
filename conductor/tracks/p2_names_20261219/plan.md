# Plan: P2-names

## Phase 1: Specs, Renames & Removals
- [x] Task 1: Add 2026-12-19 spec amendment to `docs/superpowers/specs/2026-12-05-patterns-design.md` and update `docs/superpowers/specs/2026-12-15-p2b-decisions.md` (`f56c033`)
- [x] Task 2: Rename `pure` → `per-cycle`, `ply` → `ratchet`, `bind` → `pflatmap`, `iter` → `rotate-each`, and remove `fastcat` and `iter-back` across `lisp/patterns/` (core, `play`, tests, docstrings) and `docs/guides/`

## Phase 2: `rotate-each` & `linger`
- [x] Task 3: Add reusable split-invariance + whole-completeness property helper in `lisp/patterns/tests/helpers.lisp` and extend `rotate-each` for negative `n` and patterned `n` (TDD tests + docstring examples)
- [x] Task 4: Extend `linger` for patterned amount and `|n| > 1` (cycle-aware meter changes, phrase no-`:over` length `⌈|n|⌉·L`, phrase `:over` clipped final group, `|n| <= 1` unchanged, negative, property helper tests, docstring examples) — **per-task review after Task 4**

## Phase 3: `rotate` & `zoom`
- [x] Task 5: Implement `rotate` with `:over`, phrases, negative & patterned amounts, meter changes, property helper tests & docstring examples
- [x] Task 6: Implement `zoom` with `:over`, phrases (wrapping within `[0, L)`), cycle-aware unrestricted `s < e`, patterned `s`/`e`, meter changes, property helper tests & docstring examples — **per-task review after Task 6**

## Phase 4: Docs, Verification & PR Gate
- [~] Task 7: Regenerate `docs/reference/*.md`, run full macOS suites (`lisp/patterns/test.sh`, `lisp/patterns/test.sh engine`), run `nami-linux` VM check, push branch, and open PR with the Linux check's last lines
