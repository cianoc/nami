# Plan: P2b-fixes

## Phase 1: Important fixes
- [x] Task 1: `swing-by` (constant amount) and `with-swing` whole warping across meter/swing changes (`a22a81b`)
- [x] Task 2: Derived timeline `timeline-set` `:meter`/`:tempo` inheritance & `convert-position` (`0e3d2a0`)

## Phase 2: Minor fixes & tidy-ups
- [x] Task 3: Minor #3–#6 (`with-timeline` explicit outer cycle, straight swing gaps, `:pattern` lane seed/salt, `resolve-pitch-at` `timeline-error`) (`8695064`)
- [x] Task 4: Tidy-ups #7–#13 (`snapshot-with-lanes`, lock-free timeline `id`, `eql`, exported `mode-root-note`, `with-cycle` arg order + spec amendment, `workflow.md` variable, single `tools/sbcl-version`, regenerate reference docs) (`aaa3499`)

## Phase 3: Verification & PR Gate
- [x] Task 5: Full macOS suite (`test.sh`, `test.sh docs`, `test.sh bench`, `test.sh engine`), `nami-linux` VM check, push & open PR
- [x] Task 6: Rename 0-based `beat` symbols to `beats` (`bar->beats`, `beats->seconds`, `seconds->beats`) and update spec/docs/docstrings
