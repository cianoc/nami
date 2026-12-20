# Ugen helper ideas

What's left of Gemini's ugen-helpers draft (December 2026). Each open line gives the idea, then its prerequisite: the missing feature and the plan that provides it. **Tolerance** names any assertion on a measured number the helper's tests would need; Cian approves each one before it's added (AGENTS.md, Tests).

When a plan provides a prerequisite listed here, that plan's last task adds the helper to the workshop, with tests, and updates this file (AGENTS.md, The ugens workshop).

## Open

- `householder-mix` at any width N: needs the width of a multichannel (`:expand nil`) input inside a ugen body (`length` takes only arrays today). No plan provides it yet; plan 3b2's small vectors and matrices may. Tolerance: none (exact on dyadic values, like the fixed widths).
- `adaa-1`, swept aliasing check: needs plan 3b2's `alias-energy` over a sweep. Tolerance: aliasing reduction against tanh across the sweep.
- Contract tests for the matrix ugens (`hadamard-4`, `-8`, `householder-4`, `-8`): need the test wrapper to give an `:expand nil` input its full width; queued for plan 3b2. Tolerance: none (the contract tests' own).

## Done

- In `helpers.lisp`: `clamp`, `freq-clamp`, `tau->coeff`, `hz->pole`, `t60->coeff` (ugens); `measure-null-test`; `reference-mismatch`, which covers `assert-matches-reference` until plan 3b2's contract tests check `:reference`.
- In `family.lisp`: `define-ugen-family`, one `defugen` per mode.
- In `building-blocks.lisp`: `polyblep`, `polyblamp`, `hermite4`, `lagrange-interp`, `tanh-fast`, `hadamard-4`, `hadamard-8`, `householder-4`, `householder-8` (fixed widths), `phase-advance`, `tpt-1pole`, `allpass-1`, `thiran-1`, `env-follow-ar-peak` and `env-follow-ar-rms` (a family; the draft's `:mode` keyword can't be a ugen input), `adaa-1` (with a fixed-frequency aliasing check).
- In `measurements.lisp`: `measure-filter-sweep`, `measure-gain-reduction`, `measure-attack-release`, `measure-rt60`.

## Not needed

- `cached-coeff` / `defreference`: the compiler already recomputes coefficients that depend only on parameters, and only when a parameter changes (block rate, in UPDATE). For audio-rate inputs a cache can't skip work, since `if` evaluates both branches. Don't build it.
