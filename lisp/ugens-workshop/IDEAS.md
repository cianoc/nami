# Ugen helper ideas

What's left of Gemini's ugen-helpers draft (December 2026). Each open line gives the idea, then its prerequisite: the missing feature and the plan that provides it. **Tolerance** names any assertion on a measured number the helper's tests would need; Cian approves each one before it's added (AGENTS.md, Tests).

When a plan provides a prerequisite listed here, that plan's last task adds the helper to the workshop, with tests, and updates this file (AGENTS.md, The ugens workshop).

## Open

Nothing: plan 3b2 provided what the last three needed, and no idea was waiting for plans 3b3 or 3b4.

## Done

- In `helpers.lisp`: `clamp`, `freq-clamp`, `tau->coeff`, `hz->pole`, `t60->coeff` (ugens); `measure-null-test`. The draft's `assert-matches-reference` isn't needed: contract check 7 compares a ugen with its `:reference` (plan 3b2), and `tests.lisp` compares at more sample rates, block sizes and parameter values.
- In `family.lisp`: `define-ugen-family`, one `defugen` per mode. It's optional since plan 3b3: a ugen can take its mode as a literal input, `(mode :one-of (:plain :x4))`, and choose with `case`.
- In `building-blocks.lisp`: `polyblep`, `polyblamp`, `hermite4`, `lagrange-interp`, `tanh-fast`, `hadamard-4`, `hadamard-8`, `householder-4`, `householder-8` (each `:width` 4 or 8), `householder-mix` (any width, by `length`), `phase-advance`, `tpt-1pole`, `allpass-1`, `thiran-1`, `env-follow-ar-peak` and `env-follow-ar-rms` (a family; since plan 3b3 the draft's `:mode` keyword could be a literal input instead), `adaa-1` (with aliasing checks at fixed frequencies, and over a sweep against tanh with `sweep-alias-energy`; at least 6.8 dB less over the default sweep at level 4). The five matrix ugens have contract tests; their relative energy error on random inputs is at most 1e-14.
- In `measurements.lisp`: `measure-filter-sweep`, `measure-gain-reduction`, `measure-attack-release`, `measure-rt60`.

## Not needed

- `cached-coeff` / `defreference`: the compiler already recomputes coefficients that depend only on parameters, and only when a parameter changes (block rate, in UPDATE). For audio-rate inputs a cache can't skip work: `select` computes every value and then picks one, and `if` chooses at compile time, so neither can depend on whether an input changed. Don't build it.
