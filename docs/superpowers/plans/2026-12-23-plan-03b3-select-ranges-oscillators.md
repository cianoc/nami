# Nami Plan 3b3: `select` and Compile-time `if`, Ranges that Clamp, Clean Oscillators — Implementation Plan

> **For agentic workers:** REQUIRED SUB-SKILL: Use superpowers:subagent-driven-development (recommended) or superpowers:executing-plans to implement this plan task-by-task. Steps use checkbox (`- [ ]`) syntax for tracking.

**Goal:** Make every change of the 3b3 scope that alters what existing code means (`if`, parameter ranges, `saw` and `pulse`), close 3b2's known gaps, and make the test suite faster first, so the rest of the plan runs on it.

**Tier:** Full (Opus implementers, a fresh agent per task, per-task reviews where marked, a whole-branch review at the end).

**Status:** approved by Cian 2026-12-23: the split, the 12 tasks and their reviews, the recommendations of Q1–Q6 and Q9, S1–S11, and M1–M7 as targets (the final numbers are still proposed before they are added). Q7 and Q8 were settled from the peak table below: the 32-point, zero-latency kernel.

**Architecture:**
- **Compiler front end** (`graph.lisp`, `defugen.lisp`, new `conditions.lisp`): `select` takes over today's `:if` IR op, so emitted code doesn't change. `if` and its relatives choose a branch while the form compiles and add no IR. A ugen's templates are cached by input widths and literal values.
- **Ranges** (`params.lisp`, `ranges.lisp`, `emit.lisp`): bounds that use the sample rate are init-rate values computed in LOAD. Clamping happens in the emitted code where a parameter is written, so neither the ABI nor the protocol changes.
- **Oscillators** (new `ugen-library-blep.lisp`): ordinary `defugen`s; the BLEP correction is a polynomial per tap, so no table-read primitive is needed.

**Tech Stack:** Odin `dev-2026-12` (`tools/odin-version`); SBCL 2.6.11 (`tools/sbcl-version`) with ASDF, CFFI, Parachute; GNU make; GitHub Actions.

**Spec:** `docs/spec.md` ("The language", "Parameters and types", "Testing and measuring ugens"); the 3b plan's Part B, Tasks 15 and 16 and D7 (`2026-12-12-plan-03b-language-types.md`); `docs/roadmap.md`'s 3b3 row. Where this plan and the spec disagree, the spec wins, except for S1–S11 once approved.

## The split (Q1)

The whole scope is about 18 tasks. This plan (**3b3**) has 12. The rest becomes **3b4**, straight after it and before 3c:

| Plan | Contents | Why here |
|---|---|---|
| 3b3 | Faster tests; 3b2's gaps; `select`/`if`/literal inputs; sample-rate-aware ranges; clamping; band-limited `saw`/`pulse`; intermodulation and zipper noise | These change the meaning of existing code, so the sooner they land, the less there is to migrate. The oscillators need the new ranges |
| 3b4 | Time values; load-phase stability checks (ABI v6, `ah_state_equals_image`); small vectors and matrices; `solve-newton`; native integer SIMD with the helper rewrite and the signed→unsigned barrier; SIMD kept across channels in regions with a runtime loop, a delay, or local feedback plus state | All additions; no existing synthdef changes meaning. `solve-newton`'s derivative rules need `select` settled. The ABI change stays in one plan |

## Open questions

- **Q1. Split.** As above. Recommended.
- **Q2. Choosing among several values per sample.** A separate name, `(select-nth i a b c ...)`. With one name, `(select c a b)` is ambiguous: c = 1 means a as a condition and b as an index.
- **Q3. A number as an `if` condition.** A compile error asking for a comparison. 0 is true in Lisp and false in `select`, so either choice would surprise someone.
- **Q4. `if` in code that runs once per event** (plan 5's `on-pull`, `on-reset` and `:choke`; the spec's own `dseq-lite` example needs it). There it also takes run-time conditions and runs only the branch chosen. The rule everywhere: `if` never runs both branches, `select` always does.
- **Q5. NaN sent to a clamped parameter.** Ignored: the parameter keeps its value.
- **Q6. The lowest supported sample rate,** for worst-case analysis: 8 kHz. (Bluetooth headsets run at 16 kHz.) The engine still boots at any rate.
- **Q7. The oscillators' kernel:** 32 points, minimum phase. Flat to about 16 kHz, −1 dB at about 17.75 kHz (48 kHz rate); `saw` costs about 29 ns a sample and `pulse` 50, against 7 for the naive ones (M-series Mac). A 48-point kernel is flat to about 19 kHz at 39 ns, but its sweep reading stops at −86 dB, so −90 couldn't be shown on a sweep.
- **Q8. Peaks.** Zero latency, with higher peaks, or a symmetric kernel, with 16 samples of latency. See "Peak against pitch". **Ruling (Cian, 2026-12-23): zero latency.** Until plan 4 nothing compensates 16 samples, so `saw` and `pulse` would be misaligned with other oscillators and in feedback, which is worse than the headroom cost. An opt-in symmetric kernel is noted in the roadmap's plan 4 row.
- **Q9. The small leftovers from 3b2's review** (Task 3, Step 5). Include them.

## Measurements behind the plan (macOS arm64, 2026-12-23; prototypes, not in the repo)

**`sweep-alias-energy` settings.** The floor is the reading of a clean saw built from its harmonics below Nyquist, with the oscillator's own spectrum:

| Sweep | Order | Frame | Clean saw reads |
|---|---|---|---|
| 400 → 10000 Hz, 2 s | 2 (default) | 8192 (default) | −25 dB |
| same | 3 | 2048 | −71 dB |
| same | 4 | 2048 | −88 dB |
| same | 4 | 1536 | −100 dB |
| **same** | **5** | **2048** | **−104.5 dB** (6 s to run) |
| same, over 4 s | 4 | 2048 | −110 dB |

`:settle` hardly matters once it covers the 32-sample kernel: 0 reads −40 dB, 32 samples and 2048 samples both −88 dB (order 4). At order 5 and frame 2048 the sweep can't start below about 283 Hz, since the frame needs two samples per unknown, so low notes are checked at fixed pitches with `alias-energy`.

**Oscillators,** compiled through `defugen`:

| | Sweep (settings in bold) | Worst of 7 fixed pitches, 55.3–9876.5 Hz | ns/sample |
|---|---|---|---|
| naive saw / pulse | −11.4 / −13.0 dB | −7.2 dB (pulse) | 6.5 / 6.9 |
| `saw` | −104.7 dB | −106.1 dB | 29 |
| `pulse`, width 1/2 | −106.6 dB | −106.3 dB | 50 |
| `pulse`, width 0.23 | −104.6 dB | −104.8 dB | 50 |
| `pulse`, width 0.03 | not run | −95.5 dB | 50 |

The 3b plan's own design (cutoff at Nyquist) reached only −29 to −47 dB at fixed pitches, so its kernel is replaced (Task 10).

**Peak against pitch** (asked for by Cian, 2026-12-23): the highest absolute value of a held note at 48 kHz, for the zero-latency (minimum-phase) kernel / the symmetric one. Computed edge by edge and again as a Fourier series, agreeing within 0.002; 13 of the zero-latency points also match the compiled prototypes. Naive is 1.0 everywhere. Both kernels have the same spectrum, so above 8 kHz, where the saw and square keep only one or two harmonics, they converge.

| Hz | saw | width 1/2 | 0.25 | 0.1 | 0.05 | 0.03 | 0.01 |
|---|---|---|---|---|---|---|---|
| 20 | 1.43 / 1.17 | 1.43 / 1.17 | 1.43 / 1.17 | 1.43 / 1.17 | 1.43 / 1.17 | 1.43 / 1.17 | 1.43 / 1.17 |
| 55 | 1.42 / 1.17 | 1.43 / 1.17 | 1.43 / 1.17 | 1.43 / 1.17 | 1.43 / 1.17 | 1.43 / 1.17 | 1.43 / 1.18 |
| 110 | 1.42 / 1.17 | 1.43 / 1.17 | 1.43 / 1.17 | 1.43 / 1.17 | 1.43 / 1.17 | 1.43 / 1.17 | **1.56** / 1.18 |
| 220 | 1.41 / 1.16 | 1.43 / 1.17 | 1.43 / 1.17 | 1.43 / 1.17 | 1.43 / 1.18 | 1.48 / 1.18 | **1.55** / 1.32 |
| 440 | 1.40 / 1.15 | 1.43 / 1.17 | 1.43 / 1.17 | 1.43 / 1.18 | 1.43 / 1.19 | 1.41 / 1.19 | **1.61** / 1.26 |
| 880 | 1.36 / 1.13 | 1.43 / 1.17 | 1.43 / 1.17 | 1.43 / 1.19 | 1.34 / 1.33 | **1.68** / 1.23 | 1.36 / 1.17 |
| 1760 | 1.30 / 1.09 | 1.43 / 1.17 | **1.50** / 1.18 | 1.34 / 1.33 | **1.67** / 1.26 | **1.51** / 1.23 | 1.19 / 1.09 |
| 3520 | 1.18 / 1.00 | **1.51** / 1.18 | 1.41 / 1.21 | **1.67** / 1.26 | 1.44 / 1.20 | 1.28 / 1.13 | 1.09 / 1.05 |
| 5000 | 1.03 / 0.93 | 1.47 / 1.20 | 1.44 / 1.34 | **1.53** / 1.23 | 1.30 / 1.14 | 1.18 / 1.09 | 1.06 / 1.03 |
| 7040 | 0.89 / 0.83 | 1.25 / 1.22 | **1.57** / 1.26 | 1.34 / 1.20 | 1.18 / 1.11 | 1.11 / 1.07 | 1.04 / 1.02 |
| 10000 | 0.73 / 0.67 | 1.27 / 1.27 | **1.60** / 1.17 | 1.32 / 1.08 | 1.16 / 1.04 | 1.10 / 1.03 | 1.03 / 1.01 |
| 15000 | 0.64 / 0.64 | 1.27 / 1.27 | 1.40 / 1.40 | 1.19 / 1.19 | 1.10 / 1.10 | 1.06 / 1.06 | 1.02 / 1.02 |

Between those rows (500 pitches), zero latency exceeds 1.5 for a `saw` never; for a `pulse` of width 1/2 only above 3.4 kHz; 0.25 above 1.7 kHz; 0.1 above 680 Hz; 0.05 above 340 Hz; 0.03 above 200 Hz; 0.01 above 69 Hz, in bands. What decides it is the pulse's length in samples: a lone pulse 0.8 to 2.3, 3.8 to 4.8 or about 7 samples long exceeds 1.5, at most 1.69. The highest value found is 1.88, for width 0.25 at 8.9 kHz. The symmetric kernel never exceeds 1.35 below 5 kHz, nor 1.44 at any pitch.

**Test time.** CI run 51446169746: `make test` takes 7 min 47 s, of which `measure-tests` 191 s and `contract-tests` 174 s. Causes found by profiling:
- `repository-root` asks ASDF, and so the file system, on every harness call: about two thirds of the CPU samples in `contract-multichannel-sample-rate`. With its value cached, four contract tests went from 24.4 s to 11.0 s.
- `int-state` fills an `eql` hash table with 131071 doubles, which collide: 19 s, against 0.01 s with integer keys.
- `random-contracts` runs again seven whole contract tests that the contract suite has just run (13 s on CI).
- One `odin build` per test synthdef: 542 builds and 145 s of 324 s in `measure-tests` (three suites running at once).

## Spec changes (S1–S11 approved 2026-12-23; each lands with its task's code)

- **S1 (Task 5), replacing the paragraph "`if` is a function…":**
  > **`select`** chooses per sample: `(select c a b)` is a where c is not 0 (NaN included), otherwise b. Both are computed on every sample, as with SuperCollider's `Select` and Faust's `select2` (which takes its two values in the opposite order), so stateful ugens in either keep advancing whichever is selected, and `select` vectorises like any other operator. `(select-nth i a b ...)` chooses among two or more values by index: i is truncated to an integer and clamped to the values given (NaN is 0), and every value is computed.
- **S2 (Task 6), after S1:**
  > **`if`** chooses when the call compiles, like Lisp's: its condition must be known then, and only the chosen branch is compiled, so the other costs nothing. `when`, `unless`, `cond`, `case` and `ecase` work the same way. A condition is known when it is built from literals (numbers, keywords, `t`, `nil`), literal inputs, variables bound to these, and the lengths of fixed-size arrays and channel lists, using `=`, `/=`, `<`, `<=`, `>`, `>=`, `eq`, `eql`, `not`, `and`, `or`, `+`, `-`, `*`, `/`, `min`, `max`, `abs`, `mod`, `rem` and `floor`, computed exactly. `nil` is false; `t` and keywords are true; a number as the condition is a compile error that asks for a comparison, as in `(/= n 0)`. A condition known only at run time (a parameter, a signal, `(sample-rate)`) is a compile error that points to `select`. A form that chooses no branch has no value, and using it as one is a compile error; an `ecase` with no match is a compile error listing its keys.
  >
  > Code that runs once per event rather than once per sample (`on-pull` and `on-reset`, and a voice pool's `:choke`) also takes run-time conditions in these forms, and runs only the branch chosen. In both places `if` never runs both branches, and `select` always does.

  **Spec note:** the second paragraph describes later plans: `on-pull`, `on-reset` and `:choke` don't exist yet, so nothing takes a run-time condition.
- **S3 (Task 7), after the sentence on `:width`:**
  > **Literal inputs.** A `defugen` input can be declared literal, with the values it allows: `(mode :one-of (:plain :x4) :default :plain)`. The values are keywords, `t`, `nil` and numbers. A call must give one of them as a literal, a variable bound to one, or the calling ugen's own literal input; anything else, such as a synth parameter, is a compile error naming the input and its values. The body is compiled separately for each combination of values, and in it the input is that literal, so `if` and `case` can choose on it. Every combination is compiled when the ugen is defined, so a mistake in any branch is found then; more than 64 combinations is an error. The contract tests run for each value of each literal input.
- **S4 (Task 8), after the parameter paragraph:**
  > **Ranges that follow the sample rate.** A range bound is a number, or an expression of numbers and `(sample-rate)` with `+`, `-`, `*`, `/`, `min` and `max`; `(:nyquist f)` is short for `(* f 1/2 (sample-rate))`. So `:range (20 (min 20000 (:nyquist 0.98)))` stays below Nyquist at any rate. Such a bound is computed in the load phase, so a new rate needs no recompile. Range analysis takes each bound at its widest over the supported sample rates, 8 to 192 kHz; at a rate outside them the bound stays within that. A low bound above the high one at 8, 44.1, 48, 88.2, 96, 176.4 or 192 kHz is a compile error naming the rate. An `:int`'s bounds are integers. `defugen` inputs take the same bounds, and contract tests draw values within them at each rate they test.
- **S5 (Task 8), the built-in types table, `freq`'s range:** "20 to 20000, or to 0.98 of Nyquist where that is lower".
- **S6 (Task 9), in the parameter paragraph:** "an f64 value outside its range is sent unchanged" becomes "a value outside the parameter's range is sent unchanged, and the synth clamps it (see Clamping)"; for an `:int`, "outside the parameter's range it is sent unchanged, just as the same integer is" becomes "outside the parameter's range it is sent unchanged and clamped in the synth, just as the same integer is". Then, after S4:
  > **Clamping.** A parameter with a range is clamped to it where its value enters the synth, at the start and at every change, before `:convert`. Inside the synth it is therefore always within its range, and range analysis relies on that. The default is clamped too. NaN is ignored: the parameter keeps the value it had (its default, at the start). `:clamp nil`, on the parameter or its type, passes values as sent; the range is then metadata, and still sizes delay lines and loops, which clamp their own times and counts. A `:bool` or an `:enum` is always clamped to its values. The elements of an array have no range and are not clamped.
- **S7 (Task 8), appended to the Spec note on `Param_Desc`:** "The range it holds is the widest over the supported sample rates."
- **S8 (Task 4), in "Contract tests for every ugen":** "measured latency equals declared latency" becomes (reworded and approved by Cian, 2026-12-23, twice: the second time stricter about early inputs):
  > measured latency from each audio input is never earlier than declared, at the default parameters or with every ranged parameter at its minimum or its maximum, and equals it at one of these; an input declared `:align nil`, delayed on purpose or read ahead of the others, is not checked, and delay compensation leaves it alone

  **Spec note:** until plan 4 builds delay compensation inside synths, `:align nil` on a `defugen` input affects only the contract check.

  And appended: "The :reference comparison runs with array inputs of 0, 1, max − 1 and max elements, and the reference receives a vector of the current elements."
- **S9 (Task 10), a new paragraph after S2** (approved with these peak figures, which replace the wording first proposed):
  > **Oscillators.** `saw` and `pulse` are band-limited: aliasing at least 90 dB below the signal, a spectrum flat to 15 kHz at a 48 kHz sample rate, and no latency. Their edges ring, so a held `saw` peaks at up to 1.43, and a held `pulse` at about 1.43, rising to 1.7 where the pulse (or the gap between pulses) is only a few samples long, and to 1.9 above 5 kHz. `lf-saw` and `lf-pulse` are the naive shapes, exactly −1 to 1, for modulation.
- **S10 (Task 10), the test example:**
  > `(deftest-ugen saw-aliasing (assert-db (sweep-alias-energy '(saw) :from 400 :to 10000 :order 5 :frame 2048 :hop 1024) -90 :at-most t))`
- **S11 (Task 1), the Spec note on integer SIMD:** "expected in plan 3b2" becomes "expected in plan 3b4".

## Measured-number assertions to approve

The limits are proposals from the prototypes. Each is measured again on the real code, on macOS and Linux arm64, and the final number proposed before it is added.

| | Assertion | Prototype reading | Proposed |
|---|---|---|---|
| M1 | `saw`, and `pulse` at widths 1/2 and 0.23: `sweep-alias-energy`, S10's settings | −104.6 dB at worst | ≤ −90 dB |
| M2 | The same, and `pulse` at 0.03: `alias-energy` at 55.3, 110.37, 437.91, 997.3, 2093.7, 4186.3 and 9876.5 Hz | −95.5 dB at worst | ≤ −90 dB |
| M3 | The floor of S10's settings, on a clean saw built independently from harmonics with the kernel's spectrum | −104.5 dB | ≤ −100 dB |
| M4 | `saw`'s harmonics at 437.91 Hz against 2/(πk), up to 15 kHz | 0.000 dB up to 14.9 kHz (−0.013 dB at 15.8 kHz) | within 0.1 dB |
| M5 | `saw` against `lf-saw` minus its constant lag (2τf/sr, τ = 2.9728 samples) from 32 samples after a wrap, at 100.3 Hz | 5.6e-16 | within 1e-12 |
| M6 | `intermodulation` on known tones; with no products | from the approved 3b plan | ± 0.1 dB; ≤ −140 dB |
| M7 | `zipper-noise` on a gain against a Lisp reference; on a gain that ramps | from the approved 3b plan | ± 0.1 dB; ≤ −140 dB |

M5 replaces the 3b plan's "within 0.01 of the naive one", which the lag alone breaks (0.0124 at 100 Hz). Test times are reported, not asserted.

## Global Constraints

- **Odin:** `tools/odin-version` (`dev-2026-12`); synthdef flags from `tools/odin-flags-<os>`. `odin check engine/core -vet` stays clean.
- **SBCL:** exactly `tools/sbcl-version` (2.6.11). In the VM pass `SBCL=$HOME/sbcl/bin/sbcl`.
- **Exactness:** reference, golden, harness-vs-engine and SIMD-vs-scalar comparisons are bit-equal. Output bits change only in Task 9 (values outside a range) and Task 10 (`saw`, `pulse`). Anywhere else, stop and report; never loosen a comparison or regenerate a golden file.
- **No constant folding of emitted values.** Compile-time conditions are computed in Lisp only to choose a branch; no computed value reaches the emitted code.
- **Versions:** every change to emitted code bumps `*compiler-version*` (now 0.26.0). `SYNTH_ABI_VERSION` stays 5 and `PROTOCOL_VERSION` 7.
- **RT safety:** no emitted code traps, allocates, locks or makes a system call.
- **Tests:** never weaken or skip one. Every fix has a mutation check: undo the fix, see its test fail, restore it. Every new measurement has an independent check: a known answer computed another way. Spectral tests use frequencies off the bins. Reports name tests by file:line.
- **Measured assertions:** M1–M7 only, each proposed again with its measurement before it is added.
- **Spec changes:** S1–S11 only, approved first, in the same commit as their code.
- **Documentation:** every exported symbol has a docstring with an example; `make docs`, and `make check-docs` passes, in the same commit.
- **Workshop:** Cian asked for the migration of `lisp/ugens-workshop/` (Task 5) and the `define-ugen-family` change (Task 7). Task 10 moves its modulation uses of `saw` and `pulse` to `lf-saw` and `lf-pulse`, also at Cian's request. No other task edits it, except Task 12's `IDEAS.md`. Tasks 5–10 run `lisp/ugens-workshop/test.sh`; other breakage is reported, not fixed.
- **Client track:** `lisp/patterns/` and `lisp/sound/` are off limits. Neither has a per-sample `if` or calls `saw` in a synth (checked 2026-12-23).
- **Files:** stage by explicit path; never `.acousma-tabspaces-session.el`, `driver.dylib`, `nvim.log`, `odin-issue-draft.md` or `docs/superpowers/specs/report.pdf`.
- **Platforms:** macOS arm64, then Linux arm64 (nami-linux, `tools/linux-check.sh` from a fresh clone), then CI. Run targeted tests while working and `make test` once before each commit. Checks on a real audio device are Cian's.
- **Branch:** `plan-03b3-language-types`, one PR; Cian merges.

## Review Focus

1. **Infinities, NaN and exact bounds sent to a parameter,** in `play` and in `set-param` mid-block: +inf gives the high bound, NaN changes nothing, and a value equal to a bound passes bit for bit. Task 9, `clamp-special-values`.
2. **A literal passed down through two ugens, then a value taken away:** a synth gives `:x4` to an outer ugen that passes it on; redefining the inner ugen without `:x4` is refused, naming both dependents, and changes nothing. Task 7, `literal-input-propagation`.
3. **Unusual engine rates:** at 22050 Hz a `freq` of 20000 plays as 10804.5; at 384000 Hz the bound is still 20000 and delay lines don't overrun. Task 9, `clamp-at-other-rates`.
4. **`pulse` at its edges:** width 0 and 1 are constant, width moved mid-cycle and `freq` at 0 and at Nyquist stay finite and within the output range. Task 10, `pulse-edges`.
5. **State in a branch that isn't chosen:** a `setf` in the branch not taken doesn't happen, and `(when nil …)` between two statements leaves the state and the value of the body alone. Task 6, `if-statements`.

---

## Repository layout (new and changed)

```
docs/spec.md, docs/roadmap.md, roadmap.md                     # S1-S11; Task 1
lisp/src/ffi.lisp; lisp/tests/*; tools/run-tests.sh           # Task 2
lisp/src/compiler/defugen.lisp, types.lisp, propagate.lisp    # Tasks 3, 7
lisp/measure/contracts.lisp                                   # Tasks 4, 7, 8, 9
lisp/src/compiler/ugens.lisp, graph.lisp                      # Tasks 5, 6
lisp/src/compiler/conditions.lisp (new)                       # compile-time conditions (Task 6)
lisp/src/compiler/params.lisp, ranges.lisp, emit.lisp, wrap.lisp, delays.lisp   # Tasks 8, 9
lisp/src/compiler/ugen-library-blep.lisp (new)                # saw, pulse (Task 10)
tools/blep-coefficients.lisp (new)                            # writes their coefficients (Task 10)
lisp/measure/measurements.lisp                                # Tasks 5, 10, 11
lisp/ugens-workshop/*                                         # Tasks 5, 7, 12
docs/guides/writing-ugens.md, engine-getting-started.md       # Tasks 5-7, 9-11
```

---

### Task 1: The split in the roadmaps

Per-task review: no.

**Files:** Modify `docs/roadmap.md`, `roadmap.md`, `docs/spec.md` (S11).

- [ ] **Step 1:** `docs/roadmap.md`: the 3b3 row becomes this plan's scope; a 3b4 row after it takes the rest of the split table. In 3c's row, `:out-of-memory` stays at protocol v8. In plan 5's row, add "run-time `if`, `when`, `cond` and `case` in event code (S2)".
- [ ] **Step 2:** Root `roadmap.md`: a 3b4 row after 3b3; server dates from 3b4 on re-estimated; a dated Changes note.
- [ ] **Step 3: Run** `make check-docs`. Expected: exit 0. **Commit** `docs: 3b3/3b4 split`.

### Task 2: Faster tests

Per-task review: **yes** (a test can lose its meaning silently).

**Files:** Modify `lisp/src/ffi.lisp`, `lisp/tests/types-tests.lisp` (`int-state`, line 683; `int-signed-to-unsigned`, line 640; `int-simd`), `lisp/tests/random-tests.lisp` (`random-contracts`, line 305), `lisp/tests/delay-tests.lisp`, `lisp/tests/contract-tests.lisp`; `tools/run-tests.sh` only for Step 6. Test: `lisp/tests/server-tests.lisp`.

**Interfaces:**
- Produces: `repository-root` looks the directory up once per process and returns the same pathname after that. A saved image looks it up again when it starts (an `sb-ext:*init-hooks*` entry).
- Produces: test helper `(prebuild-synthdefs names &key block-size simd)` in `lisp/tests/contract-tests.lisp`: builds NAMES in one `build-synthdefs` batch, so later `run-synthdef` calls find them in the cache.

- [ ] **Step 1: Record the baseline:** for each test in the three slow suites, its time, its number of builds and its number of passed results, written to a file outside the repo.
- [ ] **Step 2: Write the failing test** `repository-root-cached`: 1000 calls make no ASDF lookup (count calls of `asdf:system-source-directory` with `sb-int:encapsulate`); `saved-image-boots-again` still passes.
- [ ] **Step 3: Implement the cache.**
- [ ] **Step 4: `int-state`:** key the table by the integer `(round x)` after asserting that x is a whole number. `random-contracts`: run only check 5, with `run-checks`; the contract suite itself runs the seven full contract tests, and a new assertion says that those seven tests exist there.
- [ ] **Step 5: Batch the builds** of the tests with ten or more (`int-simd`, `int-signed-to-unsigned`, `local-feedback-delay`, `array-literal-no-expand`, `local-feedback-block`, `int-reference`, and the contract tests that define several test ugens). Give synthdefs that reuse one name their own names. Tests about building itself stay as they are.
- [ ] **Step 6: Measure on CI.** Target: `make test` back under 5 minutes on linux-amd64. If it isn't, run `measure-tests` and `contract-tests` at the same time in `run-tests.sh`, after one process has compiled both systems (two processes compiling into one cache can fail; 3c's row), with the doc tests, which time code, still alone.
- [ ] **Step 7: Prove nothing was lost:** every test passes as many results as in Step 1, except `random-contracts` (listed in the report). Mutation checks: a wrong LFSR tap fails `int-state`; a wrong signed→unsigned conversion fails `int-signed-to-unsigned`; a lane swap in the emitted SIMD fails `int-simd` and `random-contracts`.
- [ ] **Step 8: Run** `make test`. Expected: PASS. **Commit** `test: cache the repository root, batch builds, cheaper int-state and random-contracts`. The report gives before and after times by suite.

### Task 3: Compiler gaps from 3b2

Per-task review: no.

**Files:** Modify `lisp/src/compiler/types.lisp` (`zero-divisor-check`, line 228), `defugen.lisp`, `propagate.lisp`, `params.lisp`, `lisp/src/nodes.lisp`. Test: `compiler-tests.lisp`, `params-tests.lisp`, `measure-tests.lisp`, `random-tests.lisp`.

- [ ] **Step 1: Write failing tests.** `placeholder-divisor`: with `four` needing 4 channels, `(defugen d ((y :expand nil)) (/ 1 (four y)))` is accepted, as are `(mod (i32 1) (i32 (four y)))` and a list holding `(four y)` as a divisor; calling `d` with 4 channels matches a Lisp reference bit for bit; `(/ 1 0)` and `(/ 1 (list 1 0))` are still errors. `mutual-recursion-refused`: with b calling a, redefining a to call b is a `synth-compile-error` whose message contains "A calls B, which calls A"; a, b and a synthdef using b keep their old hashes; the same through three ugens, and under `:propagate :explicit`.
- [ ] **Step 2: Run.** Expected: FAIL.
- [ ] **Step 3: Implement.** The node that stands for a call of unknown width is never treated as a literal: `zero-divisor-check` skips ids in `*narrow-args*`. A definition is refused when the ugens its body uses, transitively, include itself, before anything is propagated.
- [ ] **Step 4: Mutation checks** for both fixes.
- [ ] **Step 5: 3b2's leftovers (Q9).** For each, check that it still exists, then fix it with a test: `note-ugen-used` keeps an indirect dependency that was dropped; no overflow-trap test for the harness; no test pins NaN from the harness; `seed-edges` doesn't pin the `type-error`; the same-named-function doc test in `compiler-tests.lisp` asserts nothing; the invalid-name error in `params.lisp` formats late; `propagation-error` has no `:report`; a rejected ugen propagation warns first; a single-float infinity sent to a parameter arrives as an infinity (test it; Task 9 clamps it); an array element beyond double range isn't a `param-type-error`; `state-equals-image-p`'s docstring doesn't say that a library of a redefined synthdef isn't detected.
- [ ] **Step 6: Run** `make test`. Expected: PASS; emitted code unchanged. **Commit** `fix(compiler): width placeholders are not zero divisors; mutually recursive ugens refused; 3b2 leftovers`.

### Task 4: Contract gaps from 3b2

Per-task review: **yes** (a wrong check passes silently).

**Files:** Modify `lisp/measure/contracts.lisp` (`check-latency`, line 343; `array-args`, 224; `check-reference`, 899; `note-array-inputs`, 313), `lisp/src/compiler/defugen.lisp` and `ugens.lisp` (`:align`), `docs/spec.md` (S8), `docs/guides/writing-ugens.md` (its description of check 1, of `:align nil` and of array inputs). Test: `lisp/tests/contract-tests.lisp`.

**Interfaces:**
- Produces: the `defugen` input option `:align` (T by default, or NIL), allowed on any input, in `ugen-metadata`'s inputs. NIL means what `:align nil` means on a bus or input elsewhere in the spec: the input is not delay-compensated, because it is delayed on purpose or read ahead of the others.
- Produces: check 1 sends an impulse into every audio input in turn, for one-channel and multichannel ugens alike, by one rule (approved by Cian, 2026-12-23, after a survey in which every library and workshop ugen passed):
  - An input's onset is its first output sample above 1e-12 in any output channel; if it reaches none alone, it is tried again with the other audio inputs held at 1, and the onset is the first sample that differs from the run without the impulse.
  - It fails when its onset is earlier than the declared latency at the default parameters, with every ranged parameter at its minimum, or with every one at its maximum. Otherwise it passes when its onset is the declared latency at one of the three, and fails when it is not, suggesting `:align nil` for a delay that is meant. Every failure names the input, the setting, the onset and the declared latency. (The first version, which let a match at one setting excuse an early onset at another, passed a dry/wet mix with an undelayed dry signal.)
  - How the onset is measured (settled in review): with and without an impulse one second after the declared latency, with the other inputs silent, held at 1, and carrying noise. The silent pair decides when it gives the declared latency; otherwise the earliest of the three does.
  - An input declared `:align nil` is skipped, with a note. An input with no onset in any of the three gets a note.
  - `check-latency-channels`' rule for each output channel stays, without the `:align nil` inputs and with the same three settings.
- Produces: check 7 runs at array lengths max, max − 1, 1 and 0 (each distinct length once), and with two or more array inputs also once with different lengths; the length changes at sample 1000. The `:reference` closure receives a vector of the current elements. Checks 2 and 8 vary the lengths over their 32 draws. The note "no shorter array is checked" goes; the other checks still run full arrays.

- [ ] **Step 1: Write failing tests.** `latency-every-input`: `(+ a (z1 b))` with latency 0 fails check 1 naming `b` and sample 1; `(* a b)` passes; `(* a (z1 b))` fails naming `b`; `(+ a (z1 b))` declared `:latency 1` fails naming `a` and sample 0. `latency-align-nil`: an echo giving only the delayed sound, 10 ms by default; a sidechain key delayed by a parameter; and a key delayed by a fixed 1 ms each fail without `:align nil` on that input and pass with it, with a note (the two parameters' ranges start above 0). `latency-at-range-ends`: the same echo and key with ranges that reach 0 pass without `:align nil`, and `thiran-1`'s shape, whose onset is its declared 1 only at the default and 0 at both ends, fails. `latency-early-mix`: a dry/wet mix declared `:latency 48` whose dry signal isn't delayed fails, defaulting to half wet, with wet and dry swapped, and defaulting to fully wet. `reference-short-arrays`: a reference that sums `max` elements by index, or divides by max instead of the length, passes at full length and fails at a shorter one, the message giving the length; a correct one passes. `bounded-empty-array`: a ugen dividing by `(length a)` fails check 2, naming length 0.
- [ ] **Step 2: Run.** Expected: FAIL. **Step 3: Implement**, with S8. **Step 4: Mutation checks:** first input only; full arrays only; default parameters only; `:align nil` ignored; every late input accepted.
- [ ] **Step 5: Run** `make test` and the workshop's tests. Expected: PASS. **Commit** `fix(measure): latency from every audio input; shorter arrays in the reference check`.

### Task 5: `select`, and every per-sample `if` migrated

Per-task review: **yes** (compiler).

**Files:** Modify `lisp/src/compiler/ugens.lisp` (`*expression-operators*`, `*reserved-operator-names*`), `graph.lisp`, `ranges.lisp` (comments), `defsynth.lisp` (docstring), `docs/spec.md` (S1). Migrate: `ugen-library.lisp` (lines 59, 212, 226), `ugen-library-random.lisp` (43, 54, 64), `lisp/measure/measurements.lisp` (`sweep-synthdef`, 1160), `lisp/ugens-workshop/building-blocks.lisp` (`polyblep`, `polyblamp`, `phase-advance`, `ar-smoother`, `tanh-exp`, `adaa-1`), and the tests in `compiler-tests.lisp`, `contract-tests.lisp`, `types-tests.lisp`, `ranges-tests.lisp`, `measure-tests.lisp` and the workshop's `tests.lisp`; docstrings and guides. Plain Lisp `if` in `:reference` closures stays. Test: `compiler-tests.lisp`.

**Interfaces:**
- Produces: `(select c a b)`: today's `:if` node. `(select-nth i a b ...)`: 2 to 64 values; it lowers to the chain of `:if` nodes that `aref` with a run-time index uses, with the same index rule. Both expand over channels and take integers as `if` did.
- Produces: `SELECT`, `SELECT-NTH`, `IF`, `WHEN`, `UNLESS`, `COND`, `CASE` and `ECASE` in `*reserved-operator-names*`. Operators are matched by name, so nothing is exported.
- Per-sample `if` still compiles until Task 6, so this task can be checked on its own.

- [ ] **Step 1: Save the emitted Odin source** of the test wrapper of every library and workshop ugen, at widths 1 to 4, SIMD on and off, to a directory outside the repo.
- [ ] **Step 2: Write failing tests.** `select-per-sample`: a where c is 1, −1, 1/2 and NaN, b where c is 0 and −0; a counter in the branch not selected keeps counting; width 3, SIMD and scalar bit-equal. `select-nth-index`: i of −3, 0, 0.9, 1, 2, 7 and NaN over three values picks the 1st, 1st, 1st, 2nd, 3rd, 3rd and 1st; one value is a compile error.
- [ ] **Step 3: Run.** Expected: FAIL. **Step 4: Implement and migrate**, with S1.
- [ ] **Step 5: Compare** with Step 1's files: identical apart from the hash. Anything else is a bug to report.
- [ ] **Step 6: Run** `make test`, the workshop's tests and `make check-docs`. Expected: PASS. **Commit** `feat(compiler): select and select-nth; per-sample if migrated`.

### Task 6: `if`, `when`, `unless`, `cond`, `case` and `ecase` at compile time

Per-task review: **yes** (compiler).

**Files:** Create `lisp/src/compiler/conditions.lisp`. Modify `graph.lisp` (`compile-form`, `compile-let`), `ugens.lisp`, `defugen.lisp`, `lisp/nami-engine.asd`, `docs/spec.md` (S2), `defsynth`'s and `defugen`'s docstrings, the guide. Test: `compiler-tests.lisp`.

**Interfaces:**
- Produces: `(known-value graph form)` → (values value known-p culprit): the compile-time value of FORM under S2's rules (rationals, keywords, T, NIL), and otherwise the first subform that isn't known. A `let` variable bound to a known form is known in conditions; the value it emits is unchanged.
- Produces: `(compile-conditional graph form statement array-allowed)`: compiles the chosen forms in place, as a body whose statements may `setf` where the conditional itself is a statement. The IR has no trace of the conditional.

- [ ] **Step 1: Write failing tests.** `if-chooses-branch`: `(if (> 3 2) (saw 100) (no-such-ugen))` compiles, and its IR equals that of `(saw 100)`; the same for each of the other five forms, including `otherwise`, `t`, key lists and a `cond` clause of several forms. `if-known-conditions`: every operator in S2; `(= (* 3 1/3) 1)` is true; a `let` variable; `(length x)` of an `:expand nil` input of width 1 and 4. `if-runtime-condition`: a parameter, an audio input, a state variable and `(sample-rate)` each give an error containing the condition, the name it depends on, and "SELECT". `if-number-condition`: `(if 0 1 2)` and `(if 1 1 2)` are errors that suggest `/=`. `if-no-value`: `(* 2 (when (> 1 2) 3))` is an error; `ecase` without a match lists its keys. `if-statements` (Review Focus 5). `loop-when-unchanged`: `loop`'s `when` still tests each iteration.
- [ ] **Step 2: Run.** Expected: FAIL. **Step 3: Implement**, with S2; bump `*compiler-version*`.
- [ ] **Step 4:** Repeat Task 5's comparison of emitted sources. Expected: identical apart from the hash.
- [ ] **Step 5: Run** `make test`, the workshop's tests and `make check-docs`. Expected: PASS. **Commit** `feat(compiler): if, when, unless, cond, case and ecase choose at compile time`.

### Task 7: Literal inputs; `define-ugen-family`

Per-task review: **yes** (compiler: template cache, propagation).

**Files:** Modify `lisp/src/compiler/defugen.lisp` (`normalize-ugen-input`, `ugen-template`, `ugen-call-arguments`, `compile-ugen-checked`), `ugens.lisp`, `propagate.lisp`, `wrap.lisp`, `lisp/measure/contracts.lisp`, `measurements.lisp` (`parse-ugen-spec`), `docs/spec.md` (S3), `defugen`'s docstring, the guide; `lisp/ugens-workshop/family.lisp`, `tests.lisp`. Test: `compiler-tests.lisp`, `contract-tests.lisp`, the workshop's tests.

**Interfaces:**
- Consumes: `known-value` (Task 6).
- Produces: input option `:one-of (value ...)`, with `:default` one of them or absent (the input is then required). It excludes `:range`, `:units`, `:type`, `:expand` and `:width`. Numbers match by `=`, and the body sees the value as written in the list. `ugen-metadata`'s inputs carry `:one-of`.
- Produces: templates keyed by (widths . literal values); `ugen-uses` is the union over every combination.
- Produces: `:literals (:mode :x4)` on `ugen-test-synthdef`; measurement specs take a literal input like any other, `(ugen-output '(my-shaper :mode :x4) n)`; contract tests run every check for each value of each literal input, the others at their defaults, and messages name the value; a `:reference` receives the value in the input's place.

- [ ] **Step 1: Write failing tests.** `literal-input-specialises`: a ugen with `(case mode (:plain a) (:x4 b))` compiles to the IR of a alone or b alone. `literal-input-errors`: a synth parameter, a value not in the list, a bad `:default`, `:one-of` with `:range`, an empty or repeated list, and 65 combinations each give an error naming the input; a keyword value given by position suggests `:mode :x4`. `literal-input-every-branch`: an unknown operator in the `:x4` branch is an error at `defugen`. `literal-input-numbers`: `(n :one-of (1 2 4))` works as a literal `loop` count and in `(* n x)`. `literal-input-propagation` (Review Focus 2), plus: a helper used only by the `:x4` branch, when redefined, rebuilds a synth that uses `:x4`. `literal-input-contracts`: a fault in the `:x4` branch alone fails the contract test, naming `:x4`.
- [ ] **Step 2: Run.** Expected: FAIL. **Step 3: Implement**, with S3.
- [ ] **Step 4: `define-ugen-family`:** a mode's `:documentation` sets `(documentation 'member 'ugen)`, replacing `:description` there; it no longer sets a function docstring. Its docstring says when a family is still worth it: modes that differ in inputs, `:reference`, `:latency` or `:characteristic`. The workshop's docstring runner also collects `ugen` documentation, so no example stops running (compare the counts).
- [ ] **Step 5:** The guide gains a section: a ugen with a `:one-of` mode, and `select` against `if`.
- [ ] **Step 6: Run** `make test`, the workshop's tests and `make check-docs`. Expected: PASS. **Commit** `feat(compiler): literal ugen inputs; ugen families use the ugen documentation type`.

### Task 8: Ranges that follow the sample rate

Per-task review: **yes** (range analysis sizes memory).

**Files:** Modify `lisp/src/compiler/params.lisp` (`normalize-param-range`, `freq`), `defugen.lisp`, `ranges.lisp`, `delays.lisp`, `emit.lisp`, `wrap.lisp`, `defsynth.lisp`, `ugen-library*.lisp` (`freq` inputs up to 24000 become `(:nyquist 1)`), `lisp/measure/contracts.lisp`, `docs/spec.md` (S4, S5, S7). Test: `ranges-tests.lisp`, `params-tests.lisp`, `contract-tests.lisp`.

**Interfaces:**
- Produces: `+min-sample-rate+` 8000 and `+max-sample-rate+` 192000 (replacing `+delay-check-sample-rate+`), exported.
- Produces: `(range-at range sample-rate)` → (values lo hi), doubles, exported: a range as written, evaluated in Lisp with the operations of the emitted code, bit for bit; `(:nyquist f)` is `(* (* f 1/2) sr)`. Where lo exceeds hi, hi is lo.
- Produces: `synthdef-param-info`'s `:range` holds the widest bounds, as doubles; a new `:range-form` holds the range as written when it uses the rate, else NIL. `Param_Desc`'s min and max are the widest bounds.
- Produces: bounds that use the rate are init-rate nodes, held in the synth's shared struct for Task 9. In range analysis `(sample-rate)` is [8000, 192000] and bounded.

- [ ] **Step 1: Write failing tests.** `range-at-known`: `(20 (min 20000 (:nyquist 0.98)))` gives 3920, 10804.5, 20000 and 20000 at 8000, 22050, 44100 and 192000 Hz, and equals the emitted bound bit for bit at each. `range-form-errors`: an unknown operator, a parameter in a bound, `:int` with `(:nyquist 1)`, and a low bound above the high one at 8 kHz only, whose message says 8000. `range-worst-case`: `(delay-l x t)` with t in `(0 (/ 480 (sample-rate)))` is sized from 480/8000 s; a low bound that falls with the rate is taken at 8 kHz. `no-recompile`: one hash, one library, right bounds at two rates. `contract-draws-at-rate`: at 44.1 kHz every drawn value is within that rate's range.
- [ ] **Step 2: Run.** Expected: FAIL. **Step 3: Implement**, with S4, S5 and S7; bump `*compiler-version*`.
- [ ] **Step 4: Mutation check:** analysis at 192 kHz only must fail `range-worst-case`.
- [ ] **Step 5: Run** `make test`. Expected: PASS; output bits at 44.1, 48 and 96 kHz unchanged. **Commit** `feat(compiler): parameter ranges that follow the sample rate`.

### Task 9: Parameters clamped to their range

Per-task review: **yes** (changes output bits; real-time code).

**Files:** Modify `lisp/src/compiler/emit.lisp` (LOAD's defaults, line 1051; START, 1090; `$set_param`, 1137; PROCESS events, 1332), `params.lisp` (`:clamp`), `defsynth.lisp`, `wrap.lisp`, `docs/spec.md` (S6), the guide. Test: `params-tests.lisp`, `measure-tests.lisp`, `e2e-tests.lisp`.

**Interfaces:**
- Produces: `:clamp` (T by default, or NIL) on a parameter and in `defparam-type`, the parameter's winning; an error on a parameter with no range, a `:bool`, an `:enum` or an array. `synthdef-param-info` gains `:clamp`.
- Produces: every write of a scalar parameter goes through one emitted procedure, `clamp_param(sh, i, value, current)`: CURRENT when VALUE is NaN, else VALUE held between the bounds. START compares with the image's value, not `Param_Desc.default_value`, since LOAD may have clamped the default.
- Test wrappers declare `:clamp nil`, so contract check 2 still sends infinities and 1e300 into the ugen itself.

- [ ] **Step 1: Write failing tests.** `clamp-special-values` (Review Focus 1). `clamp-before-convert`: a `db` parameter sent 60 gives `(db->amp 12)`. `clamp-kinds`: an `:int` in (0 7) sent 9 is 7, and a clamped default shows in `synthdef-param-info`. `clamp-off`: with `:clamp nil` an out-of-range value arrives bit for bit. `clamp-at-other-rates` (Review Focus 3). `clamp-engine-equals-harness`: the same out-of-range `set-param`, mid-block, renders bit-equal in the engine and the harness.
- [ ] **Step 2: Run.** Expected: FAIL. **Step 3: Implement**, with S6; bump `*compiler-version*`. An existing test that sends an out-of-range value on purpose gets `:clamp nil`; the report lists each by file:line.
- [ ] **Step 4: Mutation checks:** no clamp at START; no clamp on events; NaN passed through.
- [ ] **Step 5: Run** `make test` and the workshop's tests; then the Linux check. Expected: PASS. **Commit** `feat: parameters clamped to their range by default`.

### Task 10: Band-limited `saw` and `pulse`

Per-task review: **yes**. The kernel is the zero-latency one (Q8).

**This changes the output of every existing synth that uses `saw` or `pulse`** (Cian, 2026-12-23), so every use is listed and decided on, and `*compiler-version*` is bumped, so that no cached library keeps the old sound.

**Files:** Create `lisp/src/compiler/ugen-library-blep.lisp`, `tools/blep-coefficients.lisp`. Modify `ugen-library.lisp` (today's `saw` and `pulse` renamed `lf-saw` and `lf-pulse`), `lisp/measure/measurements.lisp` (docstring), `docs/spec.md` (S9, S10), and the tests, docstrings, guides and READMEs that need the naive bits (switched to `lf-saw`, `lf-pulse`). Test: `measure-tests.lisp`, `contract-tests.lisp`.

**Interfaces:**
- Produces: `lf-saw`, `lf-pulse`: today's bodies, references and output bits. `(saw freq)`, `(pulse freq width)`: `freq` in `(0 (:nyquist 1))`; `:output-range (-2.4 2.4)`, from the kernel's absolute integral, 2.362, which bounds the output for any input within ±1; `:characteristic (:fundamental freq)`; latency 0; each with a `:reference`.
- **The kernel:** a sinc of cutoff 0.40625 × the sample rate, 32 samples long, under a Kaiser window of β 9, at 512 points a sample, made minimum-phase by the real cepstrum and integrated to a step s from 0 to 1. For tap k (0 to 31), r_k(d) = 1 − s(k + d), 0 ≤ d ≤ 1, is fitted by a degree-6 polynomial (degree 4 reaches only −76 to −80 dB). `tools/blep-coefficients.lisp` writes the 224 coefficients as double literals into `ugen-library-blep.lisp`, so every platform compiles the same numbers.
- **`saw`,** at each sample, with dt = freq / sr and the phase as in `lf-saw`: the output is 2 · phase − 1 + queue[0] + c_0, then the queue moves up one place and takes c_1 … c_31. Here c_k = 2w · r_k(d) − 2dt · m_k; w is 1 when the phase wrapped on the way to this sample; d = phase / dt is the time since the wrap, in samples; m_k is r_k's mean. The second term is the ramp's own lag: without it the output has an offset that follows the frequency and reads as aliasing, and a constant offset in its place makes the start peak at 3.4.
- **`pulse`** uses the same queue with an edge up at each wrap and an edge down where the phase passes `width`, d = (phase − width) / dt (plus 1 / dt when it passed before a wrap in the same sample), clamped to [0, 1]. The level itself is phase < width at this sample, as in `lf-pulse`. An edge caused by a jump in `width` lands on the sample, and the first sample is never an edge (in the prototype it was one at width 0, which then rang to −1.38). (Changed 2026-12-24, after the review: `width` too moves in a straight line between samples, so an edge is where the phase and `width` cross, down or up, at d = (phase − width) / (dt − the change of `width`), and a jump in `width` no longer lands on the sample; taking `width` as constant over the sample left aliasing at −45 to −72 dB as soon as it moved.)

- [ ] **Step 0: List every use** of `saw` and `pulse` in a synth or ugen body: library, workshop, guides, READMEs, docstrings, spec examples and tests, by file:line, each marked "audio: stays, output changes" or "modulation, or a test of the naive bits: moves to `lf-saw`/`lf-pulse`", with the reason. The list goes in the report and in the PR description. `lisp/patterns/` and `lisp/sound/` are searched too but not edited; any use there goes in the note for the client track.
- [ ] **Step 1: Write failing tests.** `lf-names`: `lf-saw` and `lf-pulse` equal the old goldens bit for bit. `blep-coefficients-current`: the script gives the checked-in coefficients (exactly on macOS; if another platform's libm differs, report the difference before choosing a tolerance). `sweep-floor` (M3), whose clean saw is built from harmonics in the test. `saw-pulse-alias-sweep` (M1), `saw-pulse-alias-fixed` (M2), `saw-spectrum` (M4), `saw-shape` (M5): each prints its reading first. `pulse-edges` (Review Focus 4). `pulse-flat`: from 32 samples after an edge to the next, `pulse` at 100.3 Hz is exactly 1 or −1.
- [ ] **Step 2: Run.** Expected: FAIL. **Step 3: Implement,** move Step 0's modulation uses, and bump `*compiler-version*`. The contract tests pass, the bit-exact reference included.
- [ ] **Step 4: Measure** M1–M5 on macOS and Linux arm64, and the cost and SIMD gain at 1 and 4 channels. **Propose the final numbers to Cian and wait.** Then add the approved assertions, S9 and S10. `sweep-alias-energy`'s docstring gains the settings table; its defaults stay, since 3b2's approved assertions use them.
- [ ] **Step 5: Mutation checks:** cutoff at Nyquist, degree 4, and no lag term must each fail M1.
- [ ] **Step 6: Run** `make test`, the workshop's tests and `make check-docs`. Expected: PASS. **Commit** `feat: band-limited saw and pulse; the naive ones are lf-saw and lf-pulse`.
- [ ] **Step 7: Listening check 1 (Cian)**, below. Wait for the result before Task 11.

### Task 11: Intermodulation and zipper noise

Per-task review: no.

The 3b plan's Task 16, with its signatures and definitions unchanged.

**Files:** Modify `lisp/measure/measurements.lisp`, `package.lisp`, the guide. Test: `measure-tests.lisp`.

**Interfaces:**
- Produces: `(intermodulation signal sr f1 f2 &key (order 3))` → dB: the power at `|m·f1 ± n·f2|`, with m and n at least 1 and m + n ≤ ORDER, leaving out f1, f2 and their harmonics, relative to the power at f1 and f2.
- Produces: `(zipper-noise ugen-spec &key param from to (at 4800) (frames 48000) (cutoff 4000) (sample-rate *sample-rate*))` → dB: two runs on a 1 kHz sine, PARAM stepped at sample AT in one and ramped over 4800 samples in the other; the power of their difference above CUTOFF in the 4800 samples after AT, relative to the input's power. FROM or TO outside PARAM's range is an error.

- [ ] **Step 1: Write failing tests.** `imd-known-answer` (M6): tones at 1013.7 and 1187.3 Hz of amplitude 0.5, products at f2 − f1 and 2f1 − f2 of 0.005 and 0.002; the answer is `10 log10((0.005² + 0.002²) / (2 × 0.5²))`. Independent check: x + 0.01x² on the same tones, against its products worked out by hand. `zipper-known-answer` (M7): `(* in gain)` against a Lisp computation from the definition; a gain that ramps over 4800 samples.
- [ ] **Step 2: Run.** Expected: FAIL. **Step 3: Implement; measure; propose M6 and M7 and wait; add them.**
- [ ] **Step 4:** Extend the guide with both, on its own ugens. **Step 5: Run** `make test` and `make check-docs`. Expected: PASS. **Commit** `feat(measure): intermodulation and zipper noise`.
- [ ] **Step 6: Listening check 2 (Cian)**, below.

### Task 12: `IDEAS.md`, review and PR

- [ ] `lisp/ugens-workshop/IDEAS.md`: "`if` evaluates both branches" becomes `select`; the draft's `:mode` keyword can now be a literal input; `define-ugen-family` is optional.
- [ ] Whole-branch review on Opus; fix findings.
- [ ] macOS `make test`, `make check-docs` and the workshop's tests; the Linux check on nami-linux from a fresh clone; push; green CI, with its time against today's 8–10 minutes.
- [ ] PR description: what was done, what moved to 3b4, S1–S11, and the client-track note below. It states plainly that band-limited `saw` and `pulse` change the output of every existing synth that uses them, and gives Task 10's list of uses. Report to Cian and stop.

## Listening checks (Cian)

Load the client in SBCL from the repository root, then boot and mind the volume:

```lisp
(asdf:load-asd (merge-pathnames "lisp/nami-engine.asd" (uiop:getcwd)))
(asdf:load-system :nami-engine)
(in-package :nami)
(boot)
```

**1. After Task 10: naive against band-limited.** Each pair is 9 s of naive, then 9 s of band-limited, sweeping 100 Hz to 10 kHz:

```lisp
(defugen sweep-hz ()
  (fb (f) (select (= f 0) 100 (min 10000 (* f (exp (/ (log 100) (* 8 (sample-rate)))))))))
(defsynth sweep-lf-saw () (out 0 (let ((x (* 1/8 (lf-saw (sweep-hz))))) (list x x))))
(defsynth sweep-saw () (out 0 (let ((x (* 1/8 (saw (sweep-hz))))) (list x x))))
(defsynth sweep-lf-pulse () (out 0 (let ((x (* 1/8 (lf-pulse (sweep-hz) 0.23)))) (list x x))))
(defsynth sweep-pulse () (out 0 (let ((x (* 1/8 (pulse (sweep-hz) 0.23)))) (list x x))))
(let ((start (+ (now) 1/2)))
  (loop for name in '(sweep-lf-saw sweep-saw sweep-lf-pulse sweep-pulse)
        for at from start by 10
        do (free (play name :at at) :at (+ at 9))))
```

Listen for: in the naive runs, extra tones that fall while the sweep rises, and a rough, metallic top. In the band-limited runs, only the rising tone, just as bright low down, with no clicks and no jump in level.

**2. After Task 11: zipper noise.** A 225 Hz sine whose level steps every 50 ms for 5 s, first as sent, then smoothed by a one-pole at 10 Hz. (Not 220 Hz, as first planned: 50 ms is exactly 11 of its cycles, so every jump landed on a zero crossing.)

```lisp
(defsynth level-raw ((level :range (0 1) :default 0.1))
  (out 0 (let ((x (* level (sin-osc 225)))) (list x x))))
(defsynth level-smooth ((level :range (0 1) :default 0.1))
  (out 0 (let ((x (* (onepole level 10) (sin-osc 225)))) (list x x))))
(let ((start (+ (now) 1/2)))
  (loop for name in '(level-raw level-smooth)
        for at from start by 6
        for node = (play name :at at)
        do (loop for i below 100
                 do (set-param node :level (+ 0.1 (* 0.2 (mod i 2))) :at (+ at (/ i 20))))
           (free node :at (+ at 5))))
```

Listen for: a buzz of small clicks, 20 a second, in the first; the same wobble in level without clicks in the second.

## Note for the client track (Gemini)

Point 5 can be fixed as soon as 3b3 merges and not before, since `:hash` arrives with it.

> Engine plan 3b3 has merged. (1) A parameter with a range is now clamped to it inside the synth, so a pattern that sends a `freq` below 20 Hz plays 20 Hz; declare `:clamp nil` where that isn't wanted. (2) `synthdef-param-info` has two new keys, `:clamp` and `:range-form`; `:range` is still two doubles. (3) In `defsynth`, `if` now chooses at compile time and `select` per sample. (4) `saw` and `pulse` are band-limited, so every synth that uses them sounds different, and they peak above 1 (a held `saw` at up to 1.43; a held `pulse` at about 1.43, up to 1.7 where the pulse is only a few samples long and 1.9 above 5 kHz); the old ones are `lf-saw` and `lf-pulse`. Nothing in `lisp/patterns/` or `lisp/sound/` used the old forms on 2026-12-23; please check any synths added since. (5) `apply-synth` in `lisp/sound/src/stream.lisp` needs a change. A library built as a batch holds several synthdefs, and the engine used to run the first one whichever was asked for; running one without naming it is now an error, so `apply-synth` fails on a synthdef that was built in a batch (one built alone still works). Please keep the synthdef's hash (the second value of `build-synthdef`, the third of `ugen-test-synthdef`), pass it as `:hash` to both `open-synthdef-library` calls, and read the input count, output count and latency from that synthdef rather than from element 0 of `library-defs`. Add a test that builds two synthdefs with `build-synthdefs` and calls `apply-synth` on the second.
