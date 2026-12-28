# Nami Plan 3b4: Time Values, Stability Checks, Matrices, `solve-newton`, Integer SIMD — Implementation Plan

> **For agentic workers:** REQUIRED SUB-SKILL: Use superpowers:subagent-driven-development (recommended) or superpowers:executing-plans to implement this plan task-by-task. Steps use checkbox (`- [ ]`) syntax for tracking.

**Goal:** Finish the language types: synths can read the time, refuse to load when unstable, use small matrices and solve nonlinear equations; integer code and synths with delays run in SIMD.

**Tier:** Full (Opus implementers, a fresh agent per task, per-task reviews where marked, a whole-branch review at the end).

**Status:** approved by Cian 2026-12-24: the 11 tasks, the recommendations of Q1–Q8 with one condition on Q5 (existing ugens must not get slower beside a delay, Task 9), and the spec wording S1–S8. All 11 tasks are done, and merged as [#33](https://github.com/cianoc/nami/pull/33); the final timings against main are in [this comment on it](https://github.com/cianoc/nami/pull/33#issuecomment-8133977665).

**Where:** branch `plan-03b4-language-types`, in the worktree `.claude/worktrees/plan-03b3` (its name is from the previous plan). The prototypes for Tasks 8 and 9 are in the git-ignored `.superpowers/sdd/2026-12-24-plan-03b4-time-checks-solvers-simd/prototypes/`; its `README.md` says what each one is. They show the approach and are not code to copy in as it is.

**Architecture:**
- **Time values** are IR leaves computed from `Process_Ctx.sample_time`; `node-elapsed` also keeps the node's start in state.
- **Load checks** are evaluated in LOAD. The emitted code reports a failure through new `Load_Env` fields (ABI v6); the engine's loader formats the message.
- **Vectors and matrices** exist only while compiling: their elements are ordinary nodes, so ranges, rates, emission and SIMD need nothing new. `solve-newton` becomes one loop op with an early exit.
- **SIMD** changes only `emit.lisp` and `types.lisp`, and no output bit.

**Tech Stack:** Odin `dev-2026-12` (`tools/odin-version`); SBCL 2.6.11 (`tools/sbcl-version`) with ASDF, CFFI, Parachute; GNU make; GitHub Actions.

**Spec:** `docs/spec.md` ("Time inside synths", "Stability checks", "Numeric types", the ABI); the 3b plan's Tasks 10, 12, 13, 14 and D10–D12 (`2026-12-12-plan-03b-language-types.md`); `docs/roadmap.md`'s 3b4 row. Where this plan and the spec disagree, the spec wins, except for S1–S8 (approved).

## Decisions (Q1–Q8, approved 2026-12-24)

Each recommendation is approved as written, Q5 with a condition.

1. **Protocol version.** A failed check needs its own error kind, `load-check-failed`, and a new kind means a new protocol version. **Recommend:** v8 here; 3c's `:out-of-memory` moves to v9.
2. **`node-elapsed` before the exact start.** A node started at sample 1000.25 plays from sample 1000, where the exact answer is −0.25 samples. **Recommend:** 0 there, then 0.75 at sample 1001, so that `(sqrt (node-elapsed))` never gives NaN.
3. **A Newton step that is infinite or NaN.** The 3b plan doesn't say. **Recommend:** the step isn't taken and the lane stops where it is, so one overflow in `exp` can't put NaN into the output.
4. **Twice the lanes for 32-bit integers.** The spec promises it. In a micro-benchmark, 8 lanes gained only about 12% over 4, because `f64` values around them still need two registers per 4 lanes. **Recommend:** native vector code at today's lane counts, and the promise removed (S6).
5. **SIMD that loses at 2 to 4 channels.** Existing behaviour, found while measuring: division-heavy code can be slower in SIMD than scalar (table below: the integer bitcrusher takes 9.7 ns instead of 3.7 at 2 channels; the shaper 87 instead of 75 at 4). Task 8 narrows it for integers at 4 channels, not at 2; Task 9 brings it to ugens with delays that run scalar today. **Recommend:** no automatic choice in this plan; the guide says to compare with `simd-gain` and use `:simd nil`, and the roadmap gets a line for a per-region choice.
   **Cian's condition:** SIMD beside delays must not make any existing library or workshop ugen slower than today. They are measured before and after, on macOS and Linux, and the change is kept only where it isn't slower. The guide's advice is for users' own code. The prototype as it stands doesn't meet this: beside a delay at 4 channels, four `lpf` went from 11.7 to 12.8 ns. See Task 9.
6. **SIMD beside a runtime loop or local feedback.** Delays are prototyped and worth it. These two are not prototyped. **Recommend:** Task 10 measures first, and keeps each only where it is at least 1.2 times faster. Otherwise it goes back to the roadmap with its numbers.
7. **Setting a whole state array.** `(setf s v)` is an error today, but a state-space filter needs it. **Recommend:** allow it for a vector of the same length.
8. **`solve` on a singular matrix.** The 3b plan says NaN. Without a trap or a test per solve, the result is infinite or NaN depending on the right-hand side: `[1 2; 2 4]` gives infinities for (1, 1) and NaN for (1, 2). **Recommend:** say "infinite or NaN" (S4). **Corrected 2026-12-26:** when rounding hides that the matrix is singular, the result is finite, and may look ordinary (`[1 2 3; 4 5 6; 7 8 9]` with (1, 1, 1) gives −2.5, 4, −1.5). S4 now says so. No test or guide may treat the result as a sign that a matrix is singular.

## Rulings during implementation

From Cian, 2026-12-26, after Task 5:

1. S4's sentence on singular matrices is replaced (decision 8; S4 below has the new text), in the `defsynth` docstring too.
2. The spec's "Arrays" paragraph lists everything that takes an array: also `loop`'s `across`, `(setf s a)` of a whole state array and, for a vector, S4's operators. S4 defines "vector": an array whose length is a constant from 2 to 8, so a vector literal of that length is one, and an array parameter or input is not.
3. Task 6 tests a nearly singular derivative matrix and reports what happens (its Step 4). No step limit is added without asking Cian; if one is needed, propose it with its cost.
4. The Linux check runs on Tasks 1–5 before Task 9, so that a platform difference shows before the SIMD work.

From Cian, 2026-12-26, after Task 6:

5. `solve-newton` gets no step limit. A start held in state, with `exp` in f, can stick at a finite, wrong value for good after nearly singular samples, so it is clamped in the synth, as in `(max -4 (min 4 last))`. The `defsynth` docstring and `docs/guides/writing-ugens.md` say so, and what happens without it. Every example, test synth or library ugen that holds its start and has `exp` in f clamps it, unless it is about sticking. This holds for Task 7's section too. One test shows that a clamped start recovers; a measured number of samples in it goes to Cian first.
6. The stopping test is on the new x, not on the step. S5 says "before a step that would make x infinite or NaN" (text below changed). Output on the existing tests is bit-identical, and the cost is within 1% on the diode and vector cases.
7. The Linux check runs after Task 7 and is reported to Cian before any SIMD work, so before Task 8 (its Step 0; this replaces ruling 4's "before Task 9").

From Cian, 2026-12-26, after Task 7:

8. The branch is pushed and has a draft pull request before any SIMD work, so that CI's linux-amd64 checks Tasks 1–7 first. No SIMD code is committed until it passes. If a bit-for-bit test fails there, stop and tell Cian; don't loosen it.
9. The guide's two voltages, 9.68 (unfinished, from 0) and 0.65 (correct), are approved.
10. Task 8's code may be written while CI runs, but nothing is timed then. Its before and after timings are taken in the same quiet run, with "before" built from the last commit without SIMD. Tell Cian when they are ready to run: Cian keeps the other session idle for them.

From Cian, 2026-12-26, after Task 8's timings:

11. Task 8's vector code is kept as it is, with one known small loss: integer division at 2 channels on Linux arm64 (the bitcrusher, 3 to 4%). Scalar code is faster than both versions there; choosing it per region is a separate question. The timings:

    | ns per frame, before / after / scalar | 2 channels | 4 | 8 |
    |---|---|---|---|
    | Bitcrusher, macOS | 16.86 / 15.57 / 10.59 | 24.96 / 23.11 / 20.45 | 41.23 / 38.26 / 40.15 |
    | Bytebeat, macOS | 11.08 / 10.94 / 10.24 | 20.33 / 18.52 / 19.21 | 39.97 / 35.78 / 39.55 |
    | Bitcrusher, Linux | **15.28 / 15.87** / 10.86 | 23.83 / 23.24 / 20.52 | 42.49 / 39.05 / 41.51 |
    | Bytebeat, Linux | 11.37 / 11.10 / 10.35 | 20.38 / 18.65 / 19.12 | 41.09 / 36.63 / 40.36 |

    Medians of about 1,100 rounds in one run with the Mac quiet, before (`314a2e1`), after (`3e68fb6`) and scalar in turn; a second run agreed within 1%. All channels together, with the test oscillators and the writing of the output included, so they can't be compared with the prototypes' table below.
12. No library or workshop ugen uses integer `/`, `mod` or `rem`, so none has that loss. Checked in the code emitted for all 47 at 1, 2 and 4 channels, before and after Task 8: apart from helpers that are no longer emitted when unused, only `irand` changed, by one i64 to f64 conversion that is now a vector one.

From Cian, 2026-12-26, before Task 9:

13. Letting the compiler choose scalar code for a region where SIMD is slower is a follow-up after 3b4, not part of Task 9, and it starts with the first rule only. It is on the roadmap, unscheduled. (The rule below is replaced by ruling 18, after the timings it asked for.)
    - **The rule:** a per-sample region 2 channels wide with an 8 to 32-bit integer `/`, `mod` or `rem` is scalar. On arm64 only, until there are real amd64 timings.
    - **Estimate:** about 25 lines in the compiler, 10 of them a way to force SIMD, and 60 to 80 of tests. A cost table for regions that mix integer division with filters would bring the compiler part to 55 to 70 lines; it is not planned.
    - **It decides for whole regions, not node by node:** each crossing between vectors and lanes costs time. The bitcrusher before Task 8 was such a mix, and took 16.9 ns at 2 channels on macOS, against 15.6 all in vectors and 10.6 all scalar.
    - **Measurements it needs, before any code:** one quiet slot on macOS and Linux arm64, SIMD against scalar, at 2 and 4 channels: the bitcrusher alone, then with one `lpf`, four `lpf`, a `saw` and eight shapers. If the filters cost the same either way, the first rule is enough. Real amd64 timings before the rule applies there.
    - **Risks:** output can't change, since scalar and SIMD builds are bit-equal, so a wrong choice costs only speed. The 2-lane tests (`int-simd-edges`, `int-simd`, the contract tests at 2 channels) would silently compare scalar with scalar, so tests need a way to force SIMD, which is part of the cache hash too. On amd64, scalar integer division may be much slower than on arm64. It needs a new compiler version.
    - **What shows it is right:** the emitted code on both sides of the rule; the library's and workshop's emitted code unchanged (none divides integers, ruling 12); a table where the choice is never slower than the better of the two by more than the noise.
14. Delays, runtime loops and local feedback are judged separately: any one can be kept and another dropped. The delay gate covers every library and workshop ugen with a delay at 1, 2 and 4 channels, as well as Task 9's 8. The timed cases are listed for Cian before the slot is asked for. If delays need a rule, Cian is told first, and it is written as one function that ruling 13's follow-up can extend.
15. How the timings of Tasks 9 and 10 are judged (Cian, 2026-12-27). This replaces "the best of several runs" in Task 9 Step 5 and the 1.2 rule in Task 10 Step 2.
    - The figure is the median of same-round ratios. The best of several rounds is given as well for any case near a limit. "Slower" means slower than before by more than the noise, in both runs.
    - Runtime loops and local feedback are judged separately, and each at each channel count. SIMD is kept where the median gain over the cases is at least 1.2 times on both platforms and no case is slower. It can be kept at 4 and 8 channels and dropped at 2. If a few single cases are slower, they are listed and Cian decides.
    - The six sources are also timed into a 16-term `sum` loop, at 2, 4 and 8 channels.
16. After the timings (Cian, 2026-12-27): SIMD stays in regions with a delay line, a runtime loop or local feedback only where the region is wide because of vectors inside one channel, as in `saw` and `pulse`, not because it has many channels. Regions with none of the three stay as they are. One rule for all three parts, in `simd-region-p`. Local feedback at 1 channel is accepted at 1.16 times, since nothing gets slower and an exception would only add code. The gains of `freq-clamp` and `clamp` beside a delay are given up. No new timing is needed: `saw` and `pulse` must emit the code that was timed, and every other timed case the code from before (`c7e6b29`).

    **What was timed** (2026-12-27, 12:39 to 13:02, the Mac quiet, two runs on macOS arm64 and then two in the Linux arm64 VM; median ratios of about 700 rounds a run for delays): SIMD in every such region, `c7e6b29` against `fa96b7d` for delays and against the Task 10 prototype for the rest. "Slower" is beyond the noise in both runs (0.2 to 0.3% for delays).

    | Delays | Cases | Slower, macOS / Linux | Worst (after / before), macOS / Linux |
    |---|---|---|---|
    | 1 channel | 5 | 0 / 0 | none |
    | 2 | 58 | 25 / 26 | 1.12 / 1.15 |
    | 4 | 60 | 26 / 28 | 1.33 / 1.34 |
    | 8 | 58 | 20 / 23 | 1.13 / 1.05 |

    | Median gain (before / after), macOS / Linux | Loops | Slower, of all | Local feedback | Slower, of all |
    |---|---|---|---|---|
    | 1 channel | 1.40 / 1.26 | 0 / 0 of 2 | 1.16 / 1.16 | 0 / 0 of 2 |
    | 2 | 0.98 / 0.98 | 36 / 37 of 61 | 0.99 / 0.98 | 17 / 22 of 34 |
    | 4 | 1.01 / 1.00 | 28 / 30 of 63 | 0.99 / 0.97 | 18 / 21 of 34 |
    | 8 | 1.01 / 0.99 | 22 / 32 of 63 | 0.99 / 0.98 | 17 / 20 of 34 |

    **The `saw` and `pulse` cases among them,** which the rule keeps; none is slower:

    | Median gain, macOS / Linux | Delays | Loops | Local feedback |
    |---|---|---|---|
    | 1 channel | 1.40 / 1.30 | 1.40 / 1.26 | 1.16 / 1.16 |
    | 2 | 1.43 / 1.32 | 1.35 / 1.24 | 1.34 / 1.29 |
    | 4 | 1.34 / 1.34 | 1.25 / 1.22 | 1.49 / 1.32 |
    | 8 | 1.27 / 1.22 | 1.22 / 1.23 | 1.31 / 1.21 |

    Slower were mostly filters with moving inputs, `log-cosh`, and ugens that call log, exp or sine. The two runs agreed within 2.6%, but for one case (`sin-osc` at 2 channels into the comb, Linux: 7.7% apart, slower in both). Not timed: amd64, and synths with more than 8 channels.
17. Ruling 16's rule also needs a vector at least 32 wide inside one channel (Cian, 2026-12-27). Only vectors that wide were timed, and code 2 to 4 wide was often slower. Tests can force SIMD on narrower vectors, and only tests can. The Spec note's wording, the addition to "Synthdef identity" and both roadmap lines are approved and land with the code.
18. The follow-up after 3b4 (Cian, 2026-12-27) has a new rule, which replaces ruling 13's about integer division. Nothing in 3b4 changes for it. In ordinary regions (no delay line, runtime loop or local feedback) on arm64, use SIMD across channels only from 8 channels up, or for vectors at least 32 wide inside one channel. Scalar was faster in most other cases at 2 and 4 channels. Measure amd64 before applying it there. It is on the roadmap, unscheduled.

    **What was timed** (2026-12-27, 15:56 to 16:03, the Mac quiet, two runs on macOS arm64 and then two in the Linux arm64 VM; about 1,170 rounds a run): `8e0273a`, SIMD against scalar code, 34 cases at 2, 4 and 8 channels. Ugens with moving inputs, common chains, and ruling 13's bitcrusher cases. The figures are scalar time / SIMD time, so above 1 SIMD is faster. "Faster" is by more than 2%.

    | macOS / Linux | 2 channels | 4 | 8 |
    |---|---|---|---|
    | `saw` and `pulse`, 5 cases: median | 1.47 / 1.32 | 1.43 / 1.35 | 1.61 / 1.33 |
    | SIMD faster | 5 / 5 | 5 / 5 | 5 / 5 |
    | The other 29: median | 0.94 / 0.92 | 0.97 / 0.97 | 1.00 / 1.00 |
    | scalar faster | 19 / 19 | 16 / 15 | 3 / 10 |
    | SIMD faster | 0 / 2 | 3 / 3 | 7 / 10 |

    Every case, macOS / Linux. "Moving" is a cutoff that changes every sample; ugens alone have moving inputs:

    | Case | 2 channels | 4 | 8 |
    |---|---|---|---|
    | `pulse` | 1.32 / 1.24 | 1.33 / 1.24 | 1.33 / 1.23 |
    | `saw` | 1.48 / 1.38 | 1.43 / 1.35 | 1.44 / 1.33 |
    | `saw` into `crusher` | 1.47 / 1.32 | 1.45 / 1.35 | 1.61 / 1.37 |
    | `saw` into `lpf` | 1.51 / 1.33 | 1.49 / 1.35 | 1.68 / 1.36 |
    | `saw` into `lpf`, moving | 1.33 / 1.23 | 1.42 / 1.26 | 1.63 / 1.32 |
    | `adaa-1` | 0.93 / 0.91 | 0.91 / 0.99 | 0.98 / 1.04 |
    | `allpass-1` | 1.00 / 1.00 | 1.00 / 1.00 | 1.00 / 0.99 |
    | `ar-smoother` | 0.94 / 0.87 | 1.00 / 0.94 | 1.00 / 0.99 |
    | `bpf` | 0.85, 0.92 / 0.89 | 0.94 / 0.90 | 0.98 / 0.96 |
    | `env-follow-ar-peak` | 0.95 / 0.89 | 0.97 / 0.93 | 1.00 / 0.98 |
    | `env-follow-ar-rms` | 0.92 / 0.91 | 0.93 / 0.92 | 0.99 / 0.97 |
    | `hpf` | 0.94 / 0.88 | 0.95 / 0.92 | 0.99 / 0.98 |
    | `irand` | 1.00 / 0.99 | 1.00 / 0.98 | 0.99 / 0.99 |
    | `lf-pulse` | 1.00 / 1.01 | 1.04 / 1.04 | 1.03 / 1.04 |
    | `lf-saw` | 1.00 / 1.00 | 1.01 / 1.01 | 1.02 / 1.02 |
    | `lpf` | 0.92 / 0.89 | 0.93 / 0.92 | 0.98 / 0.96 |
    | `onepole` | 0.92 / 0.89 | 0.93 / 0.70 | 0.99 / 0.96 |
    | `phase-advance` | 1.00 / 1.00 | 1.00 / 1.00 | 1.00 / 1.00 |
    | `sin-osc` | 0.97 / 0.96 | 1.02 / 1.03 | 0.99 / 1.00 |
    | `thiran-1` | 0.94 / 0.94 | 0.93 / 0.93 | 0.94 / 0.94 |
    | `tpt-1pole` | 0.93 / 0.88 | 0.94 / 0.88 | 0.98 / 0.96 |
    | `workshop-lowpass` | 0.94 / 0.92 | 0.95 / 0.71 | 1.00 / 0.98 |
    | four `lpf` into `crusher` | 0.98 / 0.98 | 0.97 / 0.96 | 0.99 / 0.99 |
    | eight shapers into `crusher` | 0.87 / 0.87 | 0.86 / 0.86 | 1.32 / 1.33 |
    | `crusher` | 0.69 / 0.68 | 0.89 / 0.88 | 1.05 / 1.06 |
    | `hpf` into `lpf` | 0.99 / 0.99 | 0.99 / 0.99 | 1.00 / 1.02 |
    | `hpf` into `lpf`, moving | 0.91 / 0.91 | 0.98 / 0.95 | 0.99 / 0.99 |
    | `lpf` into `crusher` | 0.83 / 0.83 | 0.97 / 0.97 | 1.02 / 1.04 |
    | `lpf` into `lpf` | 0.99 / 0.99 | 1.00 / 1.00 | 0.99 / 1.00 |
    | `lpf` into `lpf`, moving | 0.91 / 0.91 | 1.00 / 1.00 | 0.93 / 0.96 |
    | `lpf` into `tanh-exp` | 1.01 / 1.00 | 0.98 / 1.00 | 1.05 / 1.05 |
    | `lpf` into `tanh-exp`, moving | 0.91 / 0.92 | 0.97 / 1.00 | 0.98 / 0.97 |
    | `lpf` into `tanh-fast` | 1.01 / 1.03 | 1.06 / 1.08 | 1.11 / 1.10 |
    | `lpf` into `tanh-fast`, moving | 0.92 / 1.12 | 0.95 / 0.98 | 1.00 / 1.04 |

From Cian, 2026-12-27, at the start of Task 11:

19. A ugen that itself makes 32 or more channels, and has a delay line, a runtime loop or local feedback, also gets SIMD: ruling 17's rule sees a vector at least 32 wide inside the ugen and can't tell channels from anything else there. It is left as it is. Such a ugen was not timed; the output is the same bits either way.
20. The whole-branch review (Task 11 Step 1) is run by Cian in a fresh session, after the rest of Task 11 is pushed and CI has passed. The pull request stays a draft until its fixes are in.
21. The review of `608e67e` (a comment on cianoc/nami#33) found nothing blocking. Its smaller findings, as Cian ruled: the 3b3 row of `roadmap.md`, undone by the first merge of main, is restored; `newton-ties` tests the slope taken for `abs` at 0 and for `min` and `max` of equal arguments, and the `defsynth` docstring states it; the guide says that a clamped start can still stick where the slope is almost 0. Two go on `docs/roadmap.md`: plain integers in a whole integer state array, and a wrong output of runtime loops that main has too, which is fixed first after the merge.
22. The sentence on ABI version 6 under "Versioning" (S3) is approved. The listening check (Task 11 Step 4) passed: no clicks, dropouts or sticking.

    The two runs agreed within 3%, but for `bpf` at 2 channels on macOS, whose two runs are both given. Not timed: amd64, more than 8 channels, and ugens without state, which on their own are vectorised across time.

Also in force: stop for Cian at each listening check, each measured-number proposal, each spec change beyond S1–S8, and at Task 9's results if SIMD beside delays has to be limited, even by a simple rule, or dropped.

## What the prototypes showed

macOS arm64, and Linux arm64 where given; 48 kHz, block 64; ns per frame for all channels together. Every SIMD run matched its scalar run bit for bit. The amd64 code has only been generated, never run: CI is its first test.

**Integer SIMD (Task 8)**, lane by lane as today / native / scalar:

| | 2 channels | 4 | 8 |
|---|---|---|---|
| Bitcrusher (i32 division, conversions), macOS | 9.7 / 8.8 / 3.8 | 11.1 / 9.3 / 6.7 | 13.5 / 10.5 / 13.0 |
| Bytebeat (shifts, `wrap-bits`), macOS | 4.2 / 3.7 / 3.4 | 6.7 / 4.6 / 5.6 | 12.9 / 8.1 / 12.3 |
| Bitcrusher, Linux | 8.0 / 8.9 / 3.8 | 9.7 / 9.4 / 6.8 | 13.7 / 10.6 / 13.2 |
| Bytebeat, Linux | 4.2 / 3.8 / 3.5 | 6.4 / 4.7 / 5.6 | 12.5 / 8.3 / 12.4 |

- i32 division through `f64` vectors and `f64`→i32 conversion: no mismatch in 80 million lanes each, on both.
- Plain filters and an LFSR cost about the same with and without explicit SIMD, probably because LLVM vectorises the scalar code itself.

**SIMD kept in a region with a delay line (Task 9)**, macOS, `delay-l` after the ugen, scalar (as today) / SIMD:

| | 4 channels | 8 |
|---|---|---|
| `saw` | 157.6 / 99.9 | 339.8 / 196.6 |
| Eight shapers (division) | 77.5 / 89.8 | 164.7 / 122.1 |
| Four `lpf` | 11.7 / 12.8 | 25.6 / 26.1 |

**Matrices (Task 5):** an unrolled `solve` with partial pivoting costs 9 ns per sample at 4 × 4 (205 nodes, 0.4 s to build), 30 at 6 × 6 and 67 at 8 × 8 (1,074 nodes, 1.0 s to build). Unrolling is therefore fine up to the spec's 8 × 8.

**Newton on a diode clipper (Task 6),** r = 2200, Is = 2.52e-9, vt = 0.04568:
- From 0, as in the 3b plan's example, it does **not** converge in 8 iterations above about 0.6 V, and overflows at 100 V. It needs 17 steps at 1 V, 59 at 3 V and 211 at 10 V. (Corrected 2026-12-26 from Task 7's measurements; this said "10 to 64 needed".)
- From the previous sample's solution it also fails (up to 58).
- From the smaller of |u| and vt·asinh(|u| / (2·r·Is)), with u's sign, it converges in at most 6, for 0.1 to 1000 V and 100 to 9000 Hz. The guide uses this start.

## Spec changes (each lands with its task's code)

- **S1 (Task 2), after the paragraph "Time inside synths":**
  > `(sample-time)` is the engine's sample counter, an `i64`; `(session-seconds)` is the same time in seconds. `(node-elapsed)`, or `(node-elapsed :seconds)`, is the time since the node's start, and `(node-elapsed :samples)` the same in samples. Both count from the exact, sub-sample start: a node started at sample 1000.25 reads 0.75 samples at sample 1001. At its first sample, which can lie just before the exact start, it reads 0.

  **Spec note:** beats and bars come with the clocks in plan 5; until then those units are a compile error.
- **S2 (Task 4), replacing "Stability checks":**
  > **Stability checks.** `(load-check test "message ~A" args...)` in a `defsynth` or `defugen` body is evaluated once, when the synthdef is loaded at the engine's sample rate. The test and arguments may use only numbers, `(sample-rate)` and values computed from them. If the test is 0 or NaN the load is refused: the client signals `stability-check-failed`, with the synthdef, the message and the sample rate, and the version loaded before keeps playing. The message takes `~A` and `~~` only, and at most 8 arguments. Several checks run in order, and the first to fail is reported.
- **S3 (Task 3), the ABI:** `Synth_Desc` gains `image_size: int`, "bytes of the initial state image: the state without its delay lines"; the comment on `load` gains "; reports a failed stability check in env". The version text says v6.
- **S4 (Task 5), after the first "Numeric types" paragraph:**
  > **Vectors and matrices.** A vector is an array whose length is a constant from 2 to 8: `(vec a b ...)`, whose elements are any one-channel values, a vector literal of that length such as `#(1 2 3)`, a state array of that length, or a `collect` that always gives that many. A longer or shorter vector literal is an array but not a vector here, and so is an array parameter or array input, whose length can change. `(mat (a b) (c d))` is a matrix of up to 8 × 8. `+ - * /` work element by element on equal shapes, or with a single number. `(aref v i)`, `(mref m i j)` with literal indices, `(identity-mat n)`, `(dot u v)`, `(mat* a b)`, `(transpose m)` and `(solve m v)` are the linear algebra. Shapes are checked when compiling. Operations run in the order of the textbook loops, row by row, and are never reordered. `solve` uses Gaussian elimination with partial pivoting; a singular matrix has no single answer: `solve` gives infinite or NaN values, or, when rounding hides that it is singular, finite ones, which may be very large or look ordinary. `(setf s v)` sets a whole state array from a vector of its length.
- **S5 (Task 6), after S4:**
  > **`solve-newton`.** `(solve-newton (lambda (x) f) x0 :max-iterations 8 :tolerance 1e-9)` finds x with f = 0 by Newton's method, from x0. x may be a vector, with f a vector of the same length. The compiler works out the derivative; `:derivative` replaces it. Each channel stops by itself, after the step whose size is below the tolerance (for a vector, every element's) or before a step that would make x infinite or NaN, so results don't depend on SIMD. `:max-iterations` is a literal up to 64. f has no memory: state, delays, feedback and random numbers in it are compile errors. The result is the last x, converged or not, so choose x0 with care.

  **Spec note:** `solve-newton` inside a runtime loop's body is a compile error, like a loop there.
- **S6 (Task 8):** in "Numeric types", "The widths exist for exact overflow behaviour rather than speed, although 32-bit integers also get twice the SIMD lanes of 64-bit ones" becomes "The widths exist for exact overflow behaviour, not speed". The Spec note on integer SIMD becomes: "integers use as many SIMD lanes as f64. 64-bit division and remainder, and shifts by a computed amount, run lane by lane."
- **S7 (Task 3), the protocol's error kinds:** `load-check-failed` (11): "a synthdef's stability check failed; the node field holds the index of the failing LOAD entry". Protocol v8.
- **S8 (Tasks 9, 10):** nothing in the spec changes unless one of these tasks leaves some regions scalar; then a Spec note says which regions run without SIMD across channels.

## Measured numbers

- From the approved 3b plan: `solve` on a 3 × 3 system within 1e-12 of the known solution; a 2-D Newton system within 1e-12 of its known root.
- Everything else is compared bit for bit. Costs and build times are reported, not asserted. Any further numeric limit is proposed to Cian first.

## Global Constraints

- **Odin:** `tools/odin-version` (`dev-2026-12`); synthdef flags from `tools/odin-flags-<os>`. `odin check engine/core -vet` stays clean.
- **SBCL:** exactly `tools/sbcl-version` (2.6.11). In the VM pass `SBCL=$HOME/sbcl/bin/sbcl`.
- **Exactness:** reference, golden, harness-vs-engine and SIMD-vs-scalar comparisons are bit-equal. No existing synthdef's output changes in this plan. If one does, stop and report; never loosen a comparison or regenerate a golden file.
- **No constant folding of emitted values,** and no reassociation.
- **Versions:** every change to emitted code bumps `*compiler-version*` (now 0.30.0). `SYNTH_ABI_VERSION` goes to 6 and `PROTOCOL_VERSION` to 8, once each, in Task 3.
- **RT safety:** no emitted code traps, allocates, locks or makes a system call. LOAD runs on the control thread.
- **Tests:** never weaken or skip one. Every fix has a mutation check: undo the fix, see its test fail, restore it. Spectral tests use frequencies off the bins. Reports name tests by file:line.
- **Spec changes:** S1–S8 only, in the same commit as their code.
- **Documentation:** every exported symbol has a docstring with an example. New operators are documented in `defsynth`'s docstring, as `select` is. `make docs` in the same commit, and `make check-docs` passes.
- **Workshop:** Cian asked for the two range changes in Task 1. No other task edits `lisp/ugens-workshop/`. Tasks 2, 5, 6, 8, 9 and 10 run `lisp/ugens-workshop/test.sh`; breakage is reported, not fixed.
- **Client track:** `lisp/patterns/` and `lisp/sound/` are off limits. Neither uses the new operator names as ugens (checked 2026-12-24).
- **Files:** stage by explicit path; never `.acousma-tabspaces-session.el`, `driver.dylib`, `nvim.log`, `odin-issue-draft.md` or `docs/superpowers/specs/report.pdf`.
- **Platforms:** macOS arm64, then Linux arm64 (nami-linux, `tools/linux-check.sh` from a fresh clone), then CI. Run targeted tests while working and `make test` once before each commit. Checks on a real audio device are Cian's.
- **Branch:** `plan-03b4-language-types`, one PR; Cian merges.

## Review Focus

1. **A check that fails in a library shared with other synthdefs** (a batch build): the others still load, and only the LOAD entry naming the failing one is refused. Task 3, `load-check-shared-library`.
2. **Redefining a playing synthdef so that its check fails:** the old version keeps playing, and the next `play` signals `stability-check-failed` again rather than playing stale code. Task 4, `load-check-redefinition`.
3. **A node that is reset and started again:** `node-elapsed` counts from the new start. Task 2, `node-elapsed-restart`.
4. **Newton with a zero derivative, or an `exp` that overflows,** in one channel of three: that channel stays finite and the other two keep their exact bits. Task 6, `newton-bad-step`.
5. **NaN and infinity converted to integers in vectors, and i32's minimum divided by −1:** the same as scalar, with no trap, on amd64 too. Task 8, `int-simd-edges`.

---

## Repository layout (new and changed)

```
docs/spec.md, docs/roadmap.md, roadmap.md                      # S1-S8; Tasks 1, 10, 11
lisp/ugens-workshop/helpers.lisp, building-blocks.lisp, tests.lisp  # Task 1
lisp/src/compiler/graph.lisp, loop-ir.lisp, ranges.lisp, emit.lisp  # Tasks 2, 4-6, 8-10
lisp/src/compiler/ugens.lisp                                   # reserved names (Tasks 2, 4-6)
lisp/src/compiler/linalg.lisp (new)                            # vectors, matrices (Task 5)
lisp/src/compiler/newton.lisp (new)                            # differentiation, solve-newton (Task 6)
lisp/src/compiler/defugen.lisp                                 # whole-array setf (Task 5)
lisp/src/compiler/types.lisp                                   # integer vector helpers (Task 8)
engine/abi/abi.odin, engine/core/{loader,control,protocol}.odin # Task 3
engine/testdata/abi_v5, engine/testdata/failing_check (new)    # Task 3
harness/harness.odin, lisp/measure/harness.lisp                # Tasks 2-4
lisp/src/protocol.lisp, nodes.lisp, package.lisp               # Tasks 3, 4
lisp/tests/linalg-tests.lisp (new); other lisp/tests/*         # all
docs/guides/writing-ugens.md                                   # Tasks 4, 7, 8
```

---

### Task 1: Workshop ranges and roadmap

Per-task review: no.

**Files:** Modify `lisp/ugens-workshop/helpers.lisp:54`, `lisp/ugens-workshop/building-blocks.lisp:293`, `docs/roadmap.md`, `roadmap.md`. Test: `lisp/ugens-workshop/tests.lisp`.

- [ ] **Step 1: Write the failing test** `ranges-follow-nyquist` (workshop): the `freq` input of `hz->pole` and of `phase-advance` has the range (0, Nyquist) at 44.1, 48 and 96 kHz: 0 to 22050, 24000 and 48000.
- [ ] **Step 2: Run** `lisp/ugens-workshop/test.sh`. Expected: FAIL at 44.1 and 96 kHz.
- [ ] **Step 3: Implement:** both ranges become `(0 (:nyquist 1))`. If a docstring gives the range as a number, correct it.
- [ ] **Step 4:** Roadmaps: 3b3 is done (Dec 24, cianoc/nami#30). In 3c's row, `:out-of-memory` moves to protocol v9 (Q1). "Extra windows" is already marked done; leave it.
- [ ] **Step 5: Run** `lisp/ugens-workshop/test.sh` and `make check-docs`. Expected: PASS. **Commit** `workshop: hz->pole and phase-advance follow Nyquist; roadmap: 3b3 done`.

### Task 2: Time values

Per-task review: **yes** (node start and reset).

**Files:** Modify `graph.lisp`, `ugens.lisp`, `loop-ir.lisp`, `ranges.lisp`, `emit.lisp`, `defsynth.lisp` (docstring), `harness/harness.odin`, `lisp/measure/harness.lisp`, `docs/spec.md` (S1). Test: `lisp/tests/types-tests.lisp`, `lisp/tests/e2e-tests.lisp`.

**Interfaces:**
- Produces: operators `(sample-time)` → i64, sample rate class, no state; `(session-seconds)` → f64(sample-time) / sample-rate; `(node-elapsed &optional (unit :seconds))`, unit `:seconds` or `:samples`, → f64. The names are reserved.
- Produces: IR leaves `:sample-time` (`ctx.sample_time + i64(i)`; range 0 to 2^63 − 1) and `:node-elapsed` (samples; seconds divides by the rate). A synthdef using `:node-elapsed` has two extra state fields, the start's sample and its fraction, set in the node's first `process` call from `ctx.sample_time + ctx.start` and `ctx.start_frac`, and a flag that they are set. All three are in the state image, so `reset` clears them.
- Produces: `:sample-time n` on `start-synthdef-instance` and `run-synthdef`: the instance's counter at its first frame (default 0), through a new harness export `ah_set_time(inst, sample_time: i64) -> i32`, an error once the instance has started.

- [ ] **Step 1: Write the failing tests:**
  - `time-values`: a node started at 1000.25 gives `(node-elapsed :samples)` 0 at sample 1000, 0.75 at 1001 and 1.75 at 1002; `(node-elapsed)` equals those divided by 48000; `(session-seconds)` at 1001 is 1001/48000. The same bits come from the harness and from the engine offline.
  - `time-values-late`: from sample 10⁹ + 1, `(session-seconds)` equals `(/ (float n 1d0) 48000d0)` bit for bit for 1000 samples, and `(node-elapsed :samples)` still counts 0, 1, 2.
  - `node-elapsed-restart`: run 100 frames, reset, start again: the count restarts at 0.
  - `node-elapsed-blocks`: the same output at block sizes 1, 64 and 512, with the start in mid-block.
  - `time-value-errors`: `(node-elapsed :beats)` is a compile error naming plan 5; a `defugen` named `sample-time` is refused.
  - `int-counter` (types-tests), which plays a bytebeat, also runs with `(sample-time)` in place of its counter, against the same reference.
- [ ] **Step 2: Run** the types and e2e suites. Expected: FAIL, unknown operator.
- [ ] **Step 3: Implement;** add S1. Every pass that dispatches on an op (`node-width`, `node-element`, `node-inputs`, `node-rate-classes`, `compute-ranges`, graphviz) needs both leaves.
- [ ] **Step 4: Run** `make test`. Expected: PASS. **Commit** `feat(compiler): sample-time, session-seconds and node-elapsed`.

### Task 3: ABI v6 and protocol v8: failed checks, and the state image's size

Per-task review: **yes** (the ABI, the protocol, unloading).

**Files:** Modify `engine/abi/abi.odin`, `engine/core/loader.odin`, `engine/core/control.odin`, `engine/core/protocol.odin`, `harness/harness.odin`, `emit.lisp` (descriptor), `build.lisp:18`, `lisp/src/protocol.lisp`, `lisp/measure/harness.lisp`, `docs/spec.md` (S3, S7). Create `engine/testdata/abi_v5`, `engine/testdata/failing_check`. Test: `engine/tests/abi_test.odin`, `engine/core/{loader,control,protocol}_test.odin`, `lisp/tests/measure-tests.lisp`.

**Interfaces:**
- Produces, appended to `Load_Env`: `failed: b32`, `check_control: cstring` (static in the library), `num_check_args: int`, `check_args: [8]f64`. Appended to `Synth_Desc`: `image_size: int`.
- Produces: `load_library(path, env, out, failed: ^[dynamic]Failed_Check, known)`, with `Failed_Check :: struct {name: string, message: string}` (both owned by the caller). A def whose check fails is freed, isn't put in `out` or registered, and is reported there; the library's other defs load as usual. Each `load` call gets a fresh copy of `env`. The message is formatted before the library can be closed; a library with no def left is closed.
- Produces: message formatting: `~A` takes the next argument, `~~` is a tilde. An argument that is a whole number below 1e15 prints as an integer, any other as `%.6g`, NaN and infinity as `NaN`, `+Inf`, `-Inf`.
- Produces: `Error_Kind.load_check_failed = 11` (`:load-check-failed`). LOAD_SYNTHDEF replies with it when any entry's failure is a check: the node field holds the index of the first such entry, and the message is that entry's check message, followed by the other entries' problems, if any, in today's format. Nothing is bound, as today.
- Produces: `ah_open` fails when any def's check fails, with the message `<name>: <message>`. `ah_state_equals_image` compares `image_size` bytes with the image and requires every state byte after them to be 0. `state-equals-image-p` then accepts synthdefs with delay lines; `delay-lines-synthdef` goes.

- [ ] **Step 1: Write the failing Odin tests:** `load-check-shared-library` (fixture `failing_check` holds two descriptors, one failing below 40 kHz): at 22050 Hz one def loads, `failed` holds one message, and unloading the good def closes the library; at 48 kHz both load. `load_check_reply`: a LOAD of three entries whose second fails its check replies kind 11, node 1, and binds nothing; the same LOAD without that entry succeeds. `check_message_format`: 22050 → `22050`, 0.015419501 → `0.0154195`, NaN, `~~`. `abi_v5` is refused; `SYNTH_ABI_VERSION` is 6 and `PROTOCOL_VERSION` 8.
- [ ] **Step 2: Write the failing Lisp test:** `state-equals-image-refuses-delay-lines` becomes `state-equals-image-delay-lines`: true for a delay synthdef after `prepare`, false after rendering noise, true after `reset`; and false when only a line's sample differs (a delay whose State fields are back at their initial values).
- [ ] **Step 3: Run** `odin test engine/core` and the measure suite. Expected: FAIL.
- [ ] **Step 4: Implement;** add S3 and S7. Every fixture and the client move to v6 and v8.
- [ ] **Step 5: Run** `make test`. Expected: PASS. Mutation checks: skip the zero check on the lines; reuse one `env` for every def. Each fails a test. **Commit** `feat(engine): ABI v6, load checks and the state image's size; protocol v8`.

### Task 4: `load-check`

Per-task review: **yes** (propagation).

**Files:** Modify `graph.lisp`, `ugens.lisp`, `defugen.lisp`, `emit.lisp`, `nodes.lisp`, `package.lisp`, `lisp/measure/harness.lisp`, `docs/guides/writing-ugens.md`, `docs/spec.md` (S2). Test: `lisp/tests/compiler-tests.lisp`, `lisp/tests/server-tests.lisp`, `lisp/tests/measure-tests.lisp`.

**Interfaces:**
- Consumes: Task 3's `Load_Env` fields, error kind and `ah_open` message.
- Produces: the statement `(load-check test control &rest args)` in `defsynth` and `defugen` bodies. CONTROL is a literal string. TEST and ARGS must be init-rate. Compile errors: a test or argument that is not init-rate (naming the form), a directive other than `~A` or `~~`, a count of `~A` that differs from the arguments, more than 8 arguments. Checks are roots in the IR, so an unused value isn't dropped with its check; they are emitted at the end of LOAD in source order, and the first failure wins. In a ugen called several times, equal checks run once.
- Produces: condition `stability-check-failed`, a subclass of `synthdef-load-refused` (so existing handlers catch it), with `stability-check-failed-message` and `stability-check-failed-sample-rate`; both exported.

- [ ] **Step 1: Write the failing tests:**
  - `load-check-rate`: a string model with `(load-check (< (* c (/ 1 (sample-rate))) dx) "dx ~A is below the minimum ~A" dx (/ c (sample-rate)))`, c = 340, dx = 0.01: it plays at 48 kHz. At 22050 Hz `play` signals `stability-check-failed`, whose message is `dx 0.01 is below the minimum 0.0154195` and whose rate is 22050; no node starts.
  - `load-check-harness`: `open-synthdef-library` at 22050 signals `harness-error` with that message.
  - `load-check-redefinition`: at 22050, a playing synthdef redefined with a failing check keeps its old sound (bit-equal to an undisturbed run); the next `play` signals; defining a valid version plays again.
  - `load-check-order`: of two failing checks the first is reported; NaN as the test fails.
  - `load-check-errors`: each compile error above.
- [ ] **Step 2: Run.** Expected: FAIL. **Step 3: Implement;** add S2, and a short section on checks to the guide, with the string model as its tested example.
- [ ] **Step 4: Run** `make test`. Expected: PASS. **Commit** `feat: load-phase stability checks`.

### Task 5: Vectors and matrices

Per-task review: no.

**Files:** Create `lisp/src/compiler/linalg.lisp`, `lisp/tests/linalg-tests.lisp`. Modify `graph.lisp`, `ugens.lisp`, `defugen.lisp` (`compile-setf`), `lisp/nami-engine.asd`, `docs/spec.md` (S4).

**Interfaces:**
- Produces: `(vec a b ...)`, 2 to 8 elements, returns an `array-value` of constant length (D11). `(mat (a b) (c d))` returns a `matrix-value` (`rows`, `cols`, `elements` row-major; each dimension 1 to 8), a compile-time value like `array-value`.
- Produces: `+ - * /` on equal shapes or with one number (unary `-` too); `mref` with literal indices; `identity-mat`; `dot`; `mat*` (matrix by matrix, matrix by vector); `transpose`; `solve`. Names reserved. Shape errors name the operator and both shapes. A matrix where a number is expected (`out`, a ugen input, a condition) is a compile error suggesting `mref`.
- Produces: `(setf s v)`, S a state array and V a vector of its length: every element of V is computed before any element of S is set.
- Order of operations: sums run left to right starting from the first product (no leading 0). `solve` eliminates column by column; the pivot is the first row with the largest absolute value, swapped with `select`; then back substitution from the last row.

- [ ] **Step 1: Write the failing tests:**
  - `linalg-operations`: each operator, at sizes 2, 3 and 8, equals a Lisp reference bit for bit on noise.
  - `solve-known`: a 3 × 3 system with a known solution is within 1e-12, and one that needs a row swap (a zero in the first pivot) also solves.
  - `solve-singular`: `[1 2; 2 4]` gives non-finite values for (1, 1) and (1, 2), without a trap.
  - `state-space-filter`: a 4 × 4 `x ← A x + B u, y = C·x`, with `(setf x ...)`, matches its reference; at width 3, SIMD equals scalar.
  - `linalg-errors`: shape mismatches, sizes 1 and 9, a computed `mref` index, a matrix sent to `out`, `(setf s v)` with the wrong length.
- [ ] **Step 2: Run** the new suite. Expected: FAIL. **Step 3: Implement;** add S4. No new IR op: elements are ordinary nodes.
- [ ] **Step 4: Run** `make test`. Expected: PASS. Report cost and build time of `solve` at 4, 6 and 8. **Commit** `feat(compiler): small vectors and matrices`.

### Task 6: `solve-newton`

Per-task review: **yes** (derivative rules, freezing).

**Files:** Create `lisp/src/compiler/newton.lisp`. Modify `graph.lisp`, `ugens.lisp`, `loop-ir.lisp`, `loops.lisp`, `ranges.lisp`, `emit.lisp`, `lisp/nami-engine.asd`, `docs/spec.md` (S5). Test: `lisp/tests/linalg-tests.lisp`.

**Interfaces:**
- Consumes: Task 5's `vec`, `matrix-value` and `solve`.
- Produces: `(solve-newton (lambda (x) f) x0 &key (max-iterations 8) (tolerance 1d-9) derivative)`. For a vector X the Jacobian is a matrix and the step is `(solve J f)`; `:derivative` then returns a matrix.
- Produces: one step: compute f, f′ and step = f / f′. If any element of x − step would be NaN or infinite, the lane stops with x unchanged; the operator's documentation says so. Otherwise x ← x − step, and the lane stops if every |step| < tolerance. The emitted loop leaves early once the lane has stopped. Lanes run one after another, as carried loops do today.
- Derivative rules (dx = 1; a zero derivative adds no node, a factor of 1 no multiplication), written in this order because the bits depend on it: a·b → da·b + a·db; a/b → (da − (a/b)·db)/b; sqrt → da/(2·y); exp → y·da; log → da/a; sin → cos(a)·da; cos → −(sin(a)·da); tan → (1 + y·y)·da; abs → `(select (>= a 0) da (- da))`; min, max and select → `select` on the operation's own choice; floor and comparisons → 0. y is the operation's own result. Integer operations on x are a compile error naming the operation.

- [ ] **Step 1: Write the failing tests:**
  - `newton-diode`: v − u + 2·r·Is·sinh(v/vt), written with `exp`, with the constants above and x0 = 0, matches a Lisp reference with the same steps and stopping rule bit for bit, on a sine of 0.1 to 10 V at 997.3 Hz. (It doesn't converge everywhere from there. The test is about the bits.)
  - `newton-converged`: with the asinh start, `:max-iterations` 8 and 64 give the same bits from 0.1 to 1000 V.
  - `newton-derivative`: `:derivative` with the same expression as the automatic one gives the same bits; each rule is also checked against a Lisp version of its formula.
  - `newton-vector`: x² + y² = 4 and x·y = 1, from (2, 0.6), is within 1e-12 of its root.
  - `newton-bad-step`: in one channel of three, f′ = 0 and then an overflowing `exp`; that channel is finite, and the others equal a run without it.
  - `newton-simd`: width 3 equals three single runs.
  - `newton-errors`: `z1`, `fb`, a delay, state, `white-noise` or an integer operation on x in f; `:max-iterations` 0, 65 or computed; a vector f of the wrong length; `solve-newton` in a runtime loop's body.
- [ ] **Step 2: Run.** Expected: FAIL. **Step 3: Implement;** add S5. The result's range is unbounded (source `:newton`), so using it as a delay time asks for `:max`.
- [ ] **Step 4: A nearly singular derivative matrix (Cian, 2026-12-26).** It can give a step that is huge but finite, which the rule on infinite and NaN steps doesn't catch. Run a vector `solve-newton` whose derivative matrix is nearly singular at some samples and well behaved at later ones, once with x0 computed afresh each sample and once with x0 the last sample's solution held in state. Report what the output does at those samples, and whether it recovers afterwards, in how many samples. Don't add a step limit: if one seems needed, propose it to Cian with its cost in ns per sample, and stop. Any new assertion on a measured number is proposed to Cian too.
- [ ] **Step 5: Run** `make test`. Expected: PASS. Mutation checks: give the quotient rule a wrong sign; drop the infinite-step test; stop before applying the last step. Each fails a test. **Commit** `feat(compiler): solve-newton, differentiated by the compiler`.

### Task 7: The guide's nonlinear ugen

Per-task review: no.

**Files:** Modify `docs/guides/writing-ugens.md` (a section after "A comb filter on a delay line", before "An equation solver that holds its last answer", which Task 6 added). Also the small leftovers of the reviews of Tasks 4 and 6 (`t4a`, `t4b`, `t6a` to `t6g` in the ledger), in the guide, `loops.lisp`, `newton.lisp` and `linalg-tests.lisp`.

- [ ] **Step 1:** Write the section "A diode clipper: `solve-newton`": the circuit's equation in one paragraph; the `defugen`, with r, Is and vt as above and the asinh start written with `log` and `sqrt`; why it doesn't start at 0, showing the unconverged result at 10 V; its Lisp reference; its contract tests; its THD and alias energy, read as in the earlier sections.
- [ ] **Step 2: Run** the guide tests, then `make check-docs`. Expected: PASS. **Commit** `docs: a diode clipper with solve-newton`.

### Task 8: Native integer SIMD

Per-task review: **yes** (exactness).

**Files:** Modify `types.lisp` (`emit-integer-helpers`), `emit.lisp` (`typed-expression`), `docs/guides/writing-ugens.md` (Q5's advice on `simd-gain`), `docs/spec.md` (S6), `docs/roadmap.md` (Q5's line). Test: `lisp/tests/types-tests.lisp`.

**Interfaces:**
- Produces: at today's lane counts (2 and 4), vector code for `:neg :abs :min :max`, comparisons, `:if`, `:wrap-bits`, `:ash` by a literal, conversions (f64 to and from every integer type, and between integer types), and `:/ :mod :rem` for 8 to 32 bits, through f64 vectors. 64-bit division, `mod` and `rem`, and shifts by a computed amount, stay lane by lane.
- The scalar signed→unsigned barrier (`opaque_<t>`) stays; vector conversions don't use it.
- Only the helpers a synthdef uses are emitted.

- [ ] **Step 0: The Linux check for Tasks 1–7 (Cian, 2026-12-26),** before any change in this task: `tools/linux-check.sh` in nami-linux, from a fresh clone of the branch. It includes `library_is_open` in `loader_test.odin` and `test_harness_load_check_closes_library`, which use a per-OS `RTLD_NOLOAD` value. Expected: PASS; fix or report any difference from macOS first. Report the result to Cian before starting Step 1.
- [ ] **Step 1: Write the failing test** `int-simd-native`: the emitted code of a width-4 bitcrusher (i32 division) and bytebeat calls no lane-by-lane helper.
- [ ] **Step 2: Write** `int-simd-edges` (it passes today, and must keep passing): for every integer type at widths 2, 3, 4 and 8, each operation above equals scalar bit for bit on its type's minimum, maximum, −1, 0, 1 and neighbours, all pairs; conversions from f64 on NaN, ±infinity, ±0, ±0.5, each limit and one ulp either side of it, and 2^53 + 1 for 64-bit types; `wrap-bits` at 1, the width − 1 and the width; shifts by 0, ± (width − 1), ± width and beyond.
- [ ] **Step 3: Run.** Expected: Step 1's test fails, Step 2's passes. **Step 4: Implement;** add S6.
- [ ] **Step 5: Run** `make test` on macOS and the types suite in the Linux VM (LLVM 20, the version with the signed→unsigned bug). Expected: PASS. Mutation checks: drop the saturation; drop the −1 case; use the wrong shift for a signed type. Report `simd-gain` for the bitcrusher and bytebeat at 2, 4 and 8 channels on both. **Commit** `perf(compiler): native integer SIMD`.

### Task 9: SIMD kept beside a delay line

Per-task review: **yes** (the emitter).

**Files:** Modify `emit.lisp` (`simd-region-p`, `simd-node-p`, `emit-simd-region`). Test: `lisp/tests/delay-tests.lisp`, `lisp/tests/compiler-tests.lisp`.

**Interfaces:**
- Produces: a region with delay lines is a SIMD region, wherever Step 5's gate allows it. Its `:delay` nodes are computed lane by lane, as `:input` is; values cross between vectors and lanes at their edges. Regions with a runtime loop or local feedback are still scalar.

- [ ] **Step 1: Write the failing test** `delay-region-simd`: the emitted code of `(delay-l (saw (list ...4 pitches)) 1/100 :max 1/50)` contains vector code for the `saw`.
- [ ] **Step 2: Write** `delay-simd-exact` (passes today, must keep passing): at widths 2, 3, 4, 5 and 8, SIMD equals scalar bit for bit for `delay-n`, `delay-l`, a feedback comb (the delay's input depends on its output), a delay whose time varies per channel, and two delays in series. Run at block sizes 1 and 64.
- [ ] **Step 3: Run.** Expected: Step 1's fails. **Step 4: Implement.**
- [ ] **Step 5: The gate (Cian's condition on Q5).** Measure every built-in and workshop ugen before and after the change, on macOS and Linux arm64, at 2, 4 and 8 channels: in its own test wrapper, if its emitted code changed, and followed by `delay-l` in one synth. Alternate the two builds and keep the best of several runs, as `simd-gain` does. Measure the old build against itself the same way: that spread is the noise, and "slower" means slower by more than it. Rerun anything near the limit with more frames.
  - Nothing slower: keep the change for all regions with delay lines.
  - Something slower: keep the change only where nothing is, by a simple rule on the region, such as its channel count or the operations in it, and measure again under that rule. Regions outside it stay scalar, exactly as today. The rule goes into `simd-region-p`'s docstring and S8's Spec note.
  - No simple rule passes: leave the change out, and give Cian the numbers.
- [ ] **Step 6: Tests follow the rule.** `delay-region-simd` uses a region that the rule keeps in SIMD and, if some stay scalar, also checks that one of those has no vector code. `delay-simd-exact` stays as written.
- [ ] **Step 7: Run** `make test` and the workshop's tests. Expected: PASS. The report has the whole before-and-after table for both platforms, with the noise. **Commit** `perf(compiler): keep SIMD in regions with delay lines`.

### Task 10: SIMD beside a runtime loop and local feedback

Per-task review: **yes**, if anything is kept.

**Files:** as Task 9, plus `docs/roadmap.md` or `docs/spec.md` (S8) for anything dropped. Test: `lisp/tests/loops-tests.lisp`, `lisp/tests/delay-tests.lisp`.

**Interfaces:**
- Consumes: Task 9's crossing between vectors and lanes.
- Produces, for what is kept: loops, `solve-newton` included, run as they do today, and only the nodes outside them are vectors; in a region with local feedback, nodes are vectors within each chunk.

- [ ] **Step 1: Prototype and measure, before any test:** scalar against SIMD at 4 and 8 channels, macOS and Linux, for a `saw` followed by (a) a runtime `sum` loop, (b) the diode clipper of Task 7, (c) a local-feedback comb.
- [ ] **Step 2: Apply Q6's rule** to loops (a and b) and local feedback (c) separately: keep one only where it is at least 1.2 times faster on both platforms (for example, only at 8 channels), and otherwise leave the region as today. Task 9's gate applies here too: no built-in or workshop ugen gets slower. Record the numbers in the ledger. If neither is kept, do Step 5's documentation only.
- [ ] **Step 3: Write the tests** for what is kept: `loop-region-simd`, `feedback-region-simd` (vector code is emitted) and `loop-simd-exact`, `feedback-simd-exact` (equal to scalar bit for bit at widths 2, 3, 4, 5 and 8, blocks 1 and 64; loops with counts 0, 1 and the maximum; a loop whose terms use a channel's value and whose result feeds that channel). **Run.** Expected: the first kind fails.
- [ ] **Step 4: Implement.** Run `make test`. Expected: PASS. **Commit** `perf(compiler): keep SIMD beside <what was kept>`.
- [ ] **Step 5:** Anything dropped gets a roadmap line with its numbers, and S8's Spec note. **Commit** `docs: SIMD regions left for later`.

### Task 11: Reviews, platforms and the pull request

- [ ] **Step 1:** Whole-branch review on the most capable model, then one round of fixes.
- [ ] **Step 2:** `make test`, `make check-docs`, the patterns, sound and workshop suites on macOS; then `tools/linux-check.sh` from a fresh clone in the VM. Suites that don't share a cache run at the same time.
- [ ] **Step 3:** Repeat Task 9's gate on the finished branch against main. Compare `tools/bench-build.sh` with main: a synthdef that uses none of the new features should build as fast as before. Report the numbers.
- [ ] **Step 4:** Give Cian one real-time check, about a minute: the diode clipper on a stereo `saw` into a delay, sweeping the drive. Listen for clicks and dropouts; report the engine's late-callback and underrun counts.
- [ ] **Step 5:** `docs/roadmap.md` and `roadmap.md`: 3b4 done. `lisp/ugens-workshop/IDEAS.md`: if this plan supplies a prerequisite listed there, add that helper with tests, as `AGENTS.md` asks; none is listed today.
- [ ] **Step 6:** Finish the draft PR's description and mark it ready: what was done, what moved, the spec notes, protocol v9 for 3c, anything the client track needs to know (new error kind and condition). Cian merges.
