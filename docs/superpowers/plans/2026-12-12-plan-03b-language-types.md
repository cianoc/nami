# Nami Plan 3b: Language Types Implementation Plan

> **For agentic workers:** REQUIRED SUB-SKILL: Use superpowers:subagent-driven-development (recommended) or superpowers:executing-plans to implement this plan task-by-task. Steps use checkbox (`- [ ]`) syntax for tracking.

**Goal:** The synth language gains its types: integers and bitwise operations, typed and ranged parameters (arrays included, with the syntax design's array rule), range analysis, `loop`, delay lines, `local-feedback`, small vectors and matrices with `solve-newton`, load-phase stability checks, seeded random ugens, time values, and band-limited `saw` and `pulse`. The engine-client API is documented to the documentation rule, with a README and a getting-started guide.

**Architecture:**
- **Lisp compiler** (`lisp/src/compiler/`): `value-type` gains an element type (`:f64` or an integer type) and a kind (scalar, array, matrix) beside its width (Tasks 3, 5, 13). New files: `types.lisp` (numeric types, conversions, integer ops), `params.lisp` (`defparam-type`, typed parameters), `ranges.lisp` (interval analysis), `loops.lisp` (the `loop` subset), `delays.lisp` (delay lines, `local-feedback`), `linalg.lisp` (vectors, matrices, `solve-newton`). The loop IR gains a runtime-loop region (Task 7) and variable-size state (Task 8).
- **ABI v3 and protocol v6** (Tasks 4, 5, 11, 12): `Param_Desc` gains a kind and a maximum length. Array values travel in parameter events and in start arguments. `Start_Args` gains the node's seed, and `Load_Env` gains a failure message.
- **Measure** (`lisp/measure/`): alias energy over a sweep, intermodulation and zipper noise (Tasks 15, 16).
- **Docs:** a shared docs-tooling system, docstrings for every export of `nami` and `nami-engine/measure`, generated reference pages checked by CI, `lisp/README.md` and `docs/guides/engine-getting-started.md` (Tasks 1, 2).

**Tech Stack:** Odin `dev-2026-12` (`tools/odin-version`), `base:intrinsics` SIMD lanes (integer lanes included); SBCL 2.6.11 with ASDF, CFFI, bordeaux-threads, uiop, Parachute, named-readtables (docs tooling only); GNU make; GitHub Actions.

**Spec:** `docs/spec.md`, sections "The language" (feedback, arrays and loops, numeric types, delay lines, parameters, other built-ins), "Compiler pipeline and IR" (stages 3 and 6), "Nodes" (three-phase init, stability checks), "Time, scheduling and clocks" (time inside synths) and "Testing and measuring ugens". Also `docs/superpowers/specs/2026-12-11-nami-syntax-design.md`, decision 2 (lists expand, vectors don't). Where this plan and the spec disagree, the spec wins unless this plan says "Spec note".

## Decisions (approved by the user, 2026-12-12)

All twelve recommendations were approved, with the additions noted under D1 and D2. Building starts when the user says P2a has merged.

- **D1. Split (approved).** Part A (Tasks 1–9, plus Task 9a, the writing-ugens guide, added 2026-12-15) is plan 3b with its own branch and PR. Part B (Tasks 10–16) is plan **3b2**, built on its own branch after 3b merges, with its own PR. Both roadmaps already show the split (committed with this plan).
- **D2. Integer semantics (spec change, Task 3).** Odin's integer division traps on zero, and float-to-int casts of NaN or of out-of-range values are undefined in LLVM. Neither may happen on the RT thread. Proposed spec wording, appended to "Numeric types":
  > Integer arithmetic wraps on overflow. Division, `mod` and `rem` by zero give 0. For every signed width, the most negative value divided by −1 wraps to itself, and its `mod` or `rem` by −1 gives 0 (both trap in hardware on x86). `(ash x n)` shifts left for positive n and right for negative n (arithmetic for signed types, logical for unsigned); a shift of the type's width or more gives 0, or −1 for a negative signed value shifted right. Converting a float to an integer type truncates toward zero and saturates at the type's limits; NaN gives 0. An integer literal takes the type of the integer operand it meets, and is a compile error if it does not fit. An integer and a float combine as floats. Two different integer types combine only through an explicit conversion such as `(i32 x)`. Any value reaching an f64 context (`out`, a ugen input) is converted to f64.

  **Added by the user:** the MIN / −1 and MIN `mod`/`rem` −1 cases for every signed width (i8, i16, i32, i64), tested on arm64 (macOS, nami-linux) and amd64 (CI), scalar and SIMD. A Spec note: `:debug` builds (3e) should report integer division by zero, since the safe 0 can hide bugs.
- **D3. Array parameters (spec change, Task 5).** Proposed: `(freqs :type (array :max 16) :default #(400 800 1200))`. An array parameter has a fixed maximum length and a current length, which is the length of the vector last sent (0 to max). A longer vector is an error naming the parameter and the maximum. The element type is f64, or an integer type with `(array :max 16 :element i32)`. On the wire one parameter carries a count and that many values, set atomically at one sample offset. `(length freqs)` is the current length.
- **D4. Parameter types (spec note, Task 4).** `buffer` and `bus` types wait for 3c, which creates buffers and buses; until then using them is a compile error naming plan 3c. `:convert` names a ugen (`#'db->amp` names the ugen `db->amp`), inlined at the parameter's input, so the conversion runs only when the parameter changes. Metadata (curve, units, description) stays in Lisp; the engine receives kind, range, default and maximum length. The built-in types' ranges and defaults (Task 4) are my proposals: the spec names the types only.
- **D5. Loop syntax (Task 7).** `:max` sits after the `for` clause: `(loop for i below nharm :max 32 sum ...)`. A constant count lowers to multichannel expansion: that is SIMD across iterations for free, through 3a's SIMD across channels. A runtime count with a maximum becomes a real Odin loop with state sized to the maximum, so CPU scales with the current count (the spec's rule). It runs in groups of SIMD lanes with a scalar tail, which is the 3a carry-over "SIMD across loop iterations". A count above the maximum is clamped; a negative or NaN count is 0.
- **D6. Shared docs tooling (Task 1).** The pattern track's `nami-patterns/doc-tools` already runs docstring examples and writes reference pages, but it assumes the package name is the system name (the engine's package is `nami` and its system `nami-engine`). Recommendation: move it to a shared system, `nami-doc-tools` in `lisp/tools/`, with a `:page-name` argument; `nami-patterns/doc-tools` becomes a thin system depending on it. This edits three pattern-track files (`nami-patterns.asd`, `test.sh`, the doc-tests system), so the pattern session should rebase after it lands. The alternative is an engine-only copy, which duplicates about 450 lines.
- **D7. Band-limited oscillators (Task 15).** Today's naive `saw` and `pulse` become `lf-saw` and `lf-pulse`, keeping every output bit; the spec's own example already uses `lf-pulse`. `saw` and `pulse` become band-limited with a minimum-phase BLEP (minBLEP: zero latency, 32 zero crossings) rather than polyBLEP, because polyBLEP leaves aliasing near −40 dB at high frequencies, and rather than a centred BLEP, which would give an oscillator 16 samples of latency. The spec's example asserts −90 dB alias energy over a 100–10000 Hz sweep. I'll measure first and then propose the asserted number to you (rule: new assertions on measured numbers are proposed first).
- **D8. Random numbers (Task 11).** xoshiro256**, the generator `lisp/measure/signals.lisp` already uses, so `white-noise` in a synth matches the measure package's `white-noise` exactly: a known-answer test. The node seed is splitmix64 of (global seed, node ID), or `:seed` when given to `play`. Each random ugen call gets its own stream from (node seed, call index), so calls vectorise independently and adding a call does not change the others. The global seed is `(boot :seed n)` (default 0) and `(set-random-seed n)`. The client reads it back with `(server-seed)`, which the pattern player uses as its default session seed.
- **D9. Delay ugens (Task 8).** `delay-n`, `delay-l` and `delay-c` (none, linear and cubic interpolation, time in seconds), as in SuperCollider. **Spec note:** a delay time beyond its maximum is clamped now, but "reported once" waits for 3e's synth logging, which is the first channel from synth to client.
- **D10. `solve-newton` derivatives (Task 14).** The compiler differentiates `f` in forward mode over the IR (every expression op has a rule), so users never write a derivative. `:derivative` overrides it. The iteration runs to `:max-iterations`, and a lane freezes once it converges, so SIMD and scalar results match bit for bit.
- **D11. Vectors are short arrays (Task 13).** A vector is a constant-length array (length 2 to 8); matrices are their own kind (up to 8 × 8). This needs no third collection type.
- **D12. Stability checks (Task 12).** `(load-check test "message ~A" args...)` in a defsynth or defugen body: TEST must be init-rate. A failure refuses the load with `stability-check-failed`, which names the synthdef, the formatted message and the sample rate.

## Scope

In this plan, Part A (Tasks 1–9 and 9a): docs of the existing API, README and guide; numeric types; typed parameters and `defparam-type`; arrays and array parameters with the array rule; range analysis; `loop` with `:max` and SIMD across iterations; delay lines; `local-feedback`.

Part B (Tasks 10–16): time values; seeded random ugens; stability checks; vectors, matrices and `solve-newton`; band-limited `saw` and `pulse` with alias energy over a sweep; intermodulation and zipper-noise measurements.

Not in this plan: `node-elapsed` in beats and bars, `beat-position` and other clock values (plan 5); buffers, buses and `buffer`/`bus` parameter types (3c); reporting a clamped delay time and `:debug` bounds checks (3e); oversampling, so delay sizes use k = 1 until plan 4 (the formula keeps k); per-bin arrays (4).

**Spec notes (temporary shortcuts, each removed by the plan named):**
- **Integer division by zero** gives 0 silently; `:debug` builds should report it (plan 3e) because the safe 0 can hide bugs (Task 3).
- **`buffer` and `bus` parameter types** are a compile error naming plan 3c until 3c lands (Task 4).
- **A delay time beyond its maximum** is clamped, not reported, until 3e's synth logging (Task 8).
- **`node-elapsed`** takes only `:seconds` (default) and `:samples` until plan 5's clocks (Task 10).
- **Delay sizes** use oversampling factor k = 1 until plan 4 (Task 8).
- **Parameter metadata in the engine** is kind, range, default and maximum length; curve, units and description stay in Lisp until plan 9a's schema-generated bindings and OSC need them (Task 4).

**Spec changes in this plan** (each proposed above, landing with its task's code): D2 integer semantics (Task 3); D3 array parameters (Task 5); D5 loop `:max` placement and count clamping (Task 7); D7 `lf-saw`/`lf-pulse` naming (Task 15); D8 per-call random streams and the seed API (Task 11); D12 `load-check` (Task 12).

## Global Constraints

- **Odin:** `tools/odin-version` (`dev-2026-12`); synthdef flags from `tools/odin-flags-<os>`. Emitted code imports only `engine:abi` and `base:intrinsics`, and declares libm functions directly.
- **SBCL:** exactly `tools/sbcl-version` (`2.6.11`); every other version is refused. In the VM pass `SBCL=$HOME/sbcl/bin/sbcl`.
- **Exactness:** reference, golden, harness-vs-engine and SIMD-vs-scalar comparisons are bit-equal. No task may change an output bit of an existing synthdef (the naive oscillators keep their bits under their new names). If one does, stop and report; never loosen a comparison or regenerate a golden file. No constant folding in Lisp.
- **Versions:** every change to emitted code bumps `*compiler-version*`. `SYNTH_ABI_VERSION :: 3` from Task 4 (the `Param_Desc` stride changes; old libraries are refused by version and rebuilt by hash). `PROTOCOL_VERSION :: 6` from Task 5; later protocol changes in this plan bump it again.
- **RT safety:** no emitted code traps, allocates, locks or makes a system call. Integer division, shifts and float-to-int conversions follow D2 in scalar and SIMD code alike.
- **Documentation rule:** every exported symbol has a docstring saying what it does, its arguments and its return value, with at least one example under `Examples:` (or `Examples (engine):` when it needs a running engine), run as tests. `docs/reference/nami-engine.md` and `docs/reference/nami-engine-measure.md` are generated by `make docs`, and `make check-docs` (run by CI) fails when they are stale. From Task 1, every task documents the symbols it exports in the same commit. Use the cl-api-docs skill for docstrings, cl-readme for the README and cl-tutorial for the guide.
- **Spectral measurements:** every one has a test with a non-bin-centred input and a known answer.
- **Measured assertions:** a new test assertion on a measured number (alias energy, cost ratios) is proposed to the user with the measurement before it is added.
- **Standing rules:** the spec is the source of truth; spec changes are approved first and land with the code; never weaken or skip a test; stage files by explicit path; never stage `.acousma-tabspaces-session.el`, `driver.dylib`, `nvim.log`, `odin-issue-draft.md` or `docs/superpowers/specs/report.pdf`.
- **Platform:** macOS arm64 first, then Linux arm64 (nami-linux: `tools/linux-check.sh`, then `lisp/patterns/test.sh` and `test.sh engine`, from a fresh clone) and Linux amd64 (CI).
- **Tests:** Parachute for Lisp, `core:testing` for Odin, from the repository root with `make test`. Run targeted tests while working and `make test` once before each task's commit. Real-time and loopback checks need the user's audio hardware; give the user the command instead of running it.
- **Process:** Full tier: a fresh implementer per task, a review after each, and a whole-branch review on Opus at the end. 3b on `plan-03b-language-types` and 3b2 on its own branch, one PR each, no pushes to main.

## Review Focus

1. **Integer edge cases in SIMD and scalar code:** x / 0, x mod 0, the most negative value / −1 and its `mod`/`rem` −1 at every signed width, shifts of 64 and more and of negative amounts, and NaN, ±inf and 1e300 converted to `i32` and `u8`. Expected: the D2 values, no trap, and SIMD output equal to scalar output. Test in Task 3.
2. **Array parameters at their edges:** an empty vector, one exactly at `:max`, one longer than `:max`, a list or a number sent to an array parameter, a vector sent to an f64 parameter, and an array set mid-block. Expected: lengths 0 and max work; the rest are errors naming the parameter (the number case suggests `#(…)`); a mid-block set takes effect at its sample offset with all elements at once. Tests in Task 5.
3. **A runtime loop count of 0, −3, NaN, max + 5, or one that changes at an offset inside a block.** Expected: 0, 0, 0 and max iterations, the new count from its offset on, and no read past the state sized to max. Test in Task 7.
4. **A delay time that is negative, NaN, beyond its maximum, or ranged but driven out of range by its parameter, at 44.1, 48 and 96 kHz.** Expected: clamped to [0, max] (NaN gives 0), never a read outside the line, and a line sized for each rate. Test in Task 8.
5. **Range analysis on division by an interval that contains 0, on `sqrt` and `log` of an interval that reaches below 0, and on a stateful ugen's output.** Expected: unbounded, never a wrong finite bound; a delay fed from such a value is a compile error that names that source and suggests `:max` or a ranged type. Test in Task 6.

---

## Repository layout (new and changed)

```
lisp/tools/nami-doc-tools.asd, doc-tools.lisp, reference.lisp   # shared docs tooling (Task 1)
lisp/README.md                                    # engine-client README (Task 2)
docs/guides/engine-getting-started.md             # tutorial (Task 2)
docs/guides/writing-ugens.md                      # guide (Task 9a; extended in Tasks 11, 14–16)
docs/reference/nami-engine.md, nami-engine-measure.md   # generated (Task 1 onward)
lisp/src/compiler/types.lisp       # numeric types, conversions, integer ops (Task 3)
lisp/src/compiler/params.lisp      # defparam-type, typed parameters (Tasks 4, 5)
lisp/src/compiler/ranges.lisp      # range analysis (Task 6)
lisp/src/compiler/loops.lisp       # the loop subset (Task 7)
lisp/src/compiler/delays.lisp      # delay lines, local-feedback (Tasks 8, 9)
lisp/src/compiler/linalg.lisp      # vectors, matrices, solve-newton (Tasks 13, 14)
lisp/src/compiler/ugen-library.lisp       # lf-saw, lf-pulse, band-limited saw, pulse (Task 15)
lisp/src/compiler/ugen-library-random.lisp   # random ugens (Task 11)
engine/abi/abi.odin, engine/core/protocol.odin, control.odin, loader.odin   # Tasks 4, 5, 11, 12
harness/harness.odin               # seed, array args, load failures (Tasks 5, 11, 12)
lisp/measure/measurements.lisp     # sweep alias energy, intermodulation, zipper noise (Tasks 15, 16)
lisp/tests/types-tests.lisp, params-tests.lisp, ranges-tests.lisp, loops-tests.lisp,
           delay-tests.lisp, linalg-tests.lisp, random-tests.lisp, docs-tests.lisp
```

---

# Part A

### Task 1: Shared docs tooling and the existing API documented

**Files:**
- Create: `lisp/tools/nami-doc-tools.asd`, `lisp/tools/doc-tools.lisp`, `lisp/tools/reference.lisp` (moved from `lisp/patterns/tools/`, generalised), `lisp/tests/docs-tests.lisp`, `docs/reference/nami-engine.md`, `docs/reference/nami-engine-measure.md`
- Modify: `lisp/patterns/nami-patterns.asd` (the `doc-tools` system depends on `nami-doc-tools` and keeps its name and package as nicknames), `lisp/patterns/test.sh` (loads the new asd), `lisp/nami-engine.asd` (a `nami-engine/doc-tests` system), every file under `lisp/src/` and `lisp/measure/` that defines an export (docstrings), `Makefile` (`docs`, `check-docs`; `test` runs the doc examples), `.github/workflows/ci.yml` (`make check-docs`)
- Test: `lisp/tests/docs-tests.lisp`, `lisp/patterns/tools/tests/doc-tools-tests.lisp` (unchanged, must still pass)

**Interfaces:**
- Produces: package `nami-doc-tools` exporting the current `nami-patterns/doc-tools` functions unchanged, plus `(write-reference system-name path &key package page-name)`. PACKAGE defaults to the package named like the system; PAGE-NAME defaults to the system name. For the engine: `(write-reference "nami-engine" … :package "NAMI")` writes a page titled `nami-engine`.
- Produces: `make docs` regenerates both engine pages; `make check-docs` regenerates them into a temporary directory and fails with a diff if they differ from the committed ones.

- [ ] **Step 1: Write failing tests** in `docs-tests.lisp`: `no-undocumented-exports` (`(undocumented-exports "NAMI")` and the same for `"NAMI-ENGINE/MEASURE"` are empty: every export has a docstring with an `Examples` header); `doc-examples-run` (`run-doc-examples` over both packages, plain examples, all pass); `doc-examples-engine` (the engine examples, on the `:null` driver); `reference-up-to-date` (the generated pages equal the committed files byte for byte).
- [ ] **Step 2: Run** `make test-lisp`. Expected: FAIL (about 190 undocumented exports).
- [ ] **Step 3: Move the tooling** and add `:package`/`:page-name`. Run `lisp/patterns/test.sh` and `lisp/patterns/test.sh docs`; expected: the tests pass and `git diff docs/reference/nami-patterns.md docs/reference/nami-play.md docs/reference/nami-syntax.md` is empty.
- [ ] **Step 4: Write the docstrings** (cl-api-docs skill), one commit per source file is fine. Examples that boot use `(boot :driver :null)` and `quit`. Conditions document their readers.
- [ ] **Step 5: Run** `make docs`, then `make test`. Expected: PASS. Then `make check-docs`. Expected: exit 0.
- [ ] **Step 6: Commit** `docs(engine): shared docs tooling; every export of nami and nami-engine/measure documented`.

### Task 2: README and getting-started guide

**Files:**
- Create: `lisp/README.md`, `docs/guides/engine-getting-started.md`
- Modify: `README.md` (links to both; keeps build prerequisites), `lisp/tests/docs-tests.lisp`

- [ ] **Step 1: Write the failing test** `engine-guide-examples`: `(run-guide-examples "docs/guides/engine-getting-started.md" :engine t :system "nami-engine")` passes.
- [ ] **Step 2: Write `lisp/README.md`** (cl-readme): what the engine client does, install (pointing to the root README's prerequisites), a first example (boot, defsynth, play, set-param, free, quit), where the reference and guide are.
- [ ] **Step 3: Write the guide** (cl-tutorial): one realistic task, run at the REPL. Boot, define a filtered saw with parameters, play two notes at scheduled times, change a parameter while it plays, write a ugen with `defugen`, measure its response with `measure-response`, and render offline to WAV. Every block except boot runs on `:null` in the test.
- [ ] **Step 4: Run** `make test`. Expected: PASS. **Step 5: Commit** `docs(engine): README and getting-started guide`.

### Task 3: Numeric types and integer operations

**Files:**
- Create: `lisp/src/compiler/types.lisp`, `lisp/tests/types-tests.lisp`
- Modify: `graph.lisp` (`value-type` gains `element`; `node-width` stays; new `node-element`), `loop-ir.lisp`, `emit.lisp` (integer types and lanes), `defugen.lisp` (`(state (x 0 :type u32))`), `ugens.lisp` (`*compiler-version*`), `docs/spec.md` (D2 wording)

**Interfaces:**
- Produces: element types `:f64 :i8 :i16 :i32 :i64 :u8 :u16 :u32 :u64`; `(value-type-element vt)`.
- Produces: language forms `(f64 x) (i8 x) … (u64 x)` (conversions, D2 semantics); integer `+ - * / neg abs min max`, `(mod a b)` (sign of divisor, as CL), `(rem a b)`, `(logand a b …) (logior …) (logxor …) (lognot a) (ash a n)`, `(wrap-bits x n)` (keep the low N bits, N a literal 1–64, sign-extended for signed types: a 17-bit LFSR is `(wrap-bits (… u32 …) 17)`); comparisons on integers give f64 1 or 0, as today.
- Produces: new IR ops `(:convert element a)`, `(:mod a b)`, `(:rem a b)`, `(:logand a b)`, `(:logior a b)`, `(:logxor a b)`, `(:lognot a)`, `(:ash a n)`, `(:wrap-bits a n)`; arithmetic ops keep their names and take their element type from their operands (D2 promotion).
- Produces: `(ir-value-types ir)` returns `value-type`s carrying the element.

- [ ] **Step 1: Write failing tests:**
  - `int-min-div`: for each of `i8 i16 i32 i64`, MIN / −1 is MIN, and MIN `mod` −1 and MIN `rem` −1 are 0, both as constants (init rate) and as parameters (block rate) and per sample, scalar and at SIMD widths 2, 3 and 4. It must pass on macOS arm64, nami-linux (arm64) and CI (amd64, where `idiv` traps).
  - `int-promotion`: `(+ (i32 x) 1)` is `:i32`; `(+ (i32 x) 1.5d0)` is `:f64`; `(+ (i32 x) (u8 y))` is a compile error naming `i32` and `u8`; `(+ (u8 x) 300)` is a compile error naming 300 and `u8`.
  - `int-reference`: a synth computing each D2 case per sample (`/`, `mod`, `rem`, `ash` by −70 … 70, `wrap-bits` at 1, 17 and 64 bits, conversions of NaN, ±inf, 1d300, −0.5d0 and 2.5d0 to `i32`, `u8` and `i64`) matches a Lisp reference bit for bit, through the harness.
  - `int-simd`: the same synth at widths 2, 3 and 4 equals the scalar build bit for bit.
  - `int-counter`: a bytebeat defugen counting samples in `(state (n 0 :type i64))` and outputting `(/ (f64 (logand (* n (logand (ash n -8) 42)) 255)) 128d0)` matches a Lisp reference for 48000 samples. (Task 10 adds the same synth written with `(sample-time)`.)
  - `int-state`: an LFSR defugen (`u32` state, taps 17 and 14, `wrap-bits` 17) gives the reference's sequence for 2¹⁷ samples and repeats with period 2¹⁷ − 1.
  - `f64-unchanged`: the hashes and outputs of the existing test synthdefs are unchanged except through `*compiler-version*` (outputs bit-equal).
- [ ] **Step 2: Run** `make test-lisp`. Expected: FAIL.
- [ ] **Step 3: Implement.** Emit integer division and remainder through emitted helpers that test the divisor: a divisor of 0, and a divisor of −1 for signed types, never reach the hardware instruction (scalar: `b == 0 → 0`, `b == -1 → wrapping negation` for `/` and `0` for `mod`/`rem`; SIMD: `select` with the divisor replaced by 1 in those lanes), shifts through a clamped count, and float-to-int as `select(isnan, 0, cast(clamp(x, lo, hi)))`. Add the D2 wording to the spec.
- [ ] **Step 4: Run** `make test`. Expected: PASS. **Step 5: Commit** `feat(compiler): integer types, bitwise operations and wrap-bits`.

### Task 4: Typed parameters and `defparam-type` (ABI v3)

**Files:**
- Create: `lisp/src/compiler/params.lisp`, `lisp/tests/params-tests.lisp`
- Modify: `graph.lisp` (`parse-params`), `defsynth.lisp`, `emit.lisp` (`Param_Desc`), `nodes.lisp` (`param-value` checks by kind), `engine/abi/abi.odin`, `engine/core/loader.odin`, `harness/harness.odin`, `lisp/measure/harness.lisp`, `lisp/src/package.lisp`

**Interfaces:**
- Produces: parameter syntax `(name default)` (unchanged: f64, no range) or `(name &key type default range curve units description)`; RANGE and the others override the type's.
- Produces: `(defparam-type name &key base range curve units default description convert)`: BASE is `:f64` (default), `:int`, `:bool` or `(:enum key …)`; CURVE is `:lin`, `:exp` or `:db`; CONVERT is a ugen designator (`'db->amp` or `#'db->amp`) of one input, inlined at the parameter. Returns NAME. `(find-param-type name)`.
- Produces: built-in types, with these exact values: `freq` (range 20–20000, `:exp`, "Hz", default 440); `db` (−90–12, `:db`, "dB", default 0, convert `db->amp`); `amp` (0–1, `:lin`, default 1); `pan` (−1–1, `:lin`, default 0); `midinote` (`:int`, 0–127, default 60); `ms` (0–10000, "ms", default 10); `seconds` (0–3600, "s", default 1); `beats` (0–1024, "beats", default 1); `bool` (`:bool`, default nil). New ugens `db->amp` (10^(x/20), with x ≤ −90 dB giving 0) and `amp->db`.
- Produces: `(synthdef-param-info name)` → list of plists `(:name "freq" :index 0 :kind :f64 :type freq :default 440d0 :range (20d0 20000d0) :curve :exp :units "Hz" :description nil)`. `synthdef-params` is unchanged.
- Produces: ABI v3 `Param_Desc :: struct { name: cstring, default_value, min, max: f64, kind: u32, max_length: int }`, with `PARAM_F64 :: 0`, `PARAM_INT :: 1`, `PARAM_BOOL :: 2`, `PARAM_ENUM :: 3`, `PARAM_ARRAY :: 4`. A parameter without a range has min −inf and max +inf.
- Produces: in the synth, `:int` and `:enum` parameters are `i64` values (converted from the wire f64 by D2), `:bool` is f64 1 or 0. `play` and `set-param` signal `param-type-error` (readers `param-type-error-param`, `-synthdef`, `-value`, `-expected`) for a non-integer for `:int`, a non-member for `:enum` (the message lists the members), and anything but T or NIL for `:bool`. Enums are sent as the member's index.

- [ ] **Step 1: Write failing tests:**
  - `param-syntax`: `(defsynth p1 ((freq :type freq) (level :type db :default -12) (n :type midinote)) …)` gives the `synthdef-param-info` above; an unknown type, an unknown key, or a default outside an `:enum` are compile errors naming the parameter; `(x :type buffer)` is a compile error naming plan 3c.
  - `param-convert`: a `db` parameter at −6 drives `(out 0 level)`; the output is `10^(−6/20)` bit-equal to the Lisp reference, and the conversion node is block-rate (in UPDATE, not per sample).
  - `param-kinds-client`: `(play 'p1 :args '(:n 60.5))` signals `param-type-error` naming `n`; `(:wave :tri)` for `(wave :type (:enum :sine :saw))` lists `:sine :saw`; `(:gate 1)` for a bool is an error.
  - `abi-v3` (Odin, `engine/tests/abi_test.odin`): a v2 library is refused with the version in the message; a v3 library's `Param_Desc` kinds and lengths read back as built.
- [ ] **Step 2: Run** `make test`. Expected: FAIL. **Step 3: Implement.** **Step 4: Run** `make test`. Expected: PASS.
- [ ] **Step 5: Commit** `feat: typed parameters, defparam-type and the built-in types (synth ABI v3)`.

### Task 5: Arrays and array parameters (protocol v6)

**Files:**
- Modify: `types.lisp` (array kind), `graph.lisp` (vector literals, `aref`, `length`, `channels`), `params.lisp`, `defugen.lisp` (`:type (array …)` inputs), `nodes.lisp`, `protocol.lisp`, `engine/core/protocol.odin`, `control.odin`, `engine/abi/abi.odin`, `harness/harness.odin`, `lisp/measure/harness.lisp`, `docs/spec.md` (D3), the syntax design's "Engine" section (now done)
- Test: `lisp/tests/params-tests.lisp`, `lisp/tests/types-tests.lisp`, `lisp/tests/protocol-tests.lisp`, `engine/core/protocol_test.odin`, `control_test.odin`

**Interfaces:**
- Produces: the array kind: `value-type` with kind `(:array max)`, an element type, and a current length (constant for literals). A vector literal `#(400 800 1200)` in a synth body is one constant array and never expands; a list still expands (syntax design, decision 2). `(aref a i)`: I is a literal or an integer value, clamped to [0, length − 1], and an empty array gives 0. `(length a)` is `i64`. `(channels a)` is a flat multichannel value of `max` channels, with elements at or past the current length giving 0.
- Produces: an array passed to a ugen input not declared `:type (array …)` is a compile error naming the ugen and input; a ugen input `(xs :type (array :max 8))` receives the array whole.
- Produces: wire v6. In `MSG_NEW_NODE` and `MSG_SET_PARAM` each parameter entry is `index u16, count u16, values f64 × count` (count 1 for scalars). `EVENT_PARAM`'s payload becomes `count u32, pad u32, values f64 × count` (`header.size` = 32 + 8 × count). `Start_Args` gains `counts: [^]u16` (appended; `values` holds the elements back to back). The engine rejects a count above the parameter's `max_length`, or a count other than 1 for a scalar, with `MSG_ERROR` kind `bad-param`.
- Produces: client checks, before sending, by the array rule: a vector sent to a non-array parameter, a number or list sent to an array parameter (the message suggests `#(…)`), and a vector longer than `:max` each signal `param-type-error` naming the parameter.

- [ ] **Step 1: Write failing tests:**
  - `array-rule-client`: the four errors above, with their messages checked for the parameter name and `#(`.
  - `array-param-roundtrip`: `(defsynth ap ((freqs :type (array :max 4) :default #(1 2 3))) (out 0 (channels freqs)))`, played offline with `:args '(:freqs #(10 20))`, outputs channels 10, 20, 0, 0; a `set-param` to `#(5 6 7 8)` at sample 100 changes all four channels at sample 100 exactly; `#()` gives four zeros.
  - `array-literal-no-expand`: `(sin-osc #(1 2))` is a compile error (no array input); `(aref #(1 2 3) 5)` gives 3 and `(aref #(1 2 3) -1)` gives 1.
  - `protocol-v6` (Lisp and Odin): encode/decode of a count-3 entry; the engine refuses count 5 for max 4, and count 2 for a scalar.
- [ ] **Step 2: Run** `make test`. Expected: FAIL. **Step 3: Implement**; add D3 to the spec and mark the syntax design's "Engine" section done. **Step 4: Run** `make test`. Expected: PASS.
- [ ] **Step 5: Commit** `feat: arrays and array parameters; the array rule (protocol v6)`.

### Task 6: Range analysis

**Files:**
- Create: `lisp/src/compiler/ranges.lisp`, `lisp/tests/ranges-tests.lisp`
- Modify: `defugen.lisp` (`:output-range (lo hi)` option; built-in oscillators declare (−1 1)), `defsynth.lisp`

**Interfaces:**
- Produces: `(ir-ranges ir param-ranges)` → a vector by node id of `range` structs: `(range-lo r)`, `(range-hi r)` (doubles; ±infinity allowed), and `(range-unbounded-source r)`, NIL when bounded, else a plist naming why, e.g. `(:param "time")` (no range), `(:division <form>)`, `(:state <ugen>)` (a stateful ugen with no `:output-range`), `(:function :log <form>)`.
- Produces: rules: constants are points; parameters take their declared or type range; `+ - *`, `min`, `max`, `abs` and `neg` use interval arithmetic (directed rounding outward: widen each bound by one ulp); `/` is bounded only when the divisor excludes 0; `sqrt` and `log` are bounded only on a non-negative (or positive, for `log`) interval; `sin` and `cos` give [−1, 1]; `floor` is monotone; `if` is the union of its branches; comparisons give [0, 1]; a ugen call takes its `:output-range` if declared, otherwise its inlined body's (stateful → unbounded); integer ops follow their type's limits when they can wrap.
- Produces: `(synthdef-value-range name form)` → `(values lo hi source)` for a form evaluated as in the body, for tests and users.

- [ ] **Step 1: Write failing tests:**
  - `range-arithmetic`: `(* (+ a 1) 2)` with a in [0, 10] is [2, 22]; `(/ 1 a)` with a in [0, 1] is unbounded with source `(:division …)`; with a in [0.5, 2] it is [0.5, 2] (widened outward, the bounds containing the exact values); `(sqrt (- a 1))` with a in [0, 4] is unbounded; `(sin a)` is [−1, 1].
  - `range-sources`: a parameter without a range gives `(:param "time")`; `(lpf (saw f) 1000 1)` gives `(:state lpf)` (no output range declared); `(saw f)` gives [−1, 1].
  - `range-sound`: 2000 random input points drawn inside each input range, evaluated by a Lisp reference, always fall inside the analysed range, for 30 random expression trees (seeded) over the ops above.
- [ ] **Step 2: Run.** Expected: FAIL. **Step 3: Implement.** **Step 4: Run.** Expected: PASS. **Step 5: Commit** `feat(compiler): range analysis`.

### Task 7: `loop`, with `:max` and SIMD across iterations

**Files:**
- Create: `lisp/src/compiler/loops.lisp`, `lisp/tests/loops-tests.lisp`
- Modify: `graph.lisp` (dispatch `loop`), `loop-ir.lisp` (a `:loop` region with a nested node list), `emit.lisp` (Odin `for` loops; lane groups with a scalar tail), `defugen.lisp` (state arrays: `(state (s #(0 0 0 0)))`, `(setf (aref s i) x)`), `docs/spec.md` (D5)

**Interfaces:**
- Produces: the subset: one or more `for` clauses (`for v below n`, `for v from a below|to b`, `for x across arr`; several run in parallel and stop at the shortest), an optional `:max m` (a literal positive integer) right after the `for` clauses, then `when test` and one of `sum expr`, `maximize expr`, `minimize expr`, `collect expr` (an array of `max` elements and the iteration count as its length) or `do form …` (statements: `setf` of state or state-array elements). Anything else, `while`, `return`, `into` and named loops included, is a compile error that lists the subset.
- Produces: a count is constant (a literal or a constant-length array) or runtime. A constant count unrolls as multichannel expansion: the body is one node of width n, `sum` is `mix`, `maximize` is a left fold of `max`, and SIMD across channels applies. A runtime count needs `:max` or a ranged count (the range's upper bound, rounded down, at most 4096; above that a compile error asks for `:max`). It emits `for i in 0..<count`, with count = `clamp(n, 0, max)` (NaN gives 0) and state per iteration sized to max, in groups of the region's lane width with a scalar tail. A runtime loop is a fusion barrier like a per-sample region, and runs once per sample in the region it belongs to (block-rate loops run in UPDATE).
- Produces: the loop variable is `i64` for `below`/`from`; `across` gives elements.

- [ ] **Step 1: Write failing tests:**
  - `loop-constant`: `(loop for i below 8 sum (sin-osc (* f (+ i 1))))` equals a hand-written eight-term sum bit for bit, and its region is SIMD.
  - `loop-runtime`: `(loop for i below nharm :max 32 sum (/ (sin-osc (* f (+ i 1))) (+ i 1)))` with `nharm` a parameter: matches a Lisp reference at nharm = 0, 1, 7, 32 and 40 (as 32), −3 and NaN (as 0); a `set-param` from 4 to 9 at sample 1000 changes the sum from sample 1000 on; the SIMD build equals the scalar build bit for bit at widths 1, 2 and 3.
  - `loop-cost-scales`: `cost-ns-per-sample` at nharm 32 is more than 4 times that at nharm 4 (reported, not asserted, under CI; proposed to the user before it becomes an assertion).
  - `loop-collect-across`: `collect` gives an array of the right length; `across` over an array parameter sums its current elements only.
  - `loop-errors`: `(loop for i below n sum i)` with n an unranged parameter is an error naming `n` and suggesting `:max`; `while` is an error listing the subset.
- [ ] **Step 2: Run.** Expected: FAIL. **Step 3: Implement**; add D5 to the spec. **Step 4: Run** `make test`. Expected: PASS.
- [ ] **Step 5: Commit** `feat(compiler): the loop subset, runtime counts with :max, SIMD across iterations`.

### Task 8: Delay lines sized from ranges

**Files:**
- Create: `lisp/src/compiler/delays.lisp`, `lisp/tests/delay-tests.lisp`
- Modify: `loop-ir.lisp` and `emit.lisp` (variable-size state: `state_size(sample_rate)` adds each line's length, computed in the emitted function), `ugen-library.lisp` (`delay-n`, `delay-l`, `delay-c`)

**Interfaces:**
- Produces: `(delay-n in time &key max)`, `(delay-l …)`, `(delay-c …)`: TIME in seconds. The line holds `ceil(max-seconds × sample-rate × k) + 1` samples, plus 1 for `delay-l` and 3 for `delay-c`, where k = 1 (Spec note), and max-seconds is `:max` if given, else TIME's range upper bound. An unbounded TIME without `:max` is a compile error naming the range's source (Task 6) and suggesting `:max` or a ranged parameter type. At run time TIME is clamped to [0, max] and NaN gives 0. `delay-c` uses 4-point Hermite (SuperCollider's cubic), `delay-l` linear; with a time of 0, `delay-n` passes the input through.
- Produces: contract metadata: delays declare `:latency 0`; their `:output-range` follows IN's.

- [ ] **Step 1: Write failing tests:**
  - `delay-reference`: each of the three, with a non-integer delay of 0.37 ms at 48 kHz, matches its Lisp reference bit for bit; an impulse comes out at the right sample (and with the right fractional split for `delay-l`).
  - `delay-sizing`: `(delay-n x tm)` with `(tm :type seconds :range (0 2))` gives a line of `ceil(2 × sr) + 1` samples at 44.1, 48 and 96 kHz, `delay-l` one more and `delay-c` three more (read from the synthdef's `state_size`); an unbounded TIME is the compile error above.
  - `delay-clamp`: TIME driven to 5 s (beyond max 2), −1 and NaN gives the input delayed by 2 s, undelayed and undelayed, bit-equal to the reference, which clamps the same way. A read outside the line would differ from the reference, so the comparison also checks the bounds.
  - Contract tests pick up the three ugens (block-size independence, SIMD vs scalar, rates).
- [ ] **Step 2: Run.** Expected: FAIL. **Step 3: Implement.** **Step 4: Run** `make test`. Expected: PASS. **Step 5: Commit** `feat: delay lines sized by range analysis`.

### Task 9: `local-feedback`

**Files:**
- Modify: `delays.lisp`, `graph.lisp`, `loop-ir.lisp` (chunked regions), `emit.lisp`
- Test: `lisp/tests/delay-tests.lisp`

**Interfaces:**
- Produces: `(local-feedback (y :delay d) expr …)`, D a literal positive integer of samples (or `(samples d)`), and `(local-feedback (y :block) expr …)`. Y is the forms' value D samples earlier (one block earlier for `:block`), 0 before the node has run that long; Y is bound only inside the form, and is per channel as `fb`'s. With D = 1 it is `fb`. The region runs in chunks of `min(d, block)` samples, vectorised within each chunk.
- Produces: `:block` is marked as depending on block size; the contract test's block-size check skips synthdefs and ugens that use it, and says so.

- [ ] **Step 1: Write failing tests:** `local-feedback-delay`: a comb `(local-feedback (y :delay 37) (+ x (* 0.5 y)))` matches its Lisp reference bit for bit at block sizes 64, 16 and 1, and at width 2 with SIMD; `d = 1` equals the same body written with `fb`. `local-feedback-block`: at block size 64 the delay is 64 samples, at 32 it is 32. `local-feedback-errors`: d = 0, a non-literal d, and `:delay` with `:block` are compile errors.
- [ ] **Step 2: Run.** Expected: FAIL. **Step 3: Implement.** **Step 4: Run** `make test`. Expected: PASS. **Step 5: Commit** `feat(compiler): local-feedback with a delay of d samples or one block`.

### Task 9a: Guide: writing ugens

Added 2026-12-15 at the user's request, as Part A's last task. It is numbered 9a so that Part B keeps its task numbers, which other notes cite.

**Files:**
- Create: `docs/guides/writing-ugens.md`
- Modify: `lisp/tests/docs-tests.lisp`, `lisp/README.md` and `docs/guides/engine-getting-started.md` (each links to the new guide)

**Interfaces:**
- Consumes: `defugen` with typed inputs and ranges (Tasks 4, 6), `:reference` and `:output-range`, `delay-l` (Task 8), `local-feedback` (Task 9), `define-contract-tests`/`deftest-ugen`, and from `nami-engine/measure`: `measure-response`, `magnitude-at`, `phase-at`, `thd`, `alias-energy`, `cost-ns-per-sample`, `measure-cost`.
- Produces: the guide, which 3b2 extends (Tasks 11, 14, 15 and 16).

- [ ] **Step 1: Write the failing test** `writing-ugens-guide-examples`: `(run-guide-examples "docs/guides/writing-ugens.md" :engine t :system "nami-engine" :package "NAMI")` returns no failures. Run `make test-lisp`. Expected: FAIL (no file).
- [ ] **Step 2: Write the guide** with the cl-tutorial skill: one realistic task, done at the REPL, with every example run. In order:
  1. A one-pole lowpass as a `defugen` with typed, ranged inputs (`freq` with a range; IN as audio).
  2. Its Lisp reference (`:reference`), and why it exists: the contract tests compare the compiled ugen with it bit for bit.
  3. The contract tests (`define-contract-tests`), with one sentence on what each check proves: reference equality, block-size independence, SIMD against scalar, rates, special values (NaN, infinities, denormals), the declared output range and latency. The wording comes from `lisp/measure/contracts.lisp`, not from memory.
  4. Measuring the lowpass with `nami-engine/measure`, and how to read each result:
     - Frequency response: `measure-response`, then `magnitude-at` at a frequency off the bin centres (e.g. 1234.5 Hz), against the filter's known formula.
     - THD, and why a linear filter sits at the measurement floor.
     - Aliasing: `alias-energy`, shown on a variant that adds a nonlinear stage (e.g. `tanh` drive), so the number means something.
     - Cost: `cost-ns-per-sample`.
  5. A comb filter built on 3b's delay lines: `delay-l` with a ranged delay time inside feedback, and the fixed-length form with `local-feedback (y :delay d)`. Then its response: peaks at multiples of 1/T, of height 1/(1−g), read with `magnitude-at` at peaks that fall off the bin centres.
  6. Where to keep your own ugens: in your own ASDF system that depends on `nami-engine`, with a test system that calls `define-contract-tests`. The guide says that packaging of third-party ugen sets is still an open question in the spec (Risks: "Ugen library packaging"), and promises nothing more.
- Every block is tagged `lisp` and runs on the `:null` driver or in the harness. Where a result varies by machine or platform, the guide shows a comparison that does not, not the raw number: cost as `(< ns 1000)` ⇒ T, and dB values rounded to 0.1 dB (only where arm64 and amd64 agree to that precision). Each such place says in prose what a typical number looks like.
- [ ] **Step 3: Run** `make test`, `make docs` and `make check-docs`. Expected: PASS and exit 0.
- [ ] **Step 4: Commit** `docs(engine): writing-ugens guide`.

**End of plan 3b.** Whole-branch review on Opus; macOS `make test` and `make check-docs`; the Linux check on nami-linux from a fresh clone; push; green CI; PR; report to the user and stop. Plan 3b2 (Part B) starts on its own branch after the merge.

---

# Part B: plan 3b2 (own branch and PR, after 3b merges)

## Carried over from 3b

Items the 3b final review deferred to 3b2 (review table numbers in brackets).

**Float traps**
- `lisp/measure/harness.lisp` masks Lisp work with the foreign calls (`ah_open`, `ah_start`, `%render-instance`, `%render-instance-grouped`). Move the masking into the harness's foreign entry points (save, mask, run, restore, as fpenv does for FTZ/DAZ) and delete `with-float-traps-masked` from harness.lisp; at least move the pinning, `gethash` and `check-status` out of the masked regions.
- Standing rule: if the Linux check shows a memory fault, stop and tell the user [50].

**Coverage tests**
- Local feedback: width ≥ 2 per-sample chunked (z1, blocks 64/16/1, SIMD and scalar); local-feedback sharing a region with `delay-n` (blocks 64/1); `:block` at block size 1 equals the d = 1 comb. All checked bit-exact by script in the review; commit them as tests [78].
- `(/ (i32 x) (i32 0d0))` gives 0 (a computed zero) [15].
- Shadowing by `fb` or a parallel `let` [18].
- The accepted case of a one-channel expanding loop count with another input wide, in loops-tests [90].
- Zero-divisor tests match the op name by substring; match exactly [17].

**Performance (output is exact)**
- A region with a runtime loop, a delay, or local-feedback plus state loses SIMD across channels for its other nodes; one compiler item [55, 69, 82].
- The opaque barrier on every signed→unsigned conversion; revisit with native integer SIMD (Task 13) [14].
- Integer SIMD is per lane; the spec's 2× lanes for 32-bit types is Task 13 [8].

**Correctness edges and error messages**
- Redefining a `defparam-type` does not recompile dependent synthdefs; reuse 3a's propagate.lisp, and until then say so in the docstring [21].
- Whole single-floats ≥ 2^24 are sent through their printed form; convert through `rational` [28].
- An f64 parameter given 10^400 signals float-overflow, not `param-type-error` [29].
- Poor errors for all-literal `(ash 1 3)` and `(mod 7 3)`; the unify-operands NIL path [9].
- A ugen redefined with a different arity after a param type gives a confusing error [24].
- The single-float warning says "Synthdef NAME" for `defparam-type` [26]; it warns before validating [27]; `param-type-error` doc line breaks [30].

**Refactors and cleanup**
- The integer helpers' Odin text lives in types.lisp and op names are duplicated (Task 13 rewrites them) [10]; the types.lisp D2 header comment is stale [16].
- emit.lisp's vref closure is duplicated [79]; `valid-variable-p` has a third copy [80].
- The ABI version test uses a fixed +20 offset; use `offset_of` when Task 11 changes the ABI [25].
- `ah_state_equals_image` is wrong for delay synthdefs and unused: fix it in Task 12 or delete it [65].
- docs-tests leaves the MY-UGENS package and its contract tests behind; Task 16b replaces the guide's tests [91].
- The guide's "Hear it" sweep `(expt 2 (/ i 8))` is single-float; use `(expt 2d0 …)` [92].

**Deferred to other plans**
- 3c: the synth memory budget and `:out-of-memory` (state arrays up to 32 KB per variable, delay lines up to 32 MB) [57, 60–62]; event buffers of 526 KB per node for 1024-element arrays [40]; `prepare` and `reset` zero lines up to 32 MB, so lifecycle work must not call `reset` on the audio thread for large-line synths, or must zero incrementally [64]; the out-of-memory reply formats with `aprintf`, so preformat it into a fixed buffer [75].
- 3e: `rt_tick` skips a slot ≥ len silently; make it a `:debug` assertion [41]; memory locking (mlock) [62]; run `odin check -vet` in CI, after fixing the remaining vet errors in `engine/driver` (`adapter.odin:165` shadows `frames`; four unused `i` in `adapter_test.odin`).
- 8b: whether native and Faust libraries load across ABI versions.
- Pattern track: `lisp/patterns/tests/time-tests.lisp:55` builds its NaN by subtraction under masked traps; build it from bits and drop the masking.
- Main, at or after merge: the root `roadmap.md` 3b status and 3b2 row (native integer SIMD, Task 16b) [M6].
- The user's own audio check: listen to the guide's "Hear it" [87].

### Task 10: Time values inside synths

**Files:**
- Modify: `graph.lisp`, `loop-ir.lisp` (`:sample-time` is per sample, from `ctx.sample_time` plus the frame), `emit.lisp`, `defsynth.lisp` docstring
- Test: `lisp/tests/types-tests.lisp` (bytebeat), `lisp/tests/compiler-tests.lisp`

**Interfaces:**
- Produces: `(sample-time)` → `i64`, the engine's sample counter at this sample; `(session-seconds)` → f64, `(sample-time) / sr` computed from the integer; `(node-elapsed)` / `(node-elapsed :seconds)` → f64 seconds since the node's start, including the start's sub-sample fraction (`(i − start − start_frac) / sr`); `(node-elapsed :samples)` → f64 samples with that fraction. Any other unit is a compile error naming plan 5.

- [ ] **Step 1: Write failing tests:** `time-values`: offline, a node started at sample 1000.25 reports `node-elapsed :samples` = 0.75 at sample 1001 and `session-seconds` = 1001/48000 there; after 10⁹ samples (a harness run with `sample_time` set high) `session-seconds` is exact to 1 ulp. `bytebeat` (from Task 3) now uses `(sample-time)` and matches its reference.
- [ ] **Step 2: Run.** Expected: FAIL. **Step 3: Implement.** **Step 4: Run.** Expected: PASS. **Step 5: Commit** `feat(compiler): sample-time, session-seconds and node-elapsed`.

### Task 11: Seeded random ugens (ABI and protocol)

**Files:**
- Create: `lisp/src/compiler/ugen-library-random.lisp`, `lisp/tests/random-tests.lisp`
- Modify: `engine/abi/abi.odin` (`Start_Args` appends `seed: u64`), `engine/core/control.odin` (computes the seed), `protocol.odin`/`protocol.lisp` (`MSG_SET_SEED`; `MSG_NEW_NODE` optional seed), `server.lisp` (`boot :seed`, `set-random-seed`), `nodes.lisp` (`play :seed`), `harness/harness.odin` and `lisp/measure/harness.lisp` (`:seed`), `docs/spec.md` (D8)

**Interfaces:**
- Produces: node seed = splitmix64 applied once to `(global-seed XOR (node-id × 0x9E3779B97F4A7C15))` (u64, wrapping), or the `:seed` given to `play`. Each random call k (numbered in the order its call sites are inlined, recorded in the IR as `(:rng k)` state) seeds its xoshiro256** state as `(nami-engine/measure:white-noise n :seed (+ node-seed k))` does (four splitmix64 outputs, as `tools/xoshiro-ref.c`).
- Produces: ugens `(white-noise)` (`(u >> 11) × 2⁻⁵³ × 2 − 1`, exactly the measure package's mapping), `(rand-uniform lo hi)` (per sample), `(rand-bipolar)`, `(irand lo hi)` (`i64`), `(dust density)` (impulses of random amplitude 0–1 at an average of DENSITY per second, as SuperCollider's Dust), `(lf-noise0 freq)` and `(lf-noise1 freq)` (step and linear interpolation).
- Produces: `(boot … :seed n)` (default 0), `(set-random-seed n &key server)`, `(play … :seed n)`.
- Produces: `(server-seed &key server)` returns the global seed as the client last set it: 0 by default, then the value from `boot :seed` or the latest `set-random-seed`. The pattern player uses it as the default session seed, so patterns and synths share one seed. The default stays 0, so a session repeats unless the seed is changed. The pattern track will add `(new-session-seed)`, which calls `set-random-seed` with a fresh value and logs it (added 2026-12-14 at the user's request).

- [ ] **Step 1: Write failing tests:** `white-noise-known-answer`: in the harness with node seed s and one call (k = 0), `(white-noise)` equals `(nami-engine/measure:white-noise 48000 :seed s)` bit for bit, and a second call equals `:seed (+ s 1)`. `random-reproducible`: two offline renders of one score are bit-identical; changing the global seed changes them; `:seed` overrides it; adding a second random call to a synth leaves the first call's stream unchanged. `server-seed`: 0 after a plain boot, n after `(boot :seed n)`, and m after `(set-random-seed m)`. `dust-density`: over 10 s at density 50, the count is within 4σ of 500 (Poisson: 500 ± 90). `random-simd`: widths 2 and 3 equal scalar bit for bit.
- [ ] **Step 2: Run.** Expected: FAIL. **Step 3: Implement**; add D8 to the spec. **Step 4: Run** `make test`. Expected: PASS. **Step 5: Commit** `feat: random ugens seeded from a global seed and the node ID`.
- [ ] **Step 6: Extend `docs/guides/writing-ugens.md`:** a ugen that uses noise (e.g. a noise-excited comb from the guide's comb filter), how its seed makes runs repeatable, and how its contract tests compare a seeded reference. The guide test still passes.

### Task 12: Load-phase stability checks

**Files:**
- Modify: `engine/abi/abi.odin` (`Load_Env` appends `failed: b32`, `message: [256]u8`), `engine/core/loader.odin`, `harness/harness.odin`, `graph.lisp` (`load-check`), `emit.lisp` (checks run at the end of LOAD), `nodes.lisp`, `server.lisp` (condition), `docs/spec.md` (D12)
- Test: `lisp/tests/compiler-tests.lisp`, `lisp/tests/server-tests.lisp`, `engine/core/loader_test.odin`

**Interfaces:**
- Produces: `(load-check test control &rest args)`: TEST must be init-rate (a block- or sample-rate test is a compile error naming the form); ARGS are init-rate numbers, formatted into CONTROL in Lisp's `~A` style by emitted code (only `~A` and `~~` are allowed). A false test sets `failed` and writes the message; the engine refuses the load with `MSG_ERROR` kind `load-check-failed`, and the client signals `stability-check-failed` (readers `-synthdef`, `-message`, `-sample-rate`).
- [ ] **Step 1: Write failing tests:** a finite-difference string whose stability bound `(< (* c (/ 1 (sample-rate))) dx)` holds at 48 kHz and fails at 22.05 kHz: loading at 48 kHz succeeds; at 22.05 kHz `stability-check-failed` carries the formatted message and 22050. The harness's `open-synthdef-library` signals `harness-error` with the same message. A sample-rate test in `load-check` is a compile error.
- [ ] **Step 2: Run.** Expected: FAIL. **Step 3: Implement**; add D12 to the spec. **Step 4: Run** `make test`. Expected: PASS. **Step 5: Commit** `feat: load-phase stability checks`.

### Task 13: Small vectors and matrices

**Files:**
- Create: `lisp/src/compiler/linalg.lisp`, `lisp/tests/linalg-tests.lisp`
- Modify: `types.lisp` (matrix kind), `graph.lisp`, `emit.lisp`

**Interfaces:**
- Produces: vectors are constant-length f64 arrays of 2–8 elements (D11): `(vec a b …)`. Matrices: `(mat (a b) (c d))`, up to 8 × 8, `(mref m i j)` with literal indices, `(identity-mat n)`. Element-wise `+ - * /` between equal shapes or with a scalar; `(dot u v)`; `(mat* a b)` (matrix–matrix or matrix–vector); `(transpose m)`; `(solve m v)` (Gaussian elimination with partial pivoting, unrolled; a singular matrix gives NaNs, not a trap). Shape mismatches are compile errors naming both shapes. Operations run in the order written (no reassociation), in the order of a textbook loop: row by row, left to right.
- [ ] **Step 1: Write failing tests:** each operation matches a Lisp reference bit for bit; `(solve m v)` on a 3 × 3 system with a known solution is within 1e−12 of it, and on a singular matrix gives NaN, not a crash; a 4 × 4 state-space filter `x ← A x + B u, y = C·x` matches its reference; SIMD across channels equals scalar.
- [ ] **Step 2: Run.** Expected: FAIL. **Step 3: Implement.** **Step 4: Run.** Expected: PASS. **Step 5: Commit** `feat(compiler): small vectors and matrices`.

### Task 14: `solve-newton`

**Files:**
- Modify: `linalg.lisp` (forward-mode differentiation over the IR; the solver), `graph.lisp`
- Test: `lisp/tests/linalg-tests.lisp`

**Interfaces:**
- Produces: `(solve-newton (lambda (x) expr) x0 &key (max-iterations 8) (tolerance 1d-9) derivative)`: X is a scalar or a vector (then EXPR is a vector of the same length, and the Jacobian is used). MAX-ITERATIONS is a literal of at most 64. Each iteration computes `x ← x − f(x)/f'(x)` (`solve` with the Jacobian for vectors); a lane whose step magnitude is below TOLERANCE keeps its x from then on. Returns x after MAX-ITERATIONS. The derivative comes from forward-mode rules for every expression op (`floor` and the comparisons have derivative 0; `if` differentiates the chosen branch); `:derivative` (a lambda of x) overrides it. An op without a rule, such as integer ops, is a compile error naming it.
- [ ] **Step 1: Write failing tests:** `newton-diode`: a diode clipper `(solve-newton (lambda (v) (+ (- v x) (* r is (- (exp (/ v vt)) 1)))) 0d0)` matches a Lisp reference with the same iteration and freezing bit for bit, for a sine input at 0.1–10 V; `newton-derivative`: with `:derivative` the result is bit-equal to the automatic one for that function; `newton-vector`: a 2-D system with a known root converges to within 1e−12; `newton-simd`: width 3 equals scalar.
- [ ] **Step 2: Run.** Expected: FAIL. **Step 3: Implement.** **Step 4: Run.** Expected: PASS. **Step 5: Commit** `feat(compiler): solve-newton with derivatives by forward-mode differentiation`.
- [ ] **Step 6: Extend `docs/guides/writing-ugens.md`:** a nonlinear ugen solved with `solve-newton` (the diode clipper), with its reference, and its THD and alias energy read as in the guide. The guide test still passes.

### Task 15: Band-limited `saw` and `pulse`; alias energy over a sweep

**Files:**
- Modify: `ugen-library.lisp` (naive ones renamed; new `saw` and `pulse`), every test and guide using `saw`/`pulse` for their naive bits (switched to `lf-saw`/`lf-pulse`), `lisp/measure/measurements.lisp` (`sweep-alias-energy`), `docs/spec.md` (D7 naming; the example's number, once agreed)
- Test: `lisp/tests/measure-tests.lisp`, `lisp/tests/contract-tests.lisp`

**Interfaces:**
- Produces: `lf-saw` and `lf-pulse`: today's bodies, references and output bits, under their new names. `saw (freq)` and `pulse (freq width)`: the naive waveform plus a minBLEP residual at each discontinuity, added to the current and following 31 samples (a 32-sample ring of pending corrections in the state). The table: a Blackman-Harris-windowed sinc (32 zero crossings, 64 points per crossing) made minimum-phase by the real-cepstrum method, integrated, minus the step, with linear interpolation between points. Lisp computes it once, deterministically, with a plain double-precision DFT, and the compiler emits it as constant data in the library (part of the hash): it is table data, not folded synth arithmetic. The discontinuity's sub-sample position comes from the phase. Latency 0. Declared `:output-range (-1.2 1.2)`, covering the residual's overshoot.
- Produces: `(sweep-alias-energy ugen-spec &key (param :freq) (from 100) (to 10000) (seconds 2) (frame 8192) (hop 2048) (sample-rate *sample-rate*))` → dB: the non-harmonic energy relative to the total, summed over frames. In each frame the instantaneous f0 at its centre (the sweep is exponential and known) gives the harmonics, and the harmonic model fit (`fit-harmonic-model`) removes them.
- [ ] **Step 1: Write failing tests:** `sweep-alias-known-answer`: a synthetic exponential sweep built from its first 20 harmonics, below Nyquist, plus an injected tone at a fixed 7777.7 Hz at −60 dB of the total, gives −60 ± 0.5 dB; without the tone it gives at most −120 dB. `lf-names`: `lf-saw`/`lf-pulse` outputs equal the old `saw`/`pulse` goldens and references bit for bit. `saw-bandlimited`: `sweep-alias-energy` of `saw` and of `pulse` at width 0.3 is measured and printed; **the threshold is proposed to the user before it is asserted** (target from the spec: −90 dB). `saw-shape`: at 100 Hz the band-limited saw is within 0.01 of the naive one from 40 samples after each discontinuity to the next; `saw-latency`: `measured-latency` against `lf-saw` is 0.
- [ ] **Step 2: Run.** Expected: FAIL. **Step 3: Implement and measure; propose the threshold; add the agreed assertion and the spec wording.** **Step 4: Run** `make test`. Expected: PASS. **Step 5: Commit** `feat: band-limited saw and pulse; naive ones as lf-saw and lf-pulse; alias energy over a sweep`.

### Task 16: Intermodulation and zipper-noise measurements

**Files:**
- Modify: `lisp/measure/measurements.lisp`, `lisp/measure/package.lisp`
- Test: `lisp/tests/measure-tests.lisp`

**Interfaces:**
- Produces: `(intermodulation signal sr f1 f2 &key (order 3))` → dB: the power at the intermodulation products `|m·f1 ± n·f2|` with 2 ≤ m + n ≤ ORDER (excluding f1, f2 and their harmonics), relative to the power at f1 and f2, using the harmonic-model fit at each product frequency (so off-bin tones are measured exactly).
- Produces: `(zipper-noise ugen-spec &key param from to (at 4800) (frames 48000) (cutoff 4000) (sample-rate *sample-rate*))` → dB: the ugen is run twice with a 1 kHz sine input, once with PARAM stepped from FROM to TO at sample AT and once ramped linearly over 4800 samples starting at AT. The result is the power above CUTOFF of the difference between the two runs in the 4800 samples after AT, relative to the input's power.
- [ ] **Step 1: Write failing tests:** `imd-known-answer`: tones at 1013.7 and 1187.3 Hz of amplitude 0.5 each, plus products at f2 − f1 and 2f1 − f2 of amplitudes 0.005 and 0.002, give `10 log10((0.005² + 0.002²) / (2 × 0.5²))` ± 0.1 dB; with no products, at most −140 dB. `zipper-known-answer`: for a test ugen `(* in gain)`, the step's residual is computed by a Lisp reference from the same definition, and the measurement equals it ± 0.1 dB; a ugen that smooths its gain over 4800 samples gives at most −140 dB.
- [ ] **Step 2: Run.** Expected: FAIL. **Step 3: Implement.** **Step 4: Run** `make test`. Expected: PASS. **Step 5: Commit** `feat(measure): intermodulation and zipper noise`.
- [ ] **Step 6: Extend `docs/guides/writing-ugens.md`** with the new measurements, run on the guide's own ugens: `sweep-alias-energy` (Task 15), `intermodulation`, and `zipper-noise` on the lowpass's `freq`, each with how to read it. The guide test still passes.

### Task 16b: Contract checks for `:reference` and `:output-range`

Added 2026-12-20 at the user's request (decided on the Task 9a draft). Today the contract tests check neither, and the writing-ugens guide shows a hand-written reference test instead.

**Spec change (approved by the user, 2026-12-20; lands with this task's code),** appended to the spec's "Contract tests for every ugen" paragraph:
> When a ugen declares a :reference, its compiled output equals the reference bit for bit on white noise at default parameters, with every parameter moved mid-run. When it declares an :output-range, every output sample over the drawn parameters lies within it.

**Files:**
- Modify: `lisp/measure/contracts.lisp`, `docs/spec.md`, `docs/guides/writing-ugens.md`
- Test: `lisp/tests/contract-tests.lisp`

- [ ] **Step 1: Write failing tests:** a ugen whose `:reference` differs from its body in one sample fails the reference check and names the first differing sample; one whose output leaves its `:output-range` fails the range check and names the sample and value; the guide's lowpass and every library ugen with a `:reference` or `:output-range` pass both.
- [ ] **Step 2: Run.** Expected: FAIL. **Step 3: Implement** both checks in `define-contract-tests`, with their skip reasons when the ugen declares neither. **Step 4: Run** `make test`. Expected: PASS.
- [ ] **Exactness:** the reference check is bit-equal. If the Linux check shows `exp` or another maths function in compiled code differing from the Lisp reference, stop and tell the user before choosing any tolerance.
- [ ] **Step 5:** Replace the guide's hand-written reference test with the contract check. The guide test still passes. **Step 6: Commit** `feat(measure): contract checks for :reference and :output-range`.

### End of plan 3b2: roadmap, review and PR

- [ ] Record in `docs/roadmap.md`, in this PR, any feature moved between plans. Update the README if a version changed.
- [ ] Whole-branch review on Opus; fix findings.
- [ ] macOS `make test` and `make check-docs`; the Linux check on nami-linux from a fresh clone; push; green CI; PR; report to the user.
