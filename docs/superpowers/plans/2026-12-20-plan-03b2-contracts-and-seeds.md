# Nami Plan 3b2: Contract Checks, Seeds and the 3b Carry-over — Implementation Plan

> **For agentic workers:** REQUIRED SUB-SKILL: Use superpowers:subagent-driven-development (recommended) or superpowers:executing-plans to implement this plan task-by-task. Steps use checkbox (`- [ ]`) syntax for tracking.

**Goal:** Finish what 3b left open: the 3b review's carry-over, seeded random ugens with a global seed the pattern player can read (`server-seed`), contract checks for `:reference` and `:output-range` that also cover multichannel (`:expand nil`) ugens, the width of a multichannel input inside a ugen body, `sweep-alias-energy`, and the workshop helpers these unlock.

**Tier:** Full (Opus implementers, a fresh agent per task, per-task reviews where marked, a whole-branch review at the end).

**Architecture:**
- **Harness** (`harness/harness.odin`, `engine/fpenv/`): every `ah_*` entry point that runs synthdef code masks floating-point traps itself (save, mask, run, restore), so `lisp/measure/harness.lisp` stops wrapping Lisp work in `with-float-traps-masked` (Task 2).
- **Seeds** (Task 5): `Start_Args` gains the node seed (ABI v5); `MSG_SET_SEED` and an optional seed on `MSG_NEW_NODE` (protocol v7); random ugens in `lisp/src/compiler/ugen-library-random.lisp`.
- **Compiler** (Task 6): `(length x)` of a multichannel value is its channel count, a compile-time i64; an `:expand nil` input may declare `:width n`.
- **Contracts** (`lisp/measure/contracts.lisp`, `lisp/src/compiler/wrap.lisp`; Tasks 7, 8): wrappers give `:expand nil` inputs their width and carry every output channel; checks 7 (`:reference`) and 8 (`:output-range`).
- **Measure** (`lisp/measure/measurements.lisp`; Task 9): `sweep-alias-energy`.

**Tech Stack:** Odin `dev-2026-12` (`tools/odin-version`); SBCL 2.6.11 (`tools/sbcl-version`) with ASDF, CFFI, Parachute; GNU make; GitHub Actions.

**Spec:** `docs/spec.md` ("Time, scheduling and clocks", "The language": arrays and multichannel expansion, "Testing and measuring ugens"); the 3b plan, `docs/superpowers/plans/2026-12-12-plan-03b-language-types.md`, Part B ("Carried over from 3b", D8, Tasks 11 and 16b); `docs/superpowers/specs/2026-12-05-patterns-design.md` (beat/beats amendment, 2026-12-19). Where this plan and the spec disagree, the spec wins unless this plan says "Spec note".

## Decisions (approved by Cian, 2026-12-20)

S1–S9 approved as recommended, with the amendments of 2026-12-20 folded in (S4's fallback note; Task 5's three-platform known answers; listening checks after Task 5 and in Task 10; protocol v8 for 3c's `:out-of-memory`; Task 1's rebase and roadmap order). M1–M3: measured, then proposed to Cian before any is added.

- **S1. Split.** The full 3b2 scope (the carry-over, the 3b plan's Tasks 10–16b, native integer SIMD, and the eight requested items) is about 18 tasks. This plan (3b2) takes 10; the rest becomes **3b3**, written after 3b2 merges: time values (3b plan Task 10), load-phase stability checks (Task 12), small vectors and matrices (Task 13), `solve-newton` (Task 14), band-limited `saw`/`pulse` (Task 15, using this plan's `sweep-alias-energy`), intermodulation and zipper noise (Task 16), native integer SIMD with the integer-helper rewrite and the signed→unsigned barrier ([8], [10], [14]), and regions that lose SIMD across channels ([55, 69, 82]). Task 1 records the split in both roadmaps.
- **S2. Beat names (spec change, Task 1).** Line 269 on `main` (267 in the request) becomes: "Bars are numbered from 1, as in notation and DAWs, and so is `beat`, the beat within a bar. Positions on a clock are counted in `beats` from 0, so bar 1 starts at 0 beats." Prose "beat position(s)" (lines 203, 241, 246) becomes "position(s) in beats". The synth value `(beat-position :main)` (line 233, plan 5, not built) is renamed `(clock-beats :main)`. `beat-phase`, `bar-position`, `/beat` with `(list bar beat)` and `(beats n)` already follow the rule. No engine code or docstring uses singular `beat` for the count from 0 (checked on `main`, 2026-12-20).
- **S3. Width inside a ugen body (spec change, Task 6).** Fits 3b2: a template is already compiled per width of its `:expand nil` inputs, so the width is a constant there. Proposed wording, appended to the spec's Arrays paragraph (after "`(length a)` is an i64"): "`(length x)` of a multichannel value, such as a list or an input declared `:expand nil`, is its number of channels, an i64 known when the call compiles. An `:expand nil` input may declare `:width n`: every call must give it exactly n channels, else a compile error names the input and both widths."
- **S4. Contract wrappers for `:expand nil` (Task 7).** The wrapper gives an `:expand nil` input its declared `:width`, else 1 (today's behaviour). `ugen-test-synthdef` and `define-contract-tests` take `:input-widths`, a plist from input name to width, for an input with no `:width` (e.g. `householder-mix` at 8). When an `:expand nil` input falls back to width 1 (no `:width` and no `:input-widths`), the contract test says so in its output: a note naming the ugen and the input, "run at the fallback width 1; declare :width or give :input-widths", so a multichannel ugen is never passed at width 1 unnoticed. A wrapper of a ugen with k > 1 output channels writes them all, and every check compares or bounds all of them.
- **S5. `:reference` for multichannel ugens (Task 8).** The reference closure's input list holds, at an `:expand nil` input of width w > 1, a list of w values; an array input, the zero-padded vector the body sees. It returns a number, or a list of k numbers for k output channels. Documented in `defugen`'s docstring.
- **S6. Random ugens in the contracts (Task 5).** Random ugens declare no `:reference` (their known-answer tests compare with `nami-engine/measure:white-noise`). Each channel of a multichannel random call is a call of its own (numbered in channel order), so lanes are independent streams. Check 5 therefore compares a lane with a width-1 run only when the ugen draws no random numbers, since lane l is stream k + l; SIMD vs scalar is still bit-equal. The skip reason says so.
- **S7. `defugen` documentation (Task 4).** `:description` also sets `(documentation name 'nami:ugen)`, a documentation type of its own (a ugen is not a Lisp function, and its name may also name one: `deftest-ugen` shadows such functions). `ugen-metadata` keeps returning it.
- **S8. `server-seed` signature (Task 5).** As D8: `(server-seed &key (server *server*))`, `(set-random-seed n &key (server *server*))`, like the rest of the client API. The pattern player's fallback calls `server-seed` positionally today; the client-track request below changes it.
- **S9. `ah_state_equals_image` (Task 4).** Kept (Cian's ruling during Task 4; the plan first deleted it): it is wrong for synthdefs with delay lines, so its Lisp caller, `state-equals-image-p`, refuses them until 3b3 fixes it.

**Measured-number assertions to approve** (AGENTS.md, Tests). Each is proposed with the measurement before it is added:
- **M1 (Task 9).** `sweep-alias-energy` on a synthetic 20-harmonic exponential sweep plus a 7777.7 Hz tone at −60 dB: −60 ± 0.5 dB; without the tone, at most −120 dB (both from the approved 3b plan's Task 15; re-proposed here because the task moves). Approved by Cian, 2026-12-23, with `:settle 0`.
- **M2 (Task 10).** `adaa-1` against plain `tanh`, both driven by the same sweep: the aliasing reduction in dB. Cian's rule (2026-12-23): measure `adaa-1`'s floor first, with a signal that can't alias, and propose a limit only if tanh's reading is at least 10 dB above it. Measured on macOS and Linux arm64 (the same to 0.0001 dB) at the default sweep: floor −78.84 dB (a sine of level 1/100); at level 4, tanh −21.89 dB and `adaa-1` −29.24 dB, a reduction of 7.34 dB. Approved by Cian, 2026-12-23: at least 6.8 dB less than tanh, at the default sweep and level 4.
- **M3 (Task 10).** Energy preserved by the matrix mixers (`hadamard-4`, `-8`, `householder-4`, `-8`, and `householder-mix` at 3, 4 and 8): the relative error on random inputs, measured, then proposed (the draft suggests 1e-12). Measured on macOS and Linux arm64: at most 1.4e-15; rounding theory allows 3.8e-15 at 8 channels. Approved by Cian, 2026-12-23: at most 1e-14.
- No tolerance on the `:reference` check: bit for bit. If it differs on macOS arm64, Linux arm64 or Linux amd64, stop and tell Cian before choosing any tolerance (Task 8).

## Scope

In this plan: Tasks 1–10 below. Every item of the 3b plan's "Carried over from 3b" is either a step here or recorded in `docs/roadmap.md` for the plan named (Task 1).

Not in this plan: 3b3 (S1); `if` evaluating both branches and folding a constant condition (Cian's separate decision); the pattern player's switch to `server-seed` (client track; request below).

**Spec changes in this plan:** S2 beat names (Task 1); D8 per-call random streams and the seed API (approved 2026-12-12; Task 5); S3 `length` of a multichannel value and `:width` (Task 6); the contract-test wording for `:reference` and `:output-range` (approved 2026-12-20; Task 8).

**Spec notes:** none new.

## Request for the client track (Gemini), to send when 3b2 merges

> Engine plan 3b2 has merged. `nami` now exports `(server-seed &key (server *server*))`, which returns the server's global seed (an `(unsigned-byte 64)`: 0 after a plain boot, the `:seed` given to `boot`, or the last `set-random-seed`), and `(set-random-seed n &key (server *server*))`. Please, in a P-track plan or a Light step on the client track:
> 1. In `lisp/patterns/play/api.lisp`, make `session-seed` return `(engine:server-seed :server server)` when a server is booted, and `new-session-seed` call `(engine:set-random-seed n :server server)`. Call them directly instead of through `find-symbol`. One line of `session-seed` has already changed, in 3b2 itself (a cross-track change Cian approved, so that 3b2's CI can run): `(funcall sym server)`, an error against the real keyword signature, is now `(funcall sym :server server)`. Remove `maybe-warn-missing-server-seed`, `*warned-missing-server-seed*` and the docstring text about plan 3b2; keep `*session-seed*` as the seed when no server is booted. The obsolete test is already removed (`session-seed-warns-once-when-server-lacks-seed-api`, also in 3b2).
> 2. Add a test with a booted `:null` server: `(new-session-seed)` returns n, and `(session-seed)` and `(engine:server-seed)` both return n.
> 3. Carried from the engine's 3b review: `lisp/patterns/tests/time-tests.lisp:55` builds its NaN by subtraction under masked float traps. Build it from bits, `(sb-kernel:make-double-float #x7ff80000 0)`, and drop the masking.
> 4. `render-offline` now takes `:seed`, the global seed of the engine it boots (0 by default). Make the pattern player's offline render (`lisp/patterns/play/render.lisp`) pass the session seed through to it, so that patterns and random ugens in a render share one seed.

## Global Constraints

- **Odin:** `tools/odin-version` (`dev-2026-12`); synthdef flags from `tools/odin-flags-<os>`. Emitted code imports only `engine:abi` and `base:intrinsics` and declares libm functions directly. `odin check engine/core -vet` stays clean.
- **SBCL:** exactly `tools/sbcl-version` (2.6.11). In the VM pass `SBCL=$HOME/sbcl/bin/sbcl`.
- **Exactness:** reference, golden, harness-vs-engine and SIMD-vs-scalar comparisons are bit-equal. No task changes an output bit of an existing synthdef. If one does, stop and report; never loosen a comparison or regenerate a golden file. No constant folding in Lisp.
- **Versions:** every change to emitted code bumps `*compiler-version*`. `SYNTH_ABI_VERSION :: 5` and `PROTOCOL_VERSION :: 7` from Task 5.
- **RT safety:** no emitted code traps, allocates, locks or makes a system call.
- **Documentation rule:** every exported symbol has a docstring (what, arguments, return value, at least one example under `Examples:` or `Examples (engine):`), run as tests; `make docs` regenerates `docs/reference/`, `make check-docs` (CI) fails when stale. Each task documents what it exports in the same commit.
- **Spectral measurements:** every one has a test with a non-bin-centred input and a known answer.
- **Measured assertions:** M1–M3 above, proposed before they are added; no others.
- **Workshop:** only Task 10 touches `lisp/ugens-workshop/` (AGENTS.md, The ugens workshop). If an earlier task breaks the workshop's tests, report it; don't fix it there.
- **Standing rules:** spec changes approved first and land with their code; never weaken or skip a test; stage files by explicit path; never stage `.acousma-tabspaces-session.el`, `driver.dylib`, `nvim.log`, `odin-issue-draft.md` or `docs/superpowers/specs/report.pdf`. If the Linux check shows a memory fault, stop and tell Cian [50].
- **Platform:** macOS arm64, then Linux arm64 (nami-linux: `tools/linux-check.sh` from a fresh clone, then `test.sh engine`), then Linux amd64 (CI).
- **Tests:** `make test` from the root; targeted tests while working, `make test` once before each commit. `lisp/ugens-workshop/test.sh` in Task 10. Real-time checks are Cian's.
- **Branch:** `plan-03b2-contracts-and-seeds`, one PR; Cian merges.

## Review Focus

1. **A parameter moved mid-block in the `:reference` check** (event at sample 1000 lands at offset 40 of a 64-sample block): the reference sees the new value from sample 1000 on, as the compiled code does. A mismatch is a bug to report, not a tolerance. Test in Task 8 (`reference-mid-block`).
2. **A ugen with several output channels in every contract check:** a difference, NaN or out-of-range sample only in its last channel fails the check and names that channel. Test in Task 7 (`contract-multichannel-output`).
3. **Seeds at their edges:** `set-random-seed` with 0, 2^64 − 1, −1, 2^64 and 1.5. Expected: 0 and 2^64 − 1 round-trip through the wire and `server-seed`; the rest are a `type-error` naming the argument, and the server keeps its seed. Test in Task 5 (`seed-edges`).
4. **Float traps after a failing harness call:** `ah_start` or `ah_run` returns an error, the Lisp side signals `harness-error`, and afterwards `(/ 1d0 (zero))` in Lisp still traps (the FP environment was restored on the error path too). Test in Task 2 (`traps-restored-after-error`).
5. **`length` and `:width` at their edges:** `length` of a width-1 `:expand nil` input is 1; of `(channels a)` it is the number of channels `channels` gives; a `:width 4` input given 3 channels, or a single number, is a compile error naming the input, 4 and the width given. Test in Task 6.

---

## Repository layout (new and changed)

```
docs/spec.md, docs/roadmap.md, roadmap.md                  # Tasks 1, 5, 6, 8
engine/fpenv/fpenv.c, fpenv.odin                           # trap masking (Task 2)
harness/harness.odin; lisp/measure/harness.lisp            # Tasks 2, 4, 5
engine/abi/abi.odin; engine/core/protocol.odin, control.odin   # seed (Task 5)
lisp/src/compiler/ugen-library-random.lisp                 # random ugens (Task 5)
lisp/src/server.lisp, nodes.lisp, protocol.lisp            # seed API (Task 5)
lisp/src/compiler/graph.lisp, defugen.lisp, wrap.lisp      # Tasks 4, 6, 7
lisp/src/compiler/ranges.lisp, emit.lisp, types.lisp       # Task 4
lisp/measure/contracts.lisp, measurements.lisp             # Tasks 7, 8, 9
docs/guides/writing-ugens.md                               # Tasks 5, 8, 9
lisp/tests/random-tests.lisp (new), contract-tests.lisp, measure-tests.lisp, ...
lisp/ugens-workshop/*                                      # Task 10 only
```

---

### Task 1: Beat names in the spec; roadmap notes and the split

Per-task review: no.

**Files:** Modify `docs/spec.md` (S2), `docs/roadmap.md`, `roadmap.md`.

- [ ] **Step 0:** `git fetch upstream` and rebase this branch on `upstream/main` (no other session uses this branch). Read the root `roadmap.md` as it is then: it may have a Dec 20 update with a new client order and "Extra windows" moved to straight after 3b2.
- [ ] **Step 1:** Apply S2 to `docs/spec.md`: line 269's sentence, "beat position(s)" on lines 203, 241 and 246, and `beat-position` → `clock-beats` on line 233. Then `grep -n -E '\bbeat\b|beat-position' docs/spec.md` and check that each remaining singular `beat` is the beat within a bar or plain prose ("on the beat").
- [ ] **Step 2:** `docs/roadmap.md`: replace the 3b2 row with this plan's scope and add a 3b3 row (S1's list). In 3c's row, keep "event buffers hold array chunk references" and add the figure: today a node's event buffer holds `NODE_EVENT_CAPACITY` (64) copies of its largest event, `size_of(Param_Event)` (24 B) + 1024 × 8 B, about 526 KB per node for a synthdef with a 1024-element array parameter (`max_event_size`, `engine/core/engine.odin`). 3b's Task 5 pooled message slots and array chunks on the control side only; node event buffers still copy values, so the note stands. Also add to 3c the carried items [64] (`reset` zeroing large lines on the audio thread) and [75] (preformatted out-of-memory reply), and to 3e [41] (`rt_tick` slot assertion) and `odin check -vet` in CI after the `engine/driver` vet fixes. 3b2 takes protocol v7 (Task 5), so 3c's `:out-of-memory` error kind becomes protocol v8: say so in the 3c row.
- [ ] **Step 3:** Root `roadmap.md`: 3b marked done (merged, PR #22); the 3b2 row matching S1; a 3b3 row placed so the server order reads 3b2 → Extra windows → 3b3 → 3c (keeping whatever client order the Dec 20 update set); the server dates from 3b3 on re-estimated for the new row; and a dated Changes note (2026-12-20) for the 3b2/3b3 split, the new order and dates, the beat names, and 3c's `:out-of-memory` at protocol v8. Keep the 526 KB figure in the 3c line (it still applies).
- [ ] **Step 4: Run** `make check-docs`. Expected: exit 0.
- [ ] **Step 5: Commit** `docs: beat and beats in the spec; 3b2/3b3 split and carried notes in the roadmaps`.

### Task 2: Float traps masked inside the harness

Per-task review: **yes** (floating-point environment on two architectures; a past Linux memory fault [50]).

**Files:** Modify `engine/fpenv/fpenv.c`, `engine/fpenv/fpenv.odin`, `harness/harness.odin`, `lisp/measure/harness.lisp`. Test: `lisp/tests/harness-tests.lisp`, `engine/fpenv` Odin test.

**Interfaces:**
- Produces: `fpenv.enable_ftz_masked() -> u64`: as `enable_ftz`, and also masks the invalid, divide-by-zero and overflow traps (arm64: clears FPCR.IOE, DZE, OFE, bits 8, 9, 10; x86-64: sets MXCSR.IM, ZM, OM, bits 7, 9, 10); `fpenv.restore` restores both. `fpenv.disable_ftz_masked() -> u64` likewise for `ah_set_ftz` off.
- Produces: `ah_open`, `ah_new`, `ah_start`, `ah_run`, `ah_run_timed`, `ah_run_grouped` and `ah_reset` call the synthdef's code only between `enable_ftz_masked` (or `disable_ftz_masked`) and `restore`, on every return path.

- [ ] **Step 1: Write failing tests.** `traps-masked-in-harness`: with SBCL's default traps enabled (no `with-float-traps-masked` anywhere in the call), a synthdef whose init computes `(/ 1 0)` opens, and one whose body computes `(sqrt -1)` runs and outputs NaN. `traps-restored-after-error` (Review Focus 4). Odin `test_masked_restores`: the environment read after `restore` equals the one before `enable_ftz_masked`.
- [ ] **Step 2: Run** `make test`. Expected: the Lisp tests FAIL with `floating-point-invalid-operation` or `division-by-zero`.
- [ ] **Step 3: Implement**, then delete every `sb-int:with-float-traps-masked` in `lisp/measure/harness.lisp` (lines 334, 604, 643, 697 on `main`), so pinning, `gethash` and `check-status` run with Lisp's traps on.
- [ ] **Step 4: Run** `make test`; then the Linux check (arm64) before committing, since x86 and arm64 differ here. Expected: PASS.
- [ ] **Step 5: Commit** `fix(harness): mask float traps inside the harness's entry points`.

### Task 3: Carried coverage tests and error messages

Per-task review: no.

**Files:** Modify `lisp/src/compiler/params.lisp`, `types.lisp`, `graph.lisp`, `lisp/src/nodes.lisp` (parameter conversion), `docs/guides/writing-ugens.md`. Test: `lisp/tests/delay-tests.lisp`, `types-tests.lisp`, `loops-tests.lisp`, `compiler-tests.lisp`, `params-tests.lisp`.

- [ ] **Step 1: Coverage tests, which should pass as they are** (the 3b review checked them by script; commit them as tests) [78, 15, 18, 90, 17]: local feedback at width 2 per-sample chunked (z1; blocks 64, 16 and 1; SIMD and scalar bit-equal); local feedback sharing a region with `delay-n` (blocks 64 and 1); `:block` at block size 1 equals the d = 1 comb; `(/ (i32 x) (i32 0d0))` gives 0; shadowing by `fb` and by a parallel `let`; a one-channel expanding loop count with another input wide; zero-divisor tests match the op name exactly, not by substring. Run them; any failure is a bug to report before fixing.
- [ ] **Step 2: Write failing tests for the error edges:** `param-type-redefinition` [21]: redefining a `defparam-type` used by a synthdef recompiles and rebuilds it through `propagate.lisp`'s path (under `:propagate :auto`), and the synthdef's range changes. `single-float-big-whole` [28]: `1.6777216e7` and `3.0e10` sent to an f64 parameter arrive as `(coerce (rational x) 'double-float)`. `param-overflow` [29]: `(expt 10 400)` sent to an f64 parameter signals `param-type-error` naming the parameter. `literal-int-errors` [9]: `(ash 1 3)` and `(mod 7 3)` with only literal operands give an error that says an integer type is needed and suggests `(i32 1)`. `ugen-arity-change` [24]: redefining a ugen with a different arity, after a param type uses it as `:convert`, names the param type and the ugen. `param-type-warnings` [26, 27]: the single-float warning for a `defparam-type` says "Parameter type NAME", and comes after validation. `[30]`: `param-type-error`'s report has no stray line breaks.
- [ ] **Step 3: Run.** Expected: Step 2's tests FAIL. **Step 4: Implement.** In `docs/guides/writing-ugens.md`, the "Hear it" sweep uses `(expt 2d0 (/ i 8))` [92].
- [ ] **Step 5: Run** `make test`. Expected: PASS. **Commit** `fix(compiler): carried 3b edges: param-type propagation, float conversion, error messages; coverage tests`.

### Task 4: Cleanup, `defugen` documentation and the `ranges.lisp` warning

Per-task review: no.

**Files:** Modify `lisp/src/compiler/emit.lisp` [79], the three `valid-variable-p` copies [80], `types.lisp` (D2 header comment) [16], `defugen.lisp` (S7), `ranges.lisp`, `harness/harness.odin` and `lisp/measure/harness.lisp` (S9), `lisp/src/package.lisp`. Test: `compiler-tests.lisp`, `ranges-tests.lisp`.

**Interfaces:**
- Produces: `(documentation 'name 'nami:ugen)` → the ugen's `:description`, or NIL; `(setf (documentation 'name 'nami:ugen) string)` sets it. `nami:ugen` is exported (as a documentation type; its docstring says so, with an example).

- [ ] **Step 1: Write failing tests.** `ugen-documentation`: after `(defugen doc-x (x) :description "Doubles." (* 2 x))`, `(documentation 'doc-x 'nami:ugen)` ⇒ `"Doubles."`; a ugen without one ⇒ NIL; redefining without `:description` clears it. `ranges-compiles-quietly`: with `nami-engine` loaded, `(compile-file "lisp/src/compiler/ranges.lisp" :output-file <scratch fasl>)` inside `handler-bind` on `style-warning` records none.
- [ ] **Step 2: Run.** Expected: FAIL.
- [ ] **Step 3: Implement.** Move the `(declaim (inline range-lo range-hi range-unbounded-source))` and the three definitions above the first function that calls them (the warning is a call to `range-hi` compiled before its inline declamation). One `vref` helper in emit.lisp; one `valid-variable-p`. Correct the D2 header comment in types.lisp. Keep `ah_state_equals_image` (S9): `state-equals-image-p` refuses synthdefs with delay lines until 3b3.
- [ ] **Step 4: Run** `make test` and `make check-docs`. Expected: PASS; no emitted code changes (`*compiler-version*` unchanged; the golden and hash tests pass).
- [ ] **Step 5: Commit** `refactor(compiler): ugen documentation from :description; ranges.lisp inline order; carried cleanups`.

### Task 5: Seeded random ugens and the global seed (ABI v5, protocol v7)

Per-task review: **yes** (ABI and protocol).

The 3b plan's Task 11, unchanged in design (D8, approved 2026-12-12), plus S6 and S8.

**Files:** Create `lisp/src/compiler/ugen-library-random.lisp`, `lisp/tests/random-tests.lisp`. Modify `engine/abi/abi.odin` (`Start_Args` appends `seed: u64`; `SYNTH_ABI_VERSION :: 5`), `engine/core/control.odin` (computes the node seed), `engine/core/protocol.odin` and `lisp/src/protocol.lisp` (`MSG_SET_SEED`; `MSG_NEW_NODE` gains an optional seed; `PROTOCOL_VERSION :: 7`), `lisp/src/server.lisp` (`boot :seed`, `set-random-seed`, `server-seed`), `lisp/src/nodes.lisp` (`play :seed`), `harness/harness.odin` and `lisp/measure/harness.lisp` (`:seed` on `run-synthdef` and `ugen-output`), `lisp/measure/contracts.lisp` (S6), `docs/spec.md` (D8), `docs/guides/writing-ugens.md`. The ABI version test uses `offset_of(abi.Start_Args, seed)`, not a fixed offset [25].

**Interfaces:**
- Produces (as the 3b plan's Task 11): node seed = splitmix64 once of `global-seed XOR (node-id × 0x9E3779B97F4A7C15)` (u64, wrapping), or `play`'s `:seed`. Random call k (call sites in inlining order; a multichannel call's channel c of call site j is a call of its own, numbered in that order) seeds xoshiro256** as `(white-noise n :seed (+ node-seed k))` does.
- Produces ugens `(white-noise)`, `(rand-uniform lo hi)`, `(rand-bipolar)`, `(irand lo hi)` (i64), `(dust density)`, `(lf-noise0 freq)`, `(lf-noise1 freq)`, each with `:output-range` where it has one (`white-noise` and `rand-bipolar` (-1 1); `dust` (0 1)).
- Produces `(boot … :seed n)` (default 0), `(set-random-seed n &key (server *server*))` → N, `(server-seed &key (server *server*))` → the global seed, an `(unsigned-byte 64)`, as the client last set it. Seeds are `(unsigned-byte 64)`; anything else is a `type-error`.

- [ ] **Step 1: Write failing tests** (the 3b plan's Task 11 Step 1: `white-noise-known-answer`, `random-reproducible`, `server-seed`, `dust-density` (Poisson 500 ± 90, from the approved plan), `random-simd`), plus `seed-edges` (Review Focus 3) and `random-contracts`. The known-answer tests (`white-noise-known-answer`, `random-reproducible` and `dust-density`'s count) print their numbers (the first samples' bits, the count) and assert exact values computed once from `tools/xoshiro-ref.c` and the Lisp reference, so they must give the same numbers on macOS arm64, Linux arm64 (nami-linux) and Linux amd64 (CI); a difference on any platform is a bug to report, not a tolerance: `define-contract-tests` over the random ugens passes, with check 5's skip reason for the lane-vs-width-1 half (S6).
- [ ] **Step 2: Run.** Expected: FAIL. **Step 3: Implement**; add D8's wording to the spec. **Step 4: Run** `make test`. Expected: PASS.
- [ ] **Step 5: Commit** `feat: random ugens seeded from a global seed and the node ID`.
- [ ] **Step 6:** Extend `docs/guides/writing-ugens.md` (the 3b plan's Task 11 Step 6: a noise-excited comb, and how the seed makes runs repeatable). The guide test passes. **Commit** `docs(guide): noise and seeds`.
- [ ] **Step 7: Listening check (Cian).** Give Cian the exact command, a booted real-device server playing `(white-noise)` scaled to −20 dBFS for 3 s at seed 1, then 3 s at seed 2, then seed 1 twice more, and what to listen for: steady, even noise with no clicks, dropouts or periodicity; seeds 1 and 2 indistinguishable in character; the two seed-1 runs identical (also checked by recording both to files and comparing bits, if Cian wants). Wait for Cian's result before Task 6.

### Task 6: The width of a multichannel value in a ugen body; `:width`

Per-task review: **yes** (compiler; templates are cached per width).

**Files:** Modify `lisp/src/compiler/graph.lisp` (`LENGTH`), `defugen.lisp` (`:width` in `normalize-ugen-input`, checked where a call's widths are known), `docs/spec.md` (S3), `defugen`'s docstring. Test: `lisp/tests/compiler-tests.lisp`.

**Interfaces:**
- Produces: `(length x)` where X is an f64 multichannel value (a list, a `:expand nil` input, `(channels a)`) → an i64 constant node equal to its channel count. `length` of an array is unchanged.
- Produces: input option `:width n` (an integer ≥ 1, only with `:expand nil`; anything else is an error at `defugen`); `ugen-metadata`'s inputs carry it. Wrong width at a call: `synth-compile-error` naming the ugen, the input, n and the width given.

- [ ] **Step 1: Write failing tests.** `length-of-channels`: a ugen `(defugen doc-n ((x :expand nil)) (f64 (length x)))` outputs 1, 3 and 8 when called with 1, 3 and 8 channels (three templates, each a constant); `householder-any-width`: `(defugen hh ((x :expand nil)) (- x (* (/ 2 (f64 (length x))) (mix x))))` called with 3 channels matches a Lisp reference bit for bit; `width-checked` (Review Focus 5); `width-needs-expand-nil`: `:width 4` without `:expand nil` is an error at `defugen`.
- [ ] **Step 2: Run.** Expected: FAIL. **Step 3: Implement**; add S3's wording to the spec; bump `*compiler-version*` only if emitted code changes. **Step 4: Run** `make test`. Expected: PASS.
- [ ] **Step 5: Commit** `feat(compiler): length of a multichannel value; :width on :expand nil inputs`.

### Task 7: Contract wrappers for `:expand nil` inputs and multichannel outputs

Per-task review: **yes** (a wrong check passes silently).

**Files:** Modify `lisp/src/compiler/wrap.lisp`, `lisp/measure/contracts.lisp`. Test: `lisp/tests/contract-tests.lisp`.

**Interfaces:**
- Consumes: `:width` from Task 6.
- Produces: `(ugen-test-synthdef name &key block-size width simd input-widths)`: an `:expand nil` input gets its `:width`, else `(getf input-widths :name 1)`; giving `:input-widths` for an input with a `:width` that differs is an error. The wrapper's output count is the ugen's k channels (times WIDTH lanes when inputs expand).
- Produces: `(define-contract-tests &key ugens seed input-widths)`, INPUT-WIDTHS a list of `(ugen-name :input width ...)`; `ugen-wrapper-path` and `with-wrapper` pass it on. Every check runs over all k output channels; `first-difference` and messages name the channel when k > 1.

- [ ] **Step 1: Write failing tests.** `contract-hadamard`: a test-local 4-in, 4-out Hadamard ugen with `(x :expand nil :width 4)` passes checks 1–6 at 4 channels. `contract-any-width`: Task 6's `hh` passes with `:input-widths ((hh :x 5))`. `contract-fallback-width-noted`: `hh` with no `:input-widths` runs at width 1 and its test output contains the fallback note naming `hh` and `x` (S4); with `:input-widths` the note is absent. `contract-multichannel-output` (Review Focus 2): a ugen whose channel 3 alone differs between block sizes fails check 3 naming channel 3; one whose channel 3 alone exceeds `:max-output` fails check 2. Check 5 at width W for a ugen with k > 1 outputs compares every one of its W × k channels, SIMD vs scalar.
- [ ] **Step 2: Run.** Expected: FAIL. **Step 3: Implement.** **Step 4: Run** `make test`. Expected: PASS, and every existing contract test unchanged.
- [ ] **Step 5: Commit** `feat(measure): contract wrappers give :expand nil inputs their width and check every output channel`.

### Task 8: Contract checks for `:reference` and `:output-range`

Per-task review: **yes**.

The 3b plan's Task 16b, with S5. Spec wording (approved 2026-12-20), appended to "Contract tests for every ugen":
> When a ugen declares a :reference, its compiled output equals the reference bit for bit on white noise at default parameters, with every parameter moved mid-run. When it declares an :output-range, every output sample over the drawn parameters lies within it.

**Files:** Modify `lisp/measure/contracts.lisp` (checks 7 and 8; `+contract-checks+`), `defugen`'s docstring (S5), `docs/spec.md`, `docs/guides/writing-ugens.md` (its hand-written reference test and `reference-mismatch` replaced by the contract check; the guide's tests no longer leave the `MY-UGENS` package and its tests behind [91]). Test: `lisp/tests/contract-tests.lisp`, the guide test.

**Interfaces:**
- Produces: check 7, reference: `reference-run`'s inputs and events (white noise seeded SEED on every audio input, default parameters, every ranged parameter moved at sample 1000 by `event-params`), 8192 frames at 48 kHz, block 64; the reference closure from `(funcall reference 48000)` is called once per sample with that sample's inputs (S5). Bit-equal per channel; a failure names the channel, the first differing sample and both values. Skipped with a reason when there is no `:reference`.
- Produces: check 8, output range: the 32 parameter draws of check 2 with white noise on the audio inputs (finite inputs only, as the declaration promises); a failure names the channel, sample, value, range and parameters. NaN is outside every range. Skipped with a reason when there is no `:output-range`.

- [ ] **Step 1: Write failing tests.** `reference-off-by-one-sample`: a ugen whose reference differs from its body only at sample 2000 fails check 7 naming sample 2000. `reference-mid-block` (Review Focus 1): a ugen whose output is its sample-rate parameter times its input passes. `output-range-escape`: a ugen declaring (-1 1) that outputs 1.0000001 for some draw fails check 8 naming the sample and value; one that outputs NaN for a finite input fails it. `library-references`: every library ugen with a `:reference` or `:output-range` passes checks 7 and 8.
- [ ] **Step 2: Run.** Expected: FAIL. **Step 3: Implement**; add the wording to the spec. **Step 4: Run** `make test`. Expected: PASS.
- [ ] **Exactness:** check 7 is bit-equal on all three platforms (SBCL's `exp`, `log`, `sin` and the compiled code call the same libm on each platform, so they are expected to agree). If check 7 fails on macOS, on nami-linux or in CI, stop and tell Cian with the ugen, the function and the two values before choosing any tolerance.
- [ ] **Step 5:** Rewrite the guide's reference section around check 7. The guide test passes. **Step 6: Commit** `feat(measure): contract checks for :reference and :output-range`.

### Task 9: Alias energy over a sweep

Per-task review: no.

The measurement from the 3b plan's Task 15, on its own; the band-limited oscillators wait for 3b3.

**Files:** Modify `lisp/measure/measurements.lisp`, `lisp/measure/package.lisp`, `docs/guides/writing-ugens.md`. Test: `lisp/tests/measure-tests.lisp`.

**Interfaces:**
- **Change of method (approved by Cian, 2026-12-23).** The first design took each frame's f0 at its centre and removed the harmonics with `fit-harmonic-model`. That can't work: the default sweep's f0 rises 48% within 8192 samples, and a fit at a constant f0 reads about −0.1 dB with or without the −60 dB tone. Instead the harmonics follow the sweep's known phase:
  - Per frame, least squares on DC and cos/sin of k·φ[t] for every harmonic k, φ being the sweep's own phase. Harmonic k stops at the sample where k·f0 reaches Nyquist.
  - `:order` (default 2) is the order of the polynomial in time that each harmonic's amplitude may follow within a frame, so a filter's changing gain isn't read as aliasing.
  - Every sample of the signal counts once in both energies, however many frames cover it, the first and last samples included.
  - The phase matches by construction: the function generates its own drive sweep and takes no signal, so a caller can't pass a mismatched one.
- Produces: `(sweep-alias-energy ugen-spec &key param input level (from 100) (to 10000) (seconds 2) (order 2) (frame 8192) (hop 2048) settle (sample-rate *sample-rate*))` → dB, the energy left after removing the harmonics, relative to the total energy without the DC offset (the energy of the output less its mean; approved by Cian, 2026-12-23, for `alias-energy` too), so an offset doesn't change the reading. An output that is nothing but an offset is an error. The sweep is the recurrence f ← f × r from FROM, r = (TO/FROM)^(1/(SECONDS × sr)), its phase the running sum of f. Two ways to drive the ugen, and only one at a time: PARAM (the default, `:freq`) names the parameter that sets an oscillator's fundamental, driven by the ramp inside the internal synthdef; INPUT names an audio input of a processor such as a waveshaper or `adaa-1`, fed a sine sweep the function makes from the same recurrence, of amplitude LEVEL (default 1).
- The function on a given signal, for synthetic known answers, stays internal.
- **`:settle` (added by Cian, 2026-12-23):** the seconds of output ignored at the start, one FRAME by default, so that a filter's start-up from silence isn't counted. The ugen still runs from FROM, so the measured part of the default sweep starts at 148 Hz; `:settle 0` counts every sample.
- The docstring states the floor: with no aliasing it reads, at the defaults, about −54 to −79 dB on a filtered sine and −61 to −69 dB on a filtered band-limited saw (measured with the implementation and the default settle), and a reading at or below the floor means nothing. It also says that resonant filters have a much higher floor, and that a frame near the shortest allowed reads low.

- [ ] **Step 1: Write failing tests.** `sweep-alias-known-answer`: M1 (approved 2026-12-23).
- [ ] **Step 2: Run.** Expected: FAIL. **Step 3: Implement; measure on macOS; propose M1 with the numbers; add the approved assertion.** **Step 4: Run** `make test`. Expected: PASS.
- [ ] **Step 5:** Extend the guide with `sweep-alias-energy` on the guide's driven `tanh` (printed to 0.1 dB only where arm64 and amd64 agree). **Commit** `feat(measure): alias energy over a sweep`.

### Task 10: Workshop: the helpers 3b2 unlocks

Per-task review: no (the whole-branch review covers it).

Under AGENTS.md's workshop rule: every open item of `lisp/ugens-workshop/IDEAS.md` whose prerequisite this plan provides.

**Changed since the plan was written (2026-12-23).** The branch was rebased onto main, whose PR #24 had already added `hadamard-4`, `hadamard-8`, `householder-4`, `householder-8` and `adaa-1` with references. They are not rewritten: the four matrix ugens get `:width` and contract tests, and `householder-mix` is new beside them. No output bit changes. The engine has no `tanh` operator; "plain tanh" is the workshop's `tanh-exp`.

**Files:** Modify `lisp/ugens-workshop/building-blocks.lisp`, `helpers.lisp`, `tests.lisp`, `package.lisp`, `IDEAS.md`.

- [ ] **Step 1: Write failing tests.** `hadamard-4`, `hadamard-8`, `householder-4`, `householder-8` (`:expand nil :width 4` or `8`) and `householder-mix` (`:expand nil`, any width, by `length`): each passes the contract tests (`householder-mix` at 3, 4 and 8) and matches its `:reference` bit for bit; a call with another width than a fixed one is a compile error; `householder-mix` at 4 and 8 is `householder-4` and `-8` bit for bit; the energy error on random inputs (M3) is printed. `adaa-1`: its swept alias energy, tanh's and its own floor (`sweep-alias-energy` with `:input`, which makes the same sweep for each; no sweep generator of the workshop's own) are printed. Both are asserted at the approved limits, M2 and M3.
- [ ] **Step 2: Run** `lisp/ugens-workshop/test.sh`. Expected: FAIL. **Step 3: Implement; measure M2 and M3 on macOS and Linux arm64; propose them; add the approved assertions** in a later commit.
- [ ] **Step 4:** Remove `reference-mismatch` (function, export, docstring). Contract check 7 replaces it at 48 kHz, 64-sample blocks and two values per parameter. The workshop's comparisons at other sample rates, block sizes, parameter values and signals stay, through a helper private to `tests.lisp`. Update `IDEAS.md`: move the done items to Done.
- [ ] **Step 5: Listening check (Cian).** Give Cian the exact command: on a real-device server, a sine sweep rising exponentially from 100 Hz to 10 kHz over 8 s at a drive of 4, through plain `tanh`, then the same through `adaa-1`, each at −12 dBFS, and what to listen for: the aliasing heard in the `tanh` run as tones falling or folding against the rising sweep, mostly in the upper half, much quieter in the `adaa-1` run. Wait for Cian's result.
- [ ] **Step 6: Run** `lisp/ugens-workshop/test.sh` and `make test`. Expected: PASS. **Commit** `feat(workshop): matrix mixers, adaa-1's swept aliasing; reference-mismatch retired`.

### End of plan 3b2: review and PR

- [ ] Whole-branch review on Opus; fix findings.
- [ ] macOS `make test` and `make check-docs`; the Linux check on nami-linux from a fresh clone; push; green CI.
- [ ] PR description: what was done, what moved to 3b3 (S1), the spec changes, and the client-track request above for Cian to pass to Gemini. Report to Cian and stop.
