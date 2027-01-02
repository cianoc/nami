# Nami S1c: Segment-Map Annotation Refactor — Implementation Plan

> **For agentic workers:** REQUIRED SUB-SKILL: Use superpowers:subagent-driven-development to implement this plan task-by-task. Steps use checkbox (`- [ ]`) syntax for tracking.

**Status:** approved by Cian on 2026-12-24. The reference-model fix (Q1) is in as `bb579c7`; Task 1 starts on it.

**Goal:** Make the code that carries regions, labels and loops through edits simpler, with no change in behaviour except that the known mismatches with the reference model go away.

**Architecture:** An edit under way keeps, for each kind of annotation and each channel, one ordered list of parts per copy (a *lane*). A step places its sources' lanes through the segment map and nothing else. When a version settles, one pass hands off slivers, reads runs off the lanes and works out channel masks. One matching function decides what is the same on two channels, in place of today's five separate keys.

**Tier:** Full (AGENTS.md): most capable model, a fresh agent per task, reviews where marked, a whole-branch review at the end. Client-track code, run by Claude this time.

**Tech Stack:** SBCL 2.6.11 (`tools/sbcl-version`), ASDF, Parachute.

**Spec:** `docs/superpowers/specs/2026-12-05-sound-design.md` (Regions, Loops). Two sentences are added to its regions paragraph in Task 4 (Q7 and Q9, approved) and one to its Loops paragraph in Task 5 (Q6, approved); nothing else changes, and its table of plans isn't edited to list S1c (that would need your approval as a spec change). The rules in detail are the header comment of `lisp/sound/tests/reference-model-tests.lisp:9-60`.

**Branch:** `sound-refactor`, off `8c6b4ce` (S1b, #29); one pull request; Cian merges.

## Cian's answers (approved 2026-12-24)

- **Q1. The reference model has a fault.** A step that changes nothing makes the model forget a lost loop. S has 2 frames and a loop on all of them; `(:repeat s)` has loops [0, 2) and [2, 4). A region function on [1, 3) joins its input to itself and trims frame 2 to 3. The result has only loop [0, 2), so [2, 4) is lost. The model and the code both say so. Put `(:trim (1) (0 4))` between the join and the trim, which keeps everything, and the model reports nothing lost; the code still warns, correctly. Cause: `ref-arrange` (`reference-model-tests.lisp:368`) gives every frame of a span the loops of the whole span, even when nothing is scaled. It showed up once in about 66,000 chains of small pieces.
  - *Answer:* a separate model-maintainer session checks Appendix A against the rules and applies it. **Task 1 starts on top of its commit, not before.** Done in `bb579c7`: Appendix A was right but incomplete, since each frame must also keep the name of its own loop. Its test is `step-that-changes-nothing-tests`.
- **Q2. `*known-mismatches*` is inside the model file.** Its entries count as skipped even once the code agrees.
  - *Answer:* the cases become normal tests in `segment-map-tests.lisp` (Tasks 4 and 5). The maintainer session moves the list entries in Task 6; tell Cian when it's time.
- **Q3. One region mismatch isn't on the list** (Appendix B): a region runs one frame too far after a channel mix, for the same cause as `region-scaled-then-channels-mixed`.
  - *Answer:* it counts as known. Fix it in Task 4, with its recipe as a test.
- **Q4. `model3-regression-tests` case 5** (`segment-map-tests.lisp:1455-1485`) reads `pending-loops-origin-intervals` through `%raw`, which goes away.
  - *Answer:* it may get its number another way (a new internal `%loop-origin-counts`). The assertions stay identical: 18 rounds, exactly 1 interval each time.
- **Q5. The stress run** is `lisp/sound/test.sh stress`, run by hand and not in CI, plus a slice of about 2 seconds in the default suite that splits and merges channels as separate edits.
  - *Answer:* approved, with its two assertions: 0 mismatches in 400 chains, and more than 60 merges.
- **Runs worked out mid-edit at mixes** (D3) are fine.
- **New known mismatch** (found with the model fix, and there before it): a join puts the start of loop B right before the end of loop A. When A is then put together again from its own frames, reversed, the code takes it for B, so replacing it with the original A gives a false "did not survive" warning. Three checks in `step-that-changes-nothing-tests` (`reference-model-tests.lisp`) are skipped for it.
  - *Answer:* fix it in Task 5 and turn those three skips back into normal checks there. That is the only edit to the model file this plan makes.
- **Q6. Which of two tied loop copies keeps its name** (Appendix C). Found while rerunning the baseline on `bb579c7`; the model from before the fix gives the same. Two whole copies of a loop start at the same frame, both split off once, and both come from the same channel of a merge. The rules decide by start, then standing, then channel, so they don't settle this. The model keeps the name on the copy that had it before the merge. The code gives it to the copy with the lower number, and so misses a warning one edit later.
  - *Answer:* the copy that had the name before the merge keeps it, because a merge never moves a name between copies already on one channel. It counts as known. Task 5 fixes it, with Appendix C's recipe as a test, and adds the rule to the code's docstring and the spec's Loops paragraph. In Task 6 the maintainer session adds the same line to the model's rules. The sentence is in Q13.
- **Q7. Which side a merged sliver is on** (Appendix D). Found by Task 1's new mix chains. A mix makes alike slivers of two channels into one, but they can be on different sides of a cut. The model keeps the lower channel's side. The code keeps that of whichever is first in its list, so another copy's sliver can be dropped and two regions become one. The rules don't say which.
  - *Answer:* the lower channel's side is kept, as the model does. It counts as known. Task 4 fixes it, with Appendix D's recipe as a test, and adds the rule to the spec's region paragraph. In Task 6 the maintainer session adds it to the model's rules.
- **Q8. Memory for the default suite.** It passes with a 1,000 MB heap and dies at 960; SBCL's default here is 1,024. Later tasks add tests.
  - *Answer:* `lisp/sound/test.sh` may ask for 2 GB in all its modes. Every stage also reports the suite's peak memory and what a cut allocates, and Task 4 should bring that allocation back towards S1a's.
- **Q9. Which part plays first when a mix brings two different copies to one frame** (found by Task 4; recipe in `task-4-scratch/tie.lisp` in the ledger's folder). An edit can use both sides of a cut, one on each channel, in different copies of a region. The side that plays first keeps the zero-length part, and no rule said which that is at one frame.
  - *Answer (2026-12-25):* the lower channel plays first, as the model does (checked with the lower channel on either side of the cut). Spec sentence, approved word for word, in the same commit as the code, after Q7's: "When a mix brings parts of different copies of a region that were compressed to zero frames, from opposite sides of a cut, to the same frame, the lower channel's part counts as playing first." The recipe is a test, with the lower channel on each side of the cut. If the stress run finds a case where the model orders such parts differently, stop and tell Cian.
- **Q10. Copies of a region that change places in `sound-regions`.**
  - *Answer (2026-12-25):* allowed only between copies of the same region: same id, so the same text. Two different regions never change places, even if they share name, start, end and channels.
  - *Changed (2026-12-26):* the rare places where two different regions do change places are accepted, for the order in the list only: known difference 3 below.
- **Q11. Regions on a silent output of `remix`.** The old code and the model differ here, and the model isn't changed.
  - *Answer (2026-12-25):* the old behaviour stays exactly. A region with no channel list stays on every output, silent ones included; a region limited to channels follows their audio. The case inside an edit where the old code drops the region stays too. If this takes more than a small special case, stop and tell Cian what it costs.
  - *Changed (2026-12-26):* the exact fix (32 more lines) and a partial one (6) are left out: known difference 1 below. Only regions on silent outputs may differ. Audio, and regions on any other channel, may not.
- **Q12. Alike loop slivers made one at a merge** (cause found in Task 5; `main` has the fault too, since S1b). A top-level merge matches the parts that are the same on both channels. `%runs-of-copy` uses its table for that within one channel too, without counting, and `%spread-runs` counts per set of channels. So the later of two alike slivers of a loop on one channel is folded into the first. If a later join plays on from the one that's gone, the loop can't be put together again.
  - *It can show in a result:* `sound-loops` (the public list, `:loops` in the metadata) lacks a loop or has one too many; a warning is missing, false or about the wrong loop; and a written WAV has the wrong loops, because the writer reads that list. This was wrong in the plan before, which said it never shows there. It takes parts under half an output frame that land on one frame before the merge, so it's rare: 128 of 105,000 chains made for it, none of 273,000 others. Smallest recipe, S being 2 frames with a loop on both; the model has a loop at [1, 2), the old code none:

    ```lisp
    (:join (:merge (:scale (:insert-silence (:join (:trim s 0 1) s (:trim s 0 1)) 0 5) 1) (:trim s 0 1))
           (:merge (:trim s 1 2) (:trim s 1 2)))
    ```
  - It explains `channels-in-functions-2-deep` 5004/598, which has a loop too many.
  - *Answer (2026-12-26):* the parts stay separate, as in the model. It counts as known: a difference from the old code with this cause is fine when the new code agrees with the model, and the report gives the count. Tests: the smallest recipe, a loop too many, a missing or false warning, a WAV written and read back with exported operations only, and one case with three channels and alike slivers on two of them, whose result is worked out from the rules first. No separate fix on `main`; the pull request description mentions the fault.
- **Q13. Which copy has the name after a merge: the sentence made narrower, and a fault in the model** (both found in Task 5). S has 4 stereo frames with a loop on all of them, and each recipe is the steps of `(:edit-region s nil nil nil (...))`:

  ```lisp
  ;; A
  ((:split (0) (0)) (:scale (1) (2)) (:insert-silence (2) (2 2)) (:trim (1) (0 2)) (:insert-silence (4) (2 2))
   (:merge (1 3) ()) (:split (6) (0)) (:merge (5 7) ()))
  ;; B
  ((:split (0) (0)) (:insert-silence (1) (0 6)) (:trim (2) (0 6)) (:scale (1) (6)) (:overlay (3 4) (0)) (:overlay (5 1) (0))
   (:trim (6) (4 6)) (:insert-silence (7) (2 4)) (:merge (8 6) ()))
  ;; C: as A up to the split, then
  ((:trim (7) (0 2)) (:insert-silence (8) (2 2)) (:merge (9 7) ()))
  ```

  One channel has two whole copies of the loop, and the last merge adds a lower channel that has only a part of the one with the name. That one is then split off once more. In C, the lower channel also has the other copy whole, which has the name there. Putting S in place of everything shows which copy has the name, because the warning is about the other one.

  | | A | B | C |
  |---|---|---|---|
  | Copies on the higher channel | [0, 4), [0, 2) | [0, 6), [0, 4) | [0, 4), [0, 2) |
  | Has the name before the last merge | [0, 4) | [0, 6) | [0, 4) on the higher channel, [0, 2) on the lower one |
  | Times split off, after it | 1 and 1 | 2 and 1 | 1 and 1 |
  | Has the name after it, by the rules | **[0, 4)** | **[0, 4)** | **[0, 2)** |
  | Model | [0, 2) | [0, 4) | [0, 2) |
  | Old code | [0, 2) | [0, 4) | [0, 2) |
  | New code | [0, 4) | [0, 4) | [0, 2) |
  | Warning when S replaces it all, by the rules | Loop [0, 2) | Loop [0, 6) | Loop [0, 4) |

  - *Answer (2026-12-26):* the sentence approved in Q6 is replaced by "When a merge leaves copies that start at the same frame with equal standing, the lowest channel that has one of them whole decides: of those on it, the one that came first there before the merge gets the loop's identity." "Came first there" means the copy that had the name on that channel. If it's no longer among the tied ones, it's the next in line: split off less often, then mixed in earlier. In A, the lowest channel with a tied copy whole is the higher one, where [0, 4) had the name. In B the copies don't tie, so the one split off less often gets it. In C the lower channel has [0, 2) whole, so it decides. The code already does all three and stays as it is. A is a fault in the model, which the maintainer session corrects in Task 6. All the recipes here are tests in `segment-map-tests.lisp`. Until the model is corrected, only mismatches with exactly A's cause are accepted, and each report gives the count.
  - *Why the first sentence changed:* "A merge never moves a loop's identity between copies that were already on one channel: the copy that had it before keeps it", also covered copies that don't tie. With three copies the rules could then go round in a circle. Say that after a merge A has been split off once, and B and C twice. B had the name before A, so B goes before A. A was split off less often than C, so A goes before C. C is on a lower channel than B, and they tie, so C goes before B.
  - *Why the second wording changed too:* it was "When a merge leaves copies that were already on one channel starting at the same frame with equal standing, the copy that had a loop's identity before keeps it. If different channels had it on different copies, the lowest of those channels decides." It gave the wrong copy the name in this merge of three channels. S has 4 frames, 3 channels and a loop on all of them:

    ```lisp
    ;; D
    ((:split (0) (0)) (:scale (1) (3)) (:insert-silence (2) (3 1)) (:scale (1) (2)) (:insert-silence (4) (2 2))
     (:overlay (1 3) (0)) (:overlay (6 5) (0)) (:trim (7) (2 4)) (:insert-silence (8) (0 2)) (:trim (7) (0 3)) (:insert-silence (10) (3 1))
     (:merge (9 11 7) ()))
    ```

    | Channel | Copies it has whole | Has the name there before the merge |
    |---|---|---|
    | 0 | none, only the ends of [0, 4) and [0, 3) | none |
    | 1 | [0, 3), [0, 2) | [0, 3) |
    | 2 | [0, 4), [0, 3), [0, 2) | [0, 4) |

    After the merge, [0, 3) has been split off twice, and [0, 4) and [0, 2) once each, so those two tie. By that wording [0, 4) keeps the name, because both were on channel 2 and it had the name there. The old code, the new code and the model all give it to [0, 2), as the final sentence does: channel 1 is the lowest that has a tied copy whole. S in place of everything then warns about [0, 4) and [0, 3). The new code follows the final sentence in 44,000 random merges of three channels, 6,442 of them ties, and in 14,000 more of two to four.
- **Left open on purpose (Cian, 2026-12-26): loop copies that start apart at a merge, and only start together after a later scaling.** The sentence in Q13 is about copies that start at the same frame at the merge, so it doesn't cover them. The code, old and new, and the model agree: the copy that was mixed in first gets the name. S has 4 frames, 2 channels and a loop on all of them. The recipe is from the model's maintainer:

    ```lisp
    ((:split (0) (0)) (:insert-silence (1) (0 4)) (:trim (2) (0 4)) (:scale (1) (2)) (:insert-silence (4) (0 1)) (:insert-silence (5) (3 1))
     (:overlay (3 6) (0)) (:overlay (7 1) (0)) (:merge (3 8) ()) (:scale (9) (2)))
    ```

    After the merge the loops are [0, 4) and [1, 3), and [0, 4) has the name because it starts first; S in place of everything then warns about [1, 3). Scaled to 2 frames they are [0, 2) and [0, 1). Now [0, 1), which was mixed in first, has the name, and the warning is about [0, 2). No rule says this and no test pins it.
- **Changes found in Task 4 that stay (2026-12-25), each with a test:** a mix of three channels no longer lists one region twice; the stretches beside a dropped zero-length part are one again, for labels too; a region limited to channels `(2 0)` keeps that order when its channels are split and merged in one edit. Real overlapping copies from a mix are still listed separately, with a test.
- **Stop before Task 5 (2026-12-25):** report the cut on 16,000 copies beside S1a in the same session, the suite's peak memory, and the expected size of `segments.lisp`, split into code and comments. Push once the suite is green, then wait for Cian.
- **Added: cut speed.** Try to recover S1a's speed for one cut (11.3 ms on 16,000 copies, now 29–30 ms), and report absolute times at every stage. See D8.

Two notes:
- Case 3 of `spread-and-origin-interval-tests` and the `folded-seen` case are the same test (`segment-map-tests.lisp:1286-1313`, the file's only skip). So there are three documented mismatches, not four. The suite's "6 skipped" counts each twice.
- Case 3 already expects the model's answer, `((:r 0 2 nil))`. Making it a normal test only removes the `skip`.

## Baseline, measured on `8c6b4ce` (2026-12-24, Apple Silicon Mac, SBCL 2.6.11)

- **Suite:** 2922 passed, 0 failed, 6 skipped, 71 s.
- **Model chains on fresh seeds:**

| Chains | Count | Mismatches |
|---|---|---|
| Small pieces, region functions two deep | 48,000 | 1 (Q1) |
| Small pieces, no region functions | 18,200 | 0 |
| `run-reference-chains` | 4,800 | 0 |
| Scale-heavy | 3,600 | 0 |
| New: split, merge and swap as separate edits | 38,400 | 1 (Q3) |

- **Speed,** fastest of several runs, nothing else running:

| Case | 1,600 copies | 16,000 copies |
|---|---|---|
| One `cut` (S1a, `aeeb15c`: 1.1 / 11.3 ms) | 2.6 ms | 29–30 ms |
| `apply-to-region` on 100 frames, 3 steps | 6.6 ms | 67.8 ms |
| Region function on the whole sound, 3 steps | 16.5 ms | 173.2 ms |
| Split, reverse one channel, merge, in a region function | 29.7 ms | 348.6 ms |
| Mix two channels | 2.7 ms | 30.1 ms |

| Case | Smaller | Larger |
|---|---|---|
| One cut sliver repeated (1,000 / 4,000) | 8.3 ms | 32.9 ms |
| Moving region stretches, per step (50 / 200 steps) | 1.86 ms | 3.04 ms |

S1b made a cut about 2.5 times slower than S1a. The ratio guard can't see that, so every stage reports these absolute times as well. A profile of the cut on 16,000 copies shows why: it allocates 31.8 MB (S1a: 11.7 MB), and about a third of the time goes on the `equal` keys that match runs across channels (`%item-equiv-key` with `%coalesce-spans` 18%, `gethash` on them 14%).

**Again on `bb579c7`:** suite 2,955 passed, 0 failed, 12 skipped. The same 113,000 chains plus 93,800 on fresh seeds: the Q1 mismatch is gone, and two others turned up besides Q3's. One is a region at a mix (piece chains, seed 540001, trial 1564). It has the same cause as Q3 and `region-scaled-then-channels-mixed`: matching the k-th of several alike slivers in `shared-p` clears both. The other is Q6.

## Decisions

Line numbers in `reference-model-tests.lisp` below are from before `bb579c7`; from line 370 on they are now 10 higher, and from `*known-mismatches*` on 63 higher.

- **D1. Everything stays in `segments.lisp`.** Moving code to a new file would hide what changed.
- **D2. Lanes are shared, not copied.** Channels fed by the same source lanes through the same segments get the same (`eq`) lane, and `%settled-layout` gives channels with the same annotations the same lanes, so a stereo sound with regions on both channels costs what it does today.
- **D3. Mixing still needs runs mid-edit.** Your brief says to build runs only when an edit settles. The rules make one exception: where channels are mixed or merged, a run that isn't the same on both becomes a separate copy *as a whole*. That step reads runs with the same function settling uses, and keeps none of them.
- **D4. Sides in the sliver's own direction.** A cut puts a sliver `:before` or `:after` as heard. Stored side = heard side if the sliver plays forward, else the opposite. Reversing flips both the direction and the side as heard, so the stored side never changes. The model stores sides relative to the sliver's first direction; that differs by the same flip for every sliver of one origin, and only slivers of one origin are compared. So `first-dir` isn't needed.
- **D5. Every version settles the same way,** whether it is a single edit or a step. A step also keeps its lanes. This fixes `loop-copies-separated-after-hand-off`, because a top-level merge now separates copies before hand-off.
- **D6. Kept, as the rules need them:** the side list per cut, origin intervals, and the split between a version's lanes and its settled form.
- **D7. Kept as they are:** segment maps, exactness, metadata, points (`%follow-point(s)`), rounding, and the warning texts. `eval.lisp`, `splice.lisp`, `edit.lisp` and `channels.lisp` aren't touched.

- **D8. Cut speed is a goal, not a test, and so is what a cut allocates.** On 16,000 copies that is 31.8 MB now and was 11.7 MB in S1a; every stage reports it beside the time. One cut should take no more than S1a's 1.1 ms on 1,600 copies and 11.3 ms on 16,000. Lanes should bring most of it by themselves: they need no `equal` keys and no masks mid-edit, and channels that share a lane skip the matching (D2). On top of that, an edit whose placed parts include no sliver skips naming, sides and hand-off. Beyond this, no special path for cuts: a second way to settle would bring back what this plan removes. It is part of the success criterion. If it is missed, the report gives the time reached, a profile, and what closing the gap would cost, for Cian to decide.

## Global Constraints

- `reference-model-tests.lisp` is the referee. Don't edit it; only the model-maintainer session does (Q1, Q2). The one exception is the three skips Task 5 removes. The fault in Q13 is the maintainer's to correct. If it seems wrong, stop and tell Cian with a recipe.
- No behaviour change except the known mismatches. That includes the order of `sound-regions` and `sound-labels`, spans, loop identity, and the text and order of warnings.
- Never weaken or skip a test. No new assertion on a measured number without Cian's approval.
- The 16,000-copies guard (`segment-map-tests.lisp:560`, under 30x) and the moving-stretch guard (`:1557`, under 4x) stay as they are.
- `sbcl` always with `--noinform --non-interactive --disable-debugger`, never a running image.
- Long checks are split over at most 7 processes. Timings run alone, never beside other work.
- The full suite runs once before each commit; targeted tests while working. That run goes through `/usr/bin/time -l`, and the report gives its peak memory (maximum resident set size), always with the 2 GB heap.
- Reports name tests by file:line, and show each changed test failing on the old code or its result proven equal.
- Each task's report says whether CI was green on its commits (draft pull request #32).
- Commits end with the session's attribution line. Stage files by path.
- Work only in `~/Projects/nami-refactor`. macOS, then `nami-linux`, then CI.

## Review Focus

1. **Several regions starting at the same frame:** `find-region` and the `use-first` restart take the earliest, so their order must not move. The model sorts before comparing and can't see this. Task 1's log compares order; Task 4 adds `regions-at-one-frame-keep-their-order-tests`.
2. **Three or more channels:** the model's chains only use one or two. With channels 1 and 2 alike but different from 0, or a downmix that leaves channel 0 out, each region must still appear once per differing copy. Task 4, `three-channel-mix-tests`.
3. **A region function that signals an error partway:** the next edit of the same sound behaves as if the failed one never ran, with no lanes left over. Task 6, `failed-edit-leaves-nothing-behind-tests`.
4. **A version saved from inside a region function and used in a later edit:** it counts as settled there, with no slivers from the old edit. Task 6, `saved-step-is-settled-in-a-later-edit-tests`.
5. **Many different regions met by many segments** (a `zigzag` with 1,000 legs over 1,000 regions): time grows with the number of overlaps, not with regions times segments. A row in Task 1's timing table; no assertion.

## How equivalence is checked

Each check runs at the end of every task from Task 2 on.

- **E1. Suite:** `lisp/sound/test.sh`, no failures.
- **E2. Against the model:** `test.sh stress model SEED`: about 50,000 chains in about a minute, with fresh seeds at every stage. Task 6 runs at least 500,000. Required: 0 mismatches outside the list below.
- **E3. Against the old code:** `test.sh stress log SEED FILE` writes a line for each version made. It is run once on `8c6b4ce`, exported with `git archive` to the scratchpad, and once on the branch, with the same seeds; then the two files are compared. E3 sees what the model can't: order, spans, cut-off loop parts, copies, names, metadata and segment maps. Each differing line must be one where the old code disagrees with the model and the new code agrees. Any other difference stops the task. The comparison goes field by field: a field may differ only if the old verdict names a mismatch that shows in it and the new one doesn't. A change of order alone is never accepted. A line can pass while a mismatch of another kind stays on it, so each report also gives the number of lines the new code still has wrong. Both sides use the corrected model file, since the generators live in it.

The list: `region-scaled-then-channels-mixed`, `loop-copies-separated-after-hand-off`, case 3, the chain in Q3, the loop put together again after a join (`step-that-changes-nothing-tests`), the tied loop copies in Q6, the merged sliver's side in Q7, and the merged loop slivers in Q12. The chain in Q1 isn't on it: the model is corrected. Q13 isn't on it either, because there the model is wrong and gets corrected in Task 6; mismatches with exactly the cause of its recipe A are accepted until then, and counted. Each log line ends with the model's verdict, so the comparison applies this rule itself. Each report says how many the old code got wrong on those seeds and how many are left.

**Known difference that stays: silent outputs (Q11).** On an output that a `remix` leaves silent, the model has no region at all, and the code keeps one that has no channel list. So the model doesn't judge regions there: the new code must give what the old code gives, line for line. The stress run has its own generator for silent outputs, so the chains of the others stay the same for a seed. A difference from the old code on a silent output is never accepted because the model agrees with it. The model judges regions on a channel only if nothing on it comes from a silent output: not on one that a mix adds a silent channel to, or that is silent for a few frames. About 14 in 100 of the channels it leaves out can be heard. `compare` checks those against the old code, and `stress model` prints how many were judged. Judging outputs that mix in a silent channel too gave 27 mismatches in 11,200 chains instead of 5; in those looked at, the model's step keeps other regions on silence than the code does. No more work goes into this (Cian, 2026-12-26).

**The stress run's own step for `remix` can also reach a channel that is judged.** `silent-outputs` 7340013/328 is a mismatch in `stress model`, with the same result from `8c6b4ce`, the branch before Task 5 and Task 5. The code is right. S has 2 channels of 4 frames, with `:all` on all of it:

```lisp
(apply-to-region s (span 0 3)
  (lambda (x)
    (flet ((half (c)                    ; frames 0-2 of one channel, made 1 frame
             (varispeed (nth c (split-channels x)) 2 :method :tape :region (span 0 2) :crossfade 0)))
      (remix (remix (merge-channels (list (half 0) (half 1)))
                    '((0 0) (0 1)))     ; channel 0 silent
             '((1 1) (0 1)))))          ; 0: the silent one and channel 1. 1: channel 1 alone
  :crossfade 0)
```

- By the rules, `:all` on channel 1 is [0, 3), as the code has it: nothing overlaps there. The stress run expects [0, 2) and [2, 3).
- *Cause:* `kept-in-silence` in `stress.lisp` decides frame by frame, so it keeps a part of the region on the silent output, where the code keeps a region whole or not at all. The next remix mixes that output with another channel, and `separate-mixed-channels` takes the part for an overlapping copy. It then gives the other channel's region a new copy on every output, also where that channel is passed on alone.
- It needs a silent output, and audio isn't affected. The reference model isn't involved.
- *Ruling (Cian, 2026-12-26):* the step stays as it is. In Task 6, check each such mismatch by hand, and count it only if it has a silent output and exactly this cause. Stop and tell Cian if there are more than three, or if one has another cause.

**Order (Q10).** `compare` accepts a change of places only between copies with one region id, and counts such lines separately.

**Known differences from the old code (accepted by Cian, 2026-12-26).** `compare` accepts them only in the chains listed in `*known-differences*` in `stress.lisp`, and only if the line differs in just the way described. Added under the rule below on 2026-12-26, from fresh seeds 90100: 4 chains, all with identical audio. A chain that isn't listed is rejected, however much it looks like these. If it fits a description exactly and its audio is identical, add it here and to the list, and report how many were added. In a chain without any silence, which means that no version in it has a silent channel, the rule under E3 applies as in the other generators: a change is fine if the old code disagrees with the model and the new code agrees. The verdict for `silent-outputs` doesn't compare channel lists, so check such a line by hand against the model's regions, then list the chain and count it. A change of order alone is never accepted this way. Stop and tell Cian if one doesn't fit, or if a kind becomes clearly more common than the rates given here. "Step" is the first one that differs.

1. **Regions on a silent output inside a region function** (`:silent-coverage`). A region there covers another part of the original, or is divided into copies differently. Audio is the same, and so are the regions on every channel that isn't silent; both were checked in each of these chains.

   | Generator | Seed | Trial | Step | In `compare` |
   |---|---|---|---|---|
   | `silent-outputs` | 1 | 4 | 6 | yes |
   | `silent-outputs` | 2 | 133 | 7 | yes |
   | `silent-outputs` | 502 | 68 | 4 | yes |
   | `silent-outputs` | 511 | 90 | 6 | yes |
   | `silent-outputs` | 777002 | 111 | 9 | yes |
   | `silent-outputs` | 1035 | 87 | 6 | yes |
   | `silent-outputs` | 314160 | 134 | 8 | yes |
   | `silent-outputs` | 314169 | 21 | 8 | yes |
   | `silent-outputs` | 7340007 | 32 | 6 | yes |
   | `silent-outputs` | 1006 | 329 | 3 | no |
   | `silent-outputs` | 1008 | 196 | 2 | no |
   | `silent-outputs` | 1037 | 322 | 1 | no |

   The three of 314160, 314169 and 7340007 were added in Task 5 under the rule above; audio and the regions on every channel that isn't silent are identical. The last three, with 1035/87, are the 4 of 16,000 (seeds 1000–1039, 400 chains each). A log has only trials 0–149 of a seed, so `compare` never meets those marked "no".

   Two effects go further, and are accepted too as long as audio is identical (`rv.lisp` in the ledger's folder shows both):
   - *A region can be missing* on a silent output inside a region function where the old code keeps it, in about 14 of 120,000 random chains.
   - *A silent version can bring a region to channels that aren't silent.* A region that is now listed once, on every channel, stays on a silent output at top level, where the old code listed it per channel and dropped it. Laid over an audible sound, that version brings the region along. In 60,000 random chains, 1 differed on audible channels.

2. **A region listed once on channels that also have a silent stretch** (`:listed-once`). The old code lists it more than once there, with the same start, end and coverage. All are from `silent-outputs`:
   - In `compare`: 777005/37, 1029/130, 1031/44, 1038/30, 41002/21, 41011/31, 41011/85, 52003/47, 83001/24, 90103/118, 90105/10, 90111/141 (seed/trial). In 9 seed sets, that's 12 of 18,900 chains.
   - Beyond a log's trials: 1001/200, 1007/272, 1029/335, 1033/305, 1039/349, 1010/256.
   - 83001/24 and 1010/256 don't quite fit the description: the old code lists the region as two copies, one on each of two channels, and the new code and the model have it once on both. In 83001/24, the versions that differ have no silent channel. Cian accepted both on 2026-12-26.
   - 90111/141 has other lines too: only other copy names, and at step 8 a region that stays on a silent output inside a region function, where the old code dropped it (the second further effect under 1). So it's listed with three kinds, and each line must fit one.

   8 of the 16,000 chains above are of this kind.

3. **Two different regions that start at the same frame, or copies of one region, change places in the list.** Start, end, channels and coverage are right.
   - *Different regions:* `fz7.lisp` in the ledger's folder, a random test outside the stress run, in mode `fn` with 6 steps: 12/5958, 21/5317 and 60/1379. And `silent-outputs` 1038/161, at a trial that a log doesn't reach. In `compare`: `pieces-in-functions-3-deep` 90111/46 (`:places`), step 5, inside a region function, the only one in 9 seed sets (189,000 chains). It rejects such a line in any other chain. Cian confirmed on 2026-12-26 that it stays listed here: the rule about order is for changes that the model would justify. And `mixes-in-functions` 7340010/94 (`:places`), 9 versions in step 2, accepted by Cian on 2026-12-26, the second in about 231,000 chains. The old code wrongly cuts `:right` in two at step 1, so it lists it after `:all` later. Both orders agree with the model, audio is identical, and `use-first` can't pick another region.
   - *Copies of one region:* `compare` accepts these in any chain, and counts them.
   - *This reaches `use-first`*, which takes the first of the regions that start together, and promises no more than the earliest start. It can pick another region of the same name, or another copy of the region, with another length or other channels. That's accepted for both. In 180,000 chains of `fz7.lisp` (`fn`), two different regions changed places in 1, and copies of one region did so in a way that `use-first` shows in 14: 11 with another length and 3 with other channels. There is no tie rule in this plan.

4. **Only the name that the log gives a copy** (`:copy-names`): `mixes-in-functions` 20261226/91, step 5. The log names a copy by where it was first met. The old code has that region too long at step 1, which is one of its known mistakes, so the name differs from then on.

5. **Only which copy of a loop has the name** (accepted 2026-12-26, found in Task 5). The model agrees with both codes in these versions, because it can't tell apart two copies that lie in one place with the same coverage. It never shows in the public loop list or a file. It can change a later warning, and there the usual rule applies: the new code must agree with the model, or with the sentence in cases like Q13's A.
   - *Swaps:* two copies in one place with equal coverage change names. The old code gives the name to the lower copy number; the new code follows the rules on standing. `compare` accepts them in any chain, but only if everything else in that version is identical: positions, coverage, order, loop list, warnings and audio. It counts them. On ten seed sets: 341 versions. Tell Cian if they become clearly more common than now, 44 chains of 210,000 with the next kind included. A fresh seed set (7340001) had 9 chains in 21,000, 7 with swaps and 2 of the next kind; about 4 were expected.
   - *Names carried on from an earlier step,* where the old code has a known mistake or Q13's fault. 35 versions on the ten seed sets, in chains that `compare` knows by name: `loop-pieces` 1037/192, 41000/14, 52002/178, 52004/46, 777009/101 and 90110/54, `pieces-in-functions-2-deep` 1037/33, `channels-in-functions-2-deep` 41004/59 and 83008/39. Added under the rule above from the fresh set, with identical audio: `loop-pieces` 7340001/267 and `channels-in-functions-2-deep` 7340014/30.

6. **Warnings about loops from other sounds** that a region function uses: one missing, in another order, or with another position (accepted 2026-12-26, found in Task 5's review). Loop lists and files are the same. The cause is always the same: a step cuts such a loop apart and closes the gap again, so its version has the loop whole. The old code looked for lost loops before a step's pieces were put back together, and reports it there. The new code looks after that, and reports it at the step that really loses it, if there is one. In the recipes, P has 2 frames and GAP 1 silent frame; E has 2 frames with a loop [0, 2), F has 3 with a loop [1, 3), and LATER is `(insert e gap (samples 0))`, which has E's loop at [1, 3). Each is `(apply-to-region p nil (lambda (x) ... x) :crossfade 0)` and starts with SHRINK, whose version has E's loop whole, at [0, 1):

   ```lisp
   (varispeed (insert (join-sounds (list e e)) gap (samples 1)) 5 :method :zero-order)  ; SHRINK
   ```

   | | Steps | Old code warns | New code warns |
   |---|---|---|---|
   | Missing | SHRINK | [0, 2) | nothing |
   | Another order | SHRINK, `(trim f (samples 0) (samples 2))`, `(trim e (samples 0) (samples 1))` | [0, 2), [1, 3) | [1, 3), [0, 2) |
   | Another position | SHRINK, `(trim later (samples 0) (samples 2))` | [0, 2) | [1, 3) |

   - *What the rules say:* the spec asks for one warning for each lost loop, and says nothing about their order, or which position to name when two versions have the same loop. By the model's rules, a version kept from inside a region function "is as if the edit had stopped there", and there the loop is whole. So SHRINK loses nothing, and the new code is right. The old code itself gives no warning if SHRINK's version is part of the result, and the new code's order and position without SHRINK.
   - *How often:* in 204,900 chains, 6 with only missing warnings, 6 with another order, 1 with another position. In the new generator's 7,000 chains, 1 missing (14/76). In the reviewer's 97,000 chains, 2 missing (6123 and 14084).
   - *The model can't judge these,* because its region functions don't take other sounds. So `compare` works out the expected warnings from each step's own version, settled as if the edit had stopped there. It accepts a difference only if it's about loops from other sounds, never the edited one's; both logs agree on which loops each step's version has whole; the new code's warnings are exactly the expected ones, in the order the loops were really lost and with the position they had there; and everything else in that version is identical. An extra warning, a missing one for a loop that some step really lost, and any other order or position are failures.
   - *Not matched to the old code* because that brings back the false warnings, and makes region functions slower and use about a third more memory.
   - *Tests:* the last two rows, and the first in three forms with a longer E (version not used, joined on, and joined on but cut off later). And one where a single step loses loops of two sources, which only `insert` or `paste` can do; the generators never make one. The new code reports them in the order of the step's segment map. That's what the old code's text says too, but its output can't show it: a later source loses a loop there only through a piece of no length, and the old code has then reported that loop earlier.

7. **A loop, region or label that reaches past the end of the sound** (accepted 2026-12-26, found while listing the inputs that no generator tries). A WAV can have such a loop, because `read-sound` doesn't check. Regions and labels can only get there through `make-sound-from-arrays`. If a region function covers the whole sound and its steps move nothing, as `gain` or `add-mark`, the new code keeps them as they are. The old code cut them off at the end: 6 frames with loops [2, 9) [0, 3) [7, 9) came out with only [0, 3) and two warnings, and a region [2, 9) became [2, 6). That changes the loop list and a file written afterwards. Outside a function, both codes keep them; when a step does move something, both drop such loops. No generator makes such inputs, so `compare` has no rule for them. There's a test each for a loop, a region and a label. *Gone since 2027-01-02 (`sound-s1c-followups`): `read-sound` shortens or drops such loops, and `make-sound-from-arrays` signals an error for all of these. The tests for them are gone too.*

8. **The order of a region's channel list where parts of it are joined** (accepted by Cian for now, 2026-12-27). S has 3 channels and 3 frames, and a region on all frames of channels `(2 0)`. S2 is S with two channels swapped and swapped back, so its region reads `(0 2)`. E is S joined to S2. After `(cut e (samples 1) (samples 4))`, both parts are one region. The old code gives it the list of the last part, `(0 2)`, and the new code that of the first, `(2 0)`. If a later step of the same region function cuts the first part off, or reverses the result, the new code still gives the first part's list. The region is on the same channels either way, but **the difference can change the channel order of `copy`**, which puts its output channels in the order of the list: here `(copy c :r)` has channels 0, 2 in the old code and 2, 0 in the new. `stat` lists `:per-channel` in that order too. No generator makes two orders for one region. In 6,000 random chains made for this, 1,876 of 33,113 versions differ from the old code, in the order alone. *Gone since 2027-01-01 (`sound-s1c-followups`): a region's channels are always in ascending order.*

9. **The name of a loop made of pieces of two loops, then reversed in one region function** (2026-12-27). The new code is right, by an approved rule: a loop is named after its first piece, and all that a region function does is one edit (Task 5, step 4). The model gives the same. S has 2 frames and a loop on both, W is S joined to S, and a region function on W has these steps:

   ```lisp
   ((:trim (0) (0 1)) (:trim (0) (3 4)) (:join (1 2) ()) (:reverse (3) ()))
   ```

   The piece from the second S plays first, so the loop has that S's name. The old code gives it the name of the first S. *A user sees* a warning too few or a false one in a later edit: with the first S in place of the result, the loop of the result is lost, and only the new code says so. It was already a fix of Task 5, but `guests-in-functions` also finds it, and the model doesn't judge that generator. There `compare` finds it in 4 of 280,000 chains: `5520003/3436`, `5520003/3481`, `8820001/657` and `8820007/2509`. In `8820001/657` the two pieces are from two versions of one loop, so the name is the same and only the number in the log differs: a user sees nothing. The log has loop numbers rather than names, so `compare` misses most cases. By the model, the old code has a wrong loop name in 17 of the 140,000 chains from seeds 8810001 and 8820001, and the new code in none. Those 17 aren't sorted by cause, and needn't be, since the new code is right in all of them (Cian, 2026-12-27). The reference model, given the other sounds as more sources in a scratch script, agrees with the new code on every loop of all four.
10. **Alike loop slivers kept apart at a merge, in `guests-in-functions`** (2026-12-27). This is Q12, in one chain of 140,000: `5510006/4594`, which merges a mono sound with its own reverse. The old code lists 64 loop parts and the new one 96; each extra one is a sliver that the old list has at least once. The model gives exactly the new list in the same scratch script. Smallest recipe: two alike slivers on one channel, merged with themselves, are one in the old code and two in the new and in the model. *A user sees* what Q12 says: a loop missing or one too many after a later join, also in a written file. In this chain itself, nothing.

    For 9 and 10, `compare` has the five chains by name. For 9, only the loops that the steps have may differ, not how many or the result; for 10, only slivers may be added, and only where the old code has the same one.

**Follow-ups after S1c (Cian, 2026-12-26),** not built in S1c:

- *Done (2027-01-02).* `read-sound` and `make-sound-from-arrays` should check for positions past the sound's end.
- A false warning, which `main` gives too. E has a loop, and S is E with silence inserted inside that loop. A region function on S that cuts the silence out again, and also trims E, gives the loop back whole, but still warns that it was dropped. When warnings are decided, a loop put together from pieces that were cut off before the edit doesn't count as whole. *Stays, as a known, harmless false warning (Cian, 2027-01-02), and the model, which reports the loop as lost too, stays as it is. Matching loops by name could hide a real loss when two sounds have loops of the same name.* Smallest case: E is 2 frames, all one loop `[0, 2)`, and S is E with one silent frame inserted at 1. A region function on S cuts frame 1 out again and also trims E to its first frame. The result has the loop whole at `[0, 2)`; the code and the model (`ref-edit` with `:by-name t`) both say that `[0, 2)` was lost.
- *Done (2027-01-01).* A region's channels in ascending order (approved by Cian, 2026-12-27, as a follow-up). It removes known difference 8, but changes what `copy` gives for a region written as `(2 0)`. The spec sentence, approved word for word, lands with the code: "A region's channels are always listed in ascending order; a selection keeps the order it was written in, and `copy` puts its output channels in that order."

**Known bug, to fix after S1c (Cian, 2026-12-26):** a channel that one output mixes and another passes on alone. Its regions are divided on both outputs. This isn't an accepted difference, and it isn't fixed in S1c: Appendix E. *Fixed on `sound-s1c-followups` (2027-01-01).*

**What the old code gets wrong in the stress run** (seed 1, 98,700 chains): 27 chains, and 2,148 of the 605,194 versions in the log. Scratch patches found the causes:
- 24 loop chains, all for Task 5, step 4: the loop named after the wrong part. One of them, `channels-in-functions-2-deep` 7/203, turned up once merges were real; it was only tried with the patches for names and for the k-th sliver together.
- 3 region chains: alike slivers at a mix, for two reasons: the k-th isn't matched with the k-th (Q3), and the wrong side is kept (Q7). Both patches are needed.
- With all the patches the 27 are gone. 133 log lines stay wrong, all about loops: 95 where a merge makes one of several alike loop slivers, and 38 with a wrong loop name. Task 5 covers both.
- Fixing Q7 can move regions that start at one frame, which only the log sees; Task 4, step 3 says what was tried.
- Three loop chains from an earlier search, explained in Task 5: `pieces-in-functions-2-deep` 1005/511 is the tied copies (Q6), `channels-in-functions-2-deep` 1000/415 is `loop-copies-separated-after-hand-off`, and 5004/598 is the merged loop slivers (Q12).

## Success criterion

Set by Cian on 2026-12-24, in place of a number of lines saved. All three hold at the end of Task 6:

1. **The old key and mask machinery is fully deleted:** everything in Task 6, step 2. One function, `%same-on-channels`, decides what is the same on two channels, and channel masks are made only once a version settles.
2. **The speed and memory targets are met:** one cut takes no more than 1.1 ms on 1,600 copies, and 11.3 ms and 11.7 MB on 16,000 (D8).
3. **All known mismatches with the model are resolved:** the list under "How equivalence is checked", the causes the stress run turned up, and the merged loop slivers (Q12). Regions on silent outputs aren't a mismatch to resolve but a known difference that stays (Q11).

## Expected size

An estimate, not a target.

`segments.lisp` is 1,357 lines. About 950 of them follow spans and settle slivers, and are replaced by about 620.

| After task | Lines, roughly | Why |
|---|---|---|
| 2 | 1,350 | `first-dir` gone |
| 3 | 1,670 | lanes beside the old path; labels moved |
| 4 | 1,740 | regions moved |
| 5 | 1,820 | loops moved |
| 6 | **1,030 (−330)** | old path deleted |

**Corrected after Task 3 (2026-12-24):** the file has 1,960 lines, and the final figure is out of reach. Task 6 can delete about 650 lines, counted definition by definition, not 950. With what Tasks 4 and 5 add, the file ends at about 1,350 to 1,450 lines, so no shorter than at the start. The review found the lanes about right for their job, with 20 to 30 lines to save. Task 4 added 172 lines, and its review expects 1,600 to 1,650 at the end. Tests grow by more than the 350 lines expected: `stress.lisp` alone is about 1,000.

**After Task 5 (2026-12-26):** `segments.lisp` has 2,488 lines, of which 1,899 are code. At least 613 lines that aren't blank have no caller any more and go in Task 6, so it ends at about 1,800 to 1,850. Loops needed more than expected: origins followed per frame, copies kept apart (Q12) and the warnings of region functions.

Measured on a quiet Mac, in three rounds with the versions taking turns:

| | Old | Before Task 5 | After Task 5 | Target |
|---|---|---|---|---|
| One cut, 1,600 copies | 1.13–1.14 ms, 1.17 MB (S1a) | 0.84–0.85 ms, 1.15 MB | 0.90–0.91 ms, 1.15 MB | 1.1 ms |
| One cut, 16,000 copies | 11.16–11.24 ms, 11.65 MB (S1a) | 7.95–8.06 ms, 11.40 MB | 8.53–8.58 ms, 11.40 MB | 11.3 ms, 11.7 MB |
| One cut, 16,000 loops | 37.2–38.6 ms, 45.5 MB (`8c6b4ce`) | 37.7–38.1 ms, 45.5 MB | 21.8–22.1 ms, 29.1 MB | |
| The same in a region function | 90.6–91.7 ms, 97.9 MB (`8c6b4ce`) | 89.4–91.7 ms, 97.9 MB | 24.7–25.9 ms, 33.4 MB | |
| 10 cuts in a region function | 865–877 ms, 934 MB (`8c6b4ce`) | 877–914 ms, 935 MB | 217–223 ms, 254 MB | |

**After Task 6 (2026-12-27, `7c1c912`):** `segments.lisp` has 1,783 lines: 426 more than on `8c6b4ce`, and 705 fewer than after Task 5. Measured again on a quiet Mac, since the deletion and the hand-off fix changed the timed code. Three rounds, with the versions taking turns; each cell has the fastest and slowest round.

| | S1a | Old (`8c6b4ce`) | Now | Target |
|---|---|---|---|---|
| One cut, 1,600 copies | 1.12 ms, 1.17 MB | 2.56–2.66 ms, 3.10 MB | 0.82–0.91 ms, 1.15 MB | 1.1 ms |
| One cut, 16,000 copies | 11.12–11.39 ms, 11.65 MB | 26.75–27.78 ms, 31.8 MB | 8.17–8.59 ms, 11.40 MB | 11.3 ms, 11.7 MB |

| 16,000 copies, or as stated | Old | Now |
|---|---|---|
| `apply-to-region` on 100 frames, 3 steps | 62.7–63.7 ms, 74.8 MB | 11.5–11.6 ms, 15.1 MB |
| Region function on the whole sound, 3 steps | 164–165 ms, 191 MB | 22.0–22.1 ms, 27.0 MB |
| Split, reverse one channel, merge, in a region function | 323–340 ms, 333 MB | 43.9–45.1 ms, 60.4 MB |
| Mix two channels | 27.9–28.1 ms, 31.8 MB | 9.3–9.5 ms, 11.4 MB |
| One cut, 16,000 labels | 29.2–30.7 ms, 36.8 MB | 8.2–8.4 ms, 11.4 MB |
| One cut, 16,000 loops | 36.7–37.7 ms, 45.5 MB | 21.1–22.4 ms, 29.1 MB |
| The same in a region function | 87.6–88.8 ms, 97.9 MB | 22.8–23.4 ms, 31.1 MB |
| 10 cuts in a region function | 847–858 ms, 934 MB | 182–186 ms, 231 MB |
| One cut sliver repeated 1,000 / 4,000 times | 7.9–8.0 / 30.0–30.3 ms | 2.6 / 10.3–10.4 ms |
| Moving region stretches, per step, 50 / 200 steps | 1.72–1.77 / 2.87 ms | 0.33 / 0.51–0.52 ms |
| `zigzag`, 1,000 legs over 1,000 regions | 13.6–14.0 ms, 17.9 MB | 8.8–8.9 ms, 9.6 MB |

All three points of the success criterion are met: the old machinery is gone, both targets are met, and the model finds no mismatch.

---

### Task 1: Stress run, old-against-new log, timings

Per-task review: **yes**. The other tasks rest on it. No change under `src/`.

**Files:**
- Create: `lisp/sound/tests/stress.lisp` (its own system `nami-sound/stress` in `lisp/sound/nami-sound.asd`)
- Create: `lisp/sound/tests/channel-chain-tests.lisp` (in `nami-sound/tests`, after `segment-map-tests`)
- Modify: `lisp/sound/test.sh` (mode `stress`), `lisp/sound/nami-sound.asd`

**Interfaces:**
- Consumes, from the model file: `run-piece-chains`, `run-reference-chains`, `run-scale-heavy-chains`, `random-piece-edit`, `random-small-pair`, `apply-piece-edit`, `version-mismatches`; from `s1b-integration-tests.lisp`: `%random-real-s1b-step`.
- Produces: `(run-channel-chains trials seed &key (region-functions 0))` → `(values mismatches statistics)`; `(version-log-line version warnings names)` → string; `test.sh stress model|log|compare|timing ...`.

- [ ] **Step 0: Start from the model fix.** The maintainer's commit is on this branch, and the suite passes on it. Run both chains in Q1: the model now reports [2, 4) lost in each. If the fix differs from Appendix A, repeat the baseline's piece chains before going on.
- [ ] **Step 1: `run-channel-chains`.** Chains of 5 to 14 edits on stereo sounds of 3 to 16 frames, where versions may have one or two channels. Of the edits, 12% split off a channel, 8% scale a mono version to 1–4 frames, 16% merge two mono versions of equal length, 4% swap or blend, and the rest come from `random-piece-edit`. Skip the `:exactness` check for recipes with a top-level `:blend`, which `recipe-exactness` doesn't cover.
- [ ] **Step 2: Default-suite slice.** `channel-chain-tests`: 400 chains, seed 20261230, no mismatches, and more than 60 merges. Confirm that it takes under 3 s.
- [ ] **Step 3: `log` mode.** One line per version, including those made inside region functions and those `undo` gets back to: regions, labels and marks *in their own order* with channels, text and spans; loop tracks with spans, cut-off parts included; `:loops` metadata; warnings in order; exact and dither-none bits; the segment map without its sounds. Copies and loop names are numbered by first appearance in the chain. Only use accessors that `8c6b4ce` has. Raw sliver sides and origins stay out, since Task 2 changes how they are stored. Edits are drawn from the versions' sizes alone and a chain goes on after a mismatch, so both logs hold the same versions. Each line ends with the model's verdict: agrees, or the kinds that differ.
- [ ] **Step 4: `model` mode.** Splits the seeds over 7 processes: piece chains at depths 0, 2 and 3, channel chains at 0 and 2, reference chains, scale-heavy chains, and the S1b real operations. Prints one total per generator, and the full recipe for each mismatch.
- [ ] **Step 5: `timing` mode.** The rows of the baseline tables, plus one cut with 16,000 labels and one with 16,000 loops, and `zigzag` with 1,000 legs over 1,000 regions. Megabytes allocated are printed beside each time. One process, a full GC before each row, the fastest of 5.
- [ ] **Step 6: Show that it catches faults.** In a scratch copy, plant each of these and record which check finds it:
  1. match any alike sliver, not the k-th;
  2. don't flip a side on reversal;
  3. hand a sliver to the later of two equally near parts;
  4. merge spans whose stretch differs;
  5. reverse the order of regions that start at one frame (only the log can see this);
  6. leave out a loop's origin intervals when reversing.

  All six must be caught. If one isn't, improve the generator before going on.
- [ ] **Step 7: Old log.** Export `8c6b4ce` with `git archive` to the scratchpad, copy the stress files and the corrected model file in, and record the log for seeds 1–14 of each generator. Two runs must be identical. `test.sh stress compare OLD NEW` counts the differing lines and fails on any where it isn't the case that the old code disagrees with the model and the new one agrees.
- [ ] **Step 8:** E1, then commit: `sound: stress run against the reference model and the previous code`.

### Task 2: Sides in the sliver's own direction

Per-task review: no; D4 is the proof, and E2 and E3 check it.

**Files:** Modify `lisp/sound/src/segments.lisp` (`%cut-sliver-side` :237, `%item-pieces` :244, `%name-new-slivers`, `%settle-sliver-sides`).

**Interfaces:** Produces: `(%cut-side dir heard-side)` → `:before` or `:after`; a sliver's `origin` is now just an identity compared with `eq`, no longer `(ID . DIR)`.

- [ ] **Step 0: Heap (Q8).** `lisp/sound/test.sh` asks for a 2 GB heap in every mode; `stress` keeps its 3 GB. Measure the suite's peak memory with it before anything else changes; that is the baseline for later stages. Own commit: `sound: tests ask for a 2 GB heap`.
- [ ] **Step 0b: Tighten `compare`** (`stress.lisp`, `field-change`), from the second review of Task 1. A wrong loop name now excuses any change in the `loops` field that the model can't see: mode, count, length, how spans are divided, order. For a change of content, `:LOOP-NAME` no longer counts; for a change of identity, the rows must be in the same order once names are removed. Show that each of those five changes is rejected, and that the 1,998 lines of `patch-a` with `patch-c` are still accepted. The old log stays valid. Own commit: `sound: stress run: a loop's name excuses only its name`.
- [ ] **Step 1:** Run the tests that need sides: `nested-region-function-regression-tests` (`segment-map-tests.lisp:1137`, cases 2a and 2b) and `spread-and-origin-interval-tests` (`:1248`, cases 4c and 5). They pass.
- [ ] **Step 2:** Replace `%cut-sliver-side` with `%cut-side`; append its result to the side list; origins become plain identities. For a settled loop part, the origin is the loop track itself.
- [ ] **Step 3:** The same tests pass. Then drop the flip in `%cut-side` and confirm that case 4c (`:1340`) fails; put it back.
- [ ] **Step 4:** E1, E2, E3 (no differing line at all), timings. Commit: `sound: store a sliver's side in its own direction`.

### Task 3: Lanes, with labels as the first kind to use them

Per-task review: **yes**. This is the core of the design.

**Files:** Modify `lisp/sound/src/segments.lisp`; test in `lisp/sound/tests/segment-map-tests.lisp`.

**Interfaces:** Produces:

```lisp
(defstruct part
  start length            ; output frames; LENGTH 0 is a sliver
  dir cov-start cov-end   ; direction, and what it covers of the original
  stretch                 ; which span of which scaling, during an edit, or NIL
  object                  ; the annotation it's from
  origins                 ; loops: ((START END LOOP LOOPS) ...), relative to the part;
                          ; LOOP is the one these frames are named after
  origin side seq)        ; slivers: identity, sides of its cuts, place in the output
(defstruct lane id copy parts)  ; PARTS is a vector in playing order
;; A layout is a vector with, for each channel, the list of its lanes.

(%settled-layout sound kind)             ; => layout
(%place-part part seg)                   ; => part or NIL
(%append-part parts part)                ; => parts, the last one extended if PART goes on from it
(%place-lanes map channels kind layout-of namer)   ; => layout
(%lane-runs lane)                        ; => list of runs, each a list of heard parts
(%same-on-channels layout)               ; => groups, see step 4
(%separate-copies layout namer &key spread)        ; => layout
(%name-slivers layout)                   ; => layout
(%settle-sides layout)                   ; => layout
(%hand-off lane keep-slivers-p)          ; => lane
```

- [ ] **Step 1: Placing.** `%place-part` keeps the rounding of `%item-pieces` (`segments.lisp:244-350`) term for term. Order comes from the lists: a segment takes its source lane's parts in order (reversed if it plays backward), and segments go in output order. That replaces `%piece-before-p`, `%piece-src-before-p`, `src-pos` and `src-heard-p`. Slivers are numbered (`seq`) in the order they are placed, across all lanes of the step.
- [ ] **Step 2: Appending.** `%append-part` extends the last part only if that part is heard, ends where the new one starts, has the same direction, rate and (`equal`) stretch, and touches it in the original. Adjacent origin intervals made of the same loops become one.
- [ ] **Step 3: Sharing (D2).** `%place-lanes` first lists, for each output channel and copy, the (segment, source lane) pairs that feed it, and builds one lane for each different list. A segment finds its lanes by an index on their extents (as `%items-in` does now), then its parts by binary search.
- [ ] **Step 4: The one matching function.** `%same-on-channels` groups runs and slivers over the channels: same id, copy, start and coverage, ignoring stretch, and for slivers also direction and place in the count (the k-th on one channel is the k-th on another). A run's coverage is compared after joining its parts with `%append-part`, stretch dropped. Groups come in order of their lowest channel, then of playing. A lane shared by all channels skips the comparison.
- [ ] **Step 5: Separate copies.** A group whose lowest channel isn't the lowest one its copy reaches gets a copy of its own, named after that channel. With `:spread` (labels and loops), every channel then gets every lane. This runs after each step whose channels differ, so also at a top-level merge. A part that several channels had takes the origins of all of them.
- [ ] **Step 6: Settling.** `%settle-sides`, then `%hand-off` (chains as in `%handoff-empty-pieces`, the nearest heard part, the earlier of two), then runs. For labels, slivers left without a heard part are dropped.
- [ ] **Step 7: Move labels over.** `%derive-labels` uses lanes; regions and loops stay on the old path. During an edit the label layout is stored under the settled sound. Removing a label drops its lanes, by the name in the operation as now, even if only a sliver is left; adding one adds a lane.
- [ ] **Step 7b: A step that leaves the audio unchanged,** such as `snapshot`, in the middle of an edit. `%derive-sound` handles it apart, and Task 2 found that the stress run doesn't notice when that goes wrong. `snapshot-in-an-edit-keeps-slivers-tests`: a region function squeezes a label to zero frames, cuts there, and joins both pieces again and scales up, with and without a `snapshot` between the steps. Rows and warnings are the same, and as on the old code. Tasks 4 and 5 add the same for regions and loops; for loops, with the recipe in the ledger's folder (`snapshot-recipe.lisp`: one zero-length part left, two if the origin is lost).
- [ ] **Step 8:** Tests: `scaled-segment-regions-marks-labels-tests` (`:595`), `spread-and-origin-interval-tests` cases 1 and 2, `settled-mismatch-tests` (`reference-model-tests.lisp:1671`). Mutation check: faults 1, 3 and 4 from Task 1, now planted in the new code, are caught.
- [ ] **Step 9:** E1, E2, E3 (differences in labels only, each explained), timings. Commit: `sound: follow labels as lanes of parts`.

### Task 4: Regions

Per-task review: **yes**. Channel masks and mixes; two known mismatches are fixed here.

**Files:** Modify `lisp/sound/src/segments.lisp`, `docs/superpowers/specs/2026-12-05-sound-design.md` (one sentence on regions); test in `lisp/sound/tests/segment-map-tests.lisp`.

**Interfaces:** Consumes Task 3's functions. Produces: `(%settled-runs layout channels)` → list of `(LANE CHANNEL-MASK RUN)`; this is the only place that makes masks.

- [ ] **Step 0: From Task 3's review.** Say in the docstring of `%place-lanes` that a segment may bring at most one source lane of a copy to an output channel, since everything after relies on parts in playing order. Say at `%raw` that its label list holds settled labels, of which only those of no length are read later.
- [ ] **Step 1: Write the failing tests** in `segment-map-tests.lisp`. Each fails now and passes after step 3:
  - Case 3 (`:1312`): remove the `skip`; it already expects `((:r 0 2 nil))`.
  - `regions-mixed-after-scaling-tests`: the recipe of `region-scaled-then-channels-mixed` (`reference-model-tests.lisp:1763-1770`) gives `((0 1) (1 2))` on both sides; the recipe in Appendix B has `(26 29)` on both sides, where the code now has `(26 30)`, and agrees with the model for every version made inside it.
  - `mixed-slivers-keep-the-lower-channels-side-tests` (Q7): Appendix D's recipe gives `((0 1) (0 10) (1 3) (3 10))` on both sides; now `((0 3) (0 10) (3 10))`.
- [ ] **Step 2: Write tests that must hold before and after.**
  - `regions-at-one-frame-keep-their-order-tests`: three regions added in the order `:b`, `:a`, `:c`, all starting at 2, stay in that order after a cut, a reverse, a mix and a region function.
  - `merged-slivers-keep-their-place-tests`: `mixes-in-functions` seed 5 trial 78 of the stress run gives `:all`, then `:right`, both at [0, 1). Fixing Q7 by sorting slivers by channel swaps them, and the model can't see it.
  - The regions' case of `snapshot-in-an-edit-keeps-slivers-tests` (Task 3, step 7b).
  - `three-channel-mix-tests`: three mono channels, 1 and 2 scaled alike and 0 differently, merged and then mixed with rows `(0 1 1)` and `(1 1 1)`. Also the ordering case from Task 3's review: runs at 0 and 4 on channel 0, only the one at 4 on channel 1, only the one at 0 on channel 2, then 1 and 2 added. The parts stay in playing order, and the rows agree with the model. Show it failing when step 3's `:spread` is left out. Compared with the model through `ref-merge` and `ref-separate-channels`.
- [ ] **Step 3:** Move regions over. Where a segment adds channels together, the source layout goes through `%separate-copies` first, with `:spread` over just the channels that are added. Without it, two lanes of one copy can reach one output channel, and their parts end up out of order: with runs at 0 and 4 on channel 0, only the one at 4 on channel 1 and only the one at 0 on channel 2, adding 1 and 2 gives parts at 4, then 0.
  `%separate-copies` maps a part only to a copy, so a merged part is the lowest channel's, unchanged. That gives the right side, but not the earlier place in the listing: map it to a copy and a replacement part. Task 5 needs the same to unite origins. Settled runs that are the same on several channels become one region; `%run-channels` still keeps a channel list as it was written.
  Alike slivers that a mix makes into one keep the lower channel's side (Q7), and `sound-regions` keeps its order. In the old code one place in a list decides both the order and what the next step joins a sliver to, so a region carries its place in the listing apart from its place in a lane, slivers included. A merged sliver takes the earlier of the two places in the listing.
  A scratch version that does this (`region-fix-prototype.diff` in the ledger's folder) has no region mismatch left. Against the old code it changes only what was wrong, but for one swap, which Cian accepted: in `mixes-in-functions` seed 513 trial 82, two copies of a region with the same name, start, end and channels change places, because the k-th sliver now goes to its own copy (Q3). E3 rejects those two lines on seed 501; any other rejected region line stops the task.
  Add Q7's rule to the end of the "Regions follow edits" paragraph of the spec, in the same commit: "When a mix joins matching parts of a region that were compressed to zero frames on two channels, and they lie on different sides of a cut, the lower channel's side is kept."
- [ ] **Step 4:** Tests: `overlapping-copies-stay-apart-tests` (`:50`), `channel-limited-regions-follow-their-channels-tests` (`:170`), `merge-channels-keeps-every-input-s-annotations-tests` (`:211`), `nested-region-function-regression-tests` (`:1137`), and both speed guards.
- [ ] **Step 5: Cut speed (D8).** Measure one cut on 1,600 and 16,000 copies against 1.1 and 11.3 ms, and what it allocates against S1a's 11.7 MB on 16,000, with S1a (`aeeb15c`) re-measured in the same session. If it is slower or allocates more, profile it and improve the shared path; correctness checks run again after each change.
- [ ] **Step 6:** E1, E2, E3 (also on seed 501), timings. Report how many region mismatches the old code had on these seeds and that none is left. Commit: `sound: follow regions as lanes; fix alike slivers at a channel mix`. The message's body names the accepted swap: two copies of a region that share name, start, end and channels can change places in `sound-regions`.

### Task 5: Loops

Per-task review: **yes**. Identity, warnings and what is written to files.

**Files:** Modify `lisp/sound/src/segments.lisp`, `docs/superpowers/specs/2026-12-05-sound-design.md` (one sentence in Loops), `lisp/sound/tests/reference-model-tests.lisp` (the three skips in step 4 only); test in `lisp/sound/tests/segment-map-tests.lisp`.

**Interfaces:** Consumes Task 3's functions. Produces: `(%settle-loops layout parents)` → loop tracks; `(%loop-origin-counts sound)` → a list with the number of origin intervals of each loop lane of the edit under way (Q4).

- [ ] **Step 1: Write the failing tests.**
  - `loop-copies-separated-before-hand-off-tests`: the recipe at `reference-model-tests.lisp:1771-1777` gives loops `((0 1) (1 2))`; now `((1 2))`.
  - The three chains that weren't explained (their causes are under "What the old code gets wrong"): 1005/511 and 1000/415 get a test here. 5004/598 is Q12.
  - `merged-loop-slivers-stay-apart-tests`: the five tests in Q12's answer, each but the three-channel one shown failing on the old code, and the log's own chains, `channels` seed/trial 8/24, 8/156 and 2/191. Those three show it on cut-off parts only: each lost sliver covers a whole loop of one frame, which nothing can play on from.
  - A cut-off part with frames of two loops (`loop-pieces` 6/179) names each frame's own loop after a trim; this belongs to step 4.
  - `merge-keeps-a-loops-name-on-its-copy-tests`: Appendix C's recipe gives the warning "Loop [0, 8) did not survive edit and was dropped." once, as the model does; now none.
- [ ] **Step 2: Write a test that must hold before and after,** `step-that-changes-nothing-keeps-lost-loops-tests`: the chain in Q1, with and without the extra trim, gives loops `((0 2))` and the warning for [2, 4) once. Add the loops' case of `snapshot-in-an-edit-keeps-slivers-tests` (Task 3, step 7b).
- [ ] **Step 3:** Move loops over. Cut-off parts, and slivers without a heard part, stay on the settled sound for later edits. Origin intervals are clipped as `%clip-origin-intervals` does (`segments.lisp:213`), mirrored when reversed. Mirroring gets a test of its own: the stress run barely notices when it is left out.
- [ ] **Step 3b: Origin intervals in the lanes,** left out of Task 3: `%append-part` makes adjacent intervals of the same loops into one, and a part that several channels had takes the origins of all of them. The slot is there; the places are `%place-part`, `%append-part`, `%hand-off` and `%separate-copies`.
- [ ] **Step 3c: A sliver's side after a reversal.** At least one loop test must fail when a sliver's side isn't flipped on reversal; show it failing with the flip taken out. The stress run barely catches this: in regions, `compare` rejected only 2 lines on seed 1, two checks of the suite failed, and `model` missed it.
- [ ] **Step 4: Names after a join.** Today a part joined from two loops is named after the first for all its frames (`run-first-object`), so what a trim leaves of it can have the wrong name. Each origin interval therefore keeps the name of its own loop, and a loop is named after its first interval in playing order, which after a reversal isn't the first in the list. Cut-off parts keep these names once settled, for later edits. A scaled span takes the name of its first frame in the source, also when reversed; a part that takes on a sliver is named after the first of the two for its first frame only. In `step-that-changes-nothing-tests`, show the three `:code-differs` checks failing on the old code, then make them normal checks: remove the skip, `:code-differs` and the lines of the comment that say the code differs. Nothing else in that file changes.
- [ ] **Step 5: Identity.** Settled loops are sorted by start, then by copy number. New copies are numbered in order of layer, then of lowest channel, so the original comes before mixed-in copies and the lower channel decides between equals. Check with `loop-identity-tests` (`reference-model-tests.lisp:1714`).
  Copies that still tie, because they start at one frame, have been split off equally often and were on one channel before a merge, go in the order they had there, so the one with the name keeps it (Q6). A copy number alone doesn't say this: the merge gives the copy that had the name a new, higher number.

  Add the rule to the docstring of `%settle-loops` and to the end of the spec's Loops paragraph, in the same commit: "When a merge leaves copies that start at the same frame with equal standing, the lowest channel that has one of them whole decides: of those on it, the one that came first there before the merge gets the loop's identity." (Q13; it replaces the sentence that Cian approved first.)
- [ ] **Step 6:** Change how `model3-regression-tests` case 5 gets its number (Q4). Show that the assertion still fails if intervals are appended instead of merged.
- [ ] **Step 7:** Tests: `loops-survive-only-whole-tests` (`:254`), `scaled-segment-loops-tests` (`:684`), `model3-regression-tests` (`:1386`), `spread-and-origin-interval-tests` 4a–4c, `s1b-mixed-chain-annotation-tests` (`s1b-integration-tests.lisp:391`).
- [ ] **Step 8:** E1, E2, E3, timings. Measure one cut again, time and memory, on 1,600 and 16,000 copies, with S1a in the same session: after Task 4 memory is only 0.3 MB under the target (11.39 of 11.7 MB), and loops add data to every part. Commit: `sound: follow loops as lanes; separate copies before hand-off`.

### Task 6: Delete the old path; one way to settle; full proof

Per-task review: no; the whole-branch review follows at once.

**Files:** Modify `lisp/sound/src/segments.lisp`, `lisp/sound/src/annotations.lisp` (the comment on `SPANS`, :12-19), `lisp/sound/tests/segment-map-tests.lisp`, `roadmap.md`, `docs/roadmap-patterns.md`.

**Interfaces:** Produces: `(defstruct edit layouts origins lost)` and `*edit*`, in place of `pending-loops`, `*pending-loops*` and `*defer-handoff*`; `%as-one-edit` keeps its name and arguments. `*edit*` also keeps the order of labels of no length that a step adds, which `%raw` gives today.

- [x] **Step 1: Write tests that must hold before and after.**
  - `failed-edit-leaves-nothing-behind-tests`: a region function scales, cuts, then signals an error. Afterwards the same edit without the error gives the same rows and warnings as on a fresh sound.
  - `saved-step-is-settled-in-a-later-edit-tests`: save a step that has a sliver, and use it in a second region function. The result equals that of the same version made by a top-level edit.
- [x] **Step 2:** Delete `piece`, `run`, `item`, `item-index`, `%item-pieces`, `%handoff-empty-pieces`, `%join-pieces`, `%runs-of-copy`, `%run-span-key`, `%coalesce-spans`, `%item-equiv-key`, `%index-items`, `%item-copy-in`, `%spread-runs`, `%name-new-slivers`, `%settle-sliver-sides`, `%follow-spans`, `%settle-sound-after-edit`, `%raw` and the sliver tables. Task 5 left these without a caller too: `%piece-src-before-p`, `%piece-before-p`, `%pieces-touch-in-chain-p`, `%lowest-channel`, `%item-lowest-channel`, `%items-in`, `%derive-loops`, `%note-origins`, `%loop-origins`, `%track-origin-intervals`, `%clip-origin-intervals`, `%shift-origin-intervals`, `%merge-origin-intervals`, `%sliver-origin`, `%sliver-side`, `%record-sliver-meta`. `%derive-sound` makes one sound, already settled, and stores its layouts in `*edit*` if there is one.
- [x] **Step 3:** `grep -nE "equiv-key|folded|same-runs|first-dir|defer-p|defer-handoff|pending-" lisp/sound/src/*.lisp` finds nothing. Bring the comment at the top of `segments.lisp` up to date.
- [x] **Step 4: Laziness and progress.** `eval.lisp` has no diff, and E3 shows the same segment maps. Run `s1b-futures-progress-and-cancellation-tests` (`s1b-integration-tests.lisp:7`) and the evaluator tests (`eval-tests.lisp:89, 147, 396`). Then repeat the reviewer's check in the scratchpad: 5,000 random chains with whole-buffer steps, a random span pulled with and without a progress function on old and new code. The number of whole-buffer runs and the audio must be the same in all four.
**Order (Cian, 2026-12-26):** the maintainer session runs beside steps 1–3, on `sound-s1c-model`, and those steps are checked with the suite only. When Cian says its commit is ready: merge that branch, step 5b, new verdicts for the old logs, and only then step 4's comparisons, E3 for the deletion and step 6. Once the old code is gone, also list what in `segments.lisp` could still be simpler, with rough line counts, for the whole-branch review; nothing is simplified here. Work stops at the end of step 8b with a report.

- [x] **Step 5: The maintainer session,** before the large runs, so that they run against the corrected model. Tell Cian it's time, with its prompt, `2026-12-24-sound-s1c-maintainer-prompt.md` beside this plan, and wait for the session's commit. The default suite then has no skips. The prompt has this list, which is complete; nobody works from memory.
  - *Fault:* Q13, with its four recipes, the results the rules require, and the approved sentence. The prompt says nothing about how S1c's own work deals with it.
  - *Entries:* move both entries of `*known-mismatches*`, `:region-scaled-then-channels-mixed` and `:loop-copies-separated-after-hand-off`, to normal tests.
  - *Rule lines* for the comment at the top of the model file, word for word as in the spec. The model already does the first two. The third is the one it breaks in Q13's recipe A:
    1. (Q7, regions) "When a mix joins matching parts of a region that were compressed to zero frames on two channels, and they lie on different sides of a cut, the lower channel's side is kept."
    2. (Q9, regions) "When a mix brings parts of different copies of a region that were compressed to zero frames, from opposite sides of a cut, to the same frame, the lower channel's part counts as playing first."
    3. (Q13, loops) "When a merge leaves copies that start at the same frame with equal standing, the lowest channel that has one of them whole decides: of those on it, the one that came first there before the merge gets the loop's identity."
  - Not on the list: silent outputs (Q11). The model isn't changed for them.
  - A rule that Cian approves during Task 5 is added here, word for word, in the commit that brings it into the spec.
- [x] **Step 5b: Compare the corrected model with S1c's scratch version** of it, after the commit: both on the recipe, on the suite's tests of the model, and on the same stress seeds, version by version. Report every difference to Cian; don't change the maintainer's work.
  For step 6 (Cian, 2026-12-27): run at least 100,000 `guests-in-functions` chains on fresh seeds, old code against new, and let the model judge them too. If a difference has exactly the cause of known difference 9 or 10, and the model agrees with the new code, list it and carry on. Stop for anything else.
- [x] **Step 6: Large runs,** against the corrected model. E2 with at least 500,000 chains on fresh seeds, in runs of about a minute each. E3 on seeds 1–14. Report known mismatches the old code had, those left (0), those of Q13's cause (0 from now on), and anything else (0). A mismatch in `silent-outputs` with exactly the cause noted under Q11 (the run's own step for `remix`) is checked by hand and counted; stop and tell Cian if there are more than three, or if one has another cause. The old logs need new verdicts first: copy the corrected model into the old tree and record them again.
  *Result (2026-12-27):* 556,500 fresh chains against the model, from seeds 9101001, 9102001, 9103001, 9104001 and 9105001: no mismatch in any generator, `silent-outputs` included. In 140,000 fresh `guests-in-functions` chains (seeds 8810001 and 8820001), old against new: 6 versions differ only in warnings (known difference 6), and 2 are known difference 9. The model finds no wrong loop in the new code.
- [x] **Step 7: Timings** before and after, alone on the machine, for every row of the baseline, with S1a's cut beside them. Say plainly, for each of the three points of the success criterion, whether it is met.
- [x] **Step 8:** All of these pass: `lisp/sound/test.sh`, `engine` and `docs` modes (the reference unchanged), `lisp/patterns/test.sh`, `make test`. Commit: `sound: remove the piece and run code that lanes replace`.
- [x] **Step 8b: Estimate the fix for Appendix E** on the finished code: which functions change, how many lines, what it does to time and memory for a cut, and what changes in the model's step. Report it to Cian; don't fix it in S1c.
- [x] **Step 9: Linux:** a fresh clone in `nami-linux`, with the PATH and `SBCL` of its own toolchain; sound (default, engine) and patterns. Then set S1c to done in both roadmaps, rewrite the pull request's description, and wait for CI. The description mentions that `main` has the fault in Q12, with what it can do to loops, warnings and written files.

### Whole-branch review

A fresh agent on the most capable model, given the branch and this plan but not the implementers' reports. It uses its own seeds and its own planted faults, checks E3's explained differences one by one, and re-measures the timings. It also reviews `stress.lisp`: the changes made after its review on 2026-12-26 (`6a51bd9` and later), which nobody has reviewed, and the three minor findings left open there:
- `kept-in-silence` also changes what the model expects on audible channels.
- `silent-outputs` hardly notices when a mix doesn't separate copies; `mixes-in-functions` does. More chains with channels that nearly match would help.
- In a chain that isn't listed, where the old code is wrong on `:region`, `compare` doesn't look at copies and order on a silent output.

**Result (2026-12-27, on `d3e834c`): ready, nothing blocking.** The [review](https://github.com/cianoc/nami/pull/32#issuecomment-8125059903) has every recipe, table and planted fault. What became of its findings:

- **1, fixed:** `removed-points-stay-removed-tests` removes a region and a label of no length inside a region function. It fails with the review's planted fault 4.
- **2, fixed:** the remove steps in `stress.lisp` pass the name, so `guests-in-functions` really removes regions, marks and labels.
  Afterwards `stress model` has 0 mismatches in 111,300 chains (seed 9910001). On seeds 1–14 the removals change 3,035 lines of the log, in old and new code alike, and `compare` passes with the same counts as before the fix. No new difference turned up there, not even of kind 10; the review found one of that kind in 21,000 chains.
- **5:** in Appendix E.

Noted, not fixed (Cian, 2026-12-27):

- **3:** where the old code is wrong about regions and the new one agrees with the model, `compare` accepts any change in the `regions` field (`fixed-kinds`). The model doesn't judge order there, or which copy is which. This is wider than the third open finding above, but it concerns few lines: 42 of 724,516 on the review's seeds.
- **4:** `compare` accepts known differences by chain, so it fails on fresh seeds: 46 versions in 5 of 28,000 chains from seeds 16180001 to 16180014. All five are known differences 1, 2, 3 or 5, with the same audio. The review suggests not listing them: after the merge the comparison with `8c6b4ce` has done its job, and `*known-differences*` can go.
- **6:** `expected-warnings` takes a loop for lost unless a whole loop in the result starts with it. By the model a loop survives if any frame of a whole loop is from it. The check can only reject right code, not pass wrong code (`guest-chain` seed 11, trial 4164).
- **7,** smaller limits of the checks:
  - `stress model` compares loop names only in `guests-in-functions`. The log's verdicts and the suite cover the rest.
  - It hardly notices faults in three rules: a sliver's side, which channel plays first, and which copies a mix separates. The suite and `compare` catch all three.
  - Nothing tests the checks themselves. A model check for other sounds that compared too little would go unseen.
  - The model doesn't judge the warnings of chains with other sounds, so a fault that old and new code share passes.
  - Only `stress model` tests the loop half of `4202df6`, so neither the suite nor CI covers it.

A squash message goes in the pull request when it is ready to merge.

## Appendix A: proposed correction to the model (Q1)

Replaced by `bb579c7`, which also keeps each frame's own loop name.

For the model-maintainer session to check against the rules and apply, in `ref-arrange`, `reference-model-tests.lisp:367-369`:

```lisp
(loop for i in heard
      for u from 0
      for cell in (ref-share-evenly (placed whole) (length heard))
      ;; Unscaled, each frame is still of the loops it was.
      do (unless scaling
           (setf (cell-inst cell)
                 (cell-inst (nth (if backward (- (length heard) 1 u) u) (span-cells item)))))
         (setf (aref lane i) (ref-add-cells (aref lane i) (list cell))))
```

A test to go with it: the chain in Q1, where both forms lose [2, 4).

## Appendix B: the unlisted region mismatch (Q3)

S has 6 stereo frames, all in one region. After this, the model has a region at (26 29) where the code has (26 30); the rest agrees.

```lisp
(:edit-region (:join s s s) 7 16 nil
 ((:scale-region-reversed (0) (3 6 15))
  (:edit-region (1) (nil nil nil ((:swap (0)) (:cut (0) (12 18)) (:replace-region (2 2) (10 11))
                                  (:split (3) (0)) (:split (0) (0)) (:insert-silence (4) (0 3))
                                  (:scale (6) (29)) (:merge (4 7)))))
  (:edit-region (2) (22 26 nil ((:join (0 0)) (:scale (1) (1)))))
  (:blend (3))))
```

Before the mix, channel 1 has two alike slivers at one boundary where channel 0 has one. The second should go to channel 1's own copy, but `shared-p` (`segments.lisp:616`) only looks for *a* sliver like it on channel 0, so it stays with the original.

## Appendix C: two tied loop copies (Q6)

S has 4 stereo frames with a loop on [2, 4). In the result of the region function, copies at [0, 1) and [0, 8) compete for the name of S's loop. The model leaves it with [0, 1), which had it one step earlier. The code gives it to [0, 8), so when S is inserted at frame 1, the code finds that name in S and doesn't warn that [0, 8) is lost.

```lisp
(:replace-region
 (:edit-region (:join s s) nil nil nil
  ((:split (0) (0))
   (:edit-region (0) (2 5 nil ((:scale (0) (1)) (:join (0 1) ()) (:scale-reversed (2) (17)))))
   (:edit-region (2) (nil nil nil ((:repeat (0) ()) (:trim (1) (24 28)) (:scale (2) (44))
                                   (:merge (1 3) ()) (:split (4) (0)))))
   (:scale (3) (8))
   (:merge (1 4) ())))
 s 1 1)
```

## Appendix D: a merged sliver's side (Q7)

S has 10 stereo frames, all in one region. The model has regions at (0 1), (0 10), (1 3) and (3 10), the code at (0 3), (0 10) and (3 10).

```lisp
(:edit-region s nil nil nil
 ((:edit-region (0) (1 5 (1) ((:insert (0 0) (1)) (:scale (1) (4)))))
  (:edit-region (1) (1 10 (0) ((:swap (0) ()) (:scale (1) (1)) (:scale (2) (9)))))
  (:blend (2) ())))
```

Before the mix, channel 0 has a sliver at frame 1, after the cut there. Channel 1 has two like it, one before the cut and one after. The mix makes channel 0's sliver and the first of channel 1's into one, and the other goes to channel 1's own copy, after the cut. If the merged one is before the cut, the other is on the wrong side and is dropped.

## Appendix E: a mixed channel that is also passed on alone (known bug, fix after S1c)

*Fixed on `sound-s1c-followups` (2027-01-01):* the first half below, with the reviewer's patch for the model's step. The second half isn't built. *Ruling (Cian, 2027-01-01):* tracking each overlapping copy of a mix separately is as the spec says, so a later mix may list the region twice.

Found by the review of `stress.lisp`. The old and the new code do the same, and `main` has it too. S has 3 channels of 6 frames with different samples, `:r` on all of it, and frames 0–3 of channel 1 reversed:

```lisp
(let* ((s (reverse-sound (add-region (make-sound-from-arrays channels) :r (fr 0) (fr 6))
                         :region (make-selection 0 3 :channels '(1)) :crossfade 0)))
  (apply-to-region s (span 2 5)
                   (lambda (x)
                     (remix (remix x '((0 1 0) (1 0 0) (0 0 1)))       ; swap channels 0 and 1
                            '((0 1 0) (1 0 0) (0 0.3d0 0.3d0))))       ; swap back, and mix one into 2
                   :crossfade 0))
```

- **Now:** channel 0 has the same samples as before, but `:r` on it is 0–2, 2–5 and 5–6.
- **Correct:** `:r` on channel 0 is 0–6, as it is now with `(0 0 1)` for the last row. The spec has a region go on while its source position moves on, and nothing overlaps on that output.
- **Why the stress run doesn't report it:** the model's step for a remix, `separate-mixed-channels` in `stress.lisp`, gives what is on a mixed channel a new copy on every output, as the code does. It was changed for `silent-outputs` 70609/386, where a region is on no mixed channel at all and rightly goes on. The step stays as it is.
- **The reviewer's patch** decides it for each output: `2026-12-24-sound-s1c-remix-per-output.patch`, beside this plan. It changes the model's step only, not the code, and applies to `stress.lisp` as of Task 4. With it `stress model` reports the bug, in 2 of 22,400 `silent-outputs` chains (61013/363, 71005/194). It's wrong in 12 others: a later mix takes the two copies of one region for different ones and lists it twice, against the model's rule that one frame of a copy on several channels is one when they are mixed. So the fix must also keep the two together at a later mix, in the code and in the step.

**Estimate (step 8b, 2026-12-27).** From a prototype outside the branch; nothing is fixed here. The fix has two halves.

1. *An output that gets a channel on its own keeps that channel's lanes as they are.* This cures the bug above: `:r` on channel 0 is 0–6.
   - *Code:* 5 lines in `%separate-copies`, where SOURCE is a lane.
   - *Tests:* one expectation in `lane-channel-tests` changes (`segment-map-tests.lisp:1630`), since it has today's behaviour; the rest of the suite passes. A test with the recipe comes on top.
   - *The model's step:* the reviewer's patch, which still applies. `separate-mixed-channels` goes, so `stress.lisp` gets shorter. `reference-model-tests.lisp` doesn't change. Prototype and patched step together: 0 mismatches in 222,600 chains from seeds 61001 and 71001, which have both chains named above. Today's code with the patched step has 5 in the first half of them.
   - *Time and memory of a cut:* no change. A cut doesn't come through this code; the prototype allocates the same 11.40 MB on 16,000 copies.
2. *A later mix takes the two copies for one where they're the same.* With the first half alone, mixing channels 0 and 2 of the recipe's result lists `:r` as 0–6 and also as 0–2, 2–5 and 5–6. The code and the patched step agree on that, so the stress run doesn't report it.
   - *A ruling is needed first:* the spec tracks "each overlapping copy made by a mix" separately, and doesn't say whether two copies that a mix made of one region are one again when a later mix brings them together.
   - *If they are one:* roughly 20 to 40 lines, in `%separate-groups`, `%lanes-by-copy` and `%same-on-channels`, and a change to the model by its maintainer. This is a guess: the simple form, matching all copies split from one region, is wrong and fails 4 tests, 3 of them against the model.
   - *Memory:* a copy has to know which one it was split from, also after the edit. One more slot in each lane and in each region costs 16 bytes apiece, together about 0.5 MB for a cut on 16,000 copies, which would put it at about 11.9 MB, over the target of 11.7. So the copy's own number has to carry it.

**Another disagreement about mixes (the review's finding 5, 2026-12-27).** The code and the model disagree on a rare mix inside a region function, in 2 of 45,000 of the reviewer's chains with up to 4 channels. The old code gives the same as the new. `test-scale-sound` is the test helper, and S has 4 channels of 5 frames, with `:r` on frames 0–4:

```lisp
(apply-to-region s nil
  (lambda (x)
    (let* ((apart (merge-channels (loop for ch in (split-channels x) collect (test-scale-sound ch 3))))
           (y (apply-to-region apart (make-selection 1 2 :channels '(0 2 3))
                (lambda (z)
                  (let ((ch (split-channels z)))
                    (test-scale-sound (remix (join-sounds (list (nth 3 ch) (nth 0 ch)) :crossfade 0)
                                             '((1) (1) (1) (1)))
                                      1)))
                :crossfade 0)))
      (remix y '((0 0.3d0 0 0.3d0)))))
  :crossfade 0)
```

- **Old and new code:** `:r` is 0–2.
- **Model:** 0–1 and 1–2.
- **The same steps as separate edits,** code and model: 0–1, 0–2 and 1–2.

Before the mix, channel 1 has `:r` on 0–2, and channel 3 has it on 0–1 and 1–2. In the second chain (the reviewer's seed 102, trial 12276) the code groups a region's channels in another way than the model. The spec doesn't say what one edit should give here. It belongs with the second half above, and needs the same ruling: when two copies are one.
