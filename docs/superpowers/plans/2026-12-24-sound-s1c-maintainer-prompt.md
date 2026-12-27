# Prompt for the model-maintainer session (S1c, Task 6)

For Cian to give to that session when Task 6 reaches step 5. Everything below the line is the prompt.

---

You maintain the reference model in `lisp/sound/tests/reference-model-tests.lisp` of cianoc/nami. Work in a worktree of your own, from the tip of the branch `sound-refactor`, and make one commit that changes only this file.

The model must stay independent of the code it judges. Work from the rules in the comment at the top of the file and from the Loops and Regions paragraphs of `docs/superpowers/specs/2026-12-05-sound-design.md`. Don't read `lisp/sound/src/`, the S1c plan or its working files. If the rules don't settle something, stop and ask Cian.

There are three jobs.

## 1. Correct a fault in the model

Cian approved this rule, and it's in the spec:

> When a merge leaves copies that start at the same frame with equal standing, the lowest channel that has one of them whole decides: of those on it, the one that came first there before the merge gets the loop's identity.

"Equal standing" is explained in the comment at the top of the file. "Came first there" means the copy that had the loop's identity on that channel. If it's no longer among the tied ones, it's the next in line: split off less often, then mixed in earlier. The model breaks the rule in recipe A below and gets B, C and D right. S has 4 frames with a loop on all of them, on two channels, and in D on three. In A, B and C, one channel has two whole copies of the loop, and the last merge adds a lower channel that has only a part of the one with the name. In C, the lower channel also has the other copy whole, which has the name there. The last value shows which copy has the name: S replaces everything, and the loops reported lost are the other copies.

```lisp
(in-package :nami-sound/tests)
(let ((loops '(:loops ((:mode :forward :start 0 :end 4 :count 0)))))
  (loop for (name channels . steps) in
        '((a 2 (:split (0) (0)) (:scale (1) (2)) (:insert-silence (2) (2 2)) (:trim (1) (0 2))
             (:insert-silence (4) (2 2)) (:merge (1 3) ()) (:split (6) (0)) (:merge (5 7) ()))
          (b 2 (:split (0) (0)) (:insert-silence (1) (0 6)) (:trim (2) (0 6)) (:scale (1) (6))
             (:overlay (3 4) (0)) (:overlay (5 1) (0)) (:trim (6) (4 6)) (:insert-silence (7) (2 4))
             (:merge (8 6) ()))
          (c 2 (:split (0) (0)) (:scale (1) (2)) (:insert-silence (2) (2 2)) (:trim (1) (0 2))
             (:insert-silence (4) (2 2)) (:merge (1 3) ()) (:split (6) (0))
             (:trim (7) (0 2)) (:insert-silence (8) (2 2)) (:merge (9 7) ()))
          (d 3 (:split (0) (0)) (:scale (1) (3)) (:insert-silence (2) (3 1)) (:scale (1) (2))
             (:insert-silence (4) (2 2)) (:overlay (1 3) (0)) (:overlay (6 5) (0)) (:trim (7) (2 4))
             (:insert-silence (8) (0 2)) (:trim (7) (0 3)) (:insert-silence (10) (3 1)) (:merge (9 11 7) ())))
        do (let* ((s (make-version 's (make-sound-from-arrays
                                       (loop repeat channels collect (make-array 4 :initial-element 0.0d0))
                                       :sample-rate 1000 :format :f64 :metadata loops)
                                   (ref-add (ref-new 4 channels) :loop :loop 0 4)))
                  (v (version-from-recipe `(:edit-region s nil nil nil ,steps) s)))
             (format t "~&~A: loops ~S, lost ~S~%" name (ref-view (version-model v) :loop)
                     (nth-value 1 (apply-piece-edit :replace-region (list v s)
                                                    (list 0 (ref-frames (version-model v)))))))))
```

| | A | B | C |
|---|---|---|---|
| Copies on the higher channel | [0, 4), [0, 2) | [0, 6), [0, 4) | [0, 4), [0, 2) |
| Has the name before the last merge | [0, 4) | [0, 6) | [0, 4) on the higher channel, [0, 2) on the lower one |
| Times split off, after it | 1 and 1: equal standing | 2 and 1 | 1 and 1: equal standing |
| **Has the name after it, by the rules** | [0, 4), which had it on the only channel that has them whole | [0, 4), split off less often | [0, 2), the lower channel's |
| **Reported lost, by the rules** | [0, 2) | [0, 6) | [0, 4) |
| Reported lost by the model today | [0, 4): wrong | [0, 6) | [0, 4) |

In D, the merge puts three channels together:

| Channel | Copies it has whole | Has the name there before the merge |
|---|---|---|
| 0 | none, only the ends of [0, 4) and [0, 3) | none |
| 1 | [0, 3), [0, 2) | [0, 3) |
| 2 | [0, 4), [0, 3), [0, 2) | [0, 4) |

After it, [0, 3) has been split off twice, and [0, 4) and [0, 2) once each, so those two tie. Channel 1 is the lowest that has one of them whole, so [0, 2) gets the name, and [0, 4) and [0, 3) are reported lost. The model says the same today.

Find the cause of A from the rules and correct it; B, C and D must stay as they are. A is one example: check whether the model can break the rule in other ways too, such as with other kinds of edit before or after the merge, more channels, and more than two copies. Add tests for A, B, C and D and for any other way you find. Those that the model got wrong must be shown failing on the model as it was.

## 2. Add three rule lines to the comment at the top

Word for word as in the spec. The first two describe what the model already does; the third is the rule from job 1.

1. "When a mix joins matching parts of a region that were compressed to zero frames on two channels, and they lie on different sides of a cut, the lower channel's side is kept."
2. "When a mix brings parts of different copies of a region that were compressed to zero frames, from opposite sides of a cut, to the same frame, the lower channel's part counts as playing first."
3. "When a merge leaves copies that start at the same frame with equal standing, the lowest channel that has one of them whole decides: of those on it, the one that came first there before the merge gets the loop's identity."

## 3. Turn the known mismatches into normal tests

The code now agrees with the model on both entries of `*known-mismatches*`, `:region-scaled-then-channels-mixed` and `:loop-copies-separated-after-hand-off`. Make them normal tests, with the model's result as the expected one, and remove the list and `known-mismatch-tests` if nothing else needs them.

## Before you finish

- `lisp/sound/test.sh` passes with no skips.
- `lisp/sound/test.sh stress model SEED` gives 0 mismatches on at least three fresh seeds. One exception: a mismatch in the generator `silent-outputs` can come from the stress run's own step for `remix` in `stress.lisp`, a known fault that stays. Don't change the model or `stress.lisp` for it; give Cian the seed and trial.
- Never weaken a test. If a test of the model has to change because it expected the fault, say which one and why.
- Run `sbcl` only with `--noinform --non-interactive --disable-debugger`, never in a running image.

Tell Cian: the commit, the cause in one or two sentences, any other way the model broke the rule, the tests added, and anything the rules left open.
