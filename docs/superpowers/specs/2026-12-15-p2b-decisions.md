# P2b decisions

Decisions approved by Cian on 2026-12-14 for plan P2b (timelines), before the plan is written. P2b's first task puts the spec wording below into `docs/superpowers/specs/2026-12-05-patterns-design.md` and `docs/spec.md`, landing with the first code that uses it. Code follows that task.

## `:over` on cycle-dividing functions

- `(f ... :over n)`, with n a positive rational number of beats, makes the function work on each n-beat span counted from beat 0 instead of on each cycle. The cycle itself is unchanged for everything else.
- `:over` applies to `rotate`, `rotate-each`, `palindrome`, `linger`, `zoom` and `chunk`. `rev` has it already.
- **On phrases.** The span defaults to the phrase's length. `:over` on a phrase splits it in place and keeps its length. The phrase length must be a whole multiple of n; otherwise it is an error (except `linger` with `|n| > 1`, where a short final group is clipped to the phrase end).
- **`rev` on phrases.** `rev` drops its error for `:over` on a phrase and splits the phrase in place, like the others.
- **How each function uses the spans.** `rev`, `rotate`, `linger` and `zoom` transform each span on its own. `rotate-each`, `chunk` and `palindrome` step from span to span: span j gets step (mod j |n|).
- **Default span on a phrase.** With the default span on a phrase of length L, `rev`, `rotate`, `zoom` and `linger` (for `|n| <= 1`) transform `[0, L)` keeping length L, while `rotate-each`, `chunk` and `palindrome` play once per step, so the result is a phrase of |n|·L (`palindrome`'s existing 2·L). Otherwise `rotate-each` on a phrase would rotate by 0 and change nothing. A rotation or zoom read wraps within the phrase; on an endless pattern `rotate`, `rotate-each` and `zoom` show the source further on, as now.
- **Unchanged:** `ratchet` and `swing-by` take no `:over`. `every-n`, `whenmod`, `when-cycle` and `some-cycles-by` stay cycle by cycle.
- **Deferred:** `within` gets `:over` when it is first needed.

The P2b spec task replaces the patterns design's `rev` bullet and its "Bar-by-bar functions stay bar by bar on a phrase" bullet with this wording.

## Cycles count from 0, bars from 1

- Cycle counting stays 0-based, as in Tidal: `cycle-number`, `every-n`, `whenmod`, `when-cycle`, `chunk`, `rotate-each`.
- Bars are numbered from 1, as in the patterns design and the engine spec.
- P2b's spec wording and docs say plainly that cycle 0 is bar 1 when the cycle is the bar, and explain how cycles relate to bars once meters change or the cycle is not the bar.
- Every docstring that counts cycles gets one line saying it counts from 0.
- No bar-based variants for now.

## Swing warps time

- **The warp.** Swing warps time instead of shifting notes. Within each swing subdivision the first half is stretched and the second half compressed. Every event's start and end go through the warp, so note starts land on the swung positions and lengths follow: no gaps after onbeat notes and no overlaps after offbeat ones.
- **The unit.** The swing amount s is a fraction of the offbeat's own slot, which is half the subdivision. The offbeat moves to (1 + s)/2 of the subdivision: 0 is straight, 1/3 puts the offbeat at 2/3 (the triplet feel, 4/6 + 2/6), and 1/2 puts it at 3/4. This replaces Tidal's unit, a fraction of the whole subdivision.
- **Example.** `(swing-by 1/3 4 (fast 2 (seq 60 62 64 67)))` gives 60 over [0, 2/3) and 62 over [2/3, 1), in beats with a 4-beat cycle.
- **Scope.** P2b's timeline swing and `swing-by` both use this warp and this unit. `swing-by`'s docstring records the difference from Tidal's `swingBy`.
- **Tests:** the example above; a note spanning both halves of a subdivision; query windows that cut a subdivision part-way, which must give the same events as a whole-subdivision query; amounts 0, 1/3 and 1/2.
- **`:swing-every`**, in beats, is optional on step-sequencer tracks and on `beat-trig`, matching the patterns design's rule that each swing setting carries its own subdivision. The engine side is built with the step sequencer (plan 6) and `beat-trig` (plan 5); the wording lands in P2b.

### Approved engine-spec wording

It lands in `docs/spec.md` in P2b's Task 1, together with the first code that implements the warp (`swing-by` and timeline swing), and not earlier.

1. A new paragraph after "Sub-sample timing":

   > **Swing.** A swing amount s, with 0 ≤ s < 1, warps time within each swing subdivision. The subdivision's start and end stay fixed. Its first half is stretched and its second half compressed, so the midpoint, where the offbeat falls, moves to (1 + s)/2 of the subdivision. s is a fraction of the offbeat's own slot (half the subdivision): 0 is straight, 1/3 puts the offbeat at 2/3 of the subdivision (the triplet feel), and 1/2 puts it at 3/4. An event's start and its end both go through the warp, so swung notes keep no gaps and no overlaps. This is the only definition of swing: the step sequencer's per-track `:swing`, `beat-trig :swing`, and the pattern layer's swing and `swing-by` all use this warp and this unit. Drum machines give swing as the offbeat's position within a pair of steps, as a percentage p from 50% to 75%; in this unit that is s = 2p − 1, so 56% is 0.12. Tidal's `swingBy` counts the shift as a fraction of the whole subdivision, which is half of s.

2. In the step sequencer's "Per track" bullet:

   > … swing (in the unit defined under "Swing"; the subdivision is two steps by default, so every second step is the offbeat, as on drum machines, or `:swing-every` beats when given; a step's length is warped with it) …

   The example becomes `:swing 0.12  ; a drum machine's 56%`.

3. After `beat-trig`'s example:

   > `:swing` takes the unit defined under "Swing". The subdivision is two trigger intervals by default, so every second trigger is the offbeat, or `:swing-every` beats when given. `(beat-trig :main 1/4 :swing 1/3)` fires at 0, 1/3, 1/2, 5/6 … beats.

   The example becomes `(beat-trig :main 1/4 :swing 1/3 :offset 1/8)`. The 1/4-beat interval stays.

4. In the patterns design, the line "the second half's onset moves later by the swing amount" becomes a pointer to the engine spec's Swing paragraph.

## Session seed

- `play-pattern`'s and `render-pattern`'s `:seed` default to the session seed instead of 0 (today both default to `(seed 0)`, in `lisp/patterns/play/api.lisp` and `render.lisp`). An explicit `:seed` still wins.
- The session seed is the engine's global seed when a server is booted (engine plan 3b2: `(boot :seed n)`, default 0, and `(set-random-seed n &key server)`), and 0 otherwise. The P2b plan checks that 3b2 provides a way to read the current global seed, and asks the engine track for one if it does not.
- `(new-session-seed)` picks a fresh random seed from a properly seeded source (`(make-random-state t)`), sets it for both the engine (`set-random-seed`, when booted) and patterns, logs `session seed: N` and returns N. One call gives a different performance each time, and the logged seed recreates it. The range fits the engine's u64 seed.
- The docs say that players sharing a seed share random choices, and that a different seed or `:salt` separates them.

### Player salt

- `play-pattern` and `render-pattern` take `:salt`, an integer, default 0. It is carried in the query context and mixed into every random function's own salt within that pattern, so `(play-pattern 'b p :salt 1)` gives `p` random choices independent of `(play-pattern 'a p)` under the same seed. Player names never affect randomness. (Today `:salt` exists only on the random functions, as in `(rand :salt 1)`; `rand-at` hashes seed, pass, time and salt in `lisp/patterns/src/random.lisp`.)
- A player salt of 0 leaves every existing random value unchanged, including the known-answer tests and doc examples.
- The mix is not plain addition: player salt 1 with function salt 0 must differ from player salt 0 with function salt 1. One way is to hash the player salt as its own step, only when it is nonzero.
- **Tests:** the same pattern under two players gives identical choices with equal salts and different choices with different salts; a random function's own `:salt` still separates streams within one player.
