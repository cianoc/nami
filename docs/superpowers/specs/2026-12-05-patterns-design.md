# Nami Patterns, Timelines and Scores — Design

Status: approved by the user (2026-12-05). Approach C was chosen: a separate track of plans that starts now, beside the engine work.

## Intent

A musical layer for Nami, written in Common Lisp, for both live-coded loops changed while they play and longer composed forms. One description of the music drives four outputs: the live engine, offline renders, MIDI files and notation (MusicXML and LilyPond).

It succeeds and replaces the user's two earlier libraries:
- `sc-sequencers`, a stream-based pattern library for cl-collider;
- `music-scales`, a sketch of a tunings, scales and modes model.

It keeps their good ideas and drops the stream model that caused friction.

Why: SuperCollider's pattern system becomes inconsistent and hard to reason about in real work. It hides behaviour in default events, makes swing a hack, has no time signatures, and combines rhythm with pitch awkwardly. `sc-sequencers` fixed some of this (immutable typed partial events, no hidden conversions), but it kept the stream model. Under that model, combining rhythm and values needs special patterns (`pat-with-beats`), and there is nowhere for swing, bars or harmony to live.

## Goals

1. **Functional patterns.** A pattern is an immutable value describing what happens over time. Combining patterns follows a small set of principled rules, and patterns are black boxes: you need the rules, not the internals.
2. **Rhythm and values combine cleanly**, by operators that state which side provides the structure (as in TidalCycles), rather than by special patterns.
3. **Loose typing.** Values say what they are: durations in beats, rhythms, note names (`:c4`), scale degrees, chord tones, ratios, frequencies. Nothing is converted implicitly.
4. **Musical time is first-class:** beats, bars, time signatures, tempo changes and swing.
5. **Timelines.** A global, time-varying context holds harmony, scale and tuning, meter and tempo at bar positions. Any pattern or client can ask it where it is (bar, beat, position in the bar) and what the harmony and scale are at a given moment. Several timelines can run at once, for polymeter, polyrhythm and polyharmony.
6. **DAW-like loops** with sensible defaults. A 4-bar loop with nothing else said is bars 1–4. Saying "this is bar 9" is possible but never required. The engine's clocks implement the loop, so synths, step sequencers and patterns all see the same bar and beat (see "Engine changes").
7. **Scales as flexible as possible**: any tuning (ratios, cents, EDO, Scala files, non-octave periods), scales and modes over it, note names with spellings, fractional degrees, exact just-intonation ratios.
8. **Four outputs from one neutral description:**
   - live engine control;
   - offline renders;
   - Standard MIDI Files and live MIDI;
   - notation as MusicXML and LilyPond, including microtonal accidentals.
9. **Light on garbage.** Rendering steady-state loops must not put real load on SBCL's garbage collector, because collector pauses delay events.

## Non-goals

- Compatibility with SuperCollider patterns, cl-patterns or `sc-sequencers`. Good ideas are ported; APIs are not.
- Driving anything other than Nami. The library is part of Nami. MIDI and notation are outputs, not other synthesis back-ends.
- A graphical editor or piano roll.
- Engraving beyond what MusicXML and LilyPond themselves do. We produce correct musical structure; layout is the notation program's job.

## Anti-goals (failure even if it works)

- **Hidden defaults** that change musical content. For example, a pattern silently assuming C major or a default amplitude. (Defaults for time itself, such as 4/4 at 120 bpm for a fresh timeline, are allowed; see "Defaults".)
- **Functions hidden inside events.** Events are plain data.
- **Patterns whose output depends on the order or number of times they are queried.** The same query must always give the same answer.
- **Floating-point drift in musical time.** Beat positions are exact rationals from end to end.
- **Separate, disagreeing notions of "where we are".** Everything that follows the same timeline (patterns, synths, step sequencers, notation) must agree on its bar and beat. Different timelines can of course disagree, with different meters, tempos or loops; that is what they are for. But they all share one underlying time, so converting a position on one timeline to the same moment on another is exact.

## Constraints

- **Part of the Nami repository.** New ASDF systems live under `lisp/`; the pattern core has no dependency on the engine or client.
- **The engine spec (`docs/spec.md`) is authoritative** for clocks, tempo maps, meter maps, transport, tuning objects and scheduling. This design adds to it only where stated in "Engine changes".
- **Exact time.** All positions and durations are Lisp rationals (beats). Seconds and samples appear only in renderers.
- **SBCL, Parachute for tests,** and the project's standing rules (spec changes approved first; never weaken a test; Linux check per plan).
- **Licence:** GPL-3.0-or-later, as for the whole project.

## Approaches considered

| Approach | Trade-off | Decision |
|---|---|---|
| **A. Fold into plans 5 and 6** (loops in plan 5, patterns replace plan 6) | Least bookkeeping; nothing usable until plan 6, which becomes huge | Rejected |
| **B. Own track after plan 5** | Clean design; still waits for plan 5 | Rejected |
| **C. Own track starting now, beside the engine work** | Usable soonest (notation, MIDI files, and sound through an interim renderer); the design is tested on real music early; two sessions to supervise, and the event and timing interface must be fixed early | **Chosen by the user** |

Within the core, three pattern models were considered:
- **Functions of time (as in TidalCycles):** chosen as the core.
- **Lazy streams** (SuperCollider, cl-patterns, `sc-sequencers`): rejected as the core because of the friction above, but kept as a kind of pattern; see "Generators".
- **Score algebra** (Euterpea): its sequential and parallel combinators are included for composed phrases.

## Design

### Time and events

- **Time** is measured in beats, as exact rationals. A **span** is a half-open interval `[start, end)` of beats.
- **Querying.** A pattern is queried with a span and a **context**: the timeline, the loop pass, the seed and anything else a pattern may consult. The query returns events.
- **Events.** An event has a **whole** (its full extent in beats) and a **part** (the fragment inside the queried span), as in Tidal. A query that cuts a note still knows where it really starts and ends. An event carries a **value**: an immutable map of typed fields. Events contain data only, never functions.
- **Partial events merge with `!>`** (carried over from `sc-sequencers`). A rhythm contributes timing, a pitch pattern contributes pitch, an instrument pattern contributes the instrument. When keys collide, the later one wins.
- **Purity.** A query is a pure function of `(pattern, span, context)`. Asking twice gives the same events.

### Beats, bars and cycles

- **A beat** is the timeline's tempo unit: a quarter note unless the timeline says otherwise. A meter n/d gives a bar of n × (4/d) beats, so 6/8 is 3 beats and 7/8 is 3½ beats. This matches the engine's clocks, where quantum is bar length in beats.
- **Numbering.** Cycles are numbered from 0, as in Tidal (`cycle-number`, `every-n`, `whenmod`, `when-cycle`, `chunk`, `rotate-each`). Bars and beats within a bar are numbered from 1, matching DAWs and notation: `(bar 5 1)` is the downbeat of bar 5, `(bar 5 3/2)` is "the and of 1", and sam is beat 1 of a tala. Positions on the timeline are counted in beats from 0, so `(bar 1 1)` is 0 beats in; `beat` (singular) always means the 1-based beat within a bar. *(Amendment 2026-12-19: `beat` (singular) is always the 1-based beat within a bar; `beats` (plural) is the 0-based count of beats from the start, so `bar->beats`, `beats->seconds`, `seconds->beats`.)* When a pattern's cycle is the bar, cycle `c` is bar `c + 1` (following meter changes, so each cycle takes its bar's length); with a fixed cycle length (`:cycle (beats n)`), cycles count fixed `n`-beat spans from 0 beats independently of bar boundaries.
- **A cycle** is the unit that `cat`, `<>` alternation and the `{ }` and `#{ }` brackets fit into. A pattern chooses its cycle, as one of:
  - **the bar** (default): one bar of the pattern's timeline, so it follows the time signature. A four-step string in a 7/8 bar gives four even steps over 3½ beats.
  - **a fixed length** in beats (`:cycle (beats 5)`), regardless of meter.
  - **free**: no cycle at all. A finite phrase has its own natural length and runs across bar or tala boundaries; a korvai spanning several tala cycles is the typical case.
- **Meters are general cycles,** not only Western bars:
  - **Additive groupings,** such as 2+2+3 for a Balkan 7/8.
  - **Named talas** with their angas: Adi (4+2+2), Rupaka, Misra chapu (3+2+2), Khanda chapu, and the 35-tala system's structures. A tala is a meter with grouping; sam is beat 1 of its cycle; position queries report the anga and beat within it.
  - **Nadai (gati)**, the subdivision of the beat (tisra 3, chatusra 4, khanda 5, misra 7, sankeerna 9), is a timeline property like swing, which patterns and step strings can follow, and which can change mid-cycle.
- **Alignment operators** place phrases relative to the cycle rather than by start time *(Amendment 2026-12-19, P2c)*:
  - `land-on`: `(land-on target phrase &key (align :end))` places a finite `phrase` so it lands on a fixed `target` — a `(bar n [beat])` or `(beats b)` — resolving `(bar n [beat])` at query time against the context's timeline. `:align :end` (default) lands the phrase's end (`phrase-length`) on `target`; `:align :last-onset` lands the onset of the phrase's last discrete event on `target`. Drops phrase length on the returned pattern (it is now positioned in absolute timeline beats). *(Amendment 2026-12-19, P2d: `target` may also be `:sam`, which lands on the first sam (bar beat 1) of the context's timeline at or after `start + phrase-length` with `:align :end`, or at or after `start + last-onset-offset` with `:align :last-onset`, where `start` is the swap point live and `0` offline. Because `land-on` drops phrase length, `:from-start :default` resolves to `nil`; an explicit `:from-start t` with `(land-on :sam ...)` signals `play-error` explaining the conflict.)*
  - **Offsets from sam (`eduppu`):** `(eduppu offset pattern &key (unit :beats))` shifts `pattern` by a signed exact rational `offset` (positive = *anagata* / after sam, negative = *atita* / before sam), in beats (`:unit :beats`, default) or in nadai subdivisions (`:unit :nadai`: on an endless pattern each sam uses its own nadai; on a fixed `land-on` target it uses the nadai at that target; on a phrase it uses bar 1 beat 1). Negative offsets are never clipped at beat 0 and drop phrase length (`then` on a negative `eduppu` signals `pattern-error` stating that a negative offset has no phrase length).
  - **Tihai and korvai helpers:** `(tihai pala &key gap (repeats 3) total-length target (align :last-onset))` repeats finite phrase `pala` `repeats` times with `gap` beats between repetitions (or solves `gap` from `:total-length`; giving both `:gap` and `:total-length` is an error unless they agree). Without `:target` it returns a finite phrase; with `:target` it lands via `land-on` (defaulting `:align` to `:last-onset`). `(korvai purvanga uttaranga &key target (align :last-onset))` concatenates finite phrases `purvanga` and `uttaranga` with `then`, optionally landing on `:target`. Gaps and phrase lengths are exact rationals, so the landing is exact.

### From events to synths

- **Field names are parameter names.** An event's fields map to synthdef parameters by name, with nothing renamed and nothing implicit. A field the synthdef doesn't have is an error naming both, never silently dropped.
- **Reserved fields** are not sent: `:instrument` (the synthdef), `:part`, `:voice`, `:rest`, and the timing fields.
- **Pitch resolution.** A symbolic pitch resolves to Hz in the field the synthdef declares as its pitch parameter (`freq` by convention). A synth that wants note numbers, or degrees, declares that instead.
- **Duration.** An event's whole is its sounding duration. Gaps and overlaps come from the rhythm; `:legato` scales the duration explicitly when wanted.

### Combining patterns

- **Structure operators.** Combining two patterns says where the structure (the event boundaries) comes from:
  - from the left: the rhythm drives and the right side is sampled at its onsets;
  - from the right;
  - from both: events where both overlap.

  This replaces `pat-with-beats`. The `!` operators of the syntax design (`docs/superpowers/specs/2026-12-11-nami-syntax-design.md`) are these three forms, for merging and for arithmetic.
- **Time combinators:**
  - `cat` (sequence one pattern per cycle or bar);
  - `seq` (fit into one span);
  - `stack` (parallel);
  - `fast`, `slow`, `shift`, `every`, `when`;
  - `fit` to a number of bars;
  - Euterpea-style sequential and parallel composition of finite phrases, for composed forms.
  - When a pattern's cycle is `:bar` and meters change between bars, `seq`, `steps`, `euclid`, `rhythm-tree` and signals divide each bar proportionally to its length, and `cat` scales child cycle `m` linearly to fit target bar `n` when their bar lengths differ. Use `(with-cycle (beats n) p)` to keep a fixed `n`-beat grid across meter changes. *(Amendment 2026-12-19: the `with-*` functions take the pattern last, to match `with-timeline` and `with-swing`.)*
- **Phrase length.** A phrase's length survives transformation:
  - The `!` operators, `pmap`, `as-field`, `structure-only` and `nudge` keep the length of the side whose structure is kept. With structure from both sides (`!+!` and the like), the result has the shorter of the two lengths.
  - `fast` and `slow` by a plain number scale the length by the same factor: `(fast 2 p)` on a 4-beat phrase is a 2-beat phrase.
  - `shift` by a plain amount changes the length by that amount; a negative shift cuts the start. If no length remains, the result is silence.
  - Other transformations keep the length.
  - A patterned amount, such as `(fast (seq 1 2) p)`, drops the length: the result is endless.
- **`:over` on cycle-dividing functions.** `(f ... :over n)`, with `n` a positive rational number of beats, makes the function work on each `n`-beat span counted from 0 beats instead of on each cycle. The cycle itself is unchanged for everything else.
  - `:over` applies to `rev`, `rotate`, `rotate-each`, `palindrome`, `linger`, `zoom`, and `chunk`.
  - **On phrases.** The span defaults to the phrase's length. `:over` on a phrase splits it in place and keeps its length. The phrase length must be a whole multiple of `n`; otherwise it is an error (except `linger` with `|n| > 1`, where a short final group is clipped to the phrase end).
  - **How each function uses the spans.** `rev`, `rotate`, `linger`, and `zoom` transform each span on its own. `rotate-each`, `chunk`, and `palindrome` step from span to span: span `j` gets step `(mod j |n|)`.
  - **Default span on a phrase.** With the default span on a phrase of length `L`, `rev`, `rotate`, `zoom`, and `linger` (for `|n| <= 1`) transform `[0, L)` keeping length `L`, while `rotate-each`, `chunk`, and `palindrome` play once per step, yielding a phrase of `|n|·L` (`2·L` for `palindrome`). Otherwise `rotate-each` on a phrase would rotate by 0 and change nothing. A rotation or zoom read wraps within the phrase; on an endless pattern `rotate`, `rotate-each`, and `zoom` reach into neighbouring cycles, as now.
  - **Cycle-by-cycle functions** (`every-n`, `whenmod`, `when-cycle`, `some-cycles-by`, `within`) give their function an endless view of a phrase, so `(every-n 2 #'rev phrase)` reverses each chosen bar in place, and the phrase length is restored on the result. (`within` gets `:over` when it is first needed.)
- **Tidal's standard transformations,** with the same meanings: `rev`, `every`, `whenmod`, `sometimesBy` and its family, `degradeBy`, `rotate`, `rotate-each`, `palindrome`, `off`, `superimpose`, `jux` (once panning exists), `ratchet`, `linger`, `zoom`, `chunk`, `segment`, `range`, `swingBy`, `nudge`, and continuous signals (`sine`, `saw`, `tri`, `square`, `rand`, `perlin`) sampled at event times. Sample-slicing ones (`chop`, `striate`, `slice`) come once samples exist (engine plan 7).
- **Amendment (2026-12-19, P2-names):**
  - **Renames and removals** (old names removed, not aliased): `pure` → `per-cycle`, `ply` → `ratchet` (`slice` stays reserved for sample slicing), `bind` → `pflatmap`, `iter` → `rotate-each`; `fastcat` removed (use `seq`); `iter-back` removed (use `rotate-each` with a negative `n`).
  - **`rotate-each`:** `n` may be a nonzero integer or a pattern of them; negative `n` rotates backwards (replacing `iter-back`); keeps `:over` and the phrase behaviour above (a patterned `n` drops phrase length). Rotations are cycle-aware across meter changes: cycle `c` at fraction `f` reads from cycle coordinate `c + f + amount`, with each cycle at its own bar length.
  - **`rotate`:** `(rotate amount p &key over)` shifts every cycle by `amount` (a rational fraction of a cycle or a pattern of them; negative allowed) in the same direction as `rotate-each`, following bar lengths across meter changes in cycle coordinates (so spillover reads from neighbouring cycles as fractions of their own lengths). Supports `:over` and phrases (wraps within `[0, L)` or each `:over` span keeping length `L`; patterned `amount` drops length).
  - **`linger`:** the amount may be a nonzero rational or a pattern of them (`0` is still an error; patterned amount drops phrase length). For `|n| <= 1`, every case behaves unchanged. For `|n| > 1` with `m = ⌈|n|⌉`:
    - *Endless, no `:over`:* works on spans of `m` cycles, repeating the first `n` cycles (negative `n` takes from the end) to fill each span. Under meter changes this is cycle-aware: `⌊|n|⌋` whole cycles at their own lengths plus `|n| - ⌊|n|⌋` of the next (or previous, for negative `n`) cycle.
    - *Endless, with `:over`:* works on spans of `m · over` beats, repeating the first (or last) `|n| · over` beats.
    - *Phrase of length `L`, no `:over`:* yields a phrase of length `m · L`, playing the phrase's first `n` phrase-lengths wrapping within `[0, L)` repeated to fill (negative `n` takes from the end in the same way).
    - *Phrase of length `L`, with `:over`:* groups `m` `:over`-beat spans in place keeping length `L`; a short final group is clipped to `L`, so `:over` does not have to divide `L`.
  - **`zoom`:** `(zoom s e p &key over)` plays `[s, e)` of each cycle stretched to fill the cycle (Tidal's meaning). `s` and `e` are rationals or patterns of them with any `s < e`; only `s >= e` signals `bad-span`. On endless patterns without `:over`, `[s, e)` may reach into neighbouring cycles, measured cycle-aware at their own lengths (like `linger`). On a phrase of length `L`, read positions wrap within `[0, L)` (or within each `:over` span) and length stays `L`. Patterned `s` or `e` drops phrase length.
- **Multichannel tuples** for chords are kept from `sc-sequencers`: a tuple value expands into simultaneous events. The wrap rule is SuperCollider's, as in the engine's language.

### Rhythm

Rhythm inputs, all producing patterns:
- step strings (`"x-x_ |x--x"`), as in `sc-sequencers`;
- rhythm trees (Common Music/OpenMusic style), which also give notation its tuplets directly;
- Euclidean rhythms with rotation;
- the bracket syntax of `docs/superpowers/specs/2026-12-11-nami-syntax-design.md` (`{ }`, `#{ }`, `[ ]`), with Tidal-style modifiers on its elements (`:bd*2`, `:sn@3`, `:hh?`, `:bd(3 8)`, `:a!3`, `:a/2`), added in P2c.

Tidal's mini-notation as strings is not included (decided 2026-12-12): the brackets and their modifiers take its place for quick live coding.

The notes of `euclid` and `rhythm-tree` are empty fields maps by default (their `:value` key overrides it), so a rhythm takes its values from a merge: `(!> (euclid 3 8) (fields :freq 48))`. `steps` keeps its values (numbers and keywords), because a step string also writes values; `(structure-only (steps …))` makes it a pure rhythm. A merge given a value that is not a fields map signals `fields-error`, whose message suggests `structure-only` or `as-field`.

### Generators (stateful, sequence-style)

- **Random choices** are a function of the seed and the event's position, so they don't depend on query order: the same position gives the same value.
- **Stateful generators** (random walks, Markov chains, counters, any "next value depends on the last") are a kind of pattern that unfolds event by event from the start of its region. It caches its state at checkpoints at each cycle, dense for the 64 most recent cycles and every 64th before that; loop passes keep their start state for the 64 most recent passes and every 64th before that; random access replays at most 63 cycles within a pass, or 63 passes across passes (bound approved 2026-12-06).
- **Per-pass behaviour**: by default, randomness and generator state follow elapsed time, so each loop pass differs, as in Tidal. A `:repeat-each-pass t` option makes a pattern identical on every pass, as in a DAW clip. The context provides the pass number, so patterns can also vary per pass deliberately.

### Pitch and scales

The `music-scales` model is ported into `nami-scales` and extended:
- **Layers.** A **tuning** (ratios as exact rationals where given, cents, EDO, Scala `.scl`/`.kbm`, any period) underlies a **scale** (a tuning plus a root frequency, note names with alternative spellings and offsets), which underlies a **mode** (a subset of degrees with a root).
- **Fractional degrees** interpolate in cents, as in the sketch.
- **To add:** scale subsets, frequency → nearest note, and Scala import. The Scala parser is shared with the engine's tuning loader, or matches it.
- **Symbolic pitch types:**
  - note name with spelling (`:c4`, `:c+4`, `:d-4`, microtonal accidentals);
    Accidentals are `+` (sharp) and `-` (flat), doubled for double sharp and flat; in an equal division other than 12 they move by its apotome (seven fifths less four octaves), as in ups and downs notation. `^` and `v` raise or lower by one step of the current equal division, so a quarter-tone is `:c^4` in 24-EDO. In 12-EDO a step is just a sharp or flat, so `^` and `v` there are an error naming the tuning, as they are in a tuning that is not an equal division. Octave digits are 0 or more, with C4 the octave of MIDI note 60; lower notes are written `(note :c -1)` or as MIDI numbers. In chord symbols the root uses the same accidentals, so minor is written `m`, never `-`. *(Approved 2026-12-12.)*
  - degree of a mode, given or "the current one from the timeline";
  - chord tone: a note of the current harmony, chosen by
    - **position,** counting the chord's notes upwards from the root, starting at 1. So 2 in C minor is E♭. Positions beyond the chord's size continue into the next octave (4 in a C minor triad is the C an octave above the root), and positions below 1 go down.
    - **function,** such as `:third`, `:fifth`, `:seventh` or `:ninth`: the member with that function. Asking for one the chord doesn't have is an error.

    An octave offset can be added to either, and the harmony entry or the event sets the root's octave;
  - ratio above a reference;
  - cents;
  - MIDI number;
  - frequency.

  A pitch stays symbolic in events. It is **resolved at render time** against the timeline at the event's position. That makes modulation and harmonic context work, and lets notation keep spellings.
- **Harmony values** are chords: a root and either a quality symbol (`:c9`, `:fmaj7#11`) or explicit intervals in the current tuning. The chord-symbol grammar covers common jazz and classical symbols; the exact grammar is the builder's choice, with a test list.
- **Engine tuning tables** are produced from these objects (the per-key table the engine expects), so MIDI, sample maps and stacks in the engine use the same tuning.

### Timelines

- **What a timeline holds: lanes.** A timeline is a set of named lanes. Each lane holds values at bar positions, and all lanes are read the same way.
  - **Built-in lanes,** which the system itself understands:
    - meter (time signature, with grouping, or a tala);
    - tempo;
    - swing;
    - nadai;
    - harmony;
    - scale, mode or tuning;
    - the loop region.
  - **User lanes,** any name you choose, holding any value: a sample, a number, a list, a function, a pattern. `(timeline-set tl :kick-sample (bar 5) buf)` sets one; `(lane-at tl :kick-sample pos)`, or `(lane :kick-sample)` inside a pattern, reads it. A pattern asks a user lane exactly as it asks for the harmony.
  - **How a lane's value changes over time,** chosen per entry:
    - **held** until the next entry (the default, and the only kind for non-numbers);
    - **ramped** to the next entry, linear, exponential or along a named curve (for numbers);
    - **computed:** a function of position, such as the position within the bar, the beat, the pass number or the section. A velocity curve over the bar is one function, read like any other value. Functions in lanes must be pure, because lanes, like patterns, are queried and must answer the same way every time. Events still never contain functions: the function's result is what goes into an event.
    - **patterned:** the lane's value is itself a pattern, queried at the position (an accent pattern, say).
  - **Derived timelines** inherit their parent's lanes unless they set their own.
- **Suggested standard lanes.** These come with the library because many pieces want them, but they're ordinary lanes, not special cases:
  - **Sections and markers:** labels such as `:verse`, `:a` or `:outro`, so patterns can switch on the section. They also become rehearsal marks in notation.
  - **Intensity:** a 0–1 "energy" curve that patterns can use to scale density, velocity or brightness. This is the main tool for shaping a form from one place.
  - **Metric weight:** strong and weak beats, derived from the meter's grouping by default and overridable. It's the basis for accents and velocity.
  - **Groove:** microtiming and velocity templates per subdivision, a generalisation of swing (as DAW groove templates are).
  - **Density:** a probability that generative patterns thin out by.
  - **Transposition:** a global transposition in steps or as a ratio, applied to symbolic pitch at resolution.
  - **Register:** ranges per part, which generative pitch patterns can stay within.
  - **Cues:** named points that run an action when reached live, such as starting a player, switching a scene or sending OSC, for installations and structured performances. Actions run only in live playback, never in offline queries, so queries stay pure. *(Amendment 2026-12-19, P2d: live handlers are managed via `register-cue-handler`, `unregister-cue-handler`, and `cue-handler`. Each cue runs once per window when the window is processed — ahead of time — receiving `(cue timeline beats pass)`, and must schedule by `beats`; handlers never run offline and are contained like player queries. A derived child timeline's own cues fire only when something plays on that child or one of its descendants.)*
  - **Key signature:** the key signature notation shows, kept separate from the scale because a microtonal or non-diatonic scale may still be notated in a conventional key. When no entry is set, the notation writer derives one from the scale lane if the scale is diatonic, and writes none otherwise.
  - Not included, at the user's choice: an orchestration lane (active parts per section) and other notation-only lanes (dynamics marks, hairpins, tempo text, lyrics). User lanes can add them later.
- **Several timelines** can exist. Each pattern player is bound to one, and patterns can also ask another explicitly. Timelines can be independent, or derived from another with a ratio (as engine clocks are), for polyrhythm.
- **Queries**, each at a beat or bar position:
  - `bar-at` and `beat-in-bar`;
  - position in the bar as a fraction;
  - `meter-at`, `tempo-at`, `harmony-at`, `scale-at`;
  - beats ↔ bars ↔ seconds conversion.

  Bars are numbered from 1, as in the engine spec (see "Numbering" under *Beats, bars and cycles*). Queries capture a single immutable timeline snapshot so a query is a pure function of `(pattern, span, context)` even if the timeline is edited mid-query. *(Amendment 2026-12-19, P2c: lane entries and loop bounds are stored as written — `(bar n [beat])` or rational beats — so a later `:meter` change keeps `(bar n)` positions; any `:meter` change (`timeline-set`, `timeline-remove`, or `timeline-clear`) that would leave an existing `(bar n beat)` entry beyond its bar's end signals `timeline-error` naming the entry without applying the change. For derived timelines, taking a `timeline-snapshot` inherits the parent's `:meter` or `:tempo` lane (scaled by ratio) only up to the child's first own entry for that lane, whether set at creation or later; from that entry onward only the child's entries apply, and the child's as-written entries are validated strictly against that merged map, signalling `timeline-error` naming the child and entry if a parent meter edit pushed a child entry past its bar's end.)*
- **Loops:** a region `[bar a, bar b)` that repeats.
  - Creating a loop of n bars with no position means bars 1 to n.
  - Entries inside the region repeat each pass.
  - Two counts exist, as in the engine change below: **elapsed beats** (monotonic) and **position** (bar and beat, wrapping).
- **Swing** is a time warp, defined in `docs/spec.md` under "Swing". The warp is the same function the engine's `beat-trig :swing` uses, so engine-side triggers and patterns agree. In `nami-patterns`, swing amounts are exact rationals `0 <= s < 1`, so warped beat positions remain exact rationals.
  - **Levels, as in a DAW.** Different parts can swing by different amounts. Each event's swing is resolved from the most specific setting that exists:
    1. the pattern's own swing;
    2. the player's setting (`(play-pattern … :swing 1/3)`, like a channel's swing in a DAW);
    3. the part's entry in the timeline's swing lane, which can hold a single value or a value per part (`'(:drums 1/3 :bass 1/6)`);
    4. the timeline's overall swing.

    Any of these can also scale the level above it rather than replace it (`:swing (:scale 0.5)`, half the timeline's swing), so one swing change in the timeline still moves every part.
  - **Per-entry subdivision.** Each setting carries its own subdivision (eighths, sixteenths), so the hats can swing sixteenths while the bass swings eighths.
  - **Combination and single-warp rule** *(Amendment 2026-12-19, P2d; refined 2026-12-20)*: levels combine least-to-most specific: (4) timeline overall (`:default` if the `:swing` lane holds a part plist, else the lane value) → (3) timeline part (from `with-swing :part` or player `:part`) → (2) player `:swing` (carried in the query context) → (1) pattern `(with-swing ...)`. At each non-nil level: a rational `s` (`0 <= s < 1`) or `(:amount s [:every sub])` replaces `amount` (and `every` if given); `(:scale k [:every sub])` (`k >= 0`) multiplies `amount` by `k` (signalling an error if `>= 1`) and replaces `every` if given; `(:every sub)` replaces `every` only. Final `every` defaults to `1` beat when `amount > 0`. Each event is warped **exactly once** using event-level marking and two passes at the top: `with-swing` marks emitted events with an internal `swung` flag on the event (never in `value`/fields, so it never reaches a synth), and combinators preserve that mark (`!>`/`>!` from the side supplying structure, `!>!` when either side is marked, `pflatmap`/`join` preserving marks across inner/outer events, and direct-emit combinators automatically). Material built inside an event marked as swung, as by a pflatmap or join function, follows that event's swing and is not swung again by player or timeline swing. In a merge whose structure side is unswung, values from a swung side are read at the straight position. At the top of `query`/`do-events` (and inside `with-swing` or a swung `with-timeline`), Pass A runs the query span backwards through `swing-unwarp`, drops marked events, and warps unmarked events once on the outer bar-aligned grid (clipping phrases to `[0, length)`); Pass B queries the real span and keeps only marked events unwarped and unclipped. Timeline and player swing subdivisions start at each bar start (not beat 0), matching `swing-by`'s per-cycle grid, and a partial subdivision at the end of a bar stays straight.
  - **Engine-side swing matches.** The step sequencer's per-track swing (spec) and `beat-trig :swing` take the same amounts, so a part played by an engine sequencer swings the same as the same part played by a pattern.
- **Defaults**: a fresh timeline is 4/4 at 120 bpm, with no swing and no loop. This is DAW-like and required for "no need to be explicit". Musical content has **no** default: asking for the harmony or scale where none is set is an error naming the position and timeline, not C major. Note names and MIDI numbers resolve against 12-tone equal temperament at A = 440 Hz when no scale or tuning is set, as the engine's default tuning does; degrees, chord tones and chord roots have no default. *(Approved 2026-12-12.)*

### Live use

- **Named players.** `(play-pattern :name pattern :timeline tl :quant :bar)` starts or replaces a pattern. A replacement takes effect at the next quantisation boundary, not mid-note, and only once it has passed its trial query (see "Errors"). *(Amendment 2026-12-19, P2d: `:quant` accepts `:bar` (default, next bar boundary on the player's timeline), `(beats n)`, or `nil` for immediate swap.)*
- **From start.** `play-pattern` takes `:from-start`. With `:from-start t`, the pattern's start (0 beats) is placed at the swap position. A phrase, or anything that begins at 0 beats, then plays from its beginning whenever it is played, and its cycle and pass numbers (and so its seeded random choices) count from there. With `:from-start nil`, the pattern keeps absolute beats from the scheduler's start, so players stay in phase with each other. The default is `t` for a phrase (a pattern with a length) and `nil` otherwise: a phrase plays once from the swap and ends, and a cyclic pattern keeps its phase. A pattern counts as a phrase when it carries a length; see "Phrase length" for how transformations keep it.
- **Empty trial.** When a new player's trial cycle has no notes, `play-pattern` logs a warning once for that call, suggesting `phrase` outermost or `:from-start t`, since the usual cause is a phrase played at beats that have already gone by.
- **Session seed and player `:salt`.** `play-pattern` and `render-pattern` default `:seed` to the session seed — the engine's global seed when a server is booted, and `0` otherwise (an explicit `:seed` still wins) — and accept an integer `:salt` (default `0`) carried in the query context and mixed independently into every random function's own salt. Players sharing a seed share random choices unless separated by a different `:seed` or `:salt`; player names never affect randomness. `(new-session-seed)` draws a fresh 64-bit random seed from `(make-random-state t)`, sets it for both the engine (when booted) and patterns, logs `session seed: N`, and returns `N`. The session seed is the server's global seed (`server-seed`) when a server is booted, otherwise `*session-seed*`; offline renders use it unless given `:seed`.
- **Changes to a timeline** (harmony, tempo, loop) take effect for everything not yet rendered. *(Amendment 2026-12-19, P2d: live `:tempo` and `:loop` edits at or before the current horizon — including inside an already-scheduled window — re-anchor smoothly at the horizon with no jumps, duplicate notes, or dropped bars.)*
- **Query window.** The live renderer queries a short window ahead of the clock (the scheduler lookahead) and sends events. Redefinitions therefore become audible within one window.
- **Stalls.** If the scheduler finds itself more than four lookaheads behind its clock (0.8 s at the default lookahead of 1/5 s), as after the computer sleeps or a pattern function stops in the debugger, it skips ahead: it resumes from now on the same beat grid, so every player stays in phase, and it does not query the missed span. Every note in that span would be dropped, or sent late, anyway. It logs one line (`stalled X s; skipped beats A–B`; rate-limited like other live-play log lines; the totals stay exact) and adds the span, in beats and in seconds, to the stall totals of `late-count`; no note in it counts as late or dropped. Below the threshold, nothing is skipped, and the late and dropped counts stay exact. A generator still steps through the skipped beats when it is next queried, because its state depends on every step.

### Errors

The same problems are detected the same way everywhere: an unknown event field, a harmony or scale asked for where none is set, a chord function the chord doesn't have, a bug in a user's pattern function. Each signals a Lisp condition with full context: the player or pattern, the timeline, the position (bar and beat) and the event. What changes between modes is the handling. Wherever this document says something "is an error", it means this.

- **Offline rendering, MIDI files and notation:** every error signals immediately and stops the render, with restarts offered (skip this event, use a value, abort). At the REPL you can choose interactively; an unattended render fails.
- **Live playback: nothing ever stops the music.** The live renderer handles each error at the smallest scope possible, logs it and continues:
  - **One bad event** (an unknown field, an unresolvable pitch, a missing harmony): that event is dropped; everything else plays.
  - **A whole pattern failing** when queried: that player plays nothing for that window; every other player continues. *(Amendment 2026-12-19, P2d: a `timeline-error` from refreshing a derived child's snapshot — e.g. after a parent `:meter` edit invalidates a child's `(bar n beat)` entry — is contained the same way: skip that player for the window, log rate-limited naming the child timeline and entry, and keep other players going.)*
  - **Redefinitions are tried before they take effect.** A redefined pattern is queried over its next window before it replaces the playing version. If that trial errors, the previous version keeps playing and the error is reported at the REPL. The new version takes over only once it works (confirmed by the user). Errors that appear only later (say, a harmony first needed at bar 9) follow the rules above.
  - **Logging is rate-limited.** A fault that repeats every bar is logged once, then as a count, rather than flooding the REPL. The log entry carries the same context as the condition.
- **Evaluation at the REPL** (a malformed pattern, an unknown function, a bad argument) signals normally at the REPL, because the user is there, and never touches what is already playing.
- **Engine-side errors** are handled by the engine as the engine spec describes (mute the node and report), and arrive in Lisp as notifications that go to the same log.

### Renderers

Every renderer consumes the same neutral **score**: resolved events with exact beat spans, the timeline, symbolic and resolved pitch, and parts.

1. **Interim engine renderer (now, before plan 5).** It converts beats to seconds in Lisp, using the timeline's tempo map, and schedules through the existing client: `play`, `set-param` and `free` with times in seconds, both live and in offline renders. This gives sound now. Until plan 3c, notes end with a timed `free`; once the lifecycle work lands, with a release. *(Amendment 2026-12-19, P2d: offline `render-pattern` accepts `:timeline`, `:swing`, and `:part`, and signals `play-error` if both `:timeline` and an explicit `:bpm` are given.)*
2. **Engine renderer (after plan 5).** Timelines map onto engine clocks: tempo, meter and loop region. Events are scheduled in beats on those clocks, so the engine's sample-accurate beat scheduling, tempo ramps and transport apply. It replaces renderer 1 for live use.
3. **MIDI.**
   - **Standard MIDI Files** (type 1): one track per part, with tempo and time-signature meta events from the timeline. Microtones go out as per-note pitch bend on rotating channels (MPE-style) or as MIDI Tuning Standard messages. MPE-style is the default; MTS is an option, for instruments that support it..
   - **Live MIDI** goes through the engine's MIDI output once that exists (plan 9b), with the same resolution.
4. **Notation.** A neutral notation model of parts, measures (from the timeline's meters), voices, tuplets, ties and spelled pitches with microtonal accidentals, then two writers:
   - **MusicXML:** fractional `alter` plus accidental names for quarter-tones and common microtonal symbols.
   - **LilyPond:** quarter-tone accidentals built in, and extended accidental sets where available.

   Pitches that neither format can represent get the nearest accidental plus a cents annotation. The quantiser uses exact rational durations and rhythm-tree structure for tuplets, so it detects tuplets rather than approximating them. Voices come from an explicit `:voice` field, or from separate parts. Where overlapping notes in one part have no voice marked, a simple, predictable rule applies, with no automatic voice separation beyond it: notes that start and end together become a chord; any other overlapping note goes into the next free voice, in order of onset.

### Garbage

Steady-state rendering of a loop must allocate little:
- events and values use structs or simple vectors, not a CLOS instance per event;
- the query path avoids building intermediate lists where it can;
- a benchmark reports bytes consed per event (`sb-ext:get-bytes-consed`) for a reference loop, and the number is tracked across plans.

**Target (agreed in P1, 2026-12-06; tightened in P2c, 2026-12-19; swing limits added in P2d, 2026-12-20):** the reference loop in `nami-patterns/bench` (cycle 4, `do-events` over consecutive windows) conses at most 900 bytes per event with 1/8-beat windows and 650 with 1-beat windows (down from 1300 / 950), `measure-timeline` (4/4 → 7/8 meter change with lanes) conses at most 1800 bytes per event with 1/8-beat windows (down from 3600), `measure-swing` (player swing, no `with-swing`) conses at most 2200 bytes per event with 1/8-beat windows, and `measure-swing-mixed` (player swing over a mixed tree with `with-swing`) conses at most 4000 bytes per event with 1/8-beat windows, on the pinned SBCL. A later plan may lower these numbers; raising them needs approval.

**Pitch resolution (agreed in P2a, 2026-12-12):** once a scale has resolved a pitch, resolving it again conses at most 32 bytes (`nami-patterns/bench`, `test.sh bench`, one line per kind of pitch); the scales cache parsed note names, note steps, spellings and the frequencies of up to 4096 integer steps per scale. A frequency that is not cached (a fractional step or degree, as from a glide or a signal, or a step past that limit) is computed with typed double-float arithmetic and conses only the double-float it returns, 16 bytes. An integer step's frequency is the same whether cached or not: the step's frequency in the reference's period times a power of the period. With an octave period that power of two is exact, so octaves are exact multiples, and a tuning of exact ratios gives the reference frequency times the exact ratio, rounded once; another period (Bohlen–Pierce's 3/1) is within a few units in the last place of it.

### Packaging

ASDF systems under `lisp/patterns/`, each in its own `.asd` file so this track never edits the engine's `nami.asd`:
- `nami-scales`: tunings, scales, modes, pitch types, chords.
- `nami-patterns`: time, events, patterns, rhythm, generators, timelines. Depends on `nami-scales`; no engine dependency.
- `nami-score`: the neutral score, notation model, MusicXML and LilyPond writers, and SMF writer.
- `nami-play`: the engine renderers and named players. Depends on `nami` (the client).

## Engine changes (spec additions, for plan 5)

1. **Loop regions on clocks.**
   - A clock has a loop region `[start, end)` in bars.
   - It keeps **elapsed beats** (monotonic, used for scheduling) and a **position** (bar and beat, which wraps sample-accurately at the loop end).
   - Tempo and meter maps are laid out in positions, so changes inside a loop repeat each pass.
   - Synth-side `bar-position`, `bar-trig`, `beat-trig` and step sequencers follow the position.
   - Loops extend the transport (stop, play, locate). With no loop set, position and elapsed beats coincide, offset by the start position.
2. **Two kinds of time value.** `(beats n)` keeps meaning elapsed beats. Bar positions (`(bar 5)`) are positions; scheduling at a position inside a loop means its next occurrence.
3. **A shared swing definition** between `beat-trig :swing` and the pattern layer, written once in the spec.

These go into `docs/spec.md` (Time, scheduling and clocks; Transport) when the user approves them, before plan 5 is written.

## Plan sequence for this track (proposed; the current order is in `roadmap.md`)

| Plan | Contents | Needs the engine? |
|---|---|---|
| **P1. Core** | Rational time, spans, events with whole/part, `!>`, query patterns, structure operators, time combinators, tuples, rhythm inputs (step strings, trees, Euclid), generators with seeding and checkpoints, the garbage benchmark | No |
| **P2a. Scales and pitch** | Port and extend `music-scales` (exact ratios, Scala, subsets, frequency → note), pitch types, chords | No |
| **P2b. Timelines** | Timelines as lanes (built-in and user lanes; held, ramped, computed and patterned values; the suggested standard lanes) with meter (including additive groupings and talas with nadai), tempo, swing, harmony, loops and queries, cycle choice | No |
| **P2c. Alignment, bracket modifiers and timeline internals** | Alignment operators (`land-on`, `eduppu`, `tihai`, `korvai`); modifiers inside `{ }` and `#{ }` (`*`, `/`, `@`, `?`, `(k n)`, `!`; see the syntax design's amendment) in place of mini-notation strings; timeline lane/loop entries stored as written, derived `:meter`/`:tempo` snapshot merge, and timeline query optimisation | No |
| **P2d. Player: timelines, lanes, swing and cues** | The player extended to timelines, lanes, 4-level swing (one warp per event in query context), live loops, `:quant` and live `:cue` actions, live and offline (replacing `:pitch-env`); `:sam` target for `land-on` | Uses the current client only |
| **P3. Scores and MIDI files** | Neutral score, SMF writer | No |
| **P4. Notation** | Notation model, quantiser, MusicXML and LilyPond writers with microtonal accidentals | No |
| **P5. Patterns on engine clocks** | After engine plans 5 and 5b: timelines on engine clocks with loop regions, beat scheduling, live MIDI input | Yes |
| **P5b. Step-sequencer interplay** | After engine plan 6: patterns driving and reading engine step sequencers | Yes |

## Left to the builder

- Internal representations (struct layouts, map implementation) within the garbage constraint.
- Operator and function names, except where fixed above (`!>` and the other `!` operators, `play-pattern`, `locate`, the query names).
- The exact chord-symbol grammar beyond the listed subset.
- LilyPond and MusicXML formatting details, and which extended accidental sets to support beyond quarter-tones.
- Checkpoint spacing for stateful generators.

## Decisions made while drafting

These were decided while drafting, without explicit direction. All of them have now been confirmed by the user.

1. Per-pass behaviour: randomness and generator state differ each loop pass by default; `:repeat-each-pass t` makes them identical. *(Confirmed.)*
2. Time defaults (4/4, 120 bpm) are allowed for timelines; musical content (harmony, scale) has no default. *(Confirmed.)*
3. Microtones in MIDI files: MPE-style pitch bend by default, MTS as an option. *(Confirmed.)*
4. Voices in notation come from explicit `:voice` fields or parts; unmarked overlaps become chords (same start and end) or go into the next free voice, in order. *(Confirmed.)*
5. `sc-sequencers` and `music-scales` are ported in spirit, not kept compatible. *(Confirmed.)*
6. A beat is a quarter note unless the timeline says otherwise, so 6/8 bars are 3 beats. *(Confirmed.)*
7. Event fields map to synthdef parameters by name; unknown fields are errors; pitch resolves into the synthdef's declared pitch parameter (`freq` by convention); an event's whole is its sounding duration. *(Confirmed.)*
8. A cycle is one bar of the pattern's timeline by default; a pattern can choose a fixed length or no cycle at all. Meters include additive groupings and named talas with nadai, and alignment operators (`land-on`, offsets from sam, tihai and korvai helpers) are part of P2. *(Confirmed.)*
