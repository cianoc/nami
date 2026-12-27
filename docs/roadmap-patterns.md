# Roadmap: Nami patterns and sound

Nami is a Common Lisp library of patterns, functions of exact time in the style of TidalCycles. It lives under `lisp/patterns/` and is licensed GPL-3.0-or-later. Beside it is a sound library, `nami-sound` in `lisp/sound/`.

- The pattern design is `docs/superpowers/specs/2026-12-05-patterns-design.md`.
- The sound design is `docs/superpowers/specs/2026-12-05-sound-design.md`.

Each plan has its own branch (`patterns-p1-…`, `patterns-p1b-…`, `sound-s1a`, and so on) and one pull request. A plan is written after the previous one has merged. Pattern and sound plans run on their own track, alongside the engine plans; the full order, with dates, is in `roadmap.md` at the repository root. The pattern and sound plans run in this order: P1 → P1b → P1c → P2a → P2b → P2c → P2d → S1a → S1b → S1c → S2 → S3 → P3 → P4 → P5 → P5b (P3 moved after S3 on 2026-12-20; no sound plan depends on it; S1 split into S1a and S1b on 2026-12-20; S1c added on 2026-12-24).

| Plan | Contents | Needs the engine? |
|---|---|---|
| **P1. Core** (done) | Rational time, spans, events with whole/part, `<>`, query patterns, structure operators, time combinators, tuples, rhythm inputs (step strings, trees, Euclid), generators with seeding and checkpoints, the garbage benchmark | No |
| **P1b. Minimal player** (done) | Named players with trial redefinition, fixed tempo with a 4-beat cycle, a lookahead scheduler sending timed play/free through the current client, late-event count, stop, offline render to WAV. Documentation of everything exported so far: docstrings with examples that run as tests, generated reference docs, a README and a getting-started tutorial. Measurements of GC pauses under dense playback and of memory over a long run | Uses the current client only |
| **P1c. Syntax** (done) | `nami-syntax` readtable (`[ ]`, `{ }`, `#{ }`, `_`), lists as chords and vectors as arrays, the `!` operators (replacing `<>` and `p+ p- p* p/`), `play-pattern :from-start`, rhythm constructors with empty fields | No |
| **P2a. Scales and pitch** (done) | `nami-scales`: port and extend `music-scales` (exact ratios, Scala, subsets, frequency → note), pitch types, chords, the engine key table; the player resolves pitches against an interim `:pitch-env` | Uses the current client only |
| **P2b. Timelines** (done; [decisions](superpowers/specs/2026-12-15-p2b-decisions.md)) | Timelines as lanes (built-in and user lanes; held, ramped, computed and patterned values; the suggested standard lanes) with meter (including additive groupings and talas with nadai), tempo, swing, harmony, loops and queries, cycle choice | No |
| **P2c. Alignment, bracket modifiers and timeline internals** (done) | Alignment operators (`land-on`, `eduppu`, `tihai`, `korvai`; `:sam` deferred to P2d); modifiers inside `{ }` and `#{ }` (`*`, `/`, `@`, `?`, `(k n)`, `!`; see the syntax design's amendment) in place of mini-notation strings; timeline lane and loop entries stored as written; derived `:meter`/`:tempo` merged at snapshot time; timeline query optimisation (target `<= 1800` bytes/event vs `3198.6` in P2b) and P2b/P2-names carry-overs (`sample-pattern-at`, `evict-stale-timeline-runs`, cross-bar `rotate`/`zoom` wholes, swing property tests, integer `rotate` across meter change) | No |
| **P2d. Player: timelines, lanes, swing and cues** (done) | The player extended to timelines, lanes, 4-level swing (one warp per event in query context), live loops, `:quant` and live `:cue` actions, live and offline (replacing `:pitch-env`); `:sam` target for `land-on` | Uses the current client only |
| **S1a. Sound core: versions, I/O, regions, editing, envelopes, analysis & audition** (done) | `nami-sound` in `lisp/sound/`: versions and pull-based lazy evaluation (segment maps, LRU cache, `sound-future`), named sounds, selections/regions/marks/labels, `libsndfile` I/O with TPDF dither, editing, channels, basic levels/fades/silence, envelopes, analysis (`stat`, peak overviews, onsets), auditioning (macOS `afplay` / write-WAV restart until 3c), stream processes through the harness and offline render | Offline render and the harness; `libsndfile` |
| **S1b. Sound: mastering basics, SRC, stretch & pitch** (done) | EBU R128 loudness and true-peak, true-peak look-ahead limiter, noise-shaped dither, sample-rate conversion (`libsamplerate` until engine plan 4's resampler + crude methods), length and pitch changes (Rubber Band bound directly for offline stretching + characterful bad methods) | `libsamplerate` (until plan 4's resampler) and `librubberband` |
| **S1c. Sound: annotation refactor** ([plan](superpowers/plans/2026-12-24-sound-s1c-annotation-refactor.md)) (done) | The segment-map code that carries regions, labels and loops through edits, rebuilt around one ordered list of parts per channel and copy, with masks and runs worked out when an edit settles. No change in behaviour except that the known mismatches with the reference model go away, and for the known differences listed in the plan. A stress run compares it with the model and with the previous code. Run with Claude, Full tier | No |
| **S2. Sound: spectral** | Spectral analysis objects; analysis and resynthesis, blur, freeze, time-stretch (phase vocoder, Paulstretch- and NessStretch-style), morph and cross-synthesis, spectral averaging, tracing, spectral transposition and pitch, spectral filtering and editing | The extra window functions, a Light engine step before S2 |
| **S3. Sound: wavesets, granular, radical** | Wavesets (repeat, omit, interleave, reshape, substitute), granular (brassage, wrappage, texture), radical reshaping (shred, scrub, partial reversal) | No; engine voice pools through offline render where they fit, once plan 5 has them |
| **P3. Scores and MIDI files** | Neutral score, Standard MIDI File writer | No |
| **P4. Notation** | Notation model, quantiser, MusicXML and LilyPond writers with microtonal accidentals. Notation draws only from note starts (events whose whole starts inside the part), never from leftover pieces of a note, which carry a value since P1 | No |
| **P5. Patterns on engine clocks** | After engine plans 5 (time) and 5b (MIDI input): timelines on engine clocks with loop regions, sample-accurate beat scheduling, live MIDI input | Yes |
| **P5b. Step-sequencer interplay** | After engine plan 6: patterns driving and reading engine step sequencers | Yes |

P1's plan is `docs/superpowers/plans/2026-12-05-patterns-p1-core.md`. P1 also took Tidal's transformations and signals, beyond the core listed in its row.

**Documentation, every plan from P1b on:**
- Every exported symbol has a docstring giving what it does, its arguments and its return value, with at least one example.
- Reference docs in `docs/reference/<system>.md` are generated from the docstrings by a checked-in script. CI fails if a generated file is out of date.
- Examples in docstrings and guides run as tests.
- Guides go in `docs/guides/`.
