# Nami timeline

Two tracks, one plan at a time on each: engine (Server) plans run in Claude Code in the main checkout; pattern and sound (Client) plans run alongside them in Gemini (Conductor) in the `nami-gemini` worktree. Rows are in priority order.

Dates are estimates from progress so far (2026-12-12; status updated 2026-12-20, client rows 2026-12-24): a medium engine plan has taken about 5 days with review, a large one more. They assume steady work through the holidays and that usage limits don't stall work for long. Server dates were re-estimated on 2026-12-15 for the engine having its track to itself: each engine plan keeps its earlier length, with the client plans no longer in between.

| Type | ID | Step | Description | Outcome | Expected |
| --- | --- | --- | --- | --- | --- |
| Server | — | Housekeeping | Licence in spec and `.asd` files, spec pointer to the patterns design, roadmap updates (Light tier) | Docs match the plan | Done (Dec 12) |
| Client | P2a | Scales and pitch | `nami-scales`: tunings, scales, modes, Scala, pitch types, chords; an interim `:pitch-env` for playback | Notes by name, degree and ratio | Done (Dec 12, #11) |
| Client | P2b | Timelines | Lanes, meter with groupings and talas, tempo, swing, harmony, loops and position queries | Harmony and form over time | Done (Dec 15, #15; fixes #18) |
| Client | P2-names | Core transform names | `per-cycle`, `ratchet`, `pflatmap`, `rotate-each`; new `rotate` and `zoom`, cycle-aware across meter changes; `fastcat` removed | Clearer names | Done (Dec 19, #19) |
| Client | P2c | Alignment, bracket modifiers and timeline internals | Alignment operators (`land-on`, `eduppu`, tihai, korvai); modifiers inside `{ }` and `#{ }` (`*2`, `@3`, `?`, `(3 8)`, `!3`, `/2`); lane and loop entries stored as written; a faster timeline query path | Compact rhythms and alignment | Done (Dec 19, #20) |
| Server | 3b | Language types | Typed and array parameters, integer maths, ranges, loops, delays, local feedback; engine-client docs, README and guide; a guide to writing ugens | Delays, bit-level synthesis, a documented client | Done (Dec 20, #22) |
| Server | — | Ugens workshop | `lisp/ugens-workshop/` on main for my own ugens: an example ugen with a reference, contract tests and measurements, starter helpers, an `IDEAS.md` of open helpers, its own `test.sh`, outside `make test` and CI; an AGENTS.md rule that sessions change it only when asked, except that a plan providing an `IDEAS.md` prerequisite adds that helper (Light tier) | A place to write my own ugens | Done (Dec 20, #23) |
| Client | P2d | Player: timelines, lanes, swing and cues | The player extended to timelines, lanes and 4-level swing, live loops, `:quant` and live `:cue` actions, live and offline (replacing `:pitch-env`); `land-on :sam` | Hear everything P2 adds | Done (Dec 20, #21) |
| Client | S1a | Sound core: versions, I/O, editing, envelopes & audition | `nami-sound`: versions, pull-based lazy evaluator with segment maps, LRU cache, `sound-future`, `libsndfile` I/O + TPDF dither, regions, editing, channels, basic levels/fades, envelopes, analysis, stream processes, auditioning (`afplay` on macOS / write-WAV restart elsewhere until 3c) | Offline editing, envelopes & audition | Done (Dec 23, #25) |
| Server | 3b2 | Contract checks and seeds | The 3b carry-over, seeded random ugens and the global seed (`server-seed`, ABI v5, protocol v7), contract checks for `:reference` (bit for bit) and `:output-range`, multichannel inputs in contracts and ugen bodies, alias energy over a sweep, the beat/beats rename, workshop helpers it unlocks | Reproducible randomness; ugens checked against references | Done (Dec 23, #26) |
| Server | — | Extra windows | The ExtraWindows quark's window functions added to the engine's window set, for S2 (Light tier); moved before 3c so S2 doesn't wait | S2's analysis windows | Done (Dec 23, #28) |
| Client | S1b | Sound: mastering, SRC, stretch & pitch | EBU R128 loudness, true-peak look-ahead limiter, noise-shaped dither, sample-rate conversion (`libsamplerate` until plan 4's resampler), stretch and pitch (Rubber Band offline + bad methods) | Mastering, SRC & stretching | Done (Dec 24, #29) |
| Client | S1c | Sound: annotation refactor | The code that carries regions, labels and loops through edits is rebuilt around one ordered list of parts per channel and copy; no change in behaviour except that the known mismatches with the reference model go away, and for the known differences listed in the plan (Full tier, run with Claude) | Simpler segment maps to build S2 on | Done (Dec 27, #32) |
| Server | 3b3 | `select` and compile-time `if`, clamped ranges, clean oscillators | A faster test suite; 3b2's known gaps; `select` for a per-sample choice, `if` and its relatives at compile time, literal ugen inputs; parameter ranges that follow the sample rate (`(sample-rate)` and `(:nyquist f)` in bounds), clamped by default; band-limited `saw`/`pulse`; intermodulation and zipper measurements | Clean oscillators; ugens with modes | Done (Dec 24, #30) |
| Server | 3b4 | Language types, part 4 | Time values, load-phase stability checks (ABI v6), small vectors and matrices with `solve-newton`, native integer SIMD (with the integer-helper rewrite and the signed→unsigned barrier revisited), SIMD kept for `saw` and `pulse` in regions with loops, delays or local feedback | Physical models | Done (Dec 27, #33) |
| Client | S2 | Sound: spectral | Spectral analysis and resynthesis, blur, freeze, stretch, morph (CDP-style) | Spectral sound manipulation | Jan 5 |
| Server | 3c | Runtime | Envelopes, release, NaN protection, groups, buses, buffers, recording, value channels; the synth memory budget; event buffers for array parameters hold chunk references (about 526 KB per node now; 3b's slot pools changed only the control side); `:out-of-memory` at protocol v9 | First usable as an instrument | Jan 16 |
| Client | S3 | Sound: wavesets, granular, radical | Wavesets, granular, radical reshaping (CDP-style) | More offline manipulation | Jan 12 |
| Server | 3d | Proxies | Ndef-style source replacement: a named proxy given a new source crossfades to it, carrying parameters by name; redefining a synthdef applies the same primitive to every proxy using it; `:static` channels plus a one-off `:channels n` | Comfortable live coding | Jan 20 |
| Client | P3 | Scores and MIDI files | Neutral score, Standard MIDI File writer | MIDI files from patterns | Jan 17 |
| Server | 3e | Engine hardening | Debug builds, memory locking, the rest of `engine-status`, logging, pause/run | Safer live performance, diagnostics | Jan 25 |
| Client | P4 | Notation | Notation model, quantiser, MusicXML and LilyPond | Scores from patterns | Jan 26 |
| Server | 4 | Multi-rate and delay compensation | Oversampling, spectral (FFT) processing, latency compensation, the resampler export | Alias-free distortion, spectral effects | Feb 6 |
| Server | 5 | Time | Clocks, tempo, beats and bars, transport, loop regions, demand streams, spawning, voices, tuning | Rhythmic music in beats and bars; server sequencing | Feb 18 |
| Server | 5b | MIDI input | MIDI in (libremidi, UMP, MPE), timestamped on the engine clocks | Play from a keyboard and controllers | Feb 23 |
| Client | P5 | Patterns on engine clocks | Timelines on engine clocks with loop regions, sample-accurate beat scheduling, live MIDI input | Full integration of patterns and engine | Feb 27 |
| Server | 7 | Samples and wavetables | Sample loading and streaming, sample maps, wavetables | Sampling and wavetable synthesis | Mar 3 |
| Server | 8 | Parallel groups | Multi-core processing | Larger patches, better performance | Mar 12 |
| Server | 8b | Native ugens and Faust | Wrapping C/C++ code as ugens, Faust import | More functionality | Mar 20 |
| Server | 9a | Clients and resilience | Multiple clients, OSC, crash recovery, device-loss handling | External controllers over OSC | Mar 29 |
| Server | 8c | Ugen library | Ugens from SuperCollider extensions, Csound, Pd, Max and Faust, tested against the originals (design to be written before it starts) | A large ugen library | Apr 12 |
| Server | 9b2 | Real-time sound stretching | Rubber Band as a real-time ugen (shares S1's binding) | Live stretching and pitch shifting | Apr 15 |
| Server | 3d2 | Proxy reshaping | `:expanding` and `:elastic` channel reshaping for proxies; `:orphans :keep` for width changes with plain-node readers (Medium, about 3 days) | Proxies that follow their sources' width | Apr 18 |
| Server | 6 | Step sequencing | Step-seq node, sequence and event buffers, MIDI file playback in the engine | Hardware-style sequencing | Apr 24 |
| Client | P5b | Step-sequencer interplay | Patterns driving and reading engine step sequencers | Patterns and sequencers together | Apr 27 |
| Server | 9b | MIDI output | MIDI out, MIDI clock output, MIDI and OSC ugens | Drive external gear | Apr 28 |
| Server | 10 | Plugin hosting | CLAP, then VST3 | Plugins inside Nami | May 11 |
| Server | 11 | Windows and release | WASAPI, then ASIO; release images per platform | Release | May 28 |

## Changes from the previous draft

- **Realistic durations:** about 5 days for a medium plan, 9–14 for a large one, instead of one week each.
- **P2 split into P2a, P2b and P2c**, as the pattern session proposed; extending the player to timelines, lanes and swing moved from P3 into P2c, so P2's features can be heard as soon as they exist. P3 keeps the neutral score and MIDI files.
- **Mini-notation strings dropped** (2026-12-12); P2c adds modifiers inside the bracket syntax instead.
- **P2a first** (2026-12-12): its plan was ready, so it runs before 3b.
- **3b split** (2026-12-12): plan 3b's second half becomes 3b2, right after it.
- **MIDI:** input moves forward to 5b, straight after plan 5; output stays late in 9b.
- **P5 split:** P5 follows plan 5 and 5b; step-sequencer interplay becomes P5b, after plan 6.
- **S1:** binds Rubber Band itself for offline stretching (9b2 adds only the real-time ugen) and uses plan 4's resampler, so no interim resampler is built.
- **IDs:** native ugens and Faust are 8b, the ugen library 8c.
- **Release:** about May 17 (2026-12-15; was July 17): with the client plans on their own track, the engine plans run back to back.
- **Two tracks** (2026-12-15): client plans run in Gemini alongside the engine plans, from P2b on. P2b merged on Dec 15, about a month ahead of its date.
- **P2c grows** (2026-12-15): the player-level `:swing`, a faster timeline query path (3199 bytes/event now), and lane and loop entries stored as written (a spec amendment first). P2b's review follow-ups are listed in `docs/roadmap-patterns.md`.
- **Ugens workshop** (2026-12-15): a Light step after 3b merges, before 3b2.
- **Client order** (2026-12-15): the client track now runs P2c → P3 → S1 → S2 → S3 → P4 → P5 → P5b, so it doesn't wait on the engine. S1 uses libsamplerate and an external player until plan 4's resampler and 3c's buffers exist, as the sound design already allows; S2 needs a Light engine step for the extra window functions; S3 uses engine voice pools only once plan 5 has them. Client dates assume about 5–8 days a plan.
- **3c** (2026-12-15): event buffers for array parameters hold chunk references (about 526 KB per node now), before plan 5's voice pools.
- **Status, 2026-12-20:** 3b (#22), the ugens workshop (#23), P2-names (#19), P2c (#20) and P2d (#21) are done. The player work moved from P2c into its own plan, P2d.
- **Client order** (2026-12-20): P3 moves after S3, so the client track runs S1 → S2 → S3 → P3 → P4 → P5 → P5b. No sound plan depends on P3, and P4 still follows it. MIDI files from patterns arrive about three weeks later.
- **Extra windows** (2026-12-20): moved to straight after 3b2, before 3c, so S2 doesn't wait for it.
- **3b2 split** (2026-12-20): 3b2 takes the 3b carry-over, seeds and contract checks (10 tasks); time values, stability checks, matrices, `solve-newton`, band-limited oscillators, intermodulation and zipper measurements and native integer SIMD become **3b3**, after Extra windows. 3b2 takes protocol v7, so 3c's `:out-of-memory` error moves to v8. Server dates after 3b3 move about 5 days later; release about May 22. 3b2 also settles the beat names in the spec: `beat` is the beat within a bar, numbered from 1 like bars; positions on a clock are counted in `beats` from 0 (the synth value `(beat-position :main)` becomes `(clock-beats :main)`).
- **Proxies** (2026-12-20): 3d widens to Ndef-style source replacement (a named proxy given a new source crossfades to it, carrying parameters by name), and redefining a synthdef applies the same primitive to every proxy using it. 3d ships only `:static` channels plus a one-off `:channels n`; a new Medium plan, **3d2** (about 3 days, just before plan 6), adds `:expanding` and `:elastic` reshaping and `:orphans :keep`. Plan 6 and the rows after it move 3 days later; release about May 25.
- **Sample-rate-aware ranges** (2026-12-20): 3b3 adds range bounds that use `(sample-rate)` or `(:nyquist f)`, parameters clamped to their range by default (`:clamp nil` opts out; a spec change for Cian's approval with the 3b3 plan), and a `freq` type that follows the rate. Plan 4 extends the bounds to oversampled regions, per call site. No dates move.
- **S1 split** (2026-12-20): S1 splits into **S1a** (core model, lazy evaluator, `libsndfile` I/O + TPDF dither, regions, editing, channels, basic levels/fades, envelopes, analysis, stream processes, auditioning; 10 tasks) and **S1b** (EBU R128 loudness, true-peak look-ahead limiter, noise-shaped dither, `libsamplerate` SRC, Rubber Band + bad stretch/pitch; 8 tasks). Auditioning before engine 3c uses macOS `afplay` only (write-WAV restart elsewhere); `(beats n)` waits for engine plan 5. Client rows after S1b move 1 day later.
- **3b3 split** (2026-12-23): 3b3 keeps everything that changes what existing code means, with clean oscillators and a faster test suite (12 tasks); time values, stability checks, matrices, `solve-newton` and native integer SIMD become **3b4**, straight after it and before 3c. Server dates from 3c on, and P5b's, move 3 days later; release about May 28.
- **Protocol versions** (2026-12-25): 3b4 takes protocol v8 for the stability-check error (`load-check-failed`), so 3c's `:out-of-memory` error moves to v9.
- **S1c added** (2026-12-24): a refactor of the sound library's annotation code, between S1b and S2, run with Claude. S1a and S1b finished early, so even with S1c the client rows up to P4 move 5 days earlier, each keeping its length. P5 and P5b keep their dates, since they wait for engine plans 5, 5b and 6.
