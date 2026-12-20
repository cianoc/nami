# Nami timeline

Two tracks, one plan at a time on each: engine (Server) plans run in Claude Code in the main checkout; pattern and sound (Client) plans run alongside them in Gemini (Conductor) in the `nami-gemini` worktree. Rows are in priority order.

Dates are estimates from progress so far (2026-12-12; status updated 2026-12-15): a medium engine plan has taken about 5 days with review, a large one more. They assume steady work through the holidays and that usage limits don't stall work for long. Server dates were re-estimated on 2026-12-15 for the engine having its track to itself: each engine plan keeps its earlier length, with the client plans no longer in between.

| Type | ID | Step | Description | Outcome | Expected |
| --- | --- | --- | --- | --- | --- |
| Server | — | Housekeeping | Licence in spec and `.asd` files, spec pointer to the patterns design, roadmap updates (Light tier) | Docs match the plan | Done (Dec 12) |
| Client | P2a | Scales and pitch | `nami-scales`: tunings, scales, modes, Scala, pitch types, chords; an interim `:pitch-env` for playback | Notes by name, degree and ratio | Done (Dec 12, #11) |
| Client | P2b | Timelines | Lanes, meter with groupings and talas, tempo, swing, harmony, loops and position queries | Harmony and form over time | Done (Dec 15, #15) |
| Server | 3b | Language types | Typed and array parameters, integer maths, ranges, loops, delays, local feedback; engine-client docs, README and guide; a guide to writing ugens | Delays, bit-level synthesis, a documented client | In progress (Tasks 1–5 done); Dec 21 |
| Server | — | Ugens workshop | `lisp/ugens-workshop/` on main for my own ugens: an example one-pole ugen with a reference, contract tests and measurements, its own `test.sh`, outside `make test` and CI; an AGENTS.md rule that sessions never modify it (Light tier) | A place to write my own ugens | Dec 22 |
| Client | P2c | Alignment, bracket modifiers and playback | Alignment operators (`land-on`, tihai, korvai); modifiers inside `{ }` and `#{ }` (`*2`, `@3`, `?`, `(3 8)`, `!3`, `/2`); the player extended to timelines, lanes and swing, live and offline (moved from P3), with a player-level `:swing`; a faster timeline query path; lane and loop entries stored as written (bar or beat) | Hear everything P2 adds; compact rhythms | Dec 23 |
| Server | 3b2 | Language types, part 2 | Time values, seeded random ugens, stability checks, vectors and matrices with `solve-newton`, band-limited oscillators, aliasing, intermodulation and zipper measurements | Clean oscillators, physical models | Dec 27 |
| Client | P3 | Scores and MIDI files | Neutral score, Standard MIDI File writer | MIDI files from patterns | Dec 29 |
| Server | 3c | Runtime | Envelopes, release, NaN protection, groups, buses, buffers, recording, value channels; event buffers for array parameters hold chunk references | First usable as an instrument | Jan 7 |
| Client | S1 | Sound: editing and mastering | Versions, regions, editing, mastering basics, sample-rate conversion (libsamplerate until plan 4's resampler), stretch and pitch (Rubber Band bound directly for offline use), auditioning (an external player until 3c's buffers) | Offline audio manipulation | Jan 8 |
| Server | — | Extra windows | The ExtraWindows quark's window functions added to the engine's window set, for S2 (Light tier) | S2's analysis windows | Jan 8 |
| Server | 3d | Proxies | Crossfading replacement of playing synths | Comfortable live coding | Jan 12 |
| Client | S2 | Sound: spectral | Spectral analysis and resynthesis, blur, freeze, stretch, morph (CDP-style) | Spectral sound manipulation | Jan 16 |
| Server | 3e | Engine hardening | Debug builds, memory locking, the rest of `engine-status`, logging, pause/run | Safer live performance, diagnostics | Jan 17 |
| Client | S3 | Sound: wavesets, granular, radical | Wavesets, granular, radical reshaping (CDP-style) | More offline manipulation | Jan 23 |
| Server | 4 | Multi-rate and delay compensation | Oversampling, spectral (FFT) processing, latency compensation, the resampler export | Alias-free distortion, spectral effects | Jan 29 |
| Client | P4 | Notation | Notation model, quantiser, MusicXML and LilyPond | Scores from patterns | Feb 1 |
| Server | 5 | Time | Clocks, tempo, beats and bars, transport, loop regions, demand streams, spawning, voices, tuning | Rhythmic music in beats and bars; server sequencing | Feb 10 |
| Server | 5b | MIDI input | MIDI in (libremidi, UMP, MPE), timestamped on the engine clocks | Play from a keyboard and controllers | Feb 15 |
| Client | P5 | Patterns on engine clocks | Timelines on engine clocks with loop regions, sample-accurate beat scheduling, live MIDI input | Full integration of patterns and engine | Feb 22 |
| Server | 7 | Samples and wavetables | Sample loading and streaming, sample maps, wavetables | Sampling and wavetable synthesis | Feb 23 |
| Server | 8 | Parallel groups | Multi-core processing | Larger patches, better performance | Mar 4 |
| Server | 8b | Native ugens and Faust | Wrapping C/C++ code as ugens, Faust import | More functionality | Mar 12 |
| Server | 9a | Clients and resilience | Multiple clients, OSC, crash recovery, device-loss handling | External controllers over OSC | Mar 21 |
| Server | 8c | Ugen library | Ugens from SuperCollider extensions, Csound, Pd, Max and Faust, tested against the originals (design to be written before it starts) | A large ugen library | Apr 4 |
| Server | 9b2 | Real-time sound stretching | Rubber Band as a real-time ugen (shares S1's binding) | Live stretching and pitch shifting | Apr 7 |
| Server | 6 | Step sequencing | Step-seq node, sequence and event buffers, MIDI file playback in the engine | Hardware-style sequencing | Apr 13 |
| Client | P5b | Step-sequencer interplay | Patterns driving and reading engine step sequencers | Patterns and sequencers together | Apr 16 |
| Server | 9b | MIDI output | MIDI out, MIDI clock output, MIDI and OSC ugens | Drive external gear | Apr 17 |
| Server | 10 | Plugin hosting | CLAP, then VST3 | Plugins inside Nami | Apr 30 |
| Server | 11 | Windows and release | WASAPI, then ASIO; release images per platform | Release | May 17 |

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
