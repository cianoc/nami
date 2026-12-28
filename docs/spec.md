# Nami — Design Spec

Dec 2, 2026 · @Cian

## Overview

Nami is a real-time and offline audio engine written in Odin, controlled from Common Lisp (SBCL), with SuperCollider's node/group model and synthdefs compiled from a Lisp s-expression language to native shared libraries.

**Goals**

- Fast and real-time: fused, SIMD, 64-bit code; nothing on the audio thread allocates, locks or waits.
- Flexible: equally suited to live coding, live performance and long-running installations.
- Fix SuperCollider's known mistakes (listed where each is addressed).
- Easy to do any kind of audio work: single-sample feedback, oversampling, per-bin spectral code, granular, sequencing.
- Natural to drive from Common Lisp, and usable from other languages.

**I****n scope**&#32;

Out-of-process engine, multiple clients, sample-accurate scheduling, offline rendering, parallel groups, step sequencers, MIDI in and out, typed parameters, recording taps, Faust import, samples (streaming and sampler instruments), wavetables and vector synthesis, CLAP/VST3 plugin hosting. \
\
**Later** \
Synthdef export as a plugin, the engine as a plugin, Ableton Link, AU and LV2 hosting (far future), spatial audio (channel layouts, ambisonics, binaural; designed, deferred). \
\
Release form: one Lisp image per platform with everything loaded, bundling the engine executable, the client library and the Odin toolchain (needed to compile synthdefs at runtime). **Out of scope**\
video, visual patching, serial/HID sensors (these belong in Lisp).

**License:** GPL-3.0-or-later, for the engine, the client library and all Lisp systems. Third-party code keeps its own license, noted where it is used.

\
**Terminology**

| Term | Meaning |
| --- | --- |
| Block | The engine's processing unit: 2ⁿ samples, default 64, fixed at startup |
| Sample frame | One sample across all channels; timestamps count these |
| Spectral frame | One FFT frame, with its own size and hop (both powers of two) |
| Node | A synth or a group in the engine's tree |
| Synthdef | A compiled synth definition, loaded from a shared library |
| Ugen | A reusable function in the language, inlined into synthdefs when compiled |
| Native ugen | A ugen written directly in Odin behind a declared interface; opaque to the compiler |
| Control thread | The engine's non-real-time thread that prepares everything the audio thread needs |
| RT thread | The audio thread; executes the plan each block |

## Process and thread architecture

The engine runs as its own process by default, so a crash in generated code never takes down the Lisp image; Lisp talks to it through shared-memory rings.

&#91;embedded content: process and thread architecture\]

All arrows between threads are SPSC rings; Lisp and the engine share them through shared memory.

**Processes**

- **Lisp (SBCL):** the language, the compiler front end (in-process), the client API with futures, the scheduler, the clock mirror. Runs `odin build` as a subprocess.
- **Engine (Odin):** everything else. An in-process mode remains available for embedding (e.g. a baked installation or the engine-as-plugin), using the same transport code.
- **Standalone compiler service:** the Lisp compiler packaged with `save-lisp-and-die`, only for clients in other languages.

**Engine threads**

| Thread | Real-time | Responsibilities |
| --- | --- | --- |
| Main (plugin main thread) | No | The process main thread, reserved for plugins: creation, activation, state, editor windows; runs an event loop. Headless when no GUIs are used |
| Control | No | Commands from clients, `dlopen`, all allocation, the authoritative node tree, plan building, deferred reclamation, replies and notifications, formatting synth log messages, holding far-future events, the bus graph for delay compensation, expanding group operations |
| RT (audio) | Yes | Applies timestamped events, splices prepared nodes, executes the plan, dispatches parallel tasks |
| Workers | Yes | Execute parallel-group tasks; join the device's audio workgroup on macOS, SCHED\_FIFO on Linux, MMCSS on Windows |
| Loaders | No | Buffer, sample and wavetable loading, mipmap building, analysis jobs |
| Disk | No | Recording taps, file streaming read-ahead, file writing |
| MIDI | No | OS MIDI I/O and protocol handling, timestamp conversion |
| OSC gateway | No | Optional; translates OSC into internal commands |

Every engine thread masks all asynchronous signals and sets its floating-point state explicitly at start (exceptions masked, flush-to-zero and denormals-are-zero on).

**Queues**

- Client → control: SPSC ring in shared memory. Several Lisp threads serialise through a lock on the Lisp side; the consumer is never the RT thread. Upgrade path if contention ever shows: one SPSC ring per client thread, ordered by timestamp with a stable tie-break.
- Control → RT and RT → control: SPSC only. The RT thread never consumes from a multi-producer queue. The RT → control ring that returns memory for reclamation never drops anything: when it is full, the RT thread links the item onto an overflow list (intrusive, so it needs no memory), drains that list into the ring in later blocks and sends a warning. Ring sizes come from the engine options.
- Engine → client: SPSC to one receiver thread per client, which resolves futures and dispatches notifications.
- RT → disk: SPSC rings per active tap or recording.
- Large payloads (buffers) never travel through a ring: they go into a staging allocation and only ownership of the pointer is passed.
- Ring code lives in a small client library with a C ABI, loaded by SBCL via CFFI and by any other language with an FFI. A socket next to the shared memory serves as a cross-process wake-up.

  **Client liveness.** Each client sends a heartbeat (default every 250 ms). If it misses the timeout (default 2 s) or its process exits, the engine applies that client's policy. `:keep` (the default) leaves its nodes and resources running until a client reconnects with the same client ID and receives a snapshot of what it owns, so a crashed or restarted Lisp image never stops the sound. `:free` releases its nodes and frees its resources, for short-lived clients such as scripts and tests.

  **Names.** Named engine objects (buses, clocks, tunings, choke groups, value channels, spectral buses) live in the creating client's namespace, so two clients can each have a `:drums` bus. `:global t`, or a name written `:global/drums`, puts an object in the shared namespace every client sees. Built-in objects (hardware buses, the `:main` clock, the root and default groups, the default tuning) are global. Node IDs already carry the client ID.

**Crash recovery.** Lisp keeps a model of loaded synthdefs (cached libraries), buffers and persistent nodes. If the engine dies, Lisp restarts it and restores that state. The same snapshot format serves DAW project save/restore later.

**Server profiles.** Behaviour that differs between live coding and installations is set at the server level, as a named profile chosen at boot with per-setting overrides:

| Setting | `:live` | `:installation` |
| --- | --- | --- |
| Propagate ugen/synthdef changes to dependents (`:propagate`) | `:auto` | `:explicit` (call `propagate-ugen`) |
| Engine crash | Restart and restore | Restart, restore, log, optional alert |
| Errors on the audio thread | Mute node, report | Mute node, report, log to file |
| OSC | Off | Off |
| Watchdog (engine unresponsive) | Warn | Restart automatically |
| Release of a node with no lifecycle envelope | Fade (20 ms) | Fade (20 ms) |
| Latency budget (delay compensation) | 50 ms; raised when exceeded, shrunk only on request | Set at setup to cover everything; never changes |
| Hardware inputs aligned by delay compensation | No (:align nil) | Yes |
| Node starts above the per-block cap | Next block, late notification | Refused, logged |
| Memory locking | Buffers up to 64 MB | Everything it can |
| Audio device lost | Null driver, notify | Null driver, notify, reconnect automatically |
| Concurrent synthdef builds (`:compile-jobs`) | `:auto` | `:auto` |

`:auto` is 1 on machines with 4 cores or fewer, else cores − audio threads − 2, at most 8.

## Engine core

The control thread prepares everything and the RT thread only links it in, so the audio thread never allocates, loads code or blocks.

**Control prepares, RT links**

- The control thread owns the authoritative node tree. It loads libraries, allocates and initialises instance state (sample rate is known at init), allocates buffers and buses, and builds execution plans.
- It sends prepared nodes to the RT thread with a timestamp. At the right sample the RT thread does an O(1) pointer splice.
- The execution plan (and each parallel group's task list) is rebuilt only when topology changes, never every block. The control thread rebuilds them and sends the new version with the change; the RT thread swaps it in at the block where the change lands. The one exception is a server-side spawn into a parallel group: the RT thread appends it to the lightest task (preallocated arrays, no allocation), and the control thread repacks later.

  **Bursts of work.** Some moments bring far more RT work than usual: a `set` on a group of 1,000 nodes, freeing a large group, a choke cascade, a big chord or a burst of spawns. Three rules keep bursts from causing dropouts; the first two never change timing:
  - **Big operations don't scale with node count on the RT thread.** Freeing a group detaches its subtree in one step and hands it to the control thread, which frees the nodes one by one. A `set` or `release` on a group is expanded by the control thread into a sorted, packed timed event per node, so the RT thread only applies them.
  - **Timed work and housekeeping are separate.** Timed work (node starts, scheduled `set`s, releases) always happens on its exact sample. Housekeeping (unlinking finished nodes, returning memory, notifications, cleaning up plans) runs under a per-block budget, and whatever is left carries into the following blocks.
  - **Admission limits as a safety net.** A cap on node starts per block, set in the server profile. Above it, starts move to the next block with a late notification (`:live`) or are refused (`:installation`). Polyphony limits apply as before.

  If measurements show that big chords or spawn storms still cause dropouts, a later step uses the lookahead: the control thread sees bursts coming a few blocks ahead, so start phases can run in quieter earlier blocks or on workers, with only the linking done on the exact sample.
- Server-side spawns cannot allocate, so they take memory from an O(1) real-time allocator over arenas the control thread keeps topped up, and run their light prepare and start phases on the audio thread. Synthdefs with heavy prepare work, and plugins, use preinitialised pools instead (see Spawn memory and instance pools).

**Instance memory.** Every synth's memory needs are fixed when its synthdef loads, so each instance is one block of memory.

1. The compiler computes the state size: oscillator and filter state, delay lines sized from value ranges, loop and voice-pool maximums, spectral frames, resampler state. Sample rate is fixed, so durations become exact sample counts at load.
2. Creating a synth from Lisp, the control thread takes a slot from that synthdef's slab of same-size slots (growing the slab from the OS when needed), touches its pages, and runs init. This happens when the command arrives, ahead of the scheduled time, so allocation is hidden by the client's latency; if preparation overruns it, the node starts late with a late notification.
3. The audio thread only links the ready instance in. Nothing in a synth grows at runtime.
4. Freed instances return to the slab through deferred reclamation.

**Slab sizing** needs no up-front decision: a synthdef's slab is created on first use and grows in chunks that double (8, 16, 32 slots and so on, from an engine-option starting size). A synthdef can give a hint, `:expect 16`, to allocate that many at load. If the synthdef has a polyphony limit, that limit is the hint automatically, plus a little headroom for stolen or released voices still fading out; an explicit hint overrides it. A limit set on a group rather than the synthdef is used only as an upper bound, since the group may hold other synthdefs. Chunks that stay empty past an idle timeout are returned to the OS. Instances above a size threshold (e.g. 1 MB, such as large physical models) bypass the slab and get their own page-aligned, pre-touched allocation. Per-synthdef high-water marks appear in `(engine-status)` and feed `(engine-config :suggested)`.

Nothing lingers when a synthdef falls out of use:

- Empty chunks are returned to the OS after the idle timeout, so a synthdef no longer playing shrinks to nothing on its own.
- `(unload-synthdef 'big-saw)` releases its whole slab once its last instance ends, along with its library.
- Saved hints apply only when that synthdef is actually loaded; a hint for a synthdef a session never loads costs nothing.
- Peaks can be reset with `(reset-high-water)` (all, or one synthdef), so `(engine-config :suggested)` reflects only the part of a session you care about; it includes only synthdefs loaded since the last reset.

Sizes never depend on runtime arguments: a parameter that bounds a size uses its declared maximum. Large shared data (buffers, wavetables, plugin instances) is referenced by handle, not held in the instance. Server-side spawns are covered under Spawn memory and instance pools.

**Deferred reclamation.** Anything removed (instances, buffers, plans, old libraries) is sent back to the control thread and freed once no worker can still touch it, tracked by a per-block epoch counter. Libraries are refcounted and `dlclose`d only when their last instance is gone. The same path handles discarded background-job results.

**Growable limits and introspection.** Nothing is fixed at boot except sample rate and block size: node counts, buffers, buses and instance pools grow through the control thread. Their initial sizes (node table, buffer table, buses, spawn arena, default pool sizes, growth watermarks) are set in the engine options at boot, and can be set per server profile; they are starting points, not limits. Every increase sends a notification (what grew, from and to, and why). `(engine-config)` returns the current effective configuration, and `(engine-config :suggested)` returns it with sizes raised to this session's high-water marks, as an options form ready to save and use at the next boot.

- `(engine-status)`: capacity and usage for nodes, per-synthdef pools, buffer memory, buses, queue fill levels, CPU per node, xruns, late events. It is a STATUS round trip to the engine. Device health is estimated, since miniaudio reports no xruns. A **late callback** is one that arrives more than 1.5 periods after the previous one. A **likely underrun** is counted when the frames delivered since the first callback fall behind the elapsed wall-clock time × the sample rate by more than the device buffer (periods × period frames); the comparison then starts again from that callback. Both are reported with the worst gap between callbacks, here and when the engine closes. Late events are counted exactly, including those whose notification was dropped because a queue was full. `(engine-status)` also counts the dropped notifications: those dropped because the RT thread's list of pending late reports was full, plus those dropped because the ring from the RT thread to the control thread was full.
- Push notifications when anything grows, and especially when the RT thread had to refuse something (pool exhausted, spawn refused).
- An optional periodic stats stream for dashboards and meters.

**Errors.** Every error is structured: kind, node ID, synthdef name and version, source location of the Lisp form, and a suggested fix. Over the wire it resolves the request's future as a Lisp condition, or arrives as a notification. The engine's error kinds (`engine-error-kind`) are `:bad-message`, `:protocol-version`, `:load-failed`, `:unknown-synthdef`, `:unknown-node`, `:bad-param`, `:not-offline`, `:io-error`, `:invalid-argument`, `:array-pool-full` and `:load-check-failed` (wire codes 1 to 11, protocol v8). `load-check-failed` (11): a synthdef's stability check failed; the node field holds the index of the failing LOAD entry.

**Spec note:** synth memory has no budget yet. If the engine cannot allocate a new synth's memory it refuses the synth with `:bad-message`, naming the synth and the bytes requested. The `:out-of-memory` error kind and the memory budget come in plan 3c.

**NaN/inf protection.** A per-synth check of outputs each block (a SIMD max). On NaN or inf the node is muted and reported once; then handled as follows. A NaN from an input clears once the input is valid; a NaN in internal state (filter memory, feedback delays) never clears on its own.

1. **Watch while muted.** The node keeps running silently and is still checked. If its outputs stay finite for about 100 ms, it fades back in and recovery is reported.
2. **Still NaN:** per-synthdef policy. `:reset` (default) restores the starting state and fades in; `:mute` stays silent until released; `:free` frees it.
3. **Repeated blow-ups:** a node that blows up again within a short window is freed, with one report naming the node, synthdef and how often it failed. `:on-repeat :mute` keeps it muted instead, for inspecting its state while debugging.

**Synth logging.** The RT thread writes fixed-size records (node ID, message ID, a few numbers) to an RT → control ring; the control thread formats and forwards them. Logging is rate-limited per node, and a full ring drops messages with a reported count rather than stalling.

## Time, scheduling and clocks

The engine's sample counter is the only source of time; seconds, beats and host time are all mappings onto it.

**Sample time**

- Timestamps are an int64 sample frame plus a fractional part (sub-sample timing). Most ugens ignore the fraction; band-limited sync and dense granular use it. Seconds and beats are always derived from the full position (integer sample plus fraction), everywhere they are reported: in Lisp, in OSC, and per sample inside synths. They are returned as f64, which keeps resolution far below one sample even after days of running (about 10⁻¹¹ s after 24 hours).
- Sample rate and block size are fixed for the engine's lifetime; changing either means a restart.
- The engine reports (sample time, host time) pairs; each client maps between them with a small DLL/Kalman filter, so client and engine clocks cannot drift apart.
- The engine reports output latency, and every scheduled time, in seconds or beats, means "when it reaches the speakers": the engine renders an event early by the device's output latency (plus the node's own latency and that of everything after it on the way to the outputs, via pre-roll; see Delay compensation between nodes), so its first sample leaves the speakers at the beat. MIDI output is compensated the same way with a per-device latency offset, so external gear also sounds on the beat. Live input cannot be pre-rolled and arrives late by the input latency, which is reported. The offset is a whole number of samples, so sample accuracy is unaffected. Raw sample-frame timestamps, (samples n) as an absolute time, address the engine's render position directly as an escape hatch; in offline rendering output latency is zero, so all three agree.

**Scheduling ahead**

- Each client sets its own latency (e.g. 100 ms). Its scheduler wakes at target − latency and sends the event timestamped for the target.
- The engine reports the minimum safe latency (block + device buffer + queue hop + latency budget), and the Lisp scheduler raises its own latency to match automatically.
- At HELLO the engine reports its device latency D and its callback period, in frames. An event sent after its onset minus D minus one period is late. `server-device-latency`, `server-callback-period` and `server-required-lead` (D plus one period, in frames) return them. The null driver reports 0 for both unless the server is booted with `:report-latency` and `:report-period`. These change only what is reported, for tests. If the device doesn't report its period, the block size is reported as the period, which may understate the lead; the engine warns at boot when this happens.
- Late events play immediately and send a structured "late by N ms" notification. Every notification reaches the client's notification hook. The default hook prints the first at once, then at most one summary line per second (how many, and the worst lateness). `(engine-status)` gives the exact total.
- Events at the same timestamp keep send order; across clients, a stable tie-break.

**Time values.** A bare number means seconds (session default, changeable). Other units are explicit:

```lisp
(play 'pad :dur 0.8)                       ; seconds
(play 'pad :dur (beats 2))                 ; beats on the default clock
(play 'pad :dur (beats 3/2 :clock :drums))
(play 'pad :dur (bars 1))                  ; uses the default clock's quantum
(play 'pad :dur (bars 1 :clock :seven))   ; another clock's quantum (polymeter)
(play 'pad :dur (samples 4800))
(at (beats 16) (play 'pad))                ; 16 beats on the default clock (absolute)

;; at = an absolute position, in = relative to now, next = the next boundary
(at (bar 5) (play 'pad))                   ; downbeat of bar 5 (follows the meter map)
(at (bar 5 :beat 3/2 :clock :seven) (play 'pad)) ; inside a bar, on another clock
(at 12.5 (play 'pad))                      ; 12.5 s on the session timeline
(in 0.25 (play 'pad))                      ; a quarter second from now
(in (bars 2) (play 'pad))                  ; two bars from now
(at (next (bars 1)) (play 'pad))           ; the next downbeat
(at (next (beats 1/4)) (play 'pad))        ; the next 16th
```

**Clocks** are engine objects, not ugens, so synths, Lisp, Link and quantised swaps all share one beat. A clock has a tempo, a position in beats, a quantum (bar length in beats), a meter, and a source:

| Source | Meaning |
| --- | --- |
| `internal` | Tempo map set by clients |
| `derived` | Follows a parent clock: `(make-clock :drums :from :main :ratio 3/2 :offset 1/4)` |
| `link` | Ableton Link session (plugin) |
| `midi-clock` | Incoming MIDI clock |
| `host` | DAW transport, when the engine runs as a plugin |

Clock sources implement a small C-ABI clock-source interface, so Link, MIDI clock and a DAW transport are interchangeable plugins.

**Client time sync.** Each client keeps a clock mirror so it can schedule without round trips.

- **Shared-memory clients** (Lisp, anything using the C client library): every block the engine publishes a timing record (sample time, the monotonic host time at which that block reaches the speakers, each clock's current tempo segment and position in beats, and a tempo-map version) behind a seqlock, so reading never blocks. The client library smooths it with a DLL filter and answers "what sample, second or beat is it at host time t?" locally. Tempo-map changes also arrive as notifications, so the mirror holds the same map as the engine.
- **A Lisp scheduling thread** converts each target (beat or second) to speaker time through the mirror, wakes at that time minus its latency on the monotonic clock, and sends the event timestamped. It never drifts, because the mapping is re-anchored every block.
- **OSC clients** get the same record as a periodic `/clock` bundle (rate configurable, e.g. 20 Hz, plus on every tempo change) with NTP timestamps, and can request a one-shot `/time`. The same filter applies.

**Converting between beats, seconds and samples**

```lisp
(now)                              ; seconds on the session timeline
(now :beats :clock :drums)         ; or :samples, :bars
(beats->seconds 16 :clock :main)   ; when 16 beats reaches the speakers
(seconds->beats 42.0)
(elapsed node :seconds)            ; time since a node started (or :samples, :beats, :bars)
```

Conversions of future times use the current tempo map and return its version; a later tempo change sends a notification so you can recompute.

**Time inside synths:** `(sample-time)`, `(session-seconds)`, `(node-elapsed :bars :clock :main)`, `(clock-beats :main)`, `(beat-phase :main 4)`, `(tempo :main)` and `(beats->samples 1/4 :clock :main)` are ordinary values in the language. Elapsed time (in synths and in Lisp) is available as seconds, samples (int64 plus fraction, so sub-sample starts are exact), beats or bars on any clock. Beats and bars are measured as a difference of positions on the clock, so they follow tempo and meter changes rather than assuming a fixed tempo; bar positions, from (bar-position :main), are fractional (bar 1 starts at 1.0, so 2.5 is halfway through bar 2). Buffers with a length in beats can play tempo-synced, `(play-buf b :sync :main)`, by rate (repitching) or through the time-stretcher (keeping pitch).

`(sample-time)` is the engine's sample counter, an `i64`; `(session-seconds)` is the same time in seconds. `(node-elapsed)`, or `(node-elapsed :seconds)`, is the time since the node's start, and `(node-elapsed :samples)` the same in samples. Both count from the exact, sub-sample start: a node started at sample 1000.25 reads 0.75 samples at sample 1001. At its first sample, which can lie just before the exact start, it reads 0.

**Spec note:** beats and bars come with the clocks in plan 5; until then those units are a compile error.

**External sync** (VJ software, other machines): Ableton Link where the other side supports it; MIDI clock output (24 ppqn) generated sample-accurately from any clock and latency-compensated per device; and optional OSC beat messages (`/beat`, `/bar`, at a chosen subdivision) sent ahead and timestamped with the NTP time at which the beat reaches the speakers.

**Tempo maps**

- `(set-tempo-map :main points :from T)` atomically replaces the map from T onward, all points at once, applied at a block boundary.
- Segments are `:step`, `:linear` or `:exponential`; all have closed-form integrals, so beat ↔ sample conversion is exact both ways. Other curves are sent as many linear segments.
- If T has already passed when the map arrives, the whole map starts from its first point at the current position in beats, shifted later by how late it was, and a late notification is sent; no part of the curve is skipped. Maps whose points are pinned to absolute positions in beats (:anchor :absolute) keep those positions instead and skip the part already passed. Either way tempo may jump, beats never do.
- Synths cannot change tempo. Only clients and clock sources can.

**Beat-scheduled events stay in beats** inside the engine and are converted to a sample offset only in the block where they fall, so tempo changes, ramps and Link adjustments after scheduling are always honoured. Note durations given in beats follow tempo changes too: (play 'pad :dur (beats 2)) schedules the node's release event at start beat + 2 on its clock, held in beats like any other beat event, so the release lands on the right beat whatever the tempo does in between (if the transport stops or jumps, the remaining time switches to seconds; see Transport). (note-duration) is an init-time estimate in seconds at the tempo when the note starts; envelopes that must stretch with later tempo changes use :fit :beats, which drives them from the clock's position in beats instead.

**Where future events wait.** The control thread keeps every event further ahead than a short horizon (default 4 blocks before it must be rendered, counting pre-roll; adjustable) in its own time-ordered queue and forwards it to the RT thread as it comes within the horizon; beat events keep their positions in beats when forwarded. The RT thread's queue therefore holds only a few blocks of events, however far ahead clients schedule and however large a score is.

**Quantum and meter.** Quantum is bar length in beats (Link's notion, used for phase alignment). Meter adds the denominator and grouping (6/8 vs 3/4) for `bar-trig`, accents and subdivision defaults. Meter changes go in a meter map that takes effect at bar boundaries. Each clock has its own quantum and meter, so polymeter is two clocks at the same tempo with different bar lengths, e.g. (make-clock :seven :from :main :ratio 1 :quantum 7) beside a 4-beat :main. Every form that takes bars, beats or :quant (bars, beats, bar-trig, beat-trig, quantised swaps and starts) accepts :clock.

**Changing quantum and meter** works like tempo, and can be sent in the same atomic call:

```lisp
(set-meter :main '(7 8))                          ; from the next bar (default)
(set-meter :main '(5 4) :at (bar 17))             ; from a given bar
(set-quantum :drums 3 :at (next (bars 1)))        ; quantum only
(set-meter-map :main '((:bar 1 (4 4)) (:bar 9 (7 8)) (:bar 13 (4 4))))
(set-clock-map :main :tempo tempo-points :meter meter-points :from (bar 9))
```

Changes to bar length (quantum or meter) always take effect on a bar boundary, so a bar is never split; one requested mid-bar waits for the next downbeat (with a notification if it was scheduled for earlier). Bar numbers after the change follow the new meter. With Link, quantum is local to each peer by design, so changing it changes only how this engine phase-aligns with the session, not the other peers.

**Quantised actions.** Synthdef swaps, proxy crossfades, node starts and moves accept `:quant :bar`, `:quant (beats 4)`, :quant (bars 2), :quant (beats 1/4 :clock :drums), :quant 0.5 (a half-second grid on the session timeline; a bare number means seconds here as everywhere), and :offset (beats 1/2) to land a fixed amount after the grid point (SuperCollider's quant phase).

### Transport: stop, play and locate

Transport is deliberately simple. A live engine rarely needs it, so it covers stopping, playing and jumping to a position, costs one flag per clock when unused, and changes nothing that isn't driven by beats.

- **Per clock.** Each independent clock has its own transport: `(stop :main)`, `(play :main)`, `(locate :main (bars 32))`, which can be scheduled and quantised like other clock changes. Derived clocks follow their parent, so a polymeter clock stops with `:main`.
- **Numbering.** Bars are numbered from 1, as in notation and DAWs, and so is `beat`, the beat within a bar. Positions on a clock are counted in `beats` from 0, so bar 1 starts at 0 beats.
- **Stop.** Beats and bars stop advancing. Beat-scheduled events wait and fire when play resumes and reaches them. Anything driven by beats (`beat-phase`, `bar-trig`, demand streams paced by beats) holds still. Everything timed in seconds or samples carries on: sounds keep playing, and stopping them is up to the user, through `transport-playing`. Nodes already sounding keep their shape: their `:fit :beats` envelopes, like their releases (below), continue in seconds at the tempo when the transport stopped, so no note freezes halfway through its envelope.
- **Locate.** The position jumps to the target, and tempo, quantum and meter are taken from the maps at that position, so scheduled tempo and meter changes are respected. The control thread re-sorts the beat events it holds and flushes the RT thread's few blocks of events; nothing else changes.
- **Skipped events.** On a forward jump, events between the old and new positions follow the `:skipped` option of `locate`:
  - `:chase` (default): for parameter sets, tempo, quantum and other state changes, only the latest value for each target is applied; notes, node starts and spawns are dropped.
  - `:fire`: everything plays at once, as late events.
  - `:drop`: everything is dropped.
- **Backward jumps.** Events that already fired are gone, since the engine holds no score; events scheduled for later positions wait until they are reached again. Event buffers played with `play-events` relocate naturally, because they are positioned in beats. Lisp-side patterns get the locate notification and reschedule themselves.
- **Note releases follow the node, not the timeline.** A release scheduled by `:dur` in beats or bars belongs to its node: on stop or locate, the time remaining is converted to seconds at the current tempo, so notes end as they would have instead of hanging.
- **In synths.** `(transport-playing :main)` is 1 while playing and 0 when stopped; `(transport-locate :main)` triggers on every locate. Demand streams paced by beats follow the beats; `:on-locate :reset` or `:keep` (default) chooses what they do on a jump, and stopping one when the transport stops is a matter of wiring `transport-playing` to it.
- **In Lisp.** Notifications for stop, play and locate; `(transport :main)` returns the state and position.
- **External sync.** MIDI clock output sends Stop, Continue and Song Position Pointer, so external gear follows. Link's start/stop sync, when enabled, maps to stop and play. A host transport (the engine as a plugin) drives the same operations. A clock that follows an external source takes its transport from the source where it has one (MIDI clock Start, Stop and Song Position Pointer; a host's transport); Link has no locate, so locate on a Link clock is refused with an error.

## Sequencing

Sequencing works on two levels, following the sclang model: generative patterns in Lisp, and hardware-style step sequencers inside the engine. Lisp patterns can drive the engine directly or fill a step sequencer ahead, so generative logic stays in Lisp while timing stays in the engine.

### Step sequencers in the engine

Like hardware sequencers (Elektron, Push, Eurorack step sequencers), a step sequencer is pattern data stepped by a clock. It runs inside the engine, so its timing never depends on Lisp.

- **A node, not a special object.** The built-in `step-seq` synthdef reads pattern data from a sequence buffer and sends events to an event bus or spawns synths directly. Several can run at once. It runs on any clock and follows the transport (stop, play, locate with `:chase`). It is written with the same parts available to users (buffers, event output, beat triggers, spawn), so users can write their own sequencers in the DSL.
- **Pattern data.** A sequence buffer holds tracks of steps. Each step has a trigger, note, velocity, length, a micro-timing offset from the grid, and parameter locks: per-step values for any parameter of the target, applied sample-accurately with the note.
- **Per track:** length and step resolution (polymeter, such as 16 steps against 12), swing (in the unit defined under "Swing"; the subdivision is two steps by default, so every second step is the offbeat, as on drum machines, or `:swing-every` beats when given; a step's length is warped with it), mute and solo, and a target (an event bus, or a synthdef and group).
- **Conditional triggers:** probability, and every n-th loop (Elektron's 1:4 style).
- **Editing.** `(set-step ...)` changes one step while the pattern plays. Larger edits are written into a new pattern and swapped in at the next step or pattern boundary. Pattern switches are quantised to the end of the current pattern.
- **Song mode is driven from Lisp.** A list of patterns in order is just a sequence of quantised pattern switches, which Lisp can send well ahead with no timing risk.
- **Later:** ratchets, fills and fill conditions, slides and glides, accents, and live recording from MIDI into steps (quantised or not).

```lisp
(defseq drums (:clock :main :resolution 1/16)
  (:track kick :target 'kick :length 16 :steps "x...x...x...x...")
  (:track hat  :target 'hat  :length 12 :swing 0.12  ; a drum machine's 56%
               :steps "..x...x...x."))

(set-step 'drums :track 'hat :step 3 :prob 0.5 :lock '(:decay 0.05))
(play-seq 'drums :quant :bar)
(switch-pattern 'drums 'fill)            ; at the end of the current pattern
```

### Patterns in Lisp

Patterns are a separate Common Lisp library (`nami-patterns`, with the `nami-syntax` reader and the `nami-play` player) that drives the engine as a client. Its design is in `docs/superpowers/specs/2026-12-05-patterns-design.md`, including the engine changes it needs, and its syntax in `docs/superpowers/specs/2026-12-11-nami-syntax-design.md`.

## Nodes: ABI, lifecycle, voices and spawning

Synthdefs are C-ABI shared libraries that never allocate; the engine owns every node's lifecycle, including its gate.

**Synthdef ABI**

```odin
SYNTH_ABI_VERSION :: 6

Synth_Desc :: struct {
    struct_size:   u32,                 // size_of(Synth_Desc) when built; fields are only ever appended
    abi_version:   u32,
    name:          cstring,
    hash:          [32]u8,              // content hash from the Lisp compiler
    cpu_features:  u64,                 // CPU features the code needs (AVX2, NEON...); checked before loading
    state_size:    proc "c" (sample_rate: f64) -> int,  // bytes per instance at this rate
    state_align: int,  // fixed at build time (power of two, e.g. 64); independent of rate
    num_params:    int, params: [^]Param_Desc,   // typed: kind, range and default (see Param_Desc)
    num_in, num_out: int,                        // number of audio input/output channels (each channel its own buffer)
    num_in_ports, num_out_ports: int,
    in_ports, out_ports: [^]Port_Desc,           // how those channels map onto buses
    latency:       int,                          // samples, computed by the compiler
    shared_size: proc "c" (sample_rate: f64) -> int,                 // read-only data built once per synthdef
    load:    proc "c" (shared: rawptr, env: ^Load_Env),                // once per synthdef: tables, initial state image; reports a failed stability check in env
    prepare: proc "c" (state: rawptr, shared: rawptr),                 // per instance, ignores arguments (usually copies the image)
    start:   proc "c" (state: rawptr, shared: rawptr, args: ^Start_Args), // per instance, uses arguments; bounded
    process: proc "c" (state: rawptr, shared: rawptr, ctx: ^Process_Ctx),
    reset:   proc "c" (state: rawptr, shared: rawptr),                 // for pooled reuse: restores the initial state image
    image_size:    int,                          // bytes of the initial state image: the state without its delay lines
}

Port_Desc :: struct {     // a run of consecutive channels read from or written to one bus
    channels:  int,
    bus_param: int,         // index of the bus parameter that picks the bus, or -1 for a fixed bus
    bus:       int,         // the fixed bus (or the parameter's default)
    mode:      u8,          // outputs: 0 = sum (out), 1 = replace (replace-out); inputs: 0 = normal, 1 = in-feedback
}

PARAM_F64 :: 0; PARAM_INT :: 1; PARAM_BOOL :: 2; PARAM_ENUM :: 3; PARAM_ARRAY :: 4   // Param_Desc.kind

Param_Desc :: struct {    // one per parameter, in index order. No struct_size: the array's stride
                          // is fixed by SYNTH_ABI_VERSION, so changing it bumps the version, and a
                          // library built for another version is refused (and rebuilt by hash)
    name:          cstring,
    default_value: f64,
    min, max:      f64,   // the range; -inf and +inf for a parameter without one
    kind:          u32,   // PARAM_*. Every value travels as f64: an INT or ENUM parameter becomes an
                          // i64 inside the synth by the float-to-integer conversion (see Numeric
                          // types), an ENUM value is its member's index, a BOOL is 1 or 0
    max_length:    int,   // PARAM_ARRAY: the most elements it holds; 0 for the other kinds
}

Process_Ctx :: struct {
    struct_size: u32,  // grows append-only; older synthdefs read only the fields they know
    frames:      int,  // frames to process in this call, from start; the block size except in a node's first or last block
    start:       int,  // first frame to process; > 0 only in a node's first block
    start_frac:  f64,  // sub-sample part of the start time (first block only)
    sample_time: i64,  // engine sample counter at frame 0 of this block (since engine start)
    inputs:  [^][^]f64, outputs: [^][^]f64,      // planar, 64-byte aligned
    events:  [^]u8, num_events: int,             // sorted by offset; packed back to back, each starting with an Event_Header whose size gives the next
    buffers: ^Buffer_Table,                       // refcounted handles
    services: ^Engine_Services,                    // engine functions: spawn, release, tap, log, values, jobs
    flags:   u32,                                  // state at block start: gate open, releasing, first block, offline render
                                                   // (gate changes and parameter changes arrive as events)
}

Start_Args :: struct {    // the start arguments: count parameters, parameter i being index indices[i] with counts[i] values
    struct_size: u32,
    count:       int,
    indices:     [^]u16,
    values:      [^]f64,  // back to back: parameter i's values start at the sum of the counts before it
    counts:      [^]u16,  // appended for array parameters (plan 3b): read only when struct_size covers it, else every count is 1
    seed:        u64,     // appended in version 5: the node's random seed (see Random numbers); read only when struct_size covers it, else 0
}

Event_Header :: struct {          // 24 bytes; a typed payload follows
    size:    u16,   // whole event in bytes, so readers can skip types they don't know
    type:    u16,   // registry: note, param, gate, retrigger, midi (UMP), osc, value, spawn reply...
                    // types >= 0x8000 are for extensions and user-defined ugens
    flags:   u16,
    port:    u16,   // channel, parameter slot or port, depending on type
    offset:  i32,   // frame within this block
    frac:    f32,   // sub-sample part, in [0, 1): rounded once from the exact f64 position when
                    // the event is made; a value that would round to 1.0 carries into offset.
                    // Times are never accumulated from this field, so rounding can't build up.
    node_id: u64,   // target or source node, 0 if none
}

EVENT_PARAM :: 1                  // header.port is the parameter index
Param_Event :: struct {           // 32 bytes, then count f64 values: header.size = 32 + 8 × count
    using header: Event_Header,
    count: u32,                   // 1 for a scalar parameter; 0 to max_length for an array, all its elements at once
    _:     u32,
}
MAX_ARRAY_LENGTH :: 1024          // the largest max_length

Engine_Services :: struct {
    struct_size:   u32,   // append-only: new functions go at the end, nothing is reordered or removed
    version:       u32,
    get_extension: proc "c" (id: cstring) -> rawptr,  // capability query; nil if absent
    // spawn, release, tap, log, publish_value, submit_job, ... (function pointers)
}

@(export) synth_descriptors :: proc "c" (count: ^int) -> [^]^Synth_Desc
```

- Built with `-default-to-nil-allocator -no-crt -no-thread-local` and linked with -z now. The engine opens libraries with RTLD\_NOW on the control thread, so every symbol is resolved there and the RT thread never enters the dynamic loader or waits on its lock; it then touches every code page, so a new synthdef's first block doesn't page-fault; exported procs are `"c"`/contextless and never touch Odin's `context`.

  **Versioning.** Synth_Desc, Process_Ctx, Load_Env, Start_Args and Engine_Services start with their size and are only appended to. Arrays of Param_Desc and Port_Desc have no size: their layout is fixed by SYNTH_ABI_VERSION, so the loader refuses a library built for any other version, and the client rebuilds it by hash. Newer optional features are found through `get_extension`. The engine refuses a library built for another ABI version or needing CPU features the machine lacks, with an error naming the synthdef, instead of crashing. Appending `counts` to Start_Args needed no new SYNTH_ABI_VERSION: Start_Args starts with its size, so a synthdef reads `counts` only when `struct_size` covers it and otherwise takes one value per parameter, and the engine always passes the whole struct. Version 4 changed EVENT_PARAM's payload to `count, pad, values` (a parameter event's value used to follow the header directly), so a library built for version 3 is refused and rebuilt. Version 5 appended `seed` to Start_Args; the version changed so that a library built before it, whose random ugens would ignore the seed, is refused and rebuilt. Version 6 appended `image_size` to Synth_Desc and the failed stability check to Load_Env. Events have a fixed header and a type registry, so new event kinds don't change the struct and readers skip types they don't know; the MIDI payload is a MIDI 2.0 UMP packet. The client protocol is versioned the same way: client and engine exchange protocol versions and capability lists when connecting, so older clients keep working.

  **Spec note:** native ugens and Faust libraries cannot be rebuilt by hash, so whether they load across ABI versions is decided in plan 8b.
- Synthdefs reach the outside world only through `Engine_Services`, and hold no global state. A synth never addresses buses itself: it reads its inputs and writes its outputs, and the engine copies them from and sums them into buses as its ports declare. This is what lets the engine know the bus graph (for ordering checks and delay compensation). This keeps plugin export possible.
- The engine itself holds no global state, so several engines can live in one process (needed for the engine-as-plugin).

**Starting and ending mid-block.** A node scheduled inside a block runs its first call with `start` set to its offset; frames before it are zero. Generated loops run over \[start, start + frames) with a short scalar prologue up to SIMD alignment, then the fixed-bound fast path, so only that one block pays anything extra. Block-granular parts align to the node's own start, not the engine's block grid: spectral hops, undersample steps and `:block` feedback count from the start sample. `start_frac` lets oscillators and grain onsets offset their initial phase for sub-sample accuracy. A node that finishes mid-block (end of envelope, `free`, the end of a stolen voice's fade) has a shorter `frames` in its last call and outputs nothing after it. Events in the list are always within \[start, start + frames).

**Synthdef identity.** A synthdef has a name and versions. The name (`'big-saw`) is what users refer to and always means the current version. Each version is identified by its content hash: a 256-bit hash of everything that determines its compiled code (the graph IR, which of its state is a vector inside one channel, the versions of every ugen it inlines, Lisp compiler and Odin compiler versions, ABI version, build flags, the target CPU features and the engine block size, which is compiled in so loops have fixed bounds and block-sized buffers have fixed sizes; not the sample rate, which is applied in the load phase). Unique in practice, the hash is the library cache key, lets identical definitions under different names share one library, records which version each running node uses (so old versions stay addressable while nodes still use them), and makes crash recovery and offline renders reproducible. Errors and `(engine-status)` show name plus a short hash, e.g. `big-saw@3fa9c2`.

**Lifecycle.** Every node is `running ⇄ releasing → done`.

- Each node has a built-in lifecycle gate: 1 while running, 0 from the sample a **release** event arrives. A **retrigger** event reopens it and returns the node to running (used by same-note retrigger).
- Envelopes such as `adsr` read the lifecycle gate unless given another: `(adsr ... :gate my-trig)` drives an envelope from something else and does not affect the lifecycle. `(gate)` exposes the raw value.
- A node is done when every lifecycle-bound envelope has finished. No `doneAction`.
- `(release n)` ends a note; `(free n)` stops immediately, optionally `(free n :fade 0.01)`.
- The client remembers each node's synthdef, so that `set-param` can check parameter names before anything is sent. The rules use scheduled times, not the time a command is sent. A node's free time is the time its `free` is scheduled for (the earliest, if it was freed more than once); a `free` with no time is scheduled for now. A `set-param` scheduled at or after the node's free time is refused with `unknown-node` before anything is sent, and so is any `set-param` sent once that free time has passed. A `free` scheduled at or after the node's free time, or sent once that time has passed, does nothing and returns nil: its goal is already met. `set-param` or `free` on a node `play` never started is refused with `unknown-node`. The client drops a node's entry once its free time has passed, so the table holds only nodes that are running and not yet past their free time. A node that ends on its own (its envelopes finish, or `:dur` releases it) stays in the table until the engine reports node ends (plan 3c).
- `:dur` at start makes the engine release the node itself, sample-accurately. It takes any time value: seconds (a bare number), (beats 2), (bars 1) or (samples n); beats and bars follow tempo changes during the note. `(note-duration)` is available as an init-time value, and `(env '(0 1 0) '(1/2 1/2) :fit :duration)` stretches an envelope to it, as fixed at note start; :fit :beats instead follows the clock's position in beats, so the envelope stretches with tempo changes during the note (see Time, scheduling and clocks).
- MIDI: note-on spawns, note-off releases (delayed while the sustain pedal is down); `(release-velocity)` is available.
- Percussive envelopes end on their own; an early release either does nothing or shortens the tail (per synthdef).
- `(node-state n)` returns `:running`, `:releasing` or `:done`.

**Release of a node with no lifecycle-bound envelope** (per synthdef; default from the server profile):

| Option | Behaviour |
| --- | --- |
| `:fade` (default) | Fade over `:release-fade` (default 20 ms), then done |
| `:ignore` | SuperCollider's behaviour: release does nothing; only `free` stops it |
| `:free` | Hard stop on release |

**Silence detection**

```lisp
(defsynth verb (...) ... :done '(:silent :threshold -80 :hold 0.1 :arm :after-release))
```

- Defaults match SuperCollider's `DetectSilence`: −80 dBFS held for 0.1 s. The example spells the defaults out; every option can be overridden per synthdef, per node when it starts ((play 'verb :done '(:silent :threshold -60))), and the defaults themselves are engine options.
- Measures what this synth writes, across all its bus writes and channels; silent only when the loudest stays below threshold. Narrow it with `:watch (:bus 0)` or `:watch (:channels 0 1)`.
- Arming: `:after-release` (default) ends only once released and silent; `:after-sound` waits for the first sound, then watches (DetectSilence behaviour).
- `(done-when-silent sig)` watches any internal signal. A synthdef with no bus writes using `:done :silent` is a compile error that names this fix.
- DC counts as sound; `:ignore-dc t` adds a DC blocker inside the detector only.

**Voice management** (per synthdef or per group; policies combine as an ordered list, e.g. `(:released :quietest :protect-lowest)`):

| Policy | Behaviour |
| --- | --- |
| Oldest / newest | Steal by age |
| Quietest | Steal the voice with the lowest current output level |
| Released first | Prefer voices already releasing |
| Same-note retrigger | A repeated note reuses its voice (retrigger event) |
| Protect lowest / highest | Never steal the bass or top note |
| Priority | Lowest priority stolen first. Set at start with :priority n (default from the synthdef's :priority, else 0), changed while playing with (set-priority node n), or assigned per MIDI device or channel; ties fall through to the next policy in the list |
| Refuse | Reject the new voice and notify |
| Choke groups | Starting one voice kills the others in its group, across synthdefs: (defsynth open-hat ... :choke :hats) and (defsynth closed-hat ... :choke :hats), or per node with (play 'open-hat :choke :hats). Asymmetric choking, where closed cuts open but not the other way round, uses :chokes '(:open-hats) on the closer. Group names are engine-wide, or scoped to a group node with :choke-scope |
| Mono modes | Last-, low- or high-note priority with a note stack; legato or retrigger; glide on legato |
| Stacks (unison, harmonics, chords) | One note → a stack of N instances: (play 'lead :stack '(:count 7 :freq (detune 0.12) :pan (spread 0.8))). The count is chosen per note (4 or 12, up to the polyphony limit), and any parameter can vary across the stack: built-in spreads (detune in cents or semitones, ratios such as (ratios 1 2 3 4) for harmonics, (intervals 0 4 7) for chords, linear or exponential ranges, seeded random ranges) or an explicit list of values. Each instance can also read (stack-index) and (stack-count). The stack is one voice for set, release, polyphony limits and stealing. Spreads are evaluated engine-side, so MIDI-triggered stacks need no Lisp round trip. Works for any synthdef and for plugins; a synth that builds its own unison inside itself through expansion and SIMD lanes is cheaper |

Stolen voices fade out over a configurable few milliseconds rather than cutting. Sustain (CC64) and sostenuto (CC66) and MPE per-note routing live in the engine's MIDI voice layer.

**Server-side spawning.** Synths can start other synths.

- A spawn at offset *o* in block *n* starts at offset *o* in block *n+1*: exactly one block of latency.
- Arguments can be computed at spawn time; placement is before or after the parent, or into a named group.
- The parent receives the child's ID as an event value, so it can release or set it later.
- Children are owned (freed with the parent, the default) or independent.
- Spawns count against polyphony limits and take memory from the real-time allocator, or from a preinitialised pool for synthdefs that need one (see Spawn memory and instance pools).

**Node IDs** are 64-bit: client ID (16 bits) + counter (48 bits). Clients allocate locally with no round trip and no collisions; engine-side spawns use client ID 0.

**Pause and run** apply to nodes and groups, to save CPU without freeing.

**Initialisation in three phases.** Init is split so that most work happens once per synthdef, and a server-side spawn needs only light, bounded work on the audio thread:

- **Load** (once per synthdef, control thread, when the synthdef is loaded): everything that depends only on the sample rate and block size, not on arguments or the instance, such as lookup tables, generated wavetables, filter coefficients for fixed settings and window functions. It is computed once and shared read-only by every instance. Load also builds a ready-made initial state image. The compiler hoists all argument-independent init code here automatically. Load-phase data lives in memory for the session and is rebuilt at the next boot, which normally takes milliseconds; a synthdef whose load work is expensive can opt into an on-disk cache keyed by content hash, sample rate and block size (:cache-load t).
- **Prepare** (per instance, independent of arguments) runs on the control thread: for a node created from Lisp, as soon as its command arrives (ahead of its start time); for pooled synthdefs, when the pool is filled at load and whenever it is refilled in the background. Synthdefs whose prepare work the compiler judges light are not pooled; for their server-side spawns, prepare runs on the audio thread together with start. Prepare covers: allocating the instance and copying in the initial state image (usually all there is, and cheap), plus any per-instance work that ignores arguments, such as instantiating a plugin.
- **Start** (light, depends on arguments) runs on the RT thread at spawn and must be bounded.
- **Reuse** of a pooled instance: `reset` restores its state from the initial state image in Shared. Per-instance resources created by prepare (for example an instantiated plugin) are kept, not recreated, and prepare is not run again; how a hosted plugin's own internal state is reset is left to plugin hosting. `start` then runs again with the new instance's arguments before `process`.
- The compiler classifies init-time code by whether it depends on parameters, and warns when start-phase work is heavy. Nodes created from Lisp do prepare and start on the control thread.

**Spawn memory and instance pools.** Server-side spawns allocate instance memory from an O(1) TLSF allocator over arenas. The control thread keeps free headroom above a watermark by adding arenas (no restart needed, unlike SuperCollider's fixed `-m` pool) and reports growth. The spawn's start-phase init runs on the audio thread. Synthdefs whose prepare work is heavy (flagged by the compiler) and synthdefs containing plugins use preinitialised pools instead, `:pool '(:size 8 :spare 2 :max 32)`: created at load, refilled in the background below `:spare`, capped at `:max`, trimmed back to `:size` after idling; returned instances are reset and restored to their starting state in the background before reuse. When arena headroom or a pool runs out, Lisp-started nodes wait (with a late notification if scheduled), and RT-started spawns follow the synthdef's policy: `:refuse` (default), `:steal` or `:defer`. `(engine-status)` reports arena use, pool size, free count, memory and how often each ran dry; `(prepare 'def)` returns a ready node to start later. Whether pools are ever worth using for light synthdefs too is to be measured (see Build order).

**Stability checks.** `(load-check test "message ~A" args...)` in a `defsynth` or `defugen` body is evaluated once, when the synthdef is loaded at the engine's sample rate. The test and arguments may use only numbers, `(sample-rate)` and values computed from them. If the test is 0 or NaN the load is refused: the client signals `stability-check-failed`, with the synthdef, the message and the sample rate, and the version loaded before keeps playing. The message takes `~A` and `~~` only, and at most 8 arguments. Several checks run in order, and the first to fail is reported.

## Groups and the node tree

Groups work as in SuperCollider: an ordered tree of groups and synths, executed depth-first, which defines processing order; nodes can be placed and moved at runtime without restarting.

**The tree.** A root group holds a default group, where nodes go unless placed elsewhere. Groups contain synths and other groups in order. Groups are sequential by default; `:parallel t` makes one a parallel group (see Parallel groups).

**Placing nodes** (SuperCollider's add actions):

```lisp
(play 'pad :target *fx* :at :head)        ; also :tail
(play 'pad :target *verb* :at :before)    ; also :after
(play 'pad :target *old* :at :replace)    ; takes its place; the old node is freed
(make-group :name :drums :target *root* :at :head :parallel t)
```

**Moving nodes at runtime**

```lisp
(move node :before *verb*)               ; also :after
(move node :head *fx-group*)             ; also :tail
(move node :tail *drums* :at (next (bars 1)))
```

A moved node keeps its state and keeps sounding; only its position in the processing order changes. Order is evaluated per block, so a move takes effect at the start of the block containing its timestamp. Moves can be scheduled and quantised like any command. The execution plan (and a parallel group's task list) is rebuilt only for the groups affected. A move that would break a rule, such as a `replace-out` synth into a parallel group, is refused with a clear error and the node stays where it was.

**Acting on a group** applies to everything inside it:

- `(set group :amp 0.5)` sets the parameter on every node that has it (deep), like SuperCollider's n\_set on a group.
- `(release group)`, `(free group)`, `(free-children group)`, `(pause group)`, `(run group)`.
- `(node-tree)` returns the whole tree with node names, synthdef versions and states; `(node-tree group)` returns one branch.

**Group properties** are inherited by everything inside unless overridden: default clock, tuning, voice limits and stealing policy, choke-group scope, delay-compensation settings (:pdc, :latency-budget, :align), and name. Freeing a group frees everything in it; releasing it releases everything, and the group ends when its last child is done.

### Delay compensation between nodes

Nodes with latency (oversampling, `stft` sections, look-ahead, linear-phase filters, time-stretching, plugins) delay everything that passes through them. The engine compensates so that parallel paths stay aligned and a scheduled time still means "when it reaches the speakers", after any effects the sound passes through.

- **The bus graph.** Signals travel through buses, not the tree, so compensation is worked out on the bus graph: which nodes write and read which buses. The control thread builds it from typed bus parameters and updates it as nodes start, stop, move or are rebound. A node whose bus number changes at runtime (modulated or computed) can't be followed, so it is left out of compensation with a warning.
- **Pre-roll for sources.** A node started by an event is started early by its own latency plus the longest latency between it and the outputs, so it reaches the speakers on time at no cost and adds no latency. Adding a synth with an FFT in it therefore changes nothing else. This also makes staggering FFT hop phases free for such nodes.
- **Delays where paths meet.** Signals that can't be started early (live input, free-running nodes, sound already playing) are aligned where paths meet: each shorter writer to a bus gets a compensation delay. The control thread allocates the delay lines; the RT thread only switches them in. A node's sidechain and other secondary inputs are aligned with its main input the same way.
- **Feedback.** Feedback edges (`in-feedback`, `in-delayed`) are left out; loops are compensated up to their entry point, and the engine reports when latency inside a loop makes its delay longer than requested.
- **Event and spectral buses.** Events are shifted exactly. Spectral buses are aligned in whole frames, or on the audio side when that isn't exact.
- **Opting out per input.** `:align nil` on a bus or input skips alignment, for low-latency monitoring of live input or for analysis signals that should be as fast as possible. Hardware inputs default to `:align nil` in the live profile.

**Where padding goes, and live-played notes.** Padding is applied where a signal enters the graph, on the writes of the node that produces it, so effects downstream add only their own latency and a node that skips its padding sounds with just the latency of its actual path. Nodes started by live input (MIDI notes, untimed OSC, commands with no timestamp) can't be pre-rolled, because they arrive after the moment they should sound, so by default they skip padding and play as soon as possible; `:align t` aligns them with sequenced material instead, adding up to the budget's latency. Playing a keyboard through the engine therefore stays as responsive with the budget on as with it off.

**Latency budget.** By default the engine holds the total latency constant at a budget (`:latency-budget`, set in the server profile, 50 ms in `:live`, and overridable per output bus or group):

- Every path to the outputs is padded up to the budget, and scheduled events are pre-rolled against it.
- Adding, removing or swapping a node whose path stays within the budget changes nothing audible: no shift and no crossfade. This covers most FFT synths, limiters and EQs.
- A path that exceeds the budget raises it. Sound already playing crossfades to the new timing (a few ms, adjustable), the change can be quantised (`:quant :bar`), and a notification reports the new budget. The budget never shrinks by itself; `(reset-latency)` shrinks it to what is in use, crossfaded the same way.
- In the installation profile the budget is set at setup to cover everything, so it never changes.

**Switching the budget off.** `:latency-budget nil` gives the lowest total latency, for playing live through the engine, and accepts these costs instead:

- Total latency follows what is in use: adding a node with latency on a path to the outputs raises it, and removing one lowers it.
- Every change is a transition: sound already playing crossfades from the old timing to the new, briefly smearing sustained sounds and tails, and lowering latency can repeat a few ms inside the crossfade. Changes can be quantised as above.
- Events already handed to the RT thread when the change happens were pre-rolled against the old latency and may land early or late by the difference; later events are correct.
- The Lisp scheduler's lookahead follows each change.

`:pdc nil` turns compensation off entirely, per server, group or bus: nodes pre-roll only their own latency and parallel paths aren't aligned. This gives the lowest latency, with flams and comb filtering where paths of different latency meet.

**Lookahead.** Through the clock mirror the engine publishes the minimum lookahead: device output latency, plus the budget (or the current latency with the budget off), plus a safety margin. The Lisp scheduler raises its own latency to match automatically. An event that arrives too late to pre-roll fully plays late by the shortfall and sends a late notification.

**Reporting.** `(latency)` gives the current total; `(latency-report)` lists each path's latency, the compensation delays added and their memory. Recordings of a bus are raw by default, with the latency offset stored in the file's metadata (a BWF timestamp); `:aligned t` records them time-aligned. Offline renders extend the tail by the latency.

## Compiler pipeline and IR

Synthdefs compile in Lisp through three layers of intermediate representation to fused, SIMD Odin code; every optimisation is a transformation on the IR, and the Odin text is printed only at the end.

**Stages**

1. **Build the graph.** Forms become nodes, with multichannel expansion (cl-collider's model). Width (channel count) stays part of each value's type, with room beside it for a channel layout (see Spatial audio under Future work), rather than becoming unrelated copies.
2. **Infer types and domains.** Every value gets a domain (stream@k, frame, event) and a rate class: constant, init, block or sample. Users never declare rates; a parameter with no change event in a block is treated as constant for that block, so a static value costs a scalar.
3. **Range analysis.** Value ranges from parameter metadata and ugen properties give loop maxima and delay-line sizes.
4. **Form regions** by domain and granularity: block, per-sample (any `z1`/`fb`), feedback chunks of *d* samples, oversampled ×k, spectral frame.
5. **Insert conversions and compensation:** resamplers, STFT/ISTFT, latency-compensating delays (on by default, switchable off), copies only where a spectrum fans out.
6. **Check legality.** Illegal feedback cycles, missing `:max`, `:done :silent` with no bus writes and similar are compile errors with a clear explanation and fix.
7. **Lower to loop IR:** fuse each region into one loop, pack SIMD across time, across channels or across loop iterations, specialise on rate class.
8. **Emit Odin, build, cache.** Each synthdef becomes Odin source built into a shared library, at low OS priority (utility QoS on macOS, `nice` on Linux) with -thread-count:1 and kept off the cores used by the RT and worker threads, so compiling during a performance doesn't take CPU from the audio. Builds that arrive together (a ugen change recompiling its dependents, a new block size, restoring a project) go into one batched library, each synthdef registered under its own hash. Builds use one batch by default; a caller can ask for the batch to be split into as many batches as `:compile-jobs` allows, built in parallel. If a batched build fails, its synthdefs are rebuilt one by one, in parallel up to `:compile-jobs`, so only the failing ones are reported and the rest are kept; a ugen change still switches its dependents all or nothing. Independent builds run in parallel up to the profile's `:compile-jobs`. Libraries are cached by content hash, so re-evaluating an unchanged definition is instant. `play` remembers each synthdef version's content hash for each block size, so a play that needs no build does no file-system, hashing or ASDF work. The build environment (the Odin flags file, the Odin version and path, and the cache directory) is read when a synthdef is defined or built, when a server boots, and by `(refresh-build-environment)`; a change made in between takes effect at the next of those, and until then plays keep the version already loaded.

**Why fusion matters.** Without it each ugen is its own loop, writing to memory and reading back:

```odin
for i in 0..<n { saw_buf[i] = ... }
for i in 0..<n { lpf_buf[i] = a*saw_buf[i] + ... }
for i in 0..<n { out[i] = amp * lpf_buf[i] }
```

Fused, intermediates stay in registers and state is loaded and stored once per block:

```odin
ph := s.phase; z1 := s.z1
for i in 0..<n {
    ph += inc; x := 2*ph - 1
    z1 = a*x + b*z1
    out[i] = amp * z1
}
s.phase = ph; s.z1 = z1
```

**SIMD across channels.** An expanded stereo or quad chain is one width-N value, lowered to `#simd[2]f64` or `#simd[4]f64` (padded where needed). This vectorises per-sample feedback regions that cannot vectorise across time. Planar buffers are transposed at region entry and exit. Later: SIMD across instances of the same synthdef.

**Spec note:** a region with a delay line, a runtime loop or local feedback uses SIMD lanes only for a vector at least 32 wide inside one channel, as `saw` and `pulse` have. Many channels alone don't count: on arm64, SIMD was slower there in too many cases. The output is the same, bit for bit.

**Native ugens are fusion barriers.** The compiler sees only their declared interface, so their input and output go through memory. Fine for heavy work (convolution, FFT, resampling, wrapped C libraries); small DSP belongs in the language.

**Updating ugens and synthdefs while running**

- Compiling never blocks the engine or running synths, and nothing switches until a build is done. `defugen` and propagation run on the calling Lisp thread and return when the dependents are rebuilt.
- Changing ugen X recompiles every dependent synthdef (transitively) in one batch per block size in use and switches them atomically.
- All-or-nothing: if any dependent fails, nothing switches; the error names every broken call site and the old versions keep playing.
- Running normal synths keep their code. Proxies crossfade to the new version, carrying parameter values by name (new parameters get defaults, removed ones are dropped with a warning).
- New synths use the new version once it is ready. Swaps can be quantised (`:quant :bar`).
- If a LOAD fails (the server rejects it, it times out, or the server cannot be reached), the client records no loaded version for that synthdef on that server. The next `play` there sends the LOAD again and starts the node only if it succeeds. Otherwise `play` signals an error and starts no node: `synthdef-load-refused`, naming the server and the synthdef, when the server rejects the LOAD, or the timeout or connection error otherwise. A node started through `play` never starts on a version the client has not successfully loaded on that server, even though the server still holds the previous library. The raw protocol functions (`send-command`, `load-synthdef-entries`) bypass this check.
- Redefining a synthdef follows the same rules.
- Old libraries unload through deferred reclamation. The `:installation` profile turns automatic propagation off.

**Other compiler outputs:** Graphviz export of the graph IR; a serialisable s-expression graph format that other languages can emit to the compiler service.

## The language

One s-expression language serves both ugens and synthdefs: a synthdef is a ugen with a top-level contract (parameters and outputs), and a ugen is a reusable, inlined function.

**Ugens are a function library.** Defined once, parsed and type-checked into IR once (a compile cache), recorded by version in each synthdef that uses them, generic over width and domain, and carrying a declared signature that gives good call-site errors.

**Sample rate and block size.** Ugens are cached as IR, not machine code, so they never need recompiling for either. Compiled synthdefs do not depend on sample rate: rate-dependent values are computed in the load phase. They do depend on block size, which is compiled in for speed and is part of the hash, so the first boot at a new block size recompiles the synthdefs it uses (in one batched library: about 200 ms plus about 11 ms per synthdef on a 10-core Mac, 90 ms plus 12 ms in a Linux arm64 VM) and caches them alongside the others. A baked installation can ship libraries for every block size it may use.

**Float literals.** Lisp reads `440.1` as a single float by default (440.1000061), and a `defsynth` body has already been read by the time the macro sees it. So the compiler converts every single-float literal through its printed form, giving the double the user typed (`440.1` becomes 440.1, not 440.1000061), with a style warning suggesting `(setf *read-default-float-format* 'double-float)`. This includes a parameter's default or range bound in `defsynth` or `defparam-type`, whatever its size. The client API converts every number it sends to `double-float`. A single float that reaches it at run time converts through its printed form too, whatever its size, so every single float means the number it prints as; there is no warning at run time.

**Debug builds.** `:debug t` on a synthdef, or a global setting, compiles bounds checks on buffer, delay and array indexing and NaN checks after each region; a failed check mutes the node and reports the synthdef, region and source form while the engine keeps running. The compiler also emits a line table, so a real crash in generated code produces a report naming the synthdef and source form, which Lisp shows after crash recovery.

**Domains.** Every value lives in one domain; conversions between them are explicit typed nodes the compiler checks and inserts.

| Domain | Clock | Examples |
| --- | --- | --- |
| Stream @k | Sample rate × k, processed in blocks or per sample. k is a rate multiplier, not a block size: 1 normally, 2, 4, 8 or 16 inside oversample, 1/n inside undersample n; set by those forms, never declared | Oscillators, filters, oversampled saturation |
| Frame ⟨N, hop⟩ | Once every hop samples | Spectra |
| Event | At sample offsets (with fraction) | Triggers, demand streams, spawns, MIDI, parameter changes |

A ugen's external contract is its domain signature; inside, it may use any domains, oversampling or FFT sections as long as the contract holds.

**Arithmetic broadcasts** across scalar, block, stream and multichannel values: `+` just works. Multichannel expansion follows SuperCollider's rules for every operation, arithmetic included: a list argument expands the call into one per element, lists of different lengths wrap the shorter ones, and nested lists expand recursively. A ugen can mark an argument as an array input that does not expand (like Klank's specs) with :expand nil. There are no control-rate ugens; rate inference (constant, init, block, sample) is the compiler's job.

`(mix sig)` sums channels left to right: a flat value's channels to one channel, a nested value's elements to one value (expanding). `(splay sig &key (spread 1) (level 1) (center 0) (level-comp t))` spreads a flat value's N channels across a stereo pair as SuperCollider's Splay.ar does: channel i sits at position (i · (2 / (N − 1)) − 1) · spread + center, evaluated in that order (center alone when N = 1), clipped to [−1, 1] as Pan2 clips, and is panned equal-power with gains cos(((pos + 1) · π) / 4) left and sin(((pos + 1) · π) / 4) right; each side is summed left to right and scaled by level · √(1/N) with :level-comp, by level without it. Its :spread, :level and :center are single channels and :level-comp is a literal t or nil; a nested value is an error. `(chan sig i)` picks channel i of a flat value, or element i of a nested one; i is a literal integer and out of range is a compile error. `out` of a nested value is a compile error that suggests `chan`.

**`select`** chooses per sample: `(select c a b)` is a where c is not 0 (NaN included), otherwise b. Both are computed on every sample, as with SuperCollider's `Select` and Faust's `select2` (which takes its two values in the opposite order), so stateful ugens in either keep advancing whichever is selected, and `select` vectorises like any other operator. `(select-nth i a b ...)` chooses among two or more values by index: i is truncated to an integer and clamped to the values given (NaN is 0), and every value is computed.

**`if`** chooses when the call compiles, like Lisp's: its condition must be known then, and only the chosen branch is compiled, so the other costs nothing. `when`, `unless`, `cond`, `case` and `ecase` work the same way. A condition is known when it is built from literals (numbers, keywords, `t`, `nil`), literal inputs, variables bound to these, and the lengths of fixed-size arrays and channel lists, using `=`, `/=`, `<`, `<=`, `>`, `>=`, `eq`, `eql`, `not`, `and`, `or`, `+`, `-`, `*`, `/`, `min`, `max`, `abs`, `mod`, `rem` and `floor`, computed exactly. `nil` is false; `t` and keywords are true; a number as the condition, or as one that `and`, `or` or `not` has to test, is a compile error that asks for a comparison, as in `(/= n 0)`. A condition known only at run time (a parameter, a signal, `(sample-rate)`) is a compile error that points to `select`. A form that chooses no branch has no value, and using it as one is a compile error; an `ecase` with no match is a compile error listing its keys.

Code that runs once per event rather than once per sample (`on-pull` and `on-reset`, and a voice pool's `:choke`) also takes run-time conditions in these forms, and runs only the branch chosen. In both places `if` never runs both branches, and `select` always does.

**Oscillators.** `saw` and `pulse` are band-limited: aliasing at least 90 dB below the signal, a spectrum flat to 15 kHz at a 48 kHz sample rate, and no latency. Their edges ring, so a held `saw` peaks at up to 1.43, and a held `pulse` at about 1.43, rising to 1.7 where the pulse (or the gap between pulses) is only a few samples long, and to 1.9 above 5 kHz. `lf-saw` and `lf-pulse` are the naive shapes, exactly −1 to 1, for modulation. `saw` and `pulse` hold `freq` between 0 and Nyquist and `width` between 0 and 1, so through-zero FM needs `lf-saw` or `lf-pulse`.

`min` and `max` follow IEEE 754-2019 minimum and maximum: the result is NaN if either input is NaN, and -0 is below +0, whatever the argument order, so clipping with them never hides a NaN.

**Feedback**

| Form | Delay | Compiles to | Depends on block size |
| --- | --- | --- | --- |
| `z1`, `(fb (y) ...)` | 1 sample | Per-sample region, created automatically | No |
| `(local-feedback (y :delay d) ...)`, d a literal or `(samples d)` | d samples | Vectorised in chunks of at most d samples | No |
| `(local-feedback (y :block) ...)` | Current block size | Full blocks; lowest-latency block option | Yes, by explicit choice |

In spectral sections the unit of time is a frame, not a sample, so the equivalent of z1 is the previous frame: (z1 spectrum), or a bin's value from the last frame, is legal and is how spectral delays, freezes, smearing and per-bin recursive filters are written. Feedback from a spectral section's audio output back into its own input has to pass through the inverse and forward transforms, so it needs an explicit delay at least as long as that round trip (the compiler computes the minimum and reports it). Illegal cycles are always a compile error with a clear explanation.

**Bus feedback requires explicit intent.** Reading a bus that is written later in the same block is an error unless the read says so: `(in-feedback bus)` (one block) or `(in-delayed bus :samples n)` with n ≥ block. Bus numbers can change at runtime, so detection is at runtime via per-bus read stamps. The error names both nodes and the fix, is reported once per pair, and the reader gets silence for that bus rather than the engine killing sound.

**Oversampling.** `(oversample k ...)` with k ∈ {2, 4, 8, 16}; k must be a literal 2, 4, 8 or 16; any other value, or one computed at runtime, is a compile error naming the allowed values. Nesting multiplies, and the combined factor must also be at most 16 (4 inside 4 is fine; 8 inside 4 is an error). The compiler inserts the resamplers and compensates their latency on parallel paths.

**Undersampling.** `(undersample k ...)` runs a region every k samples and interpolates its output back to audio rate. k must be a literal power of two no larger than the block size; anything else is a compile error. It is the explicit counterpart of `oversample`, for slow simulations (scanned synthesis), expensive analysis and long-hop models. It is local, explicit and user-chosen; nothing is ever implicitly control rate.

**Spectral processing**

- `(stft (:size 2048 :hop 512 :window :hann) ...)`; sizes and hops are powers of two, independent of block size.

  **Window types** cover everything SuperCollider and Csound offer, as keywords:

  | Window | From | Parameter |
  | --- | --- | --- |
  | `:rect` | SuperCollider (wintype -1), Csound GEN20 | none |
  | `:sine` | SuperCollider (wintype 0, its default) | none |
  | `:hann` | SuperCollider (wintype 1), Csound GEN20 | none |
  | `:hamming` | Csound GEN20 | none |
  | `:bartlett` (triangle) | Csound GEN20 | none |
  | `:blackman` (3-term) | Csound GEN20 | none |
  | `:blackman-harris` (4-term) | Csound GEN20 | none |
  | `:blackman-nuttall` (4-term) | SuperCollider's ExtraWindows quark | none |
  | `:gaussian` | Csound GEN20 | standard deviation, `(:gaussian 2)` |
  | `:kaiser` | Csound GEN20 | beta, `(:kaiser 6)` |
  | `:sinc` | Csound GEN20 | width, `(:sinc 3)` |
  | `:tukey` | SuperCollider's ExtraWindows quark | tapered fraction, 0 (rect) to 1 (Hann), `(:tukey 1/4)` |
  | custom |  | any buffer or a function of phase 0–1 |

  Analysis and resynthesis windows can differ (`:window` and `:synthesis-window`; the default uses the same for both, as SuperCollider does). `:window-size` smaller than `:size` gives zero-padding, like SuperCollider's winsize. Overlap-add gain is normalised automatically for any window and hop. The same window set is available to grains, voice pools and buffer generation.
- Spectra have value semantics: the user never sees in-place mutation. Under the hood the compiler does work in place wherever a spectrum has a single consumer (the usual chain), reusing the same frame buffer, and copies are inserted only where a frame fans out (no `PV_Copy`).
- **Per-bin code is first-class:** `(loop for bin below (bins) ...)` with bin index, per-bin state arrays and the previous frame's values.
- Spectral ugens take and return spectra; the default way to use them is the (stft ...) block, which takes audio in, gives the body a spectrum, and turns the result back into audio, handling analysis, resynthesis, overlap-add and latency compensation for the user. Explicit (fft ...) and (ifft ...) exist for the advanced case where a spectrum must leave the block.

  **Sharing spectra between synths: spectral buses.** One synth analyses and publishes, and others read the same frames without redoing the FFT:

  ```lisp
  (defsynth analyser ((in-bus 2))
    (spectral-out :voice-spec (fft (in in-bus) :size 2048 :hop 512 :window :hann)))
  
  (defsynth freezer ()
    (out 0 (ifft (pv-freeze (spectral-in :voice-spec) (lf-pulse 0.5)))))
  ```
  - A spectral bus carries frames plus their format (size, hop, window) and frame timing. Readers run their frame-domain code when a frame arrives, so they stay in step with the writer's hop clock.
  - The format is part of the bus's type: a reader that needs a different size or window is a clear error (or it re-analyses the audio itself).
  - The engine allocates spectral buses like audio buses. The same ordering rules apply: a reader placed before its writer needs explicit feedback, here a one-frame delay. Parallel groups use the same snapshot semantics.
  - For analysis results rather than whole spectra (pitch, centroid, onsets), publish them as audio-rate signals on ordinary buses, or as value channels for Lisp.

**Arrays and loops**

- A subset of CL `loop`: one or more `for` clauses (`for v below n`, `for v from a below b` or `to b`, `for x across arr`; several run in parallel and stop at the shortest), an optional `:max m` (a literal positive integer, at most 4096) right after the `for` clauses, an optional `when test`, then one of `sum`, `maximize`, `minimize`, `collect` (into a fixed-size array of `max` elements, its length the number collected) or `do` (statements that `setf` state variables or state-array elements). Anything else, `while`, `return`, `into` and named loops included, is a compile error that lists the subset; anything that would allocate is rejected the same way. The loop variable of `below` and `from` is an `i64`; `across` gives the elements.
- `:max` goes after the `for` clauses: `(loop for i below nharm :max 32 sum (/ (sin-osc (* f (+ i 1))) (+ i 1)))`.
- A constant count (a literal, or the length of a constant-length array) lowers to multichannel expansion: the body becomes one node of width n, `sum` is `mix`, and SIMD across channels gives SIMD across iterations for free.
- A runtime count (`nharm` as a parameter) needs a maximum, given with `:max` or inferred from the count's range (its upper bound, rounded down). Either way the maximum is at most 4096: a literal `:max` above it is a compile error naming the loop and the cap, and an inferred maximum above it, or a count with no range, is a compile error that asks for `:max`. It becomes a real loop with state per iteration sized to the maximum, so memory scales with the maximum and CPU with the current count. It runs in groups of SIMD lanes with a scalar tail, once per sample in the region it belongs to (once per block at block rate), and is a fusion barrier like a per-sample region.
- The count is clamped at run time, always: a count above the maximum runs the maximum, and a negative or NaN count runs 0 iterations.
- A runtime count is one channel. In a ugen called with a multichannel argument, a count that would differ between channels is a compile error naming the input; declare the input `:expand nil` to share one count.
- With no term (no iteration, or no `when` test true), `sum`, `maximize` and `minimize` give 0. A `do` loop's value is 0. A `collect` with `when` has a length known only at run time, even when the count is constant. The 0 is a convention for audio safety, not the mathematical maximum or minimum of nothing.
- Ugen state can be an array: in a `defugen`, `(state (s #(0 0 0 0)))` declares a state array (one state variable per element), `s` reads as an array of their current values, and `(setf (aref s i) x)` sets an element, `i` clamped to the array's indices as `aref` clamps it.
- Runtime-bounded loops also cover most runtime channel-count needs (compile for 16 channels, run an "active channels" parameter). Channel counts from expansion are otherwise fixed at compile time.

**Spec note:** a runtime loop inside another runtime loop's body (its count or its body depends on the outer loop's iterations) is a compile error. Lift this when it is first needed.

**Spec note:** a runtime `do` loop that carries state from one iteration to the next runs one iteration at a time, without SIMD. Lift this when it is first needed.

**Numeric types.** Besides f64: integers (i32, i64, plus i8 and i16, and unsigned u8 to u64 for logical shifts and unsigned wraparound; (wrap-bits x n) handles odd widths such as a 17-bit LFSR. The widths exist for exact overflow behaviour, not speed) with bitwise operations and defined wraparound (bytebeat, LFSRs, chip emulation, bitcrushing); small fixed-size vectors and matrices up to about 8 × 8 with basic linear algebra; and bounded iterative solvers such as `(solve-newton f x0 :max-iterations 8 :tolerance 1e-9)` for nonlinear physical models and circuit simulation.

**Vectors and matrices.** A vector is an array whose length is a constant from 2 to 8: `(vec a b ...)`, whose elements are any one-channel values, a vector literal of that length such as `#(1 2 3)`, a state array of that length, or a `collect` that always gives that many. A longer or shorter vector literal is an array but not a vector here, and so is an array parameter or array input, whose length can change. `(mat (a b) (c d))` is a matrix of up to 8 × 8. `+ - * /` work element by element on equal shapes, or with a single number. `(aref v i)`, `(mref m i j)` with literal indices, `(identity-mat n)`, `(dot u v)`, `(mat* a b)`, `(transpose m)` and `(solve m v)` are the linear algebra. Shapes are checked when compiling. Operations run in the order of the textbook loops, row by row, and are never reordered. `solve` uses Gaussian elimination with partial pivoting; a singular matrix has no single answer: `solve` gives infinite or NaN values, or, when rounding hides that it is singular, finite ones, which may be very large or look ordinary. `(setf s v)` sets a whole state array from a vector of its length.

**`solve-newton`.** `(solve-newton (lambda (x) f) x0 :max-iterations 8 :tolerance 1e-9)` finds x with f = 0 by Newton's method, from x0. x may be a vector, with f a vector of the same length. The compiler works out the derivative; `:derivative` replaces it. Each channel stops by itself, after the step whose size is below the tolerance (for a vector, every element's) or before a step that would make x infinite or NaN, so results don't depend on SIMD. `:max-iterations` is a literal up to 64. f has no memory: state, delays, feedback and random numbers in it are compile errors. The result is the last x, converged or not, so choose x0 with care.

**Spec note:** `solve-newton` inside a runtime loop's body is a compile error, like a loop there.

Integer arithmetic wraps on overflow. Division, `mod` or `rem` by a literal zero divisor is a compile error, as for f64; a divisor that is zero at run time gives 0. For every signed width (i8, i16, i32, i64), the most negative value divided by −1 wraps to itself, and its `mod` or `rem` by −1 gives 0 (both trap in hardware on x86). `(ash x n)` shifts left for positive n and right for negative n (arithmetic for signed types, logical for unsigned); a shift of the type's width or more gives 0, or −1 for a negative signed value shifted right. Converting a float to an integer type truncates toward zero and saturates at the type's limits; NaN gives 0. Converting between integer types keeps the low bits; converting an integer to f64 rounds to nearest, ties to even. An integer literal, or a variable bound to one by `let` or `let*`, takes the type of the integer operand it meets, and is a compile error if it does not fit, so naming a constant never changes the arithmetic. An integer and a float combine as floats. Two different integer types combine only through an explicit conversion such as `(i32 x)`. Any value reaching an f64 context (`out`, a ugen input) is converted to f64.

**Spec note:** integer division by a computed zero gives 0 silently. `:debug` builds (plan 3e) should report it, since the safe 0 can hide bugs.

**Spec note:** integers use as many SIMD lanes as f64. 64-bit division and remainder, and shifts by a computed amount, run lane by lane.

**Delay lines** are sized automatically from range analysis (seconds × sample rate × oversampling factor, allocated at init). An unbounded delay time requires `:max`. A delay line holds at most 2^22 samples (32 MB). The compiler checks the maximum at 192 kHz and the oversampling factor, and refuses a `:max` that would exceed it; at higher rates the line is capped and the delay time clamped to fit.

A delay time is unbounded when the compiler cannot know its range: read from a bus or a buffer (another synth or a file decides), a parameter declared without a range, a demand stream with no bounds, or arithmetic that can grow without limit (a division, an accumulator). The compile error names the source of the delay time and suggests either `:max` or a ranged parameter type. At runtime a delay time beyond its maximum is clamped and reported once.

**Spec note:** a delay time beyond its maximum is clamped now, but not reported: reporting it ("reported once") waits for plan 3e's synth logging, the first channel from a synth to the client.

**Spec note:** delay-line sizes use oversampling factor k = 1 until plan 4 brings oversampling.

**Spec note:** A delay inside a runtime loop body is a compile error, lifted when first needed.

**Spec note:** A `local-feedback` inside a runtime loop body is a compile error, lifted when first needed.

**Spec note:** A random ugen inside a runtime loop body is a compile error, because the loop's iterations would share one random stream; lifted when first needed. In a loop with a constant count each iteration makes a random call of its own.

**Voice pools.** `(voices :max 64 :trigger trig ...)` runs a fixed-size pool of lightweight voices inside one synth: grains and internal polyphony without spawning synths. Voices can write to and read from a pool-wide shared signal (the sum of all voices' contributions from the previous sample), which gives sympathetic resonance, coupled oscillators and shared soundboards without a block of latency.

Voice pools use the same voice-management policies as nodes (see Nodes): stealing order, same-note retrigger, mono modes and choke groups, with the same short fade on a stolen or choked voice. A choke group is chosen per voice from its trigger, e.g. `(voices (:max 16 :trigger (midi-note) :choke (case (voice-note) ((42 44) :hats) (46 :hats) (t nil)))) ...)`, so a closed hi-hat cuts an open one inside a single drum-kit synth.

For example, a piano whose strings resonate sympathetically through a shared soundboard:

```lisp
(defsynth piano ()
  (voices (:max 88 :trigger (midi-note :channel 1))     ; one voice per struck note
    (let* ((board  (shared :soundboard))                ; sum of every voice's output, previous sample
           (excite (+ (hammer (voice-velocity))
                      (* 0.002 board)))                  ; the soundboard excites this string
           (string (waveguide (voice-freq) excite :decay 8)))
      (share :soundboard string)                        ; add this string to the soundboard sum
      string)))                                         ; voices sums all strings as the synth's output
```

Holding a chord makes undamped strings ring at their own pitches when others are struck, because each string hears all the others one sample later. Using `shared` makes its voices' loop per-sample, and the compiler packs voices into SIMD lanes.

**Demand rate and sequencing.** `dseq`, `drand` and friends compile to generator state machines in the event domain, pulled by `demand` and `duty`, with explicit reset semantics. Beat triggers come from shared clocks, computed per subscriber with no order dependency:

Demand ugens are ordinary ugens whose output domain is `demand`: instead of a per-sample body they answer two questions, "next value?" (on-pull) and "start again" (on-reset). The built-ins are written this way, so users can write their own:

```lisp
(defugen dseq-lite ((values (array f64)) (repeats int)) demand
  (state (i 0) (pass 0))
  (on-reset (setf i 0 pass 0))
  (on-pull
    (if (>= pass repeats)
        (end-of-stream)
        (prog1 (aref values i)
          (incf i)
          (when (= i (length values)) (setf i 0) (incf pass))))))

(defugen dwalk ((lo f64) (hi f64) (step f64)) demand    ; a bounded random walk
  (state (x (/ (+ lo hi) 2)))
  (on-reset (setf x (/ (+ lo hi) 2)))
  (on-pull (setf x (clip (+ x (* step (rand-bipolar))) lo hi))))

(defsynth seq ()
  (let ((note (duty (dseq '(1/4 1/4 1/2) :inf)          ; durations in beats
                    (dseq (list (dseq-lite '(60 63 67) 2) (dwalk 48 72 3)) :inf)
                    :clock :main)))
    (out 0 (* 0.1 (saw (midicps note))))))
```

Inputs to a demand ugen can themselves be demand streams; they are pulled lazily only when needed, as in SuperCollider. A stream that ends passes `end-of-stream` up to its consumer, which moves on (as `dseq` does) or ends the synth if it is the top-level stream, per its done policy.

**Sub-sample timing.** `duty`, `beat-trig` and other event sources compute each event's time exactly, keeping the running position in beats (or seconds) rather than rounding to samples. Durations such as 1/3 beat therefore never drift, however long the sequence runs. Each event carries its fractional sample offset, and consumers that care use it: oscillator resets and hard sync, grain onsets, envelope starts and spawns. Others simply act at the containing sample.

```lisp
(demand (beat-trig :main 1/4) (dseq '(60 63 67 70) :inf))
(beat-trig :main 1/4 :swing 1/3 :offset 1/8)
(bar-trig :main)
(beat-phase :main 4)
```

`:swing` takes the unit defined under "Swing". The subdivision is two trigger intervals by default, so every second trigger is the offbeat, or `:swing-every` beats when given. `(beat-trig :main 1/4 :swing 1/3)` fires at 0, 1/3, 1/2, 5/6 … beats.

Grid boundaries are found by comparing integer subdivision indices, so floating-point rounding cannot drop or double a trigger.

**Swing.** A swing amount s, with 0 ≤ s < 1, warps time within each swing subdivision. The subdivision's start and end stay fixed. Its first half is stretched and its second half compressed, so the midpoint, where the offbeat falls, moves to (1 + s)/2 of the subdivision. s is a fraction of the offbeat's own slot (half the subdivision): 0 is straight, 1/3 puts the offbeat at 2/3 of the subdivision (the triplet feel), and 1/2 puts it at 3/4. An event's start and its end both go through the warp, so swung notes keep no gaps and no overlaps. This is the only definition of swing: the step sequencer's per-track `:swing`, `beat-trig :swing`, and the pattern layer's swing and `swing-by` all use this warp and this unit. Drum machines give swing as the offbeat's position within a pair of steps, as a percentage p from 50% to 75%; in this unit that is s = 2p − 1, so 56% is 0.12. Tidal's `swingBy` counts the shift as a fraction of the whole subdivision, which is half of s.

**Parameters** are typed (f64, int, bool, enum, buffer, bus, array) and carry metadata: range, curve, units, default, description. Types can be defined globally, and conversions compile into the synth's input at no cost:

```lisp
(defparam-type db :range (-90 12) :curve :db :units "dB" :default 0 :convert #'db->amp)
(defparam-type freq :range (20 (min 20000 (:nyquist 0.98))) :curve :exp :units "Hz" :default 440)
(defsynth pad ((freq :type freq) (level :type db :default -12) (pan :type pan)) ...)
```

Built-in types: freq, db, amp, pan, midinote, ms, seconds, beats, bool, plus enums. Metadata drives GUIs, MIDI mapping, OSC and plugin parameters.

A parameter is `(name default)`, an f64 without a range, or `(name &key type default range clamp curve units description)`, where `type` is a type defined with `defparam-type` or a base (`:f64`, `:int`, `:bool` or `(:enum key ...)`), and the other keys override the type's. A parameter with a range but no type is an f64 with that range. `(defparam-type name &key base range clamp curve units default description convert)`: `base` is `:f64` (the default), `:int`, `:bool` or `(:enum key ...)`; `curve` is `:lin`, `:exp` or `:db`. `:convert` names a ugen of one input (`#'db->amp` names the ugen `db->amp`), inlined at the parameter's input, so the conversion runs only when the parameter changes. Inside the synth an `:int` or `:enum` parameter is an i64 (an enum value is its member's index, and a bool is 1 or 0). A parameter with no default, and no type to take one from, gets 0 if it is an `:f64` or `:int` (the nearer end of its range when 0 is outside it), NIL if it is a `:bool`, and its first member if it is an `:enum`; a type defined without `:default` gets its default the same way. `play` and `set-param` check values by kind before sending anything and signal `param-type-error` for anything but a whole number the synth receives exactly to an `:int`, a non-member to an `:enum` (the message lists the members), or anything but T or NIL to a `:bool`; a value outside the parameter's range is sent unchanged, and the synth clamps it (see Clamping). An `:int` takes an integer or a float with no fractional part (60.0 counts as 60) that fits in an i64 and that a double holds exactly, since values travel as doubles; outside the parameter's range it is sent unchanged and clamped in the synth, just as the same integer is. 60.5, NaN, the infinities, 1e300, 10^300, −10^300 and 2^53 + 1 are refused, each with a `param-type-error` naming the parameter: at the parameter boundary anything not exactly representable is refused, while saturation applies only to arithmetic inside a synth. The same holds for the elements of an array with an integer element type. The built-in types are:

| Type | Base | Range | Curve | Units | Default |
|---|---|---|---|---|---|
| freq | f64 | 20 to 20000, or to 0.98 of Nyquist where that is lower | exp | Hz | 440 |
| db | f64 | −90 to 12 | db | dB | 0, converted by `db->amp` |
| amp | f64 | 0 to 1 | lin | | 1 |
| pan | f64 | −1 to 1 | lin | | 0 |
| midinote | int | 0 to 127 | | | 60 |
| ms | f64 | 0 to 10000 | | ms | 10 |
| seconds | f64 | 0 to 3600 | | s | 1 |
| beats | f64 | 0 to 1024 | | beats | 1 |
| bool | bool | | | | nil |

`(db->amp x)` is 10^(x/20), and exactly 0 at −90 dB and below. `(amp->db a)` is 20 log10(a), and exactly −90 for an amplitude at or below exp(−90 · ln 10 / 20), the value `db->amp`'s formula gives at −90 dB before its floor to 0 (0 and negative amplitudes included).

**Ranges that follow the sample rate.** A range bound is a number, or an expression of numbers and `(sample-rate)` with `+`, `-`, `*`, `/`, `min` and `max`; `(:nyquist f)` is short for `(* f 1/2 (sample-rate))`. So `:range (20 (min 20000 (:nyquist 0.98)))` stays below Nyquist at any rate. Such a bound is computed in the load phase, so a new rate needs no recompile. Range analysis takes each bound at its widest over the supported sample rates, 8 to 192 kHz; at a rate outside them the bound stays within that. A low bound above the high one at 8, 44.1, 48, 88.2, 96, 176.4 or 192 kHz is a compile error naming the rate. An `:int`'s bounds are integers. `defugen` inputs take the same bounds, and contract tests draw values within them at each rate they test. A `defugen` input's default follows the same rule as a parameter's (see Clamping).

**Clamping.** A parameter with a range is clamped to it where its value enters the synth, at the start and at every change, before `:convert`. Inside the synth it is therefore always within its range, and range analysis relies on that. A default outside the range at every supported sample rate is a compile error; one outside it only at some rates is clamped when loaded at those rates, with a warning. NaN is ignored: the parameter keeps the value it had (its default, at the start). `:clamp nil`, on the parameter or its type, passes values as sent; the range is then metadata, and still sizes delay lines and loops, which clamp their own times and counts. A `:bool` or an `:enum` is always clamped to its values. The elements of an array have no range and are not clamped.

**Array parameters.** `(freqs :type (array :max 16) :default #(400 800 1200))`. An array parameter has a fixed maximum length and a current length: the length of the vector last sent (0 to max). A longer vector is an error naming the parameter and the maximum. The element type is f64, or an integer type with `(array :max 16 :element i32)`. On the wire, one parameter carries a count and that many values, set atomically at one sample offset. `(length freqs)` is the current length.

The maximum is 1 to 1024. Array values travel to the engine's real-time thread through a preallocated pool of fixed-size chunks (64 values each, so a 1024-value array takes 16), and arrays are meant for parameter-sized data: a chord, a step sequence, a set of partial amplitudes. Larger data (samples, wavetables, impulse responses) belongs in buffers (plan 3c). The default is a vector of at most the maximum (`#()` when none is given); `synthdef-param-info` shows `:kind :array`, `:max` and `:element`, and the `Param_Desc` holds `PARAM_ARRAY`, the maximum as `max_length` and the default's first element (0 when it is empty) as `default_value`, while the whole default is compiled into the synthdef's initial state. Elements at or past the current length read 0. Every value travels as f64; an integer element is converted like an `:int` parameter. `play` and `set-param` signal `param-type-error` naming the parameter, before anything is sent, for a vector given to a parameter that is not an array, for a number or a list given to an array (the message suggests `#(…)`), and for a vector longer than the maximum. The engine refuses a count above the maximum, or a count other than 1 for any other parameter, with a `bad-param` error.

The values of a `set-param` wait in the array pool from when the engine receives the command until the sample they apply at; a set of one value needs no room there, and `play`'s values go straight to the new node. The pool holds 262144 values (2 MiB) by default, set at boot with `(boot :array-pool n)` (64 to 2^26 values, rounded up to whole chunks). When too few chunks are free for a `set-param`, the engine refuses it, sending nothing on, with an `:array-pool-full` error whose message names the array pool ("array pool full") and gives its size and what is free; this is distinct from a full message queue, which never refuses (the engine holds the message until there is room). Chunks come back once their message has applied, so a refused set succeeds again later. Pending messages themselves sit in a pool of `max_pending` slots (4096), the size of the pending heap, so that pool cannot run out separately.

**Spec note:** the array pool's size is fixed at boot for now; plan 3e's engine configuration and growable limits will make it adjustable at run time.

**Spec note:** event buffers for array parameters reserve the full array size per event (about 526 KB per node at 1024 elements). Plan 3c changes them to hold chunk references, before plan 5's voice pools.

**Arrays.** A vector literal such as `#(400 800 1200)` in a synth body is one constant array, and a list is still a multichannel value. An array never expands: it is one value of up to its maximum elements with a current length, and only these take one: `let` and `let*` bindings, `(aref a i)`, `(length a)`, `(channels a)`, `loop`'s `across`, a ugen input declared `:type (array :max n)`, `(setf s a)` of a whole state array, and, when the array is a vector, the operators of "Vectors and matrices", which defines the term. Anywhere else, including a ugen input not declared so, it is a compile error naming the ugen and the input.

- `(aref a i)`: I is an integer literal or an integer value, clamped to \[0, length − 1\]; an empty array gives 0. An f64 index is a compile error. A literal index into a literal array is picked at compile time.
- `(length a)` is an i64. `(length x)` of a multichannel value, such as a list or an input declared `:expand nil`, is its number of channels, an i64 known when the call compiles. An `:expand nil` input may declare `:width n`: every call must give it exactly n channels, else a compile error names the input and both widths.
- `(channels a)` is a flat value of the maximum's channels, the elements; those at or past the current length are 0.
- A ugen input `(xs :type (array :max 8))` receives the array whole: in the body, `xs` is an array of 8 f64 elements and its current length. A call passes an array of at most 8 elements (a longer one is a compile error), padded with zeros.

**Literal inputs.** A `defugen` input can be declared literal, with the values it allows: `(mode :one-of (:plain :x4) :default :plain)`. The values are keywords, `t`, `nil` and numbers. A call must give one of them as a literal, a variable bound to one, or the calling ugen's own literal input; anything else, such as a synth parameter, is a compile error naming the input and its values. The body is compiled separately for each combination of values, and in it the input is that literal, so `if` and `case` can choose on it. Where the language asks for a literal number, such as `chan`'s index or a loop's `:max`, a literal input or a variable bound to a literal counts as one. Every combination is compiled when the ugen is defined, so a mistake in any branch is found then; more than 64 combinations is an error. The contract tests run for each value of each literal input.

**Spec note:** `buffer` and `bus` parameter types wait for plan 3c, which creates buffers and buses; until then using one is a compile error naming plan 3c.

**Spec note:** the engine receives each parameter's kind, range, default and maximum length (its `Param_Desc`). Curve, units and description stay in Lisp (`synthdef-param-info`) until plan 9a's schema-generated bindings and OSC need them. The range it holds is the widest over the supported sample rates.

**Parameter ownership.** A parameter is fed from exactly one source at a time. Inside a synth, parameters are read-only inputs (modulating one is just arithmetic on it), so this concerns only the outside sources: a set value (the default), a mapping to a bus (like SuperCollider's n\_map), a MIDI CC mapping, a link group or an OSC address. If a parameter is mapped, an external `set` is a clear error naming the mapping (unmap it first, or use :mod). `:mod` gives the shared case: the outside world (`set`, MIDI, GUI) sets a base value and the mapping is added on top, e.g. (map node :cutoff :bus lfo-bus :mode :mod) lets you keep turning a cutoff knob while an LFO bus wobbles it. The same rule applies to plugin parameters (see Plugin hosting).

**Other built-ins:** `(tap :name sig)`; value channels that Lisp reads on demand; `(spawn 'def ...)`; MIDI ugens; per-node random generators seeded from a global seed plus node ID, so offline renders are reproducible. In more detail:

- **Taps.** `(tap :filtered sig)` names a point inside a synth and passes the signal through unchanged. From Lisp you can record it to a file, show it on a scope or stream it, without editing the synth. Unattached, it costs one flag check per block (see Buses, buffers, taps and recording).
- **Value channels.** `(publish :pitch (pitch-track in))` writes a named "latest value" slot that Lisp reads whenever it likes with `(node-value node :pitch)`. Useful for meters, analysis results and GUI readouts, without the flood of a notification per block.
- **Spawning.** `(spawn 'grain :at trig :args (list :freq f))` starts another synth from inside this one, one block later, with arguments computed at that moment. It returns the child's ID as an event value so the parent can release or set it (see Server-side spawning).
- **MIDI.** `(midi-note :device "Keystep" :channel 1)` and `(midi-cc 74)` read MIDI as event streams; `(midi-out ...)` sends notes and CCs with sample offsets (see MIDI).

  **OSC.** `(osc-in "/fader/1")` reads incoming OSC messages on an address as an event stream, with typed arguments (`(osc-in "/xy" :arg 1)` picks one). Bundle timetags give sample-accurate placement; untimed messages land at the next block. `(osc-out "/beat" (list bar beat) :to :vj)` sends OSC from a synth with sample offsets to a named destination configured in Lisp, sent ahead and timestamped for speaker time (like SuperCollider's SendReply, but to any destination). Both go through the OSC gateway, so they work only when OSC is enabled; using them while it is off is a clear error at synth start.
- **Random numbers.** Every random ugen draws from a per-node generator seeded from a global seed plus the node's ID. The same score therefore renders identically every time; change the global seed for a different but still repeatable result, or seed a node explicitly with `:seed`.

  The generator is xoshiro256\*\*, the one the measurement tools use, so `(white-noise)` in a synth matches the measurement tools' `white-noise` exactly. The node seed is splitmix64 of the global seed and the node ID (one step, from `global-seed XOR (node-id × 0x9E3779B97F4A7C15)`), or the `:seed` given to `play`. Each random ugen call gets its own stream from the node seed and the call's index (call k is seeded with node seed + k, calls numbered in the order they are inlined), so calls vectorise independently and adding a call after them does not change the others; inserting a call earlier renumbers the later ones, which changes their streams. In a multichannel call each channel is a call of its own. The global seed is `(boot :seed n)` (default 0) and `(set-random-seed n)`; it applies to nodes whose `play` the engine receives after it; one already scheduled for a later time keeps the seed it was given. The client reads it back with `(server-seed)`, which the pattern player uses as its default session seed. Seeds are unsigned 64-bit integers.

**Native ugens** are written in Odin behind a declared interface (`def-native-ugen`: inputs, outputs, state size, latency). They may submit background jobs:

- **Deadline jobs:** submitted at block n, due at block n+k, with k blocks of declared latency (feeds delay compensation). A miss is reported like an xrun and the ugen uses silence or its last result. Offline, the engine waits, so output is identical.
- **Best-effort jobs:** the ugen keeps running on its current state and swaps the result in at a block boundary. Offline, the engine waits.
- A synth never waits. Results for freed synths are discarded via deferred reclamation.

**Faust import.** Faust code compiled to C is wrapped as a native ugen, giving access to the Faust libraries.

How it works:

```lisp
(def-faust-ugen zita-rev "zita_rev1.dsp")   ; or inline Faust source as a string
(defsynth hall ((mix :type amp)) (out 0 (zita-rev (in 2 2) :decay 3.5)))
```

1. Lisp runs the Faust compiler with its C backend in double precision (`faust -lang c -double`). The generated C has a state struct, an init function taking the sample rate, a compute function taking a frame count plus planar input and output buffers, and a description of every control (name, range, default).
2. Lisp compiles that C to an object file (cached by content hash) and generates the native-ugen declaration from the description: input and output channel counts, a ugen parameter per Faust control (ranges feed the parameter types), and state size from the struct.
3. Faust's static tables depend on the sample rate, so they are computed once in the load phase for the engine's rate and shared by all instances. The compiled object does not depend on sample rate, so one cached build serves every rate; its per-instance init runs in prepare. The generated code does not allocate.
4. At run time the synth sets the Faust controls from its inputs at block start (or in smaller chunks when a parameter changes mid-block) and calls compute.

Like any native ugen it is a fusion barrier. Faust libraries carry their own licenses (mostly MIT, LGPL or STK-style), recorded with the ugen.

## Tuning

Tunings are first-class engine objects, like clocks: every note-to-frequency conversion in the engine (MIDI, sample maps, stacks, synths) goes through a named tuning, so microtonal work needs no special handling anywhere else.

**Defining tunings**

```lisp
(load-tuning :just "just-12.scl" :kbm "a440.kbm")     ; Scala scale + keyboard mapping
(make-tuning :19edo :edo 19 :ref-note 69 :ref-freq 440)
(make-tuning :partch :ratios '(1 81/80 33/32 21/20 ...) :ref-note 60 :ref-freq 261.63)
(make-tuning :stretched :cents (lambda (step) (* step 100.4)))
```

- **Scala .scl** gives the scale (steps in cents or ratios, any number per octave or a non-octave period). **.kbm** gives the keyboard mapping: reference key and frequency, which keys map to which degrees, and unmapped keys (which then play nothing).
- The default tuning is 12-tone equal temperament at A = 440 Hz, configurable in the engine options.
- A tuning becomes a per-key frequency table (all MIDI keys plus an extended range for MIDI 2.0 and fractional notes, interpolated in cents) together with its scale steps and period, so a lookup on the audio thread costs one table read. Lisp builds the table and hands it to the engine like any buffer: a staging copy, then an atomic swap at a block boundary, with the load returning a future. The engine's loader threads can also parse .scl and .kbm files themselves, so any client, including other languages and OSC, can load a tuning by path: (load-tuning :just "just-12.scl" :kbm "a440.kbm" :parse :engine), or the equivalent command. Malformed files give a structured error with file name and line number either way.

**Where tunings apply**

| Place | How |
| --- | --- |
| Synths | `(note->freq n)` uses the node's tuning; `(note->freq n :tuning :19edo)` picks one explicitly; fractional notes interpolate |
| MIDI input and the voice layer | Each MIDI device or channel can have its own tuning; note-ons arrive with the tuned frequency as well as the note number |
| Sample maps | Zones are repitched from their root note through the tuning, so a sampler plays in any scale |
| Stacks | `(intervals ...)` and `(ratios ...)` spreads can be given in scale degrees of the tuning |
| Groups and nodes | A tuning set on a group is inherited by everything in it, like the default clock |
| MIDI output and plugins | Microtonal notes are sent as MIDI Tuning Standard messages, as MPE per-note pitch bend, or as MIDI 2.0 per-note pitch, per device or plugin, whichever the receiver supports |

**Changing tunings while playing.** `(set-tuning group :just :at (next (bars 1)))` swaps atomically at a block boundary and can be quantised. New notes use the new tuning; sounding notes keep their pitch by default, or glide to the retuned pitch with `:retune :sounding` (useful for adaptive just intonation driven from Lisp). Tuning tables can also be updated while playing for dynamic tunings.

**Files.** Scala .scl and .kbm import and export; MIDI Tuning Standard bulk dumps import and export.

## Buses, buffers, taps and recording

Shared resources are refcounted handles that swap atomically at block boundaries, and any point in the graph can be recorded without changing a synth.

**Buses** are allocated by the engine (no client-side allocation) and growable; the three types are below. Bus-order mistakes are handled as described under The language (explicit `in-feedback`).

There are three bus types. All are allocated by the engine, addressed by ID or by name, and growable:

| Type | Carries | Per block | Writes | Created with |
| --- | --- | --- | --- | --- |
| Audio | N planar f64 channels | Cleared at block start | Summed (`out`); `replace-out` overwrites | `(make-bus :audio 2 :name :fx-send)` |
| Spectral | Frames plus their format (size, hop, window) and frame timing | Holds the latest frame; readers run when a new one arrives | One writer per frame; a second writer is an error | `(make-bus :spectral :size 2048 :hop 512 :window :hann)` |
| Event | Timestamped typed events (sub-sample offsets): triggers, notes, values | Cleared at block start | Merged in time order | `(make-bus :event :name :drum-hits)` |

Hardware inputs and outputs are a reserved range of audio buses. There are no control buses: everything is audio rate, and rate inference makes a constant audio bus as cheap as a control value. Lisp reads synth values through value channels instead. Event buses let one synth sequence another sample-accurately, e.g. a step-sequencer synth sending note events to a separate instrument synth. All three types follow the same ordering rules (explicit feedback for reading a bus written later) and the same snapshot semantics in parallel groups.

**Buffers**

Buffers come in kinds that mirror the bus types. All share one mechanism: refcounted handles, atomic swaps at block boundaries, deferred frees, loading or filling from Lisp, `(buffer-get ...)` for copying out, and recording from a synth.

| Kind | Holds | Typical use | Read and write in synths |
| --- | --- | --- | --- |
| Audio | Frames × channels, with a storage format and metadata | Samples, loops, recordings, delay memory | `play-buf`, `buf-rd`, `record-buf`, `play-stream` |
| Data | Typed N-dimensional arrays | Wave terrains, lookup tables, partial tracks, corpora, model weights | indexed reads with interpolation |
| Spectral | A sequence of frames plus their format | Recorded analysis to scrub, freeze, time-stretch or resynthesise later (SuperCollider's PV\_RecordBuf / PV\_PlayBuf) | `record-spectra`, `play-spectra` with any rate or position |
| Event | Timestamped events in beats or samples, sorted | Engine-side sequences and clips: record an event bus, loop it, edit it from Lisp | `record-events`, `play-events :clock :main :loop t` |
| Wavetable | Single-cycle frames plus generated mipmaps | Wavetable and vector synthesis | wavetable oscillators (see Wavetables) |
| Sequence | Patterns of tracks and steps, with per-track settings and parameter locks | Hardware-style step sequencing (see Sequencing) | step-seq; edited with set-step or swapped whole |

**Transfer functions** for distortion and waveshaping are data buffers: one-dimensional, with a declared input domain (normally −1 to 1) and interpolation. Unlike wavetables, they map input to output rather than holding one cycle of a waveform. They are built in Lisp:

```lisp
(shaper-from-chebyshev '(1 0.5 0.3 0.1))   ; harmonic amounts for a full-scale sine
(shaper-from-function #'tanh :drive 3)      ; any function
(shaper-from-points '((-1 -1) (0 0) (0.5 0.9) (1 1)) :curve :cubic)
```

`(shape table x)` reads one. For Chebyshev shapers the compiler can instead evaluate the polynomial directly (Clenshaw recurrence), which is exact and needs no table. Either way, use oversampling against aliasing: `(oversample 4 (shape table x))`.

Event buffers can be replaced while playing like any buffer, so Lisp can edit a running sequence and the change takes effect at the next block, or quantised to the next bar.

**File formats.** Each kind loads from, and saves to, the established formats for its data, with conversion done in Lisp or on the loader threads:

| Kind | Import and export |
| --- | --- |
| Audio | WAV and BWF (including smpl loop points, cue markers and ACID tempo chunks), RF64 for files over 4 GB, AIFF (markers and loops), FLAC; import-only MP3 and Ogg Vorbis. Ambisonic files follow AmbiX (ACN channel order, SN3D normalisation) |
| Sample instruments | SFZ for sample maps (the open, text-based standard); SoundFont 2 import |
| Data | NumPy .npy arrays, CSV, PNG and OpenEXR images (terrains), Scala .scl/.kbm tuning files (see Tuning) |
| Spectral | SDIF (the IRCAM interchange format used by SPEAR, Loris and AudioSculpt, also covering partial tracks) and Csound's PVOC-EX .pvx files |
| Event | Standard MIDI Files (type 0 and 1) for MIDI 1.0 data, and the MIDI 2.0 Clip File for UMP data |
| Wavetable | Single-cycle WAVs; multi-frame WAVs with concatenated frames (frame size from a 'clm ' chunk where present); Surge .wt |

Anything else converts through Lisp into one of these kinds.

- Handles into a table of refcounted records: storage format, dimensions, channels, native sample rate and metadata (see Samples). Playback-rate scaling from the native rate is automatic.
- Loading: Lisp (or the disk thread) fills a staging allocation; ownership is passed to the engine. Copy semantics throughout.
- Replacing or freeing a buffer in use swaps it atomically at a block boundary; the old one is freed via deferred reclamation. No crashes or garbage reads. Readers re-read a buffer's length and channel count every block. When a buffer is replaced by one of a different length, playback positions keep their value in frames, then wrap (looping readers) or clamp and finish as at the buffer's end (one-shot readers); :on-resize :scale keeps the relative position instead.
- `(buffer-get buf)` returns a future that the control thread fulfils by copying into shared memory. A copy taken while a synth writes the buffer may be torn; the engine detects and warns.
- Buffer generation (sine tables, Chebyshev, windows) is computed in Lisp and copied in.

**Taps**

```lisp
(defsynth pad ((freq 220))
  (let* ((osc (saw freq))
         (filt (tap :filtered (lpf osc 800))))
    (out 0 (reverb filt))))

(record-tap node :filtered "pad-dry.wav")
(scope-tap node :filtered)
(stop-tap node :filtered)
```

- A tap costs one flag check per block when nothing is attached. When attached, the signal is copied into an RT → disk ring (recording) or RT → control ring (scopes, meters, streams to Lisp).
- The same mechanism records any bus and any node's output. Each recording chooses its file format (:f32 by default, also :i24, :i16 and :f64), with dither when reducing word length; disk-thread overruns are reported with the number of frames lost.

**Value channels.** Named "latest value" slots that a synth writes and Lisp reads on demand, for meters, analysis results and state readback without flooding notifications.

```lisp
(defsynth tracker ((in-bus 2))
  (let ((sig (in in-bus)))
    (publish :pitch (pitch-track sig))          ; latest value, updated every block
    (publish :level (amp-db (rms sig 0.05)))
    (publish :onset (onset-detect sig) :hold t))) ; :hold keeps a trigger until read

(defparameter *t* (play 'tracker))
(node-value *t* :pitch)                    ; => 220.4  (read any time, no round trip)
(node-values *t*)                          ; => (:pitch 220.4 :level -18.2 :onset nil)
(watch-value *t* :level (lambda (v) (update-meter v)) :rate 30) ; callback at up to 30 Hz
```

Values live in shared memory, so reading one is a local memory read from Lisp. Each value carries the sample time it was written at. `watch-value` polls at the given rate and calls back only when the value changes.

## Samples

Samples of any length play exactly, cleanly and without blocking anything: positions are 64-bit, storage is compact, large files stream, and sampler instruments run engine-side.

**Memory and loading**

- **Storage format per buffer**, processing always f64. Loaded files default to f32 (more precision than any 16- or 24-bit source); packed int16/int24 optional for huge libraries; buffers written by synths default to f64. Conversion happens inside interpolation.
- **A pool of loader threads**, each load a future: one large file never blocks other commands.
- **Sample banks:** `(load-samples "kits/808/*.wav")` loads a folder in one call as a named set.
- **Formats:** libsndfile plus miniaudio's decoders (WAV, FLAC, MP3, Vorbis). Optional high-quality resampling on load.
- **No page faults on the audio thread:** the control thread touches every page before handing a buffer over. Pre-touching only helps once, so buffers are also locked in memory up to a configurable total (default 64 MB; the installation profile locks everything it can), and sample sets beyond it are streamed. The rings, the RT and worker stacks and the engine's own tables are locked at boot. At boot the engine checks the system's locked-memory limit (`RLIMIT_MEMLOCK` on Linux) and warns, with instructions, if it is below the configured total.
- **Deduplication** by path + modification time, refcounted across clients.
- **Optional file watching:** an edited file reloads in the background and swaps in atomically.

**Buffers as typed N-dimensional data.** Element type (f32, f64, i32, packed ints), dimensions (e.g. frames × channels, or 512 × 512 for a terrain), interpolation modes (1D, bilinear, bicubic), optional mipmaps, and metadata. The same type holds audio, wave terrains, partial-track data, descriptor corpora, lookup tables and model weights. Channel counts are declared on buffer parameters, `(buf :type (buffer 2))`; a mismatch is a clear error at `set` time, or adapted by policy (mono duplicated, stereo summed).

**Metadata:** native sample rate, root note, loop points, slice and cue markers (from WAV/BWF chunks or analysis), tempo or length in beats.

**Playback**

- **Positions are int64 + f64 fraction:** exact at any length and rate, forward or backward (SuperCollider's 32-bit positions degrade after about 5.8 minutes at 48 kHz).
- **Interpolation levels** up to band-limited windowed sinc; optional mipmapped buffers for wide pitch ranges.
- **Sample-accurate and sub-sample starts.**
- **Declick ramps** on start, stop and seek; **crossfaded loop points**.

**Pitch and speed, together or independently.** Playback ugens take either a single `:rate` (pitch and speed change together, like tape) or separate `:speed` and `:pitch`:

```lisp
(play-buf b :rate 1.5)                         ; faster and higher, like tape
(play-buf b :speed 0.5)                        ; half speed, same pitch
(play-buf b :pitch 7)                          ; up a fifth (semitones), same speed
(play-buf b :speed 1.25 :pitch -3 :formants :keep)
(play-buf b :sync :main)                       ; speed follows the clock's tempo, pitch unchanged
(play-stream src :speed 0.8 :method :granular) ; streams too
```

Independent pitch and speed use the time-stretcher: `:method :rubberband` (default, highest quality) or `:granular` (cheaper, lower latency, characterful). `:formants :keep` preserves vocal character when shifting pitch. Both parameters are audio rate and can be modulated; the stretcher's latency is reported and compensated like any other.

**Streaming**

```lisp
(defparameter *field* (open-stream "field-recording-2h.wav"))
(defsynth player ((src :type stream) (rate 1))
  (out 0 (play-stream src :rate rate :loop '(:start 30 :end 90))))
(seek node 1800.5)
```

- The disk thread reads ahead around the current position, adapting to rate including negative rates: scrubbing, seeking and rate changes just work.
- **Hybrid preload:** the first N seconds stay in RAM for instant starts; the rest streams.
- Many simultaneous streams; underruns are reported as notifications. The audio thread never touches the file.

**Sample instruments**

- **Sample maps:** zones by key range × velocity range → buffer, root and loop; round-robin groups; velocity crossfades. The engine's voice layer chooses zones on note-on with no Lisp round trip; voice stealing and choke groups apply.
- **Slicing:** `(play-slice buf 3)`, from file markers or onset detection run as a background job.
- **Release samples** triggered on note-off.

**Recording into buffers:** sample-accurate punch-in/out, overdub with a feedback level, crossfaded loop boundaries. Saving to disk goes through the disk thread and returns a future.

**Granular** uses voice pools: per-grain sub-sample start, window, rate and spatialisation.

**Time-stretching and pitch-shifting:** Rubber Band wrapped as a native ugen (GPL, compatible with the engine's license), latency reported for compensation.

## Wavetables

Wavetables are their own type, with automatic band-limiting and morphing, so oscillators are alias-free and vector synthesis is built in.

- **First-class type:** `(wt :type wavetable)`, one or more single-cycle frames at any size (powers of two are a fast path). No special storage format. Live edits swap atomically, the old version playing until the new one is ready, with an optional crossfade.
- **Automatic band-limited mipmaps:** a background job builds one version per octave (optionally half-octave) with harmonics above Nyquist removed, for the engine's sample rate. The oscillator picks and crossfades versions by frequency. Halving table size per octave keeps memory under 2×.
- **Morphing:** a position parameter moves through frames, `:linear` (default) or `:spectral` (interpolating harmonic magnitudes and phases).

  Interpolation is under the user's control on both axes:

  ```lisp
  (wt-osc wt freq :position pos
          :interp :cubic          ; within a frame: :none, :linear, :cubic (default), :sinc
          :morph :spectral        ; between frames: :step (jump), :linear (default), :cubic, :spectral
          :mip-blend t)           ; crossfade between band-limited levels (default) or snap
  ```

  `:step` gives the hard frame switching of classic PPG-style wavetables; `:cubic` across frames smooths movement through many frames; `:none` within a frame is for deliberately lo-fi sounds.
- **Vector synthesis:** 2D tables (an x/y grid of frames) with bilinear morphing.
- **Creation from Lisp:** from harmonics, from any function of phase, from a sample sliced into pitch-detected cycles, from a synthdef rendered offline into frames, or from files.
- **Imports:** single-cycle WAVs and multi-frame WAVs with frames concatenated at a fixed size (2048 is typical), frame size from file metadata or given explicitly.
- **Oscillator features:** phase input for FM/PM; phase warping before lookup (bend, mirror, sync-style, pulse-width-style, FM from another table); hard sync using sub-sample timing with band-limited correction; unison with detune and spread packed into SIMD lanes.
- **Waveshaping tables** are one-dimensional data buffers with an input domain, not wavetables (see Buffers: transfer functions); since mipmaps cannot band-limit a waveshaper, the idiom is `(oversample 4 (shape table x))`.

```lisp
(wavetable-from-harmonics '(1 1/2 1/3 1/4))
(wavetable-from-function (lambda (ph) (sin (* 2 pi ph (1+ ph)))))
(wavetable-from-sample buf :frames 64)
(wavetable-from-synth 'mydef :frames 32 :sweep '(:cutoff 200 8000))
(load-wavetable "pads.wav")
```

**Aliasing in loaded tables.** There are three sources, each with its own remedy:

1. **Playing the table at pitch.** Handled automatically by the mipmaps, for any table, loaded or generated: no level ever contains harmonics above Nyquist.
2. **A table that is already rough**, such as a naively drawn sawtooth or a cycle cut from a recording at a discontinuity. Load-time cleaning options repair it: `:harmonics 64` keeps only the first n harmonics, `:smooth :sigma` applies Lanczos smoothing to tame ringing at sharp edges, `:dc :remove` removes DC, and `:fix-seam t` makes the start and end of each frame join smoothly. `(wavetable-report wt)` shows each frame's spectrum and flags energy near the top harmonic.
3. **Processing after the lookup** (phase warping, FM, hard sync, waveshaping) creates new harmonics that the mipmaps never saw. Sync uses its band-limited correction; for the rest, wrap the oscillator in an oversample region: `(oversample 4 (wt-osc wt freq :warp :bend :amount a))`.

## Synthesis support

Every major synthesis method fits the architecture; the table records which engine or language features each one relies on, so none is designed out by accident.

| Method | Relies on |
| --- | --- |
| Waveguides, Karplus-Strong | Per-sample regions; SIMD across strings; fractional-delay ugens |
| Modal synthesis | Runtime-bounded loops; SIMD across modes; array parameters |
| Finite-difference models (plates, membranes, rooms) | Large per-instance state; three-phase init; stability checks; later, parallel work inside a native ugen |
| Nonlinear interactions (bow, hammer, reed) | Small vectors and matrices; bounded solvers |
| Coupled voices (sympathetic strings, soundboards) | Voice pools with a shared per-sample signal |
| Scanned synthesis | `undersample` regions |
| Wave terrain | 2D data buffers with bilinear/bicubic interpolation and 2D mipmaps; double-buffered terrains that change while playing; or the terrain as a compiled function of (x, y) |
| Vector synthesis | 2D wavetables |
| Additive resynthesis, spectral modelling | Loops; frame domain; data buffers for partial tracks |
| Corpus-based / concatenative | Data buffers holding descriptors and a precomputed search tree; bounded-time search; analysis in Lisp or background jobs |
| Virtual analog (wave digital filters, circuit solvers) | Oversampling; init-time lookup tables; small matrices; bounded solvers |
| Chaotic and ODE systems | Per-sample regions |
| Bytebeat, LFSRs, chip emulation | Integer types and bitwise operations |
| FM/PM, phase distortion, waveshaping | Oversampling regions |
| Granular, pulsar, FOF | Voice pools; sub-sample timing |
| Neural synthesis | Deadline jobs (inference allocates, so never on the audio thread); large model files as data buffers; long frame hops; GPU later |
| Ambisonics and spatial | Multichannel expansion; SIMD; later, layout tags, spatial ugens and an output stage (see Spatial audio) |

**Parallel work inside one node (reserved, later).** Synths are single-core, but the native ugen interface reserves a parallel-for across the worker pool within the current block, for large finite-difference meshes and neural models. This is the one exception to single-core synths, limited to native ugens.

## Parallel groups

A group marked parallel lets its direct children run concurrently; the engine decides whether parallelism actually pays and how to batch the work.

**Task DAG.** The node tree compiles to a task graph: sequential groups add chain edges between children, parallel groups add none. A sequential group inside a parallel group stays one chain that runs alongside its siblings; a parallel group inside a parallel group flattens into its parent's parallel set.

**Bus semantics: per-worker accumulation**

- Children write their `out` into per-worker scratch buffers (allocated lazily per touched bus), summed into the real buses at the end of the group. Reduction cost scales with workers (4–8), not children.
- Snapshot reads come free: real buses do not change until the reduction, so every child reads them as they stood when the group started.
- Summation order is not fixed, so output is not bit-identical between runs. An opt-in `:deterministic` mode uses static assignment for offline renders and tests.
- `ReplaceOut`-style writes, or reading a bus a sibling writes, inside a parallel group is an error, detected at runtime because group membership and bus numbers are only known then. A synthdef that uses replace-out is refused when it is placed or moved into a parallel group (the synthdef declares it). Reading a bus that a sibling writes is caught per block from bus stamps, reported once per pair of nodes, and the reader keeps getting the group-start snapshot, so behaviour stays defined.

**Cost-aware scheduling**

- The engine measures each node's cost per block (cycle counter, smoothed average). How: the thread running a node reads the CPU's cycle or monotonic counter just before and after its process call (about 20 ns per read, negligible next to a node's work) and updates a smoothed average and a recent peak. When: every block for nodes in parallel groups, where packing depends on it, and every eighth block for other nodes, which only feed the CPU-per-node figures in (engine-status). A new node starts from its synthdef's running average, or a conservative default for a synthdef never run before. The control thread reads these figures and repacks a group's tasks only when costs drift (by more than about 20%) or membership changes, at most every 100 ms or so. The new task list swaps in at a block boundary.
- At plan time it packs children into tasks of a target size (around 20–50 µs).
- If the group is too light to benefit, it runs serially.
- Workers spin briefly at block start, then sleep. They are real-time threads in the device's workgroup.

Synths themselves are always single-core; a very heavy synth is split into a parallel group by the user.

## I/O and integration

miniaudio and libremidi cover all three desktop platforms from day one; other clients reach the engine through the same C-ABI client library or, optionally, OSC.

**Audio backends**

- miniaudio behind a thin driver interface. Drivers: miniaudio (real time), null (offline rendering), and later host-driven (the engine as a plugin). The engine asks the device for a period that is a multiple of the block size and warns, with the resulting worst-case load, if the device refuses. If the device disappears (a USB interface unplugged), the engine switches to the null driver running in real time so clocks and scheduled events carry on, notifies clients, and reopens the device or a configured fallback when one is available; automatic reconnection is on in the installation profile.
- The engine block is independent of the device callback size; an adapter sits at the edge. Device I/O is interleaved f32, converted to planar f64 at the boundary.
- macOS: get the device's audio workgroup through miniaudio's AudioUnit handle so workers can join it (verify early).
- Windows: add an ASIO backend later; WASAPI exclusive mode until then.

**Offline rendering** uses the same engine with the null driver: blocks run as fast as the CPU allows and write to a file, driven by a time-sorted score or interactively. Because everything is sample-timestamped, output is identical to real time; offline renders double as regression tests. The engine waits for synthdef compiles and background jobs.

**MIDI (libremidi via its C API)**

- Chosen for MIDI 2.0/UMP support on all desktop platforms, current backends (CoreMIDI, ALSA, PipeWire, JACK, Windows MIDI Services), hot-plug, input and output, and consistent timestamping across backends. Falls back to MIDI 1 backends on older systems. RtMidi is the fallback library.
- A MIDI thread handles protocol work: running status, SysEx, 14-bit CC and NRPN, MPE, sustain and sostenuto, and converts OS timestamps to sample time.
- UMP is the internal format; MIDI 1.0 converts losslessly.
- Ugens in the event domain read MIDI (`(midi-note :device "Keystep" :channel 1)`, `(midi-cc 74)`) and send it (`(midi-out ...)`) with sample offsets.

  Input and output cover every message type: notes with velocity and release velocity, CC (7-bit and 14-bit, RPN and NRPN), pitch bend, channel and polyphonic aftertouch, program change, SysEx (from preallocated byte buffers), clock and transport, MPE per-note expression, and MIDI 2.0's high-resolution and per-note controllers.

  ```lisp
  (midi-out :note note :vel 100 :dur (beats 1/4) :device "Moog" :channel 2)  ; note-off sent for you
  (midi-out :cc 74 (* 127 lfo) :every (samples 32)) ; a CC from a signal, at most every 32 samples
  (midi-out :bend (* 8191 bend-sig))
  (midi-out :program 12)
  ```

  Note-offs are tracked per device and channel: a note started with `:dur` gets its own off, and if a node is freed or the engine stops, any notes it left hanging are turned off automatically. A CC or bend driven by a signal is sent only when the value changes, at most once per `:every` interval (any time value, e.g. (samples 32)), so it never floods the MIDI port.

  Synths can detect note-offs in three ways, depending on how the note arrived:

  ```lisp
  ;; 1. Raw MIDI in a synth: the stream carries both kinds of event
  (let ((ev (midi-note :channel 1)))
    (when (note-off? ev) ...)                 ; or (midi-note-off :channel 1) for offs only
    (event-note ev) (event-velocity ev))       ; velocity is release velocity on an off
  
  ;; 2. A synth started by a MIDI note: the note-off is its release event
  (release-trig)        ; fires once, at the release sample
  (released?)           ; true from then on
  (release-velocity)
  
  ;; 3. Inside a voice pool: the same, per voice
  (voice-release-trig) (voice-released?) (voice-release-velocity)
  ```

  The sustain pedal delays all three: a note-off held by the pedal fires when the pedal lifts.
- Per-device choice: deliver immediately (lowest latency, up to a block of jitter) or timestamp plus fixed delay (no jitter).
- MIDI-triggered synths and the voice layer run engine-side, with no Lisp round trip.

**Clients**

- One command set, defined as a schema file from which bindings are generated.
- Shared-memory transport via the C-ABI client library: Lisp and any language with an FFI.
- OSC gateway: off by default, configured by the user, localhost-only unless changed, UDP and TCP. Request IDs as arguments for futures; NTP bundle timestamps mapped through the clock mirror; client IDs issued at registration.
- Every command carries a request ID and returns a future: `(await (load-buffer "pad.wav"))`. Dependencies are tracked engine-side, so dependent commands can be sent without waiting; a dependency not ready by its time produces a structured late error.
- Other languages define synths by emitting the serialisable graph format to the compiler service, or use precompiled synthdefs.

**Ableton Link (later, as a plugin).** The engine is GPL-compatible, so Link's GPLv2+ license is fine. Link is a clock-source plugin built on Ableton's `abl_link` C wrapper, whose per-block session capture is realtime-safe. Output latency is reported so Link sync is heard in time with peers.

## Plugin hosting

CLAP and VST3 plugins are third-party native code, loaded in advance and run inside nodes, bridged to the engine's parameters, events, clocks, latency handling and lifecycle. CLAP comes first; VST3 is bound through its C API (MIT-licensed since VST 3.8). AU and LV2 are in scope for the far future.

**Getting a plugin ready**

| Stage | When | Where | What happens |
| --- | --- | --- | --- |
| Scan | Once, then when files change | Separate scanner process | Discover, validate and cache metadata: IDs, parameters, ports, latency, categories |
| Load | `(define-plugin ...)` | Engine control side | Open the library and resolve the plugin from the scan cache |
| Instantiate | Node prepare, or ahead of time into a pool | Plugin main thread | Create and activate with sample rate and block size; can take seconds, never on the audio thread |

**In the language.** A plugin is a ugen-like form inside a synthdef, bound to an instance during the prepare phase. `play-plugin` generates the wrapper synthdef for the plain-node case.

```lisp
(define-plugin :diva "com.u-he.diva")
(define-plugin :room "com.valhalla.room" :format :vst3)

(defparameter *d* (play-plugin :diva :out 0 :preset "Bass 1" :name "bass"))
(set *d* :cutoff 0.4)
(note-on *d* 60 100)

(defsynth fx-chain ((mix :type amp))
  (let* ((dry (in 2 2))
         (wet (plugin :room dry :params (:decay 4.0 :mix 1.0) :pool 4)))
    (out 0 (+ (* (- 1 mix) dry) (* mix (tanh wet))))))
```

- A plugin is a fusion barrier; the code around it is still fused. Plugins run at the engine rate (stream@1).
- **Instances:** each synth gets its own plugin instance. Four `:big-saw` synths mean four independent instances. For one shared effect, route synths to a bus and process it with one plugin node. Polyphonic plugin instruments are normally one node receiving all notes.
- **Pools** follow the synthdef instance pools: `:pool '(:size 8 :spare 2 :max 32)`, background refill, reset and state restore before reuse, and the `:refuse`, `:steal` or `:defer` policy for RT-started spawns.

**Parameters**

| Form | Owner | External `set` / GUI |
| --- | --- | --- |
| `:params` / `:drive` | The synthdef sets the absolute value (constant, or a signal sent as sample-accurate events at a set resolution, e.g. `:every (samples 16)`, only on change) | `set` is an error naming the owner; GUI changes do not stick |
| `:mod` | The outside world owns a base value; the synthdef adds modulation | `set`, MIDI and GUI change the base |
| Not mentioned | The outside world | Normal |

`:mod` uses CLAP's non-destructive modulation where available. For VST3 the engine sends base + modulation and treats GUI changes as base changes (the knob visibly moves with the modulation).

**Bridging to the engine**

| Engine concept | Plugin mapping |
| --- | --- |
| Typed parameters | From scan metadata: ranges, units, enums; `set`, MIDI mapping, OSC and GUIs work as for synthdefs |
| Events and MIDI | CLAP note events and VST3 events with sample offsets; MPE via per-note modulation and note expression |
| Clocks | The node's clock supplies the plugin transport (tempo, bar position, playing) |
| Latency | Reported by the plugin, may change at runtime; a synth's latency = compiled + plugin latency, resolved when the instance is bound |
| Lifecycle | The plugin's tail length keeps a released node alive until the tail ends, or silence detection applies |
| Audio format | f64 ↔ f32 at the boundary unless the plugin supports 64-bit; ports and sidechains map to planar inputs and outputs |
| Offline rendering | Plugins are told they are rendering offline; output may not be bit-reproducible |
| State | Saved and restored from Lisp via futures; included in crash-recovery snapshots and DAW project state |
| Parallel groups | Plugin nodes run on workers like any node; CLAP's thread-pool extension is backed by the engine's workers |

**Threads and safety**

- The engine's **main thread is reserved as the plugin main thread**, running an event loop: creation, activation, state and GUIs happen there (required on macOS). The control thread is separate. Headless in the installation profile.
- **In-engine or sandboxed, per plugin.** In-engine is fastest; a crash means an engine restart and crash recovery. Sandboxed runs the plugin in a helper process, exchanging audio within the same block over shared memory: more CPU, no added latency, and a crash only mutes that node. The server profile sets the default.

**GUIs**

- Each instance has its own editor window, created by the engine with the plugin view embedded, titled plugin name + node name + node ID. Window placement is remembered by node name.
- `(show-plugin-gui node [slot])`, `(hide-plugin-gui ...)`, `(plugin-guis)`. GUI parameter changes notify Lisp, tagged with the node ID.
- **Link groups** (`(link-plugins :drum-bus a b c)`, or `:link` in a synthdef) make edits in any one window apply to all; `(copy-plugin-state a b)` copies full state on demand. Pooled and per-voice instances have no window by default; open a representative and link.
- Platform windowing layer: Cocoa, Win32, X11 (XWayland on Wayland). Remote clients get generic GUIs generated from parameter metadata.

## Testing and measuring ugens

An offline framework, outside the engine, for unit tests, measurements and test data, in the spirit of what is usually built with Python, scipy and DSP libraries. It tests exactly the code the engine runs.

- **Harness.** A small library (Odin, C ABI) loads a compiled synthdef (a ugen under test is wrapped in a generated test synthdef) and calls `load`, `prepare`, `start` and `process` directly, with no threads or real-time machinery. Inputs are buffers, events and parameter changes at exact sample positions; outputs are captured into buffers. Sample rate, block size and CPU features (SIMD or scalar) are chosen per run. The harness also exports the engine's own FFT, windows and resampling for analysis. Runs are fast and deterministic, so they suit CI.
- **Lisp.** Tests and measurements are written in Lisp, run from the REPL alongside the compiler, plug into a standard test framework (FiveAM or Parachute) and can read each ugen's metadata.
- **Python is optional.** Any signal or result can be written as `.npy` or WAV for exploration and plotting in Jupyter with scipy and matplotlib. Tests never need Python.

**Test signals.** Generators with exact, reproducible output: impulse, step, DC and silence; sines placed exactly on FFT bins, and multitone; linear and exponential sweeps (the exponential sweep gives impulse response and harmonic distortion together); seeded white and pink noise; bursts and clicks; tiny values to provoke denormals; NaN, infinity and extreme values; parameter ramps and steps; trigger and note sequences at chosen sample offsets.

**Measurements.**

- Frequency domain: magnitude, phase and group delay; impulse response; THD and THD+N; SNR; intermodulation.
- Aliasing: energy that isn't harmonic under a sweep, for checking oversampling and anti-aliased oscillators and nonlinearities.
- Time domain: DC offset; measured latency against declared latency (delay compensation relies on it); envelope timing; trigger onsets on the scheduled sample; zipper noise under parameter changes.
- Cost: nanoseconds per sample and per block, scalar against SIMD, and cost spikes from denormals on decaying input. Absolute timings are specific to the machine and its clock speed. Tests assert ratios only, apart from one loose sanity bound (cost below 10,000 ns per sample) that catches gross breakage such as a debug build or the wrong library.
- Stability: bounded output and no NaN over long runs and parameter sweeps.

**Kinds of test.** Assertions with tolerances; golden files compared within a tolerance or bit for bit; comparisons with a reference (a plain scalar version, a stored scipy result or a Faust implementation); property tests that draw random parameter values from their declared ranges; benchmarks tracked over time to catch performance regressions.

**Contract tests for every ugen.** Generated from each ugen's metadata, with no test code written: measured latency from each audio input is never earlier than declared, at the default parameters or with every ranged parameter at its minimum or its maximum, and equals it at one of these; an input declared `:align nil`, delayed on purpose or read ahead of the others, is not checked, and delay compensation leaves it alone; no NaN or unbounded output anywhere in the parameter ranges; identical output at block size 64 and at the smallest block size the ugen allows (forms that depend on block size by design, such as :block feedback, excepted); sensible scaling with sample rate (a 1 kHz cutoff stays at 1 kHz at 44.1, 48 and 96 kHz); SIMD output matches scalar output bit for bit (the compiler never reorders arithmetic for SIMD); repeated offline runs are bit-identical. An optimisation that reorders arithmetic would be an explicit opt-in, with its own tolerance tests; the default stays bit for bit. User tests then cover only what is specific to the ugen. When a ugen declares a :reference, its compiled output equals the reference bit for bit on white noise at default parameters, with every parameter moved mid-run. When it declares an :output-range, every output sample over the drawn parameters lies within it. The :reference comparison runs with array inputs of 0, 1, max − 1 and max elements, and the reference receives a vector of the current elements.

**Spec note:** until plan 4 builds delay compensation inside synths, `:align nil` on a `defugen` input affects only the contract check.

```lisp
(deftest-ugen lpf-basics
  (let ((r (measure-response (lpf :freq 1000 :q 0.707) :sample-rate 48000)))
    (assert-db (magnitude-at r 1000) -3.01 :tolerance 0.1)
    (assert-db (magnitude-at r 10000) -40 :at-most t)))

(deftest-ugen saw-aliasing
  (assert-db (sweep-alias-energy '(saw) :from 400 :to 10000 :order 5 :frame 2048 :hop 1024) -90 :at-most t))
```

## Risks and mitigations

A review for performance, stability, dropouts, musical limits and extensibility found 30 issues. Most are now handled in the sections above (ABI and event versioning, loader and page faults, the reclamation ring, CPU features in the hash, float literals, client liveness, namespaces, far-future events, device loss, buffer resizing, recording formats, debug builds, delay compensation between nodes, transport, bursts of RT work). These remain open or only partly mitigated.

| Risk | Effect | Status and next step |
| --- | --- | --- |
| Compiler competing for CPU | Dropouts while re-evaluating on 2-core machines, even at low priority | Partly mitigated (low priority, one thread, kept off audio cores). Measure on a 2-core laptop; consider a remote compile host. |
| Spectral hops aligned | Many spectral synths started on one beat compute their FFTs in the same block: CPU spikes | Partly mitigated: for synths started by events, staggering is free because pre-roll absorbs it. Add a `:hop-phase :stagger` option; later, spread one FFT over several blocks for extra latency. |
| Device period not a multiple of the block | Some callbacks render two blocks, doubling worst-case load | Partly mitigated (period requested, warning). Devices with fixed odd periods remain a limit. |
| Bursts of RT work | A broadcast `set` to 1,000 nodes, freeing a large group, a choke cascade or a big chord lands in one block | Partly mitigated (O(1) group operations, housekeeping budget, admission limits; see Engine core). Next: run start phases early using the lookahead if measurements need it. Still to discuss: shared group parameters, so a group-wide set costs one write. |
| Locked-memory limits | Large sample sets can still be paged out if the user doesn't raise the system limit | Partly mitigated (boot check, streaming). Needs install documentation per platform. |
| Worker wake-up latency | 10–50 µs per wake, a real share of a 1.3 ms block; spinning costs power on laptops and small boards | Open. Adaptive spin time; a power-saving setting in the installation profile. |
| Fixed per-node overhead | Cost measurement, NaN and silence checks, taps and events dominate with thousands of tiny nodes | Open. Set an overhead budget and benchmark it in the first build phase; sample cost measurement once stable; steer dense granular work to voice pools. |
| Misbehaving in-engine plugins | A plugin that allocates or locks on the audio thread causes dropouts | Partly mitigated (sandboxing). Flag plugins whose cost spikes and suggest sandboxing them. |
| SBCL garbage collection | Stop-the-world pauses can exceed the scheduling latency and make events late | Open. Report pauses, recommend latency above the worst one, tune the collector, and put tight timing in the engine (event buffers, demand streams, beat triggers). |
| Feedback between synths | Every bus loop between synths costs at least one block (64 samples) | Inherent to the design, as in SuperCollider. Future: fused groups compiled into one synthdef for sample-level patching. |
| One device clock | Two interfaces drift apart | Documented limit; use OS aggregate devices. Later: engine-side asynchronous resampling. |
| Ugen library packaging | Third-party ugen sets with native code or Faust have no packaging or versioning story | Open; likely ASDF systems with bundled native code. |
| Closed set of domains | Stream, frame and event are built in, so a new kind of domain (e.g. video-frame sync) means redesign | Open; consider a general "domain with its own clock" framework. |
| TLSF vs pools for spawns | The spawn allocator choice is unproven | Benchmark planned (see Nodes). |

## Future work and constraints to preserve

Later features are kept possible by rules that apply from day one: no global state in the engine or in synthdefs, synthdefs reach the world only through `Engine_Services`, parameters carry metadata, and the event model is CLAP-shaped.

| Feature | What it needs | Constraint to keep now |
| --- | --- | --- |
| AU and LV2 hosting (far future) | Further formats behind the same plugin-node bridge | Plugin bridge kept format-neutral |
| Synthdef as a CLAP plugin | A wrapper implementing `Engine_Services`; parameter metadata mapped to CLAP parameters | No global state in synthdefs; all outside access via `Engine_Services` |
| Engine as a CLAP/VST3 plugin (installation mode) | A host-driven driver; DAW transport as a clock source; CLAP thread-pool extension for workers; project save/restore via the crash-recovery snapshot; control from a baked installation or Lisp over the usual transport | No global state in the engine; driver abstraction; block adapter for variable host buffers |
| Small Linux boards | ARM64/NEON; baked mode shipping precompiled libraries, no compiler or Lisp needed at boot | Content-hashed library cache that can be shipped |
| Parallel work inside a native ugen | A parallel-for across workers within the current block | Reserved in the native ugen interface |
| Spatial audio: channel layouts, ambisonics, binaural, speaker arrays | Layout tags on signals and buses, spatial ugens, an output stage with decoder and speaker calibration (see Spatial audio below) | A value's type has room for a channel layout beside its width; buses carry an optional layout field; plugin ports and file loaders keep the layout metadata they read |

### Spatial audio (deferred design)

Not needed for the first versions (stereo and headphones cover the main use), but designed now so it can be added without changing the core. It keeps SuperCollider's model, where signals are arrays of channels and buses have channel counts, and adds three light things on top.

**Why not mix to surround at the end.** Once sources are summed to stereo, only a left/right balance remains, so a stereo mix can't be spread onto surround or a speaker array afterwards. Position has to be decided per source, before summing. Ambisonics still allows the speaker layout to be decided at the end: each source is encoded at a direction into a fixed set of channels (16 for third order), sources and effects are mixed in that form, and one decoder at the end produces stereo, 5.1, an installation's speaker ring or binaural for headphones.

**1. Optional layout tags.** Buses and signals can carry a layout: `:stereo`, `:5.1`, `(:ambi 3)` or a named speaker array. It is metadata beside a value's width, not a new type system, and stereo-only users never see it.

- **Channel roles.** Each layout has one canonical channel order used everywhere inside the engine: `:stereo` is L, R; `:5.1` is L, R, C, LFE, Ls, Rs (WAV/SMPTE order); `(:ambi n)` is AmbiX (ACN order, SN3D normalisation); a speaker array follows the order of its configuration file. A tagged signal's channel i therefore has a known role, and a 4-channel signal can be told apart as quad, first-order ambisonics or plain channels. A tag whose channel count doesn't match is a compile error; untagged signals behave exactly as in SuperCollider.
- **Conversion at the edges.** Files (WAV channel masks, AmbiX metadata), plugin ports (CLAP and VST3 surround and ambisonic layouts) and the output stage convert other orders, such as film 5.1 or FuMa ambisonics, to and from the canonical one.
- **Groups of signals are arrays of tagged values.** Two stereo signals are an array of two `:stereo` values, not a flat 4-channel signal. Channel-wise ugens (filters, gain, delays) expand across every channel as usual; layout-aware ugens (decoders, rotators, a stereo reverb) take a tagged value as one input, so two stereo signals into a stereo reverb make two reverbs, not four. This stops expansion from splitting an ambisonic signal into unrelated mono signals, which would break the spatial image under distortion, per-channel compression or most reverbs.
- **Buses.** `(make-bus :audio :layout :5.1)` reserves contiguous channels, and the bus handle carries the layout. Writes are checked against it; an untagged signal with the right channel count is accepted as canonical order. Mismatches, such as stereo into 5.1, warn instead of silently landing on the wrong channels.
- **Access by role.** `(chan sig :c)`, `(untag sig)`, `(tag sig :quad)` and `(ambi-order sig 1)` (cut down to a lower order). Usually unnecessary: panners and encoders produce tagged signals, and files and plugins are tagged from their metadata.

**2. Spatial ugens.** Ambisonic encoders (direction and distance), VBAP for speakers at known positions, plain surround panners, ambisonic rotation (cheap; head tracking and moving whole scenes), and decoders built from a speaker-position file (AllRAD for irregular layouts) or binaural (HRTF) for headphones.

**3. An output stage.** At the end of the graph: the decoder, per-speaker calibration (delay, gain and EQ for irregular rooms), bass management and LFE routing, and the mapping from layout roles to physical outputs, so moving to another interface changes one mapping, not the synths. It is configured per server profile, so an installation's speakers live in one file and switching between headphones at home and the venue is a profile change. Object-based rendering (mono sources with positions, placed by a renderer at the end) can be added here later.

**Costs.** Third-order ambisonic buses carry 16 channels, so effects on them cost 16 times as much as mono, much of it recovered by SIMD across channels. Good decoders for irregular layouts need established algorithms and libraries.

For export, CLAP first; VST3 and AU via the existing `clap-wrapper` project.

**Accepted limitations:** a single synth cannot use multiple cores; channel counts from expansion are fixed at compile time (about 150 ms to recompile).

**Out of scope:** video and matrix processing, visual patching (a GUI client could add it), serial/HID sensors (Lisp).

## SuperCollider fixes at a glance

| SuperCollider problem | Fix here |
| --- | --- |
| Client-allocated node, bus and buffer IDs collide | 64-bit IDs with client ID; engine-allocated buses and buffers |
| Fire-and-forget commands plus `/sync` | Request IDs and futures; engine-side dependencies |
| Synths cannot start mid-block | Sample-accurate (and sub-sample) timestamps on every event |
| Client/server clock drift | Engine sample counter is the only time; the clock mirror maps it |
| Freeing a buffer in use | Refcounted handles, atomic swaps, deferred frees |
| Fixed limits at boot | Growable via the control thread, with notifications and `(engine-status)` |
| PV\_ chains mutate in place | Value semantics for spectra; compiler-inserted copies |
| Flat float arguments | Typed parameters with metadata and ownership |
| `In` vs `InFeedback` footgun | Explicit intent required; runtime detection with a clear error |
| "FAILURE IN SERVER" | Structured errors with node, synthdef and source location |
| Silent NaN blowups | Per-synth check; mute and report |
| JITLib is client-side | Crossfade replacement as an engine primitive |
| Block-size-dependent feedback | Feedback delays stated in samples; `:block` only by explicit choice |
| No delay compensation | Automatic latency compensation inside synths and between nodes, with a fixed latency budget that can be switched off; pre-roll for scheduled nodes |
| `gate` and `doneAction` conventions | Engine-owned lifecycle gate and states |
| Control vs audio rate split | Everything audio rate; rate inference in the compiler; explicit `undersample` |
| No server-side synth creation | `spawn` with one block of latency |
| 32-bit playback positions degrade after about 5.8 minutes at 48 kHz | int64 + f64 positions |
| Whole files loaded as f32; one large load blocks other commands | Per-buffer storage format; loader pool with futures |
| `DiskIn` cannot seek, change rate or loop easily | First-class streams with adaptive read-ahead and hybrid preload |
| Cubic interpolation aliases when pitching up | Band-limited sinc interpolation; mipmapped buffers |
| No sampler instruments | Sample maps with zones, layers, round-robin, engine-side |
| Wavetable format, no band-limiting, `VOsc` consecutive buffers | First-class wavetables with automatic mipmaps, morphing and 2D tables |
| `GrainBuf` grain caps and fixed envelopes | Voice pools with per-grain everything |

## Build order and measured data

Compile latency was the main risk and measures at about 150 ms per optimised synthdef build on a modest 2-core machine, so it no longer blocks the design.

**Measured Odin build times** (Odin dev-2026-12, LLVM 18, 2-core cloud VM, best of 3; a stereo fused synth with SIMD lanes, verified by loading and running it):

| Build | Time |
| --- | --- |
| Default flags, `-o:none` | 125 ms |
| Default flags, `-o:speed` | 244 ms |
| Lean flags, `-o:speed` (`-default-to-nil-allocator -no-crt -no-thread-local -linker:lld`) | 152 ms |
| Empty library, lean flags | 150 ms |
| 30 synthdefs in one library, lean flags | 265 ms |

Nearly all the time is fixed overhead (Odin regenerating its runtime). A typical desktop should land around 70–120 ms.

**Measured again in plan 3a** (Odin dev-2026-12; 10-core Mac / 9-core Linux arm64 VM): a single build takes about 220 / 100 ms. Twenty synthdefs take 4.4 / 2.0 s one at a time, 1.18 / 0.47 s in parallel at 7 / 6 jobs, and 0.44 / 0.33 s batched into one library; each extra synthdef in a batch adds about 12 ms. Background QoS on macOS is about 10× slower than utility, so builds use utility. Further cuts, if ever needed: building large batches in parallel, and trimming or caching the runtime.

**Build order**

1. **Risk spikes.** Compile time on target machines; SBCL launching and supervising the engine; shared-memory transport; miniaudio block adapter; macOS workgroup access via miniaudio.
2. **Single-threaded core.** Control/RT split, sample-timestamped events, stream@1 domain, compiler stages end to end with a handful of ugens, offline rendering and golden-file tests, the ugen test harness with contract tests, structured errors, futures.
3. **Language depth.** Per-sample regions, rate inference, fusion, SIMD across channels, loops, numeric types, parameter types and ownership, lifecycle and silence detection, three-phase init, slabs, the spawn allocator and pools, buffers, taps and recording.
4. **Multi-rate.** Oversampling and undersampling with latency compensation; the frame domain with per-bin code.
5. **Samples and wavetables.** Storage formats, loader pool, streaming, band-limited interpolation, sample maps; wavetables with mipmaps, morphing and 2D tables.
6. **Events and time.** Clocks and tempo maps, demand streams, beat triggers, spawn (benchmark TLSF allocation against preinitialised pools for spawn latency and jitter), voice pools with shared signals, voice management, the step-sequencer node with pattern switching, the Lisp pattern library, tuning.
7. **Parallel groups.** Task DAG, per-worker accumulation, cost-aware packing, workgroups.
8. **Integration.** MIDI, OSC gateway, crash recovery, crossfade replacement, Faust import, native ugens with background jobs, Rubber Band.
9. **Plugin hosting.** CLAP, then VST3: scanner, pools, parameter bridge, GUIs, sandboxing.
10. **Later.** Link, synthdef export, engine as plugin, ASIO, small boards, parallel work inside native ugens, AU and LV2, spatial audio.
