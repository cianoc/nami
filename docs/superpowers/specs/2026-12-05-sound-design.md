# Nami Sound: Offline Editing and Processing — Design

Status: approved by the user (2026-12-05). The user chose approach B: this library is built in the pattern session's track, after P2.

## Intent

An offline sound-editing and processing library for Nami, written in Common Lisp, for interactive work at the REPL. You load a sound, try things, listen, undo, and save.

It covers three things:
- the editing and mastering work people do with SoX, Audacity and Snd;
- CDP-style transformations, in a Nami and Lisp style rather than as an exact port;
- non-real-time buffer manipulation generally.

Why: these processes either need the whole sound (reverse, normalise, spectral transformations, waveset operations), or are offline by nature (editing, mastering, analysis-driven splitting). The engine's real-time design can't do them, and stream processes don't need reimplementing, because the engine's offline rendering and the test harness already run any synth over a sound.

## Goals

1. **Interactive editing at the REPL.** Every operation returns a new version; undo is going back to an earlier one; any two versions can be compared; nothing is destructive.
2. **Three kinds of process share one sound model:**
   - **stream processes** run through the harness or the engine's offline render, using any synthdef;
   - **whole-buffer processes** are written in Lisp;
   - **spectral whole-buffer processes** are written in Lisp using the engine's FFT through the harness.
3. **CDP's ideas, Nami's style.** Functions exist for CDP operations where that makes sense, composable with everything else; it is not a port of CDP's programs or parameters.
4. **Editing and mastering:**
   - **editing:** trim, cut, paste, splice with crossfades, join, mix, loops and extension;
   - **levels and dynamics:** gain, peak and loudness normalisation, fades, silence handling, limiting, dither;
   - **conversion:** sample-rate and channel conversion;
   - **analysis:** statistics and clipping detection.
5. **Regions, marks and labels** as first-class parts of a sound: bdef's splits, Snd's marks, Audacity's labels. They can be created by hand, from onsets, or imported from Audacity label files, and any operation can be limited to one.
6. **Foundations for a visual editor later:** versions, selections and regions are plain data that announce their changes, and the library computes the analyses a view would draw (peak overviews at several zoom levels, onsets, spectrogram frames).

## Non-goals

- An exact port of CDP, SoX or Snd.
- A graphical editor now (REPL only, but see goal 6).
- Real-time processing: that is the engine's job.
- Reimplementing stream DSP (filters, EQ, compressors, reverbs) in Lisp: synthdefs do that.

## Anti-goals (failure even if it works)

- **An edit that loses the original,** or any earlier version still held.
- **Silent loss of precision:** Writing at a lower bit depth applies TPDF dither unless the version is already exact at that depth, which includes a version produced by `dither`. To truncate deliberately, use `(dither s :method :none)`; the choice is recorded in the version history. Exactness, and the `:none` choice, survive any edit that doesn't change sample values, such as plain channel duplication. Silence is exact at every depth. Clipping is reported on write, and resampling never uses a low-quality algorithm without saying so.
- **A REPL that freezes during a long render** with no way to see progress or cancel.
- **Recomputing everything for a small change:** editing the last second of a ten-minute file must not re-render ten minutes.

## Constraints

- **Common Lisp (SBCL, the pinned version).** No new Odin code: numerical kernels the engine already has (the FFT now; the resampler after engine plan 4) are used through the harness.
- **File I/O through libsndfile,** via CFFI. That is the library the engine spec already uses.
- **Lives in the pattern track's area,** `lisp/sound/`, with its own `.asd` (`nami-sound`), never editing engine files. It may depend on the engine track's Lisp systems for the harness bindings (read-only use).
- **Error rules from the pattern design:** offline work signals a condition with restarts and stops; there is no live mode in this library.
- **Licence:** GPL-3.0-or-later, as for the whole project.
- **Exact positions:** sample positions are integers. Times can be given in seconds or `(samples n)` (from `nami`); `(beats n)` arrives with engine plan 5.

## Approaches considered

**Scheduling:**

| Approach | Trade-off | Decision |
|---|---|---|
| A. A third parallel session now | Fastest; three sessions to supervise | Rejected |
| **B. In the pattern session's track, after P2** | Two sessions, as now; arrives after two pattern plans | **Chosen by the user** |
| C. After engine plan 7 | Cleanest dependency order; waits longest without technical need | Rejected |

**Editing model:**

| Approach | Trade-off | Decision |
|---|---|---|
| Functional copies (each operation returns new sample data) | Simple; memory-hungry with long files and long chains | Rejected |
| **Versions with edit lists** (each operation returns a version that records the operation and its parent; computed lazily, with shared data and caches) | Functional API, cheap undo and long chains, non-destructive | **Chosen** (follows from the user's "interactive") |

## Design

### Sounds and versions

- **A sound is a version.** Each version holds:
  - its parent version and the operation that made it, with parameters;
  - metadata: sample rate, channels, length, storage format, and file metadata (loop points, markers, tempo, BWF fields);
  - its regions, marks and labels;
  - a cache.
- **Root versions** come from a file, from an array, or from a render (harness or offline engine).
- **Versions are immutable.** `(normalize s)` returns a new version; `s` is unchanged.
- **History.** `(undo s)` returns the parent; `(history s)` lists the chain; any version can be named (`(snapshot s :before-eq)`) and compared with another.
- **Memory.** Dropping references to versions lets their caches be freed. A cache budget (in MB, adjustable) evicts least-recently-used rendered data.
- **Named sounds** (as in bdef): `(defsound :kick "kits/kick.wav")` registers a sound by name, loads each file once (by path and modification time), and is re-evaluable without reloading.
- **Change notifications:** a hook is called when a sound's versions, selections or regions change, for a future view.

### Evaluation

- **Lazy means "computed when first needed", not "computed in small pieces".** Every operation is lazy in that sense: making a version costs nothing until something asks for its audio (listening, saving, an analysis, a later operation). How much it then has to compute depends on the kind of operation:
  1. **Local operations** (gain, fades, panning, stream processes through a synthdef): each piece of output needs only the matching piece of input, so asking for one second computes one second.
  2. **Analyse, then local** (peak or loudness normalisation, DC removal, the limiter): one pass over the whole input computes a small result (the peak, the loudness, the gain curve), which is cached for that version. After that the output is computed piece by piece like a local operation.
  3. **Remapping operations** (reverse, cut, paste, splice, repeat, zigzag): each piece of output comes from a known, different piece of the input (the end of the input, for reverse), so they are still computed piece by piece once the input's length is known.
  4. **Truly whole-buffer operations** (most spectral transformations that look across the whole sound, waveset reordering, some granular processes): the output depends on all of the input at once. The first request computes the whole result in one go, which is then cached for that version. They are still lazy and non-destructive (nothing happens until it's needed, and earlier versions are untouched), just not piecewise.
- **Each operation declares its kind,** so the evaluator knows what to compute. Whole-buffer results are held by their version, outside the chunk cache, and freed with it. Analyses (category 2) are computed once per version and kept.
- **Segment maps.** Every operation declares a segment map: for each span of its output, the source (or sources, for mixes), the input span and output span (whose ratio gives the exact rational time-scale factor when they differ), the direction, the channels, and whether sample values are unchanged. Regions, marks, labels, loops and exactness are all derived from it by one function. Time-scaled spans map positions by exact rational center-based rounding, never preserve exactness or `:dither :none`, and scale BWF `:time-reference` on a sample-rate change.
- **Pull-based.** A request for a range travels back through the chain, so a later local operation on top of a whole-buffer one only recomputes its own part, using the cached whole result beneath it.
- **Large files are not loaded whole.** A file root reads on demand through libsndfile's seeking.
- **Storage** is f32 by default (as the engine stores loaded files); processing is f64. `:format :f64` keeps f64 storage when wanted.
- **Long operations run in the background** and return a `sound-future`, with progress reporting (`future-progress`) and cancellation (`cancel-future`), so the REPL stays usable. `(await-sound …)` waits for it (distinct from `nami:await` so both packages can be used together without conflict).

### Selections, regions, marks and labels

- **A selection** is a span (start and end, in any time unit) and optional channels. Every operation takes `:region`, given as a span or the name of a region. The result is spliced back into the whole sound, with a short crossfade at the edges by default (adjustable; 0 for none).
- **Regions** are named spans stored with the sound:
  - made by hand;
  - from onset detection (spectral flux; parameters exposed);
  - at silences;
  - from Audacity label files (import and export);
  - from file markers (BWF, AIFF, `cue` and `smpl` chunks).
- **Regions follow edits** where that is defined: a cut before a region shifts it. Cutting inside a region shortens it; a region appears more than once only where its audio does (a repeat, a loop, a joined copy). A region continues while its source position moves on in the same direction, including over a cut; a backward jump starts a new one. Each overlapping copy made by a mix is tracked separately. A region limited to some channels follows those channels. A region's channels are always listed in ascending order; a selection keeps the order it was written in, and `copy` puts its output channels in that order. Under time-scaling (`resample`, `time-stretch`, `varispeed`), regions, marks and labels scale with the segment map (and regions straddling a `:region`-scoped stretch continue across its boundaries); a region compressed to zero output frames is dropped. When a mix joins matching parts of a region that were compressed to zero frames on two channels, and they lie on different sides of a cut, the lower channel's side is kept. When a mix brings parts of different copies of a region that were compressed to zero frames, from opposite sides of a cut, to the same frame, the lower channel's part counts as playing first.
- **Loops:** A file loop survives if the result holds it whole and continuous from one copy (covering its full original source range with no gaps and at least one output frame), even if an earlier step cut it; otherwise it is dropped with one warning. `read-sound` shortens a loop that runs past the end of the file so that it stops at the end, and drops a loop that starts at or past the end, with one warning for each. Loops scale under `resample`, `time-stretch` and `varispeed` when whole, and stay in place under `pitch-shift`. Everything a region function does counts as one edit. When copies of a loop compete, the original keeps its identity over a mixed-in copy, and the lower channel decides only between copies of equal standing. When a merge leaves copies that start at the same frame with equal standing, the lowest channel that has one of them whole decides: of those on it, the one that came first there before the merge gets the loop's identity.
- **Duplicate names:** Naming a region that occurs more than once signals `invalid-region`, listing the matches, with a `use-first` restart that takes the earliest. Pass a region or a span to choose another.
- **Marks** are single positions (frame starts: reversing maps a mark at `p` to `N − 1 − p`, and the end mark `N` to `0`); **labels** are named marks or regions with text.

### The three kinds of process

1. **Stream processes.**
   - `(apply-synth s 'def :args … :tail seconds)` runs a synthdef over the sound (or a region) through the harness. It handles the synthdef's declared latency (output aligned to input) and a tail (reverb decay) that extends the result.
   - A whole graph of synths can be rendered offline through the engine and returned as a sound.

   Filters, EQ, compressors, reverbs and mastering chains are written as synthdefs and used this way.
2. **Whole-buffer processes** in Lisp, operating on typed arrays (see "Families").
3. **Spectral processes:**
   - `(analyse s :size :hop :window)` returns an immutable, lazy `spectral` object that streams STFT frames on demand through `nami-engine/measure` (`fft-real`, `ifft-real`, `window`) rather than keeping the whole spectrogram in memory; queried frame blocks are cached under `*cache-budget-mb*`.
   - Spectral transformations (`blur-spectrum`, `freeze-spectrum`, `shift-spectrum`, `filter-spectrum`, `gate-spectrum`, `trace-partials`, `average-spectrum`, `edit-spectrum`) accept either a `spectral` object (returning a new lazy `spectral` so chains fuse without intermediate IFFT/FFT round-trips) or a `sound` (returning a lazy `sound` with `:region` and `:crossfade`). `compute-spectrogram` analyses a `sound` (or `:region`) or `spectral` into calibrated spectrogram frames (optionally downsampled to zoom columns). `gate-spectrum` calibrates bin levels by coherent window gain and smooths the detector across neighbouring bins (`:freq-smooth 2` by default), so at the defaults a steady tone at `threshold` loses about 15 dB (about 5.8 dB with `:freq-smooth 0`), reaches −3 dB about 4 dB above `threshold`, and passes untouched from about 8 dB above `threshold`.
   - `(resynthesise spec)` rebuilds a `sound` by symmetric WOLA with full-overlap zero-padded boundaries, reconstructing unmodified sounds (including empty and short sounds) within floating-point precision and rejecting weak-overlap window/hop pairs.
   - Spectral stretching (`:phase-vocoder`, `:paulstretch`, `:nessstretch`) and pitch-shifting (`:phase-vocoder`) extend `time-stretch` and `pitch-shift` via `:method` (keeping `:rubberband` default; inapplicable options signal `sound-error`). The phase vocoder uses identity phase locking and inter-channel phase-difference preservation by default, with optional bin-selective rising-energy attack resets (`:transient-reset t` for percussion or an explicit list of hit times). Random phases are seeded.
   - Annotations follow the existing segment maps: in-place spectral ops (`blur-spectrum`, `shift-spectrum`, `filter-spectrum`, `gate-spectrum`, `trace-partials`, `edit-spectrum`) keep regions, marks, labels and loops in place; spectral stretches scale them; `freeze-spectrum` and `average-spectrum` drop regions, marks and labels and drop loops with one warning. All spectral ops drop PCM exactness.
   - Import and export of SDIF and PVOC-EX wait for the engine's spectral buffer formats.

### Families, in the user's order of priority

**1. Editing, envelopes, mastering basics and I/O (first plan, S1):**
- **I/O:**
  - read and write WAV, BWF, RF64, AIFF and FLAC; read Ogg and MP3;
  - metadata and markers;
  - bit depth and format chosen on write. Writing at a lower bit depth applies TPDF dither unless the version is already exact at that depth, which includes a version produced by `dither`. To truncate deliberately, use `(dither s :method :none)`; the choice is recorded in the version history. Exactness, and the `:none` choice, survive any edit that doesn't change sample values, such as plain channel duplication. Silence is exact at every depth.
- **Editing:**
  - trim, cut, copy, paste and insert;
  - splice and join, with crossfades;
  - mix or overlay at an offset;
  - repeat and loop;
  - extension: zigzag and iterate, in CDP's sense;
  - reverse.
- **Channels:** split, merge, remix (matrix), pan, mono and stereo conversion.
- **Levels:**
  - gain;
  - peak, RMS and loudness normalisation (EBU R128: integrated, short-term and momentary loudness, and true peak);
  - fades with curve shapes;
  - silence detection, trimming and truncation;
  - a true-peak limiter with look-ahead and oversampled peak detection.
- **Dither:** TPDF and noise-shaped.
- **Sample-rate conversion:** the engine's resampler once engine plan 4 exports it; until then libsamplerate at its best quality, through CFFI, with the algorithm reported. Deliberately crude conversions are available by name (`:method :drop` or `:zero-order` with no interpolation, `:linear`), for their aliasing and grit.
- **Changing length and pitch,** independently or together, each with "good" (transparent) and "bad" (characterful) methods, chosen with `:method`:
  - **Length only** (`time-stretch`), **pitch only** (`pitch-shift`, in semitones, cents or a ratio, optionally `:formants :keep`), or **both together** (`varispeed`, like tape).
  - **Good:**
    - `:rubberband`, Rubber Band's offline mode, which studies the whole sound first and gives its best quality;
    - `:resample`, for varispeed, using the best sample-rate converter.
  - **Bad, on purpose:**
    - `:tape` varispeed with cheap interpolation and aliasing;
    - `:granular`, with audible grains and adjustable grain size and jitter;
    - `:ola`, plain overlap-add with no phase alignment, which smears and phases;
    - `:drop-repeat`, which drops or repeats whole samples or small blocks (the crudest digital stretch);
    - `:zero-order`, pitch changes with no interpolation at all.
  - The spectral methods (phase vocoder, Paulstretch and NessStretch-style stretching) arrive with S2 and add to the same functions.
  - Rubber Band is GPL, which fits the project's licence (GPL-3.0-or-later).
- **Envelopes:**
  - extract an amplitude envelope (with a choice of follower);
  - impose an envelope;
  - warp an envelope (scale, invert, exaggerate, smooth);
  - envelopes as breakpoint data shared with the engine's envelope format.
- **Analysis:**
  - statistics in the style of SoX's `stat` (peak, RMS, DC offset, crest factor, clipping);
  - peak overviews at several zoom levels;
  - onsets.
- **Auditioning:**
  - `(audition s :region … :loop t)` plays a version, or part of it, through the engine once engine plan 3c provides buffers;
  - until then, on macOS it renders to a temporary WAV file and plays it with macOS's built-in `afplay`; on other platforms, `audition` signals a clear error with a restart that writes a WAV file and returns its path.

**2. Spectral (S2):** analysis and resynthesis, blur, freeze, time-stretch (phase vocoder, and Paulstretch and NessStretch-style multi-resolution stretching), morph and cross-synthesis, spectral averaging, tracing (keeping the strongest partials), spectral transposition and pitch manipulation, and spectral filtering and editing. The extra window functions of the ExtraWindows quark are added to the engine's window set when this plan needs them (proposed to the engine track, not done here).

**3. The rest (S3 and later):**
- wavesets (Wishart): repeat, omit, interleave, reshape and substitute zero-crossing cycles;
- granular: brassage, wrappage and texture, using engine voice pools through the offline render where that fits, and Lisp otherwise;
- radical reshaping: shred, scrub, and partial reversal.

### Use elsewhere in Nami

- **In the engine:** a sound becomes an engine buffer (when buffers exist): `(sound->buffer s)` sends the rendered version, and the name in `defsound` refers to it in synths.
- **In patterns:** named sounds can be values in events and lanes (a sample lane in a timeline holds one).
- **Wavetables:** engine plan 7's `wavetable-from-sample` accepts a sound.

## Plan sequence (in the pattern session's track, after P2)

| Plan | Contents |
|---|---|
| **S1a. Sound core: versions, I/O, regions, editing, envelopes, analysis & audition** | Versions and pull-based lazy evaluation (with segment maps, LRU cache, `sound-future`), named sounds (`defsound`), selections/regions/marks/labels, `libsndfile` I/O with TPDF dither on bit-depth reduction, editing, channels, basic levels/fades/silence, envelopes, analysis (`stat`, peak overviews, onsets), auditioning (macOS `afplay` / write-WAV restart until 3c), stream processes through the harness and offline render |
| **S1b. Mastering basics, SRC, stretch & pitch** | EBU R128 loudness and 4× oversampled true-peak, true-peak look-ahead limiter, noise-shaped dither, sample-rate conversion (`libsamplerate` interim + crude methods), length and pitch changes (Rubber Band offline + characterful bad methods) |
| **S2a. Sound: spectral core, blur, freeze, stretch & pitch** | Lazy `spectral` analysis/resynthesis (`analyse`, `resynthesise`, `spectral-frame`), `blur-spectrum`, `freeze-spectrum`, `shift-spectrum`, `time-stretch` (`:phase-vocoder`, `:paulstretch`, `:nessstretch`), `pitch-shift` (`:phase-vocoder`, `:formants :keep`) |
| **S2b. Sound: spectral envelope, filtering, gating, tracing, averaging, editing & spectrogram** | Shared spectral envelope & `:formants :keep` overhaul, `blur-spectrum` memory & stacked-progress repairs, `filter-spectrum`, `gate-spectrum`, `trace-partials`, `average-spectrum`, `edit-spectrum`, and `compute-spectrogram` |
| **S2c. Sound: two-sound spectral ops** | `cross-synthesise` (using the shared spectral envelope), `morph-spectrum`, and multi-source spectral provenance |
| **S3. Wavesets, granular, radical** | As listed |
| *Later* | The visual editor, building on goal 6 |

## Left to the builder

- Internal representation of versions, chunks and caches, within the constraints above.
- Default crossfade length at region edges, and the default cache budget.
- Onset-detection details beyond spectral flux with exposed parameters.
- Function names, except where given above.

## Decisions made while drafting

All of them have been confirmed by the user.

1. Versions are immutable and computed when first needed: piece by piece where an operation allows (local, analyse-then-local and remapping operations), in one go for truly whole-buffer operations; results cached under an LRU budget. *(Confirmed.)*
2. Storage is f32 by default, with f64 processing; f64 storage on request. *(Confirmed.)*
3. Long operations run in the background and return futures with progress and cancellation. *(Confirmed.)*
4. Until engine plan 4's resampler is exported, sample-rate conversion uses libsamplerate at its best quality, reported in the result's metadata. *(Confirmed.)*
5. Before engine plan 3c, auditioning plays a temporary WAV via macOS's built-in `afplay`; on other platforms it signals an error with a restart that writes a WAV file and returns its path. *(Amended 2026-12-20.)*
6. Loudness follows EBU R128, with true-peak measured by oversampling. *(Confirmed.)*
7. Operations on a region splice back with a short crossfade by default. *(Confirmed.)*
