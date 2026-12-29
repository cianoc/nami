# Specification: S2a — Spectral Core, Phase Vocoder, Blur, Freeze & Stretch/Pitch

**Branch:** `sound-s2a` (cut from `upstream/main` `3715335`; will rebase onto `main` once `ifft-real` merges before Task 1).
**Tier:** Medium. One Claude review checkpoint after Task 2 (spectral core + phase-tracking kernel + segment maps) before Task 3 begins, and one whole-branch Claude review before PR merge.
**Authoritative design:** `docs/superpowers/specs/2026-12-05-sound-design.md` (shorter final S2a-only amendment to be proposed to Cian after Task 2).
**Off-limits files:** `engine/`, `harness/`, `lisp/src/`, `lisp/measure/`, `lisp/sound/src/segments.lisp`, `lisp/sound/tests/reference-model-tests.lisp`, `lisp/sound/tests/stress.lisp`.

---

## Pre-Coding Answers (Confirmed Before Task 1)

### 1. Following regions, labels, and loops through a spectral chain containing `freeze-spectrum` (without editing `segments.lisp`)
*(Internal S2a-only representation; S2b's two-sound chains will need a multi-source map representation.)*
Every `spectral` object carries an internal cumulative provenance state `map-kind` relative to its root `source-sound` `s0`:
- `analyse s0` starts with `map-kind = :identity` (`source = s0`, `out-frames = (sound-frames s0)`).
- Any in-place spectral op (`blur-spectrum`, `shift-spectrum`) preserves its parent `spectral`'s `map-kind` and `out-frames`: `:identity → :identity`, `:scaled → :scaled`, `:synthetic → :synthetic`.
- `freeze-spectrum` **always** transitions `map-kind` to `:synthetic` (absorbing everything upstream, regardless of whether its input was `:identity`, `:scaled`, or already `:synthetic`) and sets `out-frames` to the freeze duration in samples. Any later spectral op on the frozen `spectral` (e.g. `analyse → blur → freeze → shift → resynthesise`) keeps `map-kind = :synthetic`.
- When `(resynthesise sp)` creates the single output `sound` derived from `s0`, it chooses the segment map from `sp`'s final `map-kind` using unmodified `segments.lisp` constructors (all with `kept = nil`, so PCM exactness is always dropped):
  - `:identity` → `(identity-map s0)` — regions, marks, labels, and loops stay in place.
  - `:scaled` → `(scaled-map s0 out-frames)` — regions, marks, labels, and loops scale proportionally.
  - `:synthetic` → `(list (%segment nil 0 out-frames 0))` (`source = nil`, `kept-p = nil`).
- What unmodified `%derive-sound` in `segments.lisp` does with `(list (%segment nil 0 out-frames 0))`:
  - Drops all regions, marks, and labels (the frozen output is a stationary texture with no source timeline).
  - `%settle-loops` compares the empty output loop layout against `s0`'s loops and drops every loop on `s0` with **one warning**.
  - `%derive-exactness` returns `(values nil nil)` (exactness dropped, not treated as exact silence).
- When a chain containing `freeze-spectrum` runs inside `apply-to-region` (`:region`), `apply-to-region` wraps the whole chain in `%as-one-edit`, passes `(%subsound-slice s0 r-start r-end)`, receives `processed` with `source = nil`, and splices `s0[0, r-start)` + `processed` + `s0[r-end, orig-len)` as one edit: prefix annotations stay intact, suffix annotations shift by `out-frames - (r-end - r-start)`, annotations inside the region are dropped, a region/label straddling the region splits into its untouched prefix and shifted suffix (matching `ref-replace` with `ref-new` in `reference-model-tests.lisp`), and any loop inside or straddling the region is dropped with one warning.

### 2. `spectral-frame` on a blurred or frozen `spectral` object: replay behavior and cost
- **`freeze-spectrum` — $O(1)$ closed-form, no replay:**
  - Computing the frozen snapshot pulls only the small input slice around `:at` once (cached on the frozen `spectral` object, $O(\text{span})$ frames, $< 1\text{ ms}$), yielding frozen magnitudes $M_k$, tracked instantaneous frequencies $\hat{\omega}_k$, and initial phases $\phi_{k,0}$.
  - Default phase-carrying mode (`:phase :coherent`): frame $f$'s phase is closed-form $\psi_k[f] = \operatorname{princarg}(\phi_{k,0} + f \cdot H \cdot \hat{\omega}_k)$ (with DC/Nyquist imaginary parts zeroed). Jumping directly to any frame $f$ costs $O(N)$ (~10 $\mu\text{s}$), with zero replay from frame 0.
  - Random-phase mode (`:phase :random`): stateless SplitMix64 keyed by `(seed, channel, frame-index, bin)` is likewise $O(N)$ with zero replay.
- **`blur-spectrum` — checkpointed forward carry:**
  - Because `blur-spectrum` averages magnitudes and magnitude-weighted tracked instantaneous frequencies over a sliding window of $W$ frames and integrates synthesis phase forward ($\psi_k[f] = \operatorname{princarg}(\psi_k[f-1] + H \cdot \bar{\omega}_k[f])$), frame $f$'s phase genuinely depends on frames $0 \dots f$.
  - To avoid $O(f^2)$ repeated replay: computed frames are cached in blocks of 64 frames in `*audio-cache*` (bounded by `*cache-budget-mb*`), together with the end-of-block phase-accumulator checkpoint (~8 KB per 64-frame checkpoint).
  - **Costs:**
    - Sequential access (`f = 0, 1, 2, ...`, including `resynthesise`): $O(1)$ amortized per frame (zero replay).
    - Nearby/repeated access after a block is cached: $O(1)$ cache hit, or $< 64$ frames from the nearest prior checkpoint.
    - Cold jump to frame $f$ on an uncached `blur-spectrum`: replays forward from the nearest cached prior checkpoint (frame 0 on the first cold jump) to $f$, costing $O(f \cdot N \log N)$ time and $O(W \cdot N)$ transient working memory (~1–2 MB), while populating checkpoints along the way so later queries do not replay from 0. **Actual cold-replay cost will be measured in Task 3** (the engine's FFT computes its sines and cosines on every call; if FFT time turns out to matter, report it to Cian for the engine side rather than working around it).

### 3. Sources and licences for every S2a method
No external code is copied into `nami-sound`; every algorithm is implemented cleanly from scratch in Common Lisp under **GPL-3.0-or-later** using `nami-engine/measure` (`fft-real`, `ifft-real`, `window`).

| Method / Component | Published Description / Paper | Existing Code Licence Audit |
|---|---|---|
| **STFT / WOLA exact reconstruction** (`analyse`, `resynthesise`) | Griffin & Lim (1984), *"Signal Estimation from Modified Short-Time Fourier Transform"*, IEEE TASSP 32(2), pp. 236–243 | From scratch from paper equations; uses engine `fft-real`, `ifft-real`, `window`. |
| **Phase vocoder & identity phase locking** (`time-stretch :phase-vocoder`) | Flanagan & Golden (1966); Laroche & Dolson (1999), *"Improved Phase Vocoder Time-Scale Modification of Audio"*, IEEE TSAP 7(3), pp. 323–332 | From scratch from Laroche & Dolson (1999). No code studied or copied from Rubber Band, SuperCollider, Csound, or CDP. |
| **Bin-selective attack phase reset** | Röbel (2003), *"A New Approach to Transient Processing in the Phase Vocoder"*, DAFx-03 | From scratch from published paper; resets only bins whose energy rises so sustained partials under a transient stay phase-continuous. |
| **`blur-spectrum` & `freeze-spectrum`** | Standard STFT temporal smoothing & phase-coherent freeze (Wishart, *Audible Design*, 1994; CDP conceptual documentation) | From scratch from mathematical definitions; no CDP source code (LGPL-2.1/mixed) studied or copied. |
| **Paulstretch** (`time-stretch :paulstretch`) | Nasca Octavian Paul (2006), published Paulstretch algorithm description (large windowed FFT, uniform random bin phases, overlap-add) | `paulnasca/paulstretch_python` and `paulnasca/paulstretch_cpp` are **GPL-2.0-or-later** (compatible with GPL-3.0-or-later); PaulXStretch is GPL-3.0. Implemented cleanly from scratch from the published algorithm description with our SplitMix64 PRNG. |
| **NessStretch** (`time-stretch :nessstretch`) | Alex Ness & Sam Pluta, *"The NessStretch: This Paul Stretch Goes to 9"*, ICMC proceedings (multi-resolution octave-band parallel STFT stretching with decreasing power-of-two FFT sizes from lowest to highest octave, band-limited random-phase synthesis, summed) | **Audit finding:** `spluta/TimeStretch` and `spluta/ness_stretch` on GitHub have **no root `LICENSE` file** (all rights reserved by default), and the crates.io `ness_stretch` crate is **GPL-3.0** (GPL-3.0-only, **not** compatible with copying into a GPL-3.0-or-later project). **We do NOT read, study, or copy any code from those repos or crate**; implemented strictly from scratch from the published ICMC algorithm description. Any detail left open by the published paper is decided by us and documented as our choice — never checked against the repositories. |
| **PV pitch shift & cepstral formants** (`pitch-shift :phase-vocoder`) | PV time-stretch + `libsamplerate` `:best` + real-cepstrum liftering (Oppenheim & Schafer, *Discrete-Time Signal Processing*) | From scratch from textbook equations using `fft-real`/`ifft-real`. |
| **Linear frequency shift** (`shift-spectrum`) | Analytic-signal STFT modulation $y_m[n] = \operatorname{Re}\{z_m[n] e^{j 2\pi \Delta f (s_m + n)/f_s}\}$ using real/Hilbert `ifft-real` + band-edge muting | From scratch from first principles; uses engine `fft-real`/`ifft-real`. |

### 4. Proposed Roadmap Dates (S2a & S2b)
- **S2a:** **Jan 2** (~5–6 days from Dec 27, including the Task 2 Claude checkpoint and listening checks once `ifft-real` is on `main`).
- **S2b** (draft; own proposal after S2a merges): **Jan 7** (~5 days after S2a merges).

---

## Functional & Technical Requirements

### Engine Interface (`nami-engine/measure`)
- Uses `fft-real`, `window`, and `ifft-real` only; no custom FFT implementation.
- `ifft-real`: `(ifft-real re im)` returns `(simple-array double-float (n))` (supports optional output array), $n \in [2, 2^{24}]$ power of two, already scaled by $1/n$ (undoes `fft-real`).
- **Thread safety:** `load-harness-library` is not thread-safe; S2a pre-loads the harness library synchronously before launching any `eval-async` future that evaluates spectral ops.
- **DC & Nyquist invariant:** Bins `0` and `N/2` must have zero imaginary part (`im[0] = 0.0d0`, `im[N/2] = 0.0d0`) before every `ifft-real` call, especially after any phase modification.

### Core STFT / WOLA & Window-Hop Limit
- Symmetric WOLA ($w_s = w_a$, dividing by $D[n] = \sum_m w_a[n - mH]^2$) with full-overlap zero-padded boundaries: frame $m$ starts at $s_m = mH - (N - H)$ for $m = 0 \dots M-1$, $M = \lfloor (L - 1 + N) / H \rfloor$.
- Empty sound ($L = 0$): $M = 0$ frames, no FFT calls. Short sound ($0 < L < N$): keeps requested `fft-size` with virtual zero-padding and reconstructs sample-accurately down to $L = 1$.
- **Stricter NOLA window/hop limit:** In Task 1, measure error amplification / WOLA denominator ratio $\min(D)/\max(D)$ across all 12 engine windows under modified frames, and propose a stricter minimum threshold to Cian before locking in the assertion and validation cutoff.

### Phase-Tracking Kernel & `time-stretch :method :phase-vocoder`
- Unwrapped instantaneous frequency tracking per bin, Laroche–Dolson identity phase locking (`:phase-locking :identity` default, `:none` optional).
- **Bin-selective attack phase reset** (`:transient-reset t` default, `nil` optional): detects attack frames and resets synthesis phase to analysis phase **only on bins whose energy rises** (above a relative/absolute rise threshold), leaving steady-state bins (such as a sustained note held under a drum hit) phase-continuous so they do not click.
- **Stereo / multi-channel link** (`:channel-link t` default for `channels > 1`, `nil` optional): joint-power peak detection and shared peak phase rotation preserving inter-channel phase difference (IPD) exactly.

### `blur-spectrum` and `freeze-spectrum`
- `blur-spectrum`: polymorphic (`sound` or `spectral`), averages magnitudes AND **magnitude-weighted tracked instantaneous frequencies** over the blur window and carries synthesis phases forward so a decaying tail after the source goes silent preserves its exact off-bin pitch.
- `freeze-spectrum`: polymorphic (`sound` or `spectral`), holds the frozen slice's magnitudes and tracked instantaneous frequencies and carries phases forward by default (`:phase :coherent`), with `:phase :random` (seeded SplitMix64) as an option; `:channel-link t` default preserves IPD.

### `time-stretch :paulstretch` & `:nessstretch`, `pitch-shift :phase-vocoder`, `shift-spectrum`
- `:rubberband` stays the default for `time-stretch` and `pitch-shift`.
- **Inapplicable option errors:** Any keyword option supplied to `time-stretch` or `pitch-shift` that does not apply to the chosen `:method` signals `sound-error`:
  - `time-stretch`: common `:method`, `:region`, `:crossfade`; `:rubberband` none extra; `:granular` `:grain-size`, `:jitter`, `:seed`; `:ola` `:grain-size`; `:drop-repeat` `:block-size`; `:zero-order` none extra; `:phase-vocoder` `:fft-size`, `:hop`, `:window`, `:phase-locking`, `:transient-reset`, `:channel-link`; `:paulstretch` `:fft-size`, `:window`, `:seed`, `:channel-link`; `:nessstretch` `:min-fft-size`, `:max-fft-size`, `:window`, `:seed`, `:channel-link`.
  - `pitch-shift`: common `:unit`, `:method`, `:region`, `:crossfade`; `:rubberband` `:formants`; `:granular` `:grain-size`, `:jitter`, `:seed`; `:ola` `:grain-size`; `:drop-repeat` `:block-size`; `:zero-order` none extra; `:phase-vocoder` `:formants`, `:fft-size`, `:hop`, `:window`, `:phase-locking`, `:transient-reset`, `:channel-link`.
- **`shift-spectrum` (arbitrary non-integer-bin linear Hz shift):**
  - For each frame $m$ starting at global sample index $s_m = mH - (N - H)$ with spectrum $(R, I)$:
    1. Mute bins whose shifted frequency $f_k + \Delta f$ would cross DC ($\le 0$) or Nyquist ($\ge f_s/2$), with a short 2-bin edge taper so nothing folds/aliases.
    2. Compute the windowed analytic time frame $z_m[n] = x_r[n] + j x_i[n]$ using engine `ifft-real` twice: $x_r = \operatorname{IFFT}_{\text{real}}(R, I)$ and $x_i = \operatorname{IFFT}_{\text{real}}(I_{\text{no-dc-nyq}}, -R_{\text{no-dc-nyq}})$.
    3. Modulate by global phase $\theta_m[n] = 2\pi \Delta f \cdot (s_m + n) / f_s$: $y_m[n] = x_r[n]\cos\theta_m[n] - x_i[n]\sin\theta_m[n]$.
    4. Run `fft-real` on $y_m$ (with DC/Nyquist imaginary parts zeroed) to yield the shifted spectral frame.
  - Because $\theta_m[n]$ uses the exact global sample index $s_m + n$, overlapping frames $m$ and $m+1$ advance phase by exactly $\Delta\omega H = 2\pi \Delta f H / f_s$ and agree sample-for-sample in the overlap region for **any** fractional or sub-Hz shift $\Delta f$, with zero bin-rounding error or bin-collision phasiness.
  - The docstring of `shift-spectrum` must explicitly state what happens to content pushed below `0 Hz` or above Nyquist (`rate / 2`): it is muted cleanly (with a short edge taper) rather than folding back or aliasing.

### Exported Symbols (S2a)
`spectral`, `spectralp`, `spectral-rate`, `spectral-channels`, `spectral-fft-size`, `spectral-hop`, `spectral-window`, `spectral-frame-count`, `spectral-bin-count`, `spectral-audio-frames`, `spectral-duration`, `spectral-format`, `spectral-parent`, `spectral-operation`, `spectral-frame`, `analyse`, `resynthesise`, `blur-spectrum`, `freeze-spectrum`, `shift-spectrum` (plus `:phase-vocoder`, `:paulstretch`, `:nessstretch` on `time-stretch` and `:phase-vocoder` on `pitch-shift`).

### Testing, Scaling & Verification Standards
- All spectral DSP tests use off-bin frequencies (e.g. `113.7`, `211.3`, `437.3`, `997.0`, `1511.7`, `2741.3`, `3517.3` Hz at 48 kHz) and independent checks (direct sample comparison, pure-Lisp Goertzel / direct DFT, time-domain crest/envelope/cross-correlation, reference model).
- Every task includes immutability checks and mutation checks (reports list each test by `file:line` and show it failing when the code is broken).
- Every new assertion on a measured number is proposed to Cian before being added.
- Every operation that changes time joins the S2 random-chain property tests in the same task (in a new test file using `ref-*` from unmodified `reference-model-tests.lisp`).
- **Performance & memory scaling tests:** verify runtime grows linearly with input length ($T(4L)/T(L)$ within linear scaling bound) and live memory beyond the rendered output buffer does **not** grow with input length.

### Out of Scope for S2a
- S2b (`cross-synthesise`, `morph-spectrum`, `average-spectrum`, `trace-partials`, `filter-spectrum`, `gate-spectrum`, `edit-spectrum`, `compute-spectrogram`) — gets its own proposal after S2a merges. Note: S2a's internal single-source `map-kind` is S2a-only; S2b chains made from two sounds will need a multi-source map representation.
- SDIF and PVOC-EX file import/export.
