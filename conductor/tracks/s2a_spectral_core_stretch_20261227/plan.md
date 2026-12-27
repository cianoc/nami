# Plan: S2a — Spectral Core, Phase Vocoder, Blur, Freeze & Stretch/Pitch

Approved with changes by Cian on 2026-12-27. **Medium tier** on branch `sound-s2a`: direct TDD implementation, **one Claude review checkpoint after Task 2** (covering core, phase-tracking kernel, and segment maps — nothing after Task 2 is built until it passes), listening checks after Tasks 3, 4, and 5, Linux VM check in `nami-linux`, CI, and one whole-branch Claude review at the end.

> **Stop gate:** Wait for Cian to say `nami-engine/measure:ifft-real` is on `main`, then merge `upstream/main` into `sound-s2a` and build with `make engine client harness` before starting Task 1.

---

## Pre-Coding Answers (Confirmed 2026-12-27)

1. **Regions, labels & loops through a spectral chain containing `freeze-spectrum` (without editing `segments.lisp`):**
   *(Internal, S2a-only; S2b's two-sound chains will need more.)*
   Every `spectral` object carries an internal cumulative `map-kind` relative to its root `source-sound` `s0`: `analyse` starts at `:identity`; in-place ops (`blur-spectrum`, `shift-spectrum`) preserve `map-kind`; `freeze-spectrum` always transitions `map-kind` to `:synthetic` (absorbing everything upstream) and any later op on the frozen `spectral` keeps `:synthetic`. At `(resynthesise sp)`, the single resulting `sound` uses unmodified `segments.lisp` maps (`kept = nil` always): `:identity` → `(identity-map s0)`, `:scaled` → `(scaled-map s0 out-frames)`, `:synthetic` → `(list (%segment nil 0 out-frames 0))`. With `source = nil`, `%derive-sound` drops regions, marks, and labels, drops every loop on `s0` with one warning, and drops exactness. Inside `:region` (`apply-to-region` / `%as-one-edit`), prefix annotations stay in place, suffix annotations shift by `delta`, annotations inside the region are dropped, straddling regions/labels split at the frozen region (matching `ref-replace` with `ref-new`), and any loop touched by the frozen region drops with one warning.
2. **`spectral-frame` on a blurred or frozen object (replay & cost):**
   - `freeze-spectrum`: **$O(1)$ closed-form, no replay.** The frozen magnitudes, tracked frequencies $\hat{\omega}_k$, and initial phases $\phi_{k,0}$ are computed once from the small slice around `:at`. Coherent mode computes $\psi_k[f] = \operatorname{princarg}(\phi_{k,0} + f H \hat{\omega}_k)$ directly; `:phase :random` uses stateless SplitMix64 keyed by `(seed, channel, frame, bin)`. Cost per random frame query: $O(N)$.
   - `blur-spectrum`: **checkpointed forward carry.** Because synthesis phase integrates the blurred tracked frequencies cumulatively from frame 0, frames are cached in 64-frame blocks in `*audio-cache*` along with end-of-block phase checkpoints (~8 KB/checkpoint). Sequential access is $O(1)$ amortized (zero replay); repeated/nearby queries hit cache or replay $< 64$ frames; a cold jump to frame $f$ replays from the nearest cached prior checkpoint (frame 0 initially), costing $O(f \cdot N \log N)$ time and $O(W \cdot N)$ transient memory (~1–2 MB), populating checkpoints as it goes. **Actual replay cost will be measured in Task 3** (the engine's FFT computes sines/cosines on every call; if FFT time turns out to matter, report it to Cian for the engine side rather than working around it).
3. **Sources and licences (NessStretch above all):**
   Every algorithm is implemented cleanly from scratch under **GPL-3.0-or-later** from published descriptions; **no external source code is copied**:
   - **WOLA STFT/ISTFT:** Griffin & Lim (1984, IEEE TASSP) — from scratch, using `nami-engine/measure` `fft-real`/`ifft-real`/`window`.
   - **Phase vocoder & identity phase locking:** Flanagan & Golden (1966); Laroche & Dolson (1999, IEEE TSAP) — from scratch.
   - **Bin-selective attack reset:** Röbel (2003, DAFx-03) — from scratch.
   - **Blur & freeze:** Standard STFT temporal smoothing & phase-coherent freeze (Wishart, *Audible Design*; CDP conceptual manuals) — from scratch; no CDP source (LGPL-2.1/mixed) studied or copied.
   - **Paulstretch:** Nasca Octavian Paul (2006) published algorithm description (`paulnasca/paulstretch_python` and `paulstretch_cpp` are GPL-2.0-or-later, compatible; still implemented cleanly from scratch).
   - **NessStretch:** Alex Ness & Sam Pluta, *"The NessStretch: This Paul Stretch Goes to 9"* (ICMC). **Audit:** `spluta/TimeStretch` and `spluta/ness_stretch` on GitHub have **no root `LICENSE` file** (all rights reserved), and the crates.io `ness_stretch` crate is **GPL-3.0** (GPL-3.0-only, incompatible with copying into a GPL-3.0-or-later project). **No code from those repos or crate will be read or copied**; implemented strictly from scratch from the published ICMC multi-resolution octave-band description. Any detail left open by the published paper is decided by us and documented as our choice — never checked against the repositories.
   - **PV pitch shift & cepstral formants:** PV stretch + existing `libsamplerate` `:best` + Oppenheim & Schafer real-cepstrum liftering — from scratch.
   - **Linear frequency shift (`shift-spectrum`):** Analytic-signal STFT modulation via real/Hilbert `ifft-real` with global sample-index phase $\theta_m[n] = 2\pi \Delta f (s_m + n)/f_s$ and DC/Nyquist edge muting (explicitly documented in `shift-spectrum`'s docstring) — from scratch.
4. **Confirmed roadmap dates:** **S2a: Jan 2**; **S2b (draft): Jan 7**.

---

## Phase 1: Spectral Core & Phase-Tracking Kernel (Gated by Claude Review)

- [x] **Task 1 (`M`): Spectral core — `spectral` object, `analyse`, `resynthesise`, `spectral-frame`, WOLA & streaming**
  - [x] Merge `upstream/main` into `sound-s2a` once Cian says `ifft-real` is on `main`, and build with `make engine client harness`; verify `nami-engine/measure:ifft-real` signature and `1/n` scaling.
  - [x] Write failing unit & integration tests (off-bin multi-tones `437.3 + 1511.7 + 3917.9 Hz`, impulses, noise, DC, stereo, empty `0` and short `1`, `7`, `513`-sample sounds across all 12 engine windows; DC/Nyquist zero-imaginary invariant; laziness, immutability, harness pre-load before `eval-async`, `identity-map` & exactness drop via reference model).
  - [x] Measure WOLA error amplification under modified frames across all 12 engine windows and hops; **propose stricter NOLA window/hop limit and measured reconstruction bounds to Cian** before locking them in (`+wola-min-overlap-ratio+ = 0.15d0`, `:f64` max ≤ `1e-14` / rms ≤ `1e-15`, `:f32` max ≤ `1e-7`, fastest-of-5 `T(4s)/T(1s) <= 6.0`, after-run overhead ≤ 256 KB, mid-run growth ≤ 1 MB — approved).
  - [x] Implement `lisp/sound/src/spectral-core.lisp`: `spectral` struct + accessors + cumulative `map-kind`, `analyse`, `resynthesise`, `spectral-frame` with 64-frame LRU block cache, symmetric WOLA with full-overlap zero-padded boundaries, reusable scratch buffers, DC/Nyquist cleanup, harness pre-loading, progress & cancellation.
  - [x] Mutation checks (corrupt WOLA denominator, remove boundary padding, relax NOLA floor, leak nonzero `im[0]`/`im[N/2]`, set `kept t`, plus both retained and build-and-drop spectrogram memory faults) & 5-min 48 kHz stereo 2 GB heap run (18.84 s, peak 718.9 MB).

- [~] **Task 2 (`L`): Phase-tracking kernel & `time-stretch :method :phase-vocoder`**
  - [ ] Write failing tests:
    - Exact output frame counts (`0.5`, `1.5`, `2.0`, `1.0594631`); independent Goertzel pitch accuracy on off-bin `437.3`, `997.0`, `2741.3 Hz`.
    - `:phase-locking :identity` vs `:none` envelope coherence on a multi-partial signal.
    - **Bin-selective attack reset test:** sustained off-bin tone (`437.3 Hz`) held continuously underneath a sharp high-frequency drum/click hit — verify the drum hit stays sharp (`:transient-reset t` vs `nil`) AND the sustained tone shows **no click/phase discontinuity** across the drum hit (whereas a full-spectrum reset clicks!).
    - Stereo IPD preservation (`:channel-link t`): bit-identical L/R on mono-in-stereo; time-domain cross-correlation lag preserved on 12-sample delayed stereo.
    - Inapplicable-option errors on `time-stretch` for all methods (`:rubberband`, `:granular`, `:ola`, `:drop-repeat`, `:zero-order`, `:phase-vocoder`).
    - Join S2 random-chain property tests (`time-stretch :method :phase-vocoder`, whole sound & `:region`, against `ref-scale` / `ref-replace`).
  - [ ] Implement streaming phase-tracking kernel (unwrapped instantaneous frequency, Laroche–Dolson identity phase locking, bin-selective rising-energy attack reset, joint-power IPD-preserving stereo linking) and wire `:method :phase-vocoder` + strict option validation into `time-stretch`.
  - [ ] Measure pitch/transient/click bounds and propose exact numbers to Cian; run mutation checks (disable phase unwrapping, disable identity locking, reset *all* bins on attack instead of rising bins only, break stereo link) and report by `file:line`.
  - [ ] Draft shorter final S2a-only design-doc wording for Cian's approval.
  - [ ] **CHECKPOINT: Claude review of Spectral Core + Phase-Tracking Kernel + Segment Maps (Tasks 1–2). Do not start Task 3 until this passes and Cian confirms design wording.**

---

## Phase 2: Spectral Transformations & Stretch/Pitch Extensions

- [ ] **Task 3 (`M`): `blur-spectrum` and `freeze-spectrum`**
  - [ ] Write failing tests:
    - `blur-spectrum`: sharp off-bin `997.0 Hz` tone burst followed by silence — verify time-domain energy extends into the silent tail AND **Goertzel pitch in the tail (after source goes silent) matches `997.0 Hz`** (proving magnitude-weighted frequency averaging + phase carry); Parseval energy check; `spectral-frame` checkpoint consistency (sequential vs cold random jump match bit-for-bit); polymorphic `sound`/`spectral` + `:region`; immutability.
    - `freeze-spectrum`: two-section sound (`437.3 Hz` then `1511.7 Hz`) — default coherent phase carry keeps exact pitch & steady RMS across 8 slices; `:phase :random` deterministic by `:seed` and differs across seeds; closed-form $O(1)$ `spectral-frame`; `:channel-link t` preserves IPD; polymorphic `sound`/`spectral` + `:region`; loop-loss warning emitted; spectral chain `analyse → blur → freeze → resynthesise` drops annotations and warns once on lost loops.
    - **Explicit freeze annotation tests against the reference model (`reference-model-tests.lisp`):** whole sound AND `:region`, specifically including a region that **straddles** the frozen part and a loop that **touches / straddles** the frozen part.
    - Join S2 random-chain property tests (`freeze-spectrum` whole, `:region`, and inside chains; `blur-spectrum` whole & `:region`).
  - [ ] Implement `blur-spectrum` (sliding ring buffer of magnitudes + magnitude-weighted instantaneous frequencies + phase carry + 64-frame checkpoints) and `freeze-spectrum` (default coherent phase carry + optional seeded `:phase :random`, internal `:synthetic` map-kind).
  - [ ] **Measure actual cold-replay cost of `blur-spectrum`** via `spectral-frame` (noting the engine's FFT computes sines/cosines per call; if FFT time turns out to matter, report it to Cian for the engine side rather than working around it).
  - [ ] Propose measured bounds to Cian; run mutation checks (unweighted frequency average detuning silent tail, ignore `:at`/`:seed`, wrong segment map on `freeze` chain) and report by `file:line`.
  - [ ] **Listening check 1 (wait for Cian):** `:phase-vocoder` stretch (drums + voice + stereo), `blur-spectrum` (0.1s & 0.5s), `freeze-spectrum` (coherent vs `:phase :random`, whole & `:region`).

- [ ] **Task 4 (`M`): `time-stretch :method :paulstretch` and `:method :nessstretch`**
  - [ ] Write failing tests:
    - Exact output frame counts at `0.5x`, `2.0x`, `4.0x`, `8.0x`; Goertzel preservation on off-bin `113.7 Hz + 3517.3 Hz`; seeded determinism; `:channel-link t` vs `nil` stereo correlation; DC/Nyquist zero-imaginary check; inapplicable-option errors for `:paulstretch` and `:nessstretch`.
    - Multi-resolution check: on low doublet (`113.7 Hz + 131.3 Hz`) + 5 ms `4500 Hz` click, `:nessstretch` resolves the low doublet while keeping the high click sharper in time than `:paulstretch`.
    - Join S2 random-chain property tests (`:paulstretch` & `:nessstretch`, whole & `:region`).
  - [ ] Implement `:paulstretch` (large-window 50%-overlap WOLA, stateless SplitMix64 phases, `:channel-link`) and `:nessstretch` (multi-resolution octave-band parallel STFT stretcher from published ICMC description, band-limited & summed; record any design detail left open by the paper explicitly as our choice and never look at the NessStretch repositories) and wire strict option validation into `time-stretch`.
  - [ ] Propose measured bounds to Cian; run mutation checks (zero one octave band, ignore `:seed`, break band summing) and report by `file:line`.
  - [ ] **Listening check 2 (wait for Cian):** 8× Paulstretch vs 8× NessStretch on vocal + bass + hi-hat.

- [ ] **Task 5 (`M`): `pitch-shift :method :phase-vocoder` (with `:formants :keep`) and `shift-spectrum`**
  - [ ] Write failing tests:
    - `pitch-shift :method :phase-vocoder`: exact frame count preserved; Goertzel pitch accuracy on off-bin `997.0 Hz` (`+7 st`, `-5 st`, `+100 cents`, `1.5` ratio); synthetic `211.3 Hz` harmonic complex with 1000 Hz formant shifted `+7 st` (`:formants :keep` holds formant centroid near 1000 Hz vs `:shift` moving toward ~1500 Hz); inapplicable-option errors on `pitch-shift` for all methods.
    - `shift-spectrum`: **non-integer-bin shifts** (e.g. `+10.0 Hz`, `+120.0 Hz`, `-37.3 Hz` at `N = 2048, sr = 48000` where bin spacing is `23.4375 Hz`) on off-bin `437.3 Hz + 874.6 Hz` — Goertzel verifies exact shifted frequencies (`447.3 / 884.6`, `557.3 / 994.6`, `400.0 / 837.3`), inharmonic ratio, inter-frame phase continuity (clean steady envelope across hops, no hop-rate modulation), and DC/Nyquist edge muting without foldover; polymorphic `sound`/`spectral` + `:region`; chains cleanly with `blur`/`freeze`.
    - Join S2 random-chain property tests (`pitch-shift :method :phase-vocoder` and `shift-spectrum`, whole & `:region`, plus `blur → freeze → shift` chains).
  - [ ] Implement `pitch-shift :method :phase-vocoder` (PV stretch + `libsamplerate` `:best` + real-cepstrum liftering for `:formants :keep` + strict option validation) and `shift-spectrum` (analytic-signal STFT modulation via real/Hilbert `ifft-real` with global sample-index phase $\theta_m[n] = 2\pi \Delta f (s_m + n)/f_s$ and edge taper; document in `shift-spectrum`'s docstring what happens to content pushed below `0 Hz` or above Nyquist).
  - [ ] Propose measured bounds to Cian; run mutation checks (disable cepstral envelope for `:keep`, round shift to integer bins, drop inter-frame phase term $\Delta\omega s_m$, disable Nyquist muting) and report by `file:line`.
  - [ ] **Listening check 3 (wait for Cian):** Voice/instrument `+7 st` (`:phase-vocoder` `:shift` vs `:keep` vs `:rubberband`), and harmonic synth shifted `+10 Hz` & `+85 Hz` with `shift-spectrum`.

---

## Phase 3: Integration, Scaling, Docs & Final Gate

- [ ] **Task 6 (`S`): S2a integration, scaling tests, docs & PR gate**
  - [ ] Write end-to-end `eval-async` tests: harness pre-loaded before spawning futures, monotonic progress & mid-run cancellation without cache poisoning across all S2a ops (whole & `:region`), lazy non-evaluation checks.
  - [ ] Write **time & memory scaling tests** across S2a ops (`resynthesise (analyse s)`, `:phase-vocoder`, `:paulstretch`, `:nessstretch`, `blur-spectrum`, `freeze-spectrum`, `shift-spectrum`):
    - **Time scales linearly with length:** compare $T(4L) / T(L)$ (best of 3) to catch superlinear regressions.
    - **Memory does not grow with length beyond output:** measure live heap delta after `(sb-ext:gc :full t)` minus output buffer bytes for $L$ vs $4L$, proving streaming stays $O(1)$ in non-output memory.
  - [ ] Verify full S2a random-chain property suite (`nami-sound/tests`), all engine/spectral DSP tests (`nami-sound/engine-tests`), docstring `Examples (engine):`, regenerated `docs/reference/nami-sound.md`, S2a section in `docs/guides/sound.md`, and final approved S2a amendment in `docs/superpowers/specs/2026-12-05-sound-design.md` (+ roadmap updates if approved).
  - [ ] Run full macOS pass (`lisp/sound/test.sh`, `engine`, `docs`), `nami-linux` OrbStack VM check on a fresh clone of `sound-s2a`, push & open PR for **whole-branch Claude review**.

---

## Draft Note: S2b (Deferred Until After S2a Merges)
S2b (`cross-synthesise`, `morph-spectrum`, `average-spectrum`, `trace-partials`, `filter-spectrum`, `gate-spectrum`, `edit-spectrum`, `compute-spectrogram`, plus two-sound channel/annotation decisions) gets its own proposal and Conductor track after S2a merges. **Provenance note:** S2a's internal `map-kind` handles single-source chains only; S2b chains combining two sounds will need a multi-source map representation.
