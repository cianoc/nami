# Track: S2a — Sound: Spectral Core, Phase Vocoder, Blur, Freeze & Stretch/Pitch

- **Spec:** [spec.md](./spec.md)
- **Plan:** [plan.md](./plan.md)
- **Metadata:** [metadata.json](./metadata.json)
- **Branch:** `sound-s2a`
- **Tier:** Medium (single Claude checkpoint review after Task 2 covering spectral core, phase-tracking kernel, and segment maps; listening checks after Tasks 3, 4, and 5; whole-branch Claude review at the end)
- **Waiting on:** `nami-engine/measure:ifft-real` on `main` (then merge `upstream/main` into `sound-s2a` and build `make engine client harness` before Task 1).
