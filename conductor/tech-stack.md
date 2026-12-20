# Nami — Technology Stack

Per [`AGENTS.md`](../AGENTS.md), this file summarizes the stack and points to
the authoritative configuration and design files rather than restating them.

## Client Track (Primary Scope)

- **Language & Runtime:** Common Lisp on **SBCL**, pinned to the exact version
  in [`tools/sbcl-version`](../tools/sbcl-version) (`2.6.11`).
- **Systems (ASDF):** `nami-scales`, `nami-patterns`, `nami-play`,
  `nami-syntax` (in `lisp/patterns/`), and upcoming `nami-sound` (in
  `lisp/sound/`).
- **Quicklisp Dependencies:** `cffi`, `bordeaux-threads`, `named-readtables`,
  `parachute` (test framework).
- **Docs & Testing Tooling:** `lisp/patterns/test.sh` (unit suites, doc
  example tests, reference generator, engine integration tests, garbage
  benchmark, and GC/memory/stall measurements).

## Engine Track (Interface Only — Off Limits to Client Track)

- **Audio Engine & Client Library:** Odin, pinned in
  [`tools/odin-version`](../tools/odin-version) (`dev-2026-12`), plus small C
  helpers (`cc`, `ar`) and `vendor:miniaudio`. Built with `make engine client`
  when running `nami-play` engine tests.
- **Engine Lisp Client:** `lisp/nami-engine.asd` and `lisp/src/` (used by
  `nami-play` via shared-memory SPSC rings).

## Platforms & CI

- **Development & Verification:** macOS (arm64), Linux check
  ([`tools/linux-check.sh`](../tools/linux-check.sh)), and GitHub Actions
  ([`.github/workflows/patterns.yml`](../.github/workflows/patterns.yml),
  [`.github/workflows/ci.yml`](../.github/workflows/ci.yml)).

## Authoritative References

- [`docs/spec.md`](../docs/spec.md)
- [`README.md`](../README.md) and [`lisp/patterns/README.md`](../lisp/patterns/README.md)
- [`Makefile`](../Makefile)
