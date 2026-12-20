# Nami — Product Context

Nami is a real-time and offline audio engine written in Odin, controlled from
Common Lisp (SBCL) over shared-memory rings, paired with a TidalCycles-inspired
exact-time pattern library (`lisp/patterns/`) and an upcoming offline sound
manipulation library (`lisp/sound/`). License: GPL-3.0-or-later.

## Track Scope

Per [`AGENTS.md`](../AGENTS.md), this Conductor workspace covers the **client
track** (`lisp/patterns/` and `lisp/sound/`, plans P2b onwards and S1–S3).
Engine files (`engine/`, `client/`, `harness/`, and `docs/roadmap.md`'s
numbered plans) and the engine's Lisp side (`lisp/src/` — the engine client
`nami-play` uses — `lisp/measure/`, `lisp/tests/`, and `lisp/nami-engine.asd`)
belong to the engine track and are off limits here; any engine capability
needed by a client plan is requested via Cian.

Shared files (`lisp/tools/` doc tools, `.github/workflows/`, the top-level
`README.md`, `roadmap.md`) may need small edits from either track; keep them
minimal and call them out in the PR description.

## Authoritative Sources

Do not duplicate spec or roadmap content here; read the source documents
directly:

- **Engine & overall design spec:** [`docs/spec.md`](../docs/spec.md)
- **Patterns design:** [`docs/superpowers/specs/2026-12-05-patterns-design.md`](../docs/superpowers/specs/2026-12-05-patterns-design.md)
- **Sound design:** [`docs/superpowers/specs/2026-12-05-sound-design.md`](../docs/superpowers/specs/2026-12-05-sound-design.md)
- **Syntax design:** [`docs/superpowers/specs/2026-12-11-nami-syntax-design.md`](../docs/superpowers/specs/2026-12-11-nami-syntax-design.md)
- **P2b decisions:** [`docs/superpowers/specs/2026-12-15-p2b-decisions.md`](../docs/superpowers/specs/2026-12-15-p2b-decisions.md)
- **Patterns & sound roadmap:** [`docs/roadmap-patterns.md`](../docs/roadmap-patterns.md)
- **Engine roadmap:** [`docs/roadmap.md`](../docs/roadmap.md)
- **Interleaved timeline:** [`roadmap.md`](../roadmap.md)
- **Overview & usage:** [`README.md`](../README.md), [`lisp/patterns/README.md`](../lisp/patterns/README.md)

New design decisions go into `docs/superpowers/specs/`, and any spec/design
change requires Cian's approval before implementation.
