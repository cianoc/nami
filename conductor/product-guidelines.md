# Nami — Product & Documentation Guidelines

Guidelines for user-facing APIs, documentation, and ergonomics on the client
track (`lisp/patterns/` and `lisp/sound/`). Standing rules in
[`AGENTS.md`](../AGENTS.md) always take precedence.

## API & Ergonomics

- **Idiomatic Common Lisp first:** Every feature has a plain Lisp form;
  optional reader syntax (`nami-syntax`) is strictly additive and never
  required by core systems.
- **Exactness and clarity:** Keep musical time exact (rationals in beats) and
  surface clear, actionable error messages when inputs or engine preconditions
  fail.
- **Minimal dependencies:** Keep core pattern/scale libraries independent of
  the audio engine where the roadmap specifies ("Needs the engine? No").
- **Code style:** Follow the conventions of the existing code in
  `lisp/patterns/` and [`AGENTS.md`](../AGENTS.md) (no separate style-guide
  files).

## Documentation Standards

- **Docstrings:** Every exported symbol has a docstring stating what it does,
  its arguments, its return value, and at least one runnable example.
- **Generated reference docs:** Reference files in `docs/reference/<system>.md`
  are generated from docstrings via `lisp/patterns/test.sh docs`. Never hand-edit
  generated reference files; regenerate them whenever docstrings or exports
  change.
- **Executable examples:** Examples in docstrings and guides run as tests
  (`nami-patterns/doc-tests`) and must pass.
- **Guides:** User-facing tutorials and conceptual guides live in `docs/guides/`
  in direct, concrete prose without filler.
