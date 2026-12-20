# Agent instructions for Nami

These rules apply to every coding agent working in this repository, whatever the tool. `CLAUDE.md` and `GEMINI.md` only point here.

## Cost: match the process to the risk

Choose the lightest process that keeps the work safe, and say which tier you're using when you start.

- **Full** (the most capable model; brainstorm or design if open questions; written plan; a fresh agent per task with a review after each; whole-branch review): new designs, real-time or engine-core code, the compiler, the protocol and ABI, anything where a mistake changes output bits or causes dropouts.
- **Medium** (written plan; implement directly in the session; one whole-branch review on the most capable model at the end): features whose design is already settled, documentation plans, small multi-task plans.
- **Light** (no plan document; work directly in the session; a cheaper model; verification by tests, the Linux check and CI only): renames and mechanical refactors, doc and comment fixes, CI and tooling tweaks, version bumps, bug fixes whose cause is already known.

Also:
- Run the targeted tests while working; run the full suite once before committing a task, not after every edit.
- Per-task reviews only where a task is risky; otherwise rely on the final review.
- Keep reports to Cian short: results, decisions needed, nothing repeated from earlier reports.
- Batch questions for Cian into one message.
- Never resend a report that's already been sent. If an agent repeats itself, stop it.
- When unsure which tier applies, ask in one line rather than defaulting to Full.

## Who runs what

- **Engine track** (`engine/`, the engine client, `docs/roadmap.md`'s numbered plans): run with Claude.
- **Client track** (`lisp/patterns/`, `lisp/sound/`; P2b onwards, and S1–S3; `docs/roadmap-patterns.md`): run with Gemini.
- Each Gemini plan gets one Claude whole-branch review before merging.
- Cian runs every check that uses a real audio device (real time, loopback). Agents never open the device: give Cian the exact command and what to listen or look for, then wait.
- Cian merges pull requests.

## Handoffs

- The two tracks share one repository. The engine track works in the main checkout; client-track work goes in its own worktree. Never switch branches, rebase or stash in a checkout another session is using.
- When a client plan needs something from the engine (for example a way to read the global seed), say so to Cian with the exact request for the engine track rather than editing engine files. Engine files are off limits to the client track, and the reverse.
- A plan is written only after the previous plan on its track has merged, so it builds on what implementation found.
- At the end of a plan, the pull request description says what was done, what moved between plans, and any spec notes, so the next plan and the other track can pick it up from there.

### Handing over mid-plan

A plan may be handed between people or tools partway through. When asked to prepare a handoff: finish the current task (never hand over mid-task), write HANDOFF.md on the plan's branch (tasks done with commits, the next task, rulings made, decisions pending and who they wait on, parked items from the ledger, checks still owed, tier and model), commit and push. A session continuing someone else's plan reads HANDOFF.md first. The plan's final pull request deletes HANDOFF.md.

## The ugens workshop

`lisp/ugens-workshop/` (system `nami-ugens-workshop`) is Cian's workshop for ugen helpers and example ugens. It is not part of `make test` or CI; `lisp/ugens-workshop/test.sh` runs its tests.

- Sessions don't modify `lisp/ugens-workshop/` unless Cian asks for that change in that session. If an engine change breaks the workshop, report it to Cian; don't fix it.
- Exception: when a plan provides a prerequisite listed in `lisp/ugens-workshop/IDEAS.md`, that plan's last task adds the helper to the workshop, with tests, and updates `IDEAS.md`.

## Gemini's Conductor

Gemini's Conductor may keep working files in `conductor/`. Its product and tech-stack files point to `docs/spec.md`, the design docs and the roadmaps rather than restating them; its workflow file points here. A Conductor track plan counts as a plan once Cian approves it; design decisions still go into `docs/superpowers/specs/`. No tool may overwrite `AGENTS.md` or `CLAUDE.md` with generated content.

## Standing rules

- **Spec and design changes.** `docs/spec.md` and the design docs in `docs/superpowers/specs/` are the source of truth. Any change to them is approved by Cian before it is made, and lands in the same commit or pull request as the code that implements it. Temporary shortcuts go in the plan as a "Spec note".
- **Tests.** Never weaken or skip a test to make it pass. Propose any new assertion on a measured number to Cian before adding it.
- **Spectral tests** use frequencies that are not bin-centred, so leakage and windowing are exercised.
- **SBCL** is pinned to the version in `tools/sbcl-version`; tests run against it, locally, on Linux and in CI.
- **One branch and one pull request per plan.**
- **Platforms.** Each plan is finished on macOS, then passes the Linux check, then CI.
- **Documentation.** Every exported symbol has a docstring saying what it does, its arguments and its return value, with at least one example. Reference docs in `docs/reference/<system>.md` are generated from the docstrings by a checked-in script, and CI fails when they are stale. Examples in docstrings and guides run as tests. Guides go in `docs/guides/`.
- **Other repositories.** Never file issues, post comments or open pull requests on any repository other than this one (cianoc/nami). For anything outside the project, write the text and give it to Cian to post.
