# Conductor Workflow

[`AGENTS.md`](../AGENTS.md) is the authoritative workflow for this repository.
Follow its process tiers (**Full**, **Medium**, **Light**), track boundaries,
standing rules, and handoff rules at all times.

## Plans & Specs

- A Conductor track plan (`conductor/tracks/<track>/plan.md`) counts as a plan
  once approved by Cian.
- Design decisions go into `docs/superpowers/specs/`; any spec or design change
  requires Cian's approval and lands in the same commit or PR as its code.
- Never overwrite `AGENTS.md` or `CLAUDE.md`.
- One branch and one pull request per plan; never switch branches, rebase, or
  stash in a checkout another session is using.
- Before `/conductor:conductor-new-track` or `/conductor:conductor-implement`,
  check that `git branch --show-current` is a fresh plan branch cut from
  `upstream/main`, not `main`, `chore/conductor-setup` or a merged branch.

## Task Execution Loop

1. **Select & mark task:** Pick the next pending task in `plan.md` (`[ ]` → `[~]`).
2. **TDD:** Write failing Parachute tests first, verify failure, implement the
   minimal change, then refactor with tests green. Never weaken or skip a test;
   propose any new assertion on a measured number to Cian before adding it.
3. **Docs & examples:** Update docstrings (with runnable examples) for every
   exported symbol and regenerate reference docs with `lisp/patterns/test.sh docs`.
4. **Targeted verification while working; full suite before committing a task:**
   - Core/no-engine tests & doc tests: `lisp/patterns/test.sh`
   - Engine-backed player tests (after `make engine client`): `lisp/patterns/test.sh engine`
   - Reference freshness check: `lisp/patterns/test.sh docs` (verify `docs/reference/` is clean)
   - Garbage benchmark (when relevant): `lisp/patterns/test.sh bench`
5. **Real audio devices:** Agents never open a real audio device. Give Cian the
   exact command and what to listen/look for, then wait.
6. **Commit & push:** Commit each completed task on the plan's branch (mark it
   `[x]` with the short SHA). Push the branch when the plan is ready for review
   or when Cian asks. Cian reviews the plan before work starts and the pull
   request at the end; never push to `main`.

## End-of-Plan Gate

- Passes on macOS, then the Linux check in the OrbStack Ubuntu VM (`nami-linux`) on a fresh clone of the plan branch:
  ```bash
  NAMI_REPO="${NAMI_REPO:-$(git rev-parse --show-toplevel)}"
  orb -m nami-linux bash -c "export PATH=\"\$HOME/tools/odin-linux-arm64-nightly+2026-12-01:\$HOME/sbcl/bin:\$PATH\"; export SBCL=\"\$HOME/sbcl/bin/sbcl\"; rm -rf ~/nami-check && git clone -b <branch> \"$NAMI_REPO\" ~/nami-check && cd ~/nami-check && tools/linux-check.sh && lisp/patterns/test.sh && lisp/patterns/test.sh engine"
  ```
  then CI (`.github/workflows/patterns.yml` and `.github/workflows/ci.yml`).
- One Claude whole-branch review before merging.
- Cian merges pull requests; PR description records what was done, what moved
  between plans, any spec notes, and any minimal edits to shared files.
