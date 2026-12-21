# PLAN — ocaml-agent

B is retired. This is the sole writing session; use at most two local subagents
in parallel and keep fresh-eyes review with a different local model family.

## Current State

**Working:** Main `bc884b9` passes the full build, unit tests, sandbox tests,
and diff checks. Directed model, turn-limit, and skills/memory configuration
changes are integrated.

**Known broken:** The B integration candidate was blocked by the four defects
in `bugs/`. B's branch also contains reranker changes that have not been merged.

**Tests:** Use the commands in `README.md`; do not maintain test-count indexes.

**Environment:** OCaml opam switch `default`.

## Completed Goals

### Directed configuration integration — COMPLETED

- [x] Absorb the directed model, turn-limit, and skills/memory changes into
  `SPEC.md` and integrate them into main.
- **Verified:** Main `bc884b9` passes the full verification suite.

## Phase 1: Workspace and contract tidy (P0) — IN PROGRESS

### Goal

Make the repository documentation and transient state match the absorbed
architecture and the sole-writing-session workflow.

- [x] Create `PLAN.md` and file the verified defects in `bugs/`.
- [x] Absorb the remaining `DESIGN.md` rationale, judgement limits, gated
  targets, and sources into `SPEC.md` and `README.md`.
- [x] Delete `DESIGN.md` after absorption and remove stale references.
- **Verified:** Commits `1a38b22` and `bbf3688`; strict spec lint reports zero
  errors and warnings.
- [ ] Delete the ignored `HANDOFF.md` after the plan and defect records are
  merged into main.

## Phase 2: Integration and defect fixes (P0) — IN PROGRESS

### Goal

Integrate main with B's branch, preserve the directed fixes, and resolve the
blocking defects with regression tests.

- [x] Commit the main-to-B integration merge after validation.
- **Verified:** Merge commit `1a38b22`; the full suite passed after the
  runtime-safe reranker test correction.
- [ ] `BUG-2026-12-21-1`: deliver SSE deltas incrementally and add a delayed-chunk
  timing test.
- [ ] `BUG-2026-12-21-2`: handle SSE metadata, event boundaries, and multi-line
  data with tests.
- [ ] `BUG-2026-12-21-3`: correct process signal-status conversion and add a
  direct regression test.
- [ ] Verify the `!command` credential shell-builtin behaviour and file a defect
  if the regression is confirmed.
- [ ] Resolve `ISSUE-2026-12-21-1` before merging B's reranker provisioning
  commits; the download helper needs an explicit network-contract decision.

## Phase 3: Review and merge (P0) — NOT STARTED

- [ ] Run the full build, unit tests, sandbox tests, and diff checks.
- [ ] Obtain fresh-eyes review with a different local model family.
- [ ] Merge the reviewed branch into main and resolve any integration conflicts.

## Phase 4: Final cleanup (P1) — NOT STARTED

- [ ] Remove B's worktree and merged feature branch.
- [ ] Delete `HANDOFF.md` and retire obsolete coordination artifacts.
- [ ] Sweep for stale `DESIGN.md`, `HANDOFF.md`, and B-worktree references.
- [ ] Run final verification and leave a clean committed state.
