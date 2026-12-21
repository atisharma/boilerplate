# PLAN — ocaml-agent

B is retired. This is the sole writing session; use at most two local subagents
in parallel and keep fresh-eyes review with a different local model family.

## Current State

**Working:** The integration branch at `f84ebbf` passes the full build, unit
tests, sandbox tests, and diff checks. Directed configuration changes and the
SSE parser and process signal-status fixes are integrated.

**Known broken:** Incremental SSE delivery (`BUG-2026-12-21-1`) remains open.
The reranker provisioning decision (`ISSUE-2026-12-21-1`) remains open.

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
- [x] `BUG-2026-12-21-2`: handle SSE metadata, event boundaries, and multi-line
  data with tests. Committed `bafdebb`.
- [x] `BUG-2026-12-21-3`: correct process signal-status conversion and add a
  direct regression test. Committed `81bde95` and `09e2c65`.
- [x] Verify the `!command` credential shell-builtin behaviour. The pre-streaming
  code already ran credentials through `timeout`, so no shell-builtin regression
  was found; external binary execution is the documented existing behaviour.
- [x] Resolve `ISSUE-2026-12-21-1`: Ati decided explicit reranker weight
  provisioning through `scripts/fetch_rerank_model.py` is an allowed manual
  setup operation, while runtime search and reranking remain local.

## Phase 3: Review and merge (P0) — NOT STARTED

- [ ] Run the full build, unit tests, sandbox tests, and diff checks.
- [ ] Obtain fresh-eyes review with a different local model family.
- [ ] Merge the reviewed branch into main and resolve any integration conflicts.

## Phase 4: Final cleanup (P1) — NOT STARTED

- [ ] Remove B's worktree and merged feature branch.
- [ ] Delete `HANDOFF.md` and retire obsolete coordination artifacts.
- [ ] Sweep for stale `DESIGN.md`, `HANDOFF.md`, and B-worktree references.
- [ ] Run final verification and leave a clean committed state.
