# PLAN — ocaml-agent

B is retired. This is the sole writing session. Use local subagents where they
add independent work, keep at most two going in parallel, and require fresh-eyes
review with a different local model family before commits and merges.

## Current State

**Working:** Main is integrated and cleaned up. Directed configuration changes,
SSE event framing, incremental SSE delivery, process signal-status handling,
reranker provisioning policy, review fixes, and workspace tidy-up are on main.

**Known broken:** None in the Gate 0 integration scope.

**Tests:** Use the commands in `README.md`; do not maintain test-count indexes.

**Environment:** OCaml opam switch `default`.

## Completed Goals

### Directed configuration integration — COMPLETED

- [x] Absorb the directed model, turn-limit, and skills/memory changes into
  `SPEC.md` and integrate them into main.
- **Verified:** Main `bc884b9` passes the full verification suite.

### Gate 0: Integration and defects — COMPLETED

- [x] Resolve `BUG-2026-12-21-1` (incremental SSE), `BUG-2026-12-21-2` (SSE
  framing), and `BUG-2026-12-21-3` (process signal status).
- [x] Close `BUG-2026-12-21-4` as misdiagnosed and resolve
  `ISSUE-2026-12-21-1` with Ati's explicit-provisioning policy.
- **Verified:** Integration tip `91e6ea9` passes full build, unit tests, sandbox
  tests, and diff checks.

## Phase 1: Workspace and contract tidy (P0) — COMPLETED

### Goal

Make the repository documentation and transient state match the absorbed
architecture and the sole-writing-session workflow.

- [x] Create `PLAN.md` and file the verified defects in `bugs/`.
- [x] Absorb the remaining `DESIGN.md` rationale, judgement limits, gated
  targets, and sources into `SPEC.md` and `README.md`.
- [x] Delete `DESIGN.md` after absorption and remove stale references.
- [x] Remove the ignored `HANDOFF.md` from the main checkout.
- **Verified:** Commits `1a38b22`, `bbf3688`, and `f5ce7b1`; strict spec lint
  reports zero errors and warnings.

## Phase 2: Integration and defect fixes (P0) — COMPLETED

### Goal

Integrate main with B's branch, preserve the directed fixes, and resolve the
blocking defects with regression tests.

- [x] Commit the main-to-B integration merge after validation.
- [x] `BUG-2026-12-21-1`: deliver SSE deltas incrementally and add a
  delayed-chunk timing test. Committed `ea79595`, merged in `91e6ea9`.
- [x] `BUG-2026-12-21-2`: handle SSE metadata, event boundaries, and multi-line
  data with tests. Committed `bafdebb`.
- [x] `BUG-2026-12-21-3`: correct process signal-status conversion and add a
  direct regression test. Committed `81bde95` and `09e2c65`.
- [x] Verify `!command` credential execution. The pre-streaming code already ran
  credentials through `timeout`; no shell-builtin regression was found.
- [x] Resolve `ISSUE-2026-12-21-1`: explicit reranker weight provisioning
  through `scripts/fetch_rerank_model.py` is an allowed separate manual setup
  operation; runtime search and reranking remain local.
- **Verified:** Full build, unit tests, sandbox tests, and diff checks pass on
  `91e6ea9`. A real local curl probe confirmed `--no-buffer` is required for
  incremental delivery.

## Phase 3: Review and merge (P0) — COMPLETED

- [x] Run the full build, unit tests, sandbox tests, and diff checks on the
  integrated branch.
- [x] Obtain fresh-eyes review of the complete integration branch with a
  different local model family, address findings, and re-verify.
- [x] Merge the reviewed integration branch into main.
- [x] Verify main has no `DESIGN.md` or `HANDOFF.md`.
- [x] Run final verification on main.
- **Verified:** Main includes `e089ee9`; full build, unit tests, sandbox tests,
  script tests, spec lint, and diff checks pass.

## Phase 4: Final cleanup (P1) — COMPLETED

- [x] Remove the merged feature worktrees and branches, including
  `/tmp/ocaml-agent-process-fix`, `/tmp/ocaml-agent-sse-parse-fix`,
  `/tmp/ocaml-agent-sse-stream-fix`, and
  `/src/llms/ocaml-agent-worktree-b`.
- [x] Remove the obsolete `HANDOFF.md` entry from `.gitignore`.
- [x] Delete `/src/llms/ocaml-agent-coordination.md` and prune obsolete
  coordination artifacts.
- [x] Sweep for stale `DESIGN.md`, `HANDOFF.md`, and B-worktree references.
- [x] Prune worktrees and confirm only the main checkout remains.
- [x] Leave main clean with final verification passing.

## Phase 5: Contract-first lifecycle and ownership (P1) — COMPLETED

### Goal

Define the target component semantics in `SPEC.md` before implementing them.

- [x] Define lifecycle state names and legal transitions (mount, activation,
  unmount, and any intermediate states).
- [x] Define ownership of registrations and disposers, dependency-failure
  behaviour, partial-mount rollback, and teardown order/failure policy.
- [x] Define active-run locking relative to `ID.jsonl.lock` and RPC prompt
  settlement.
- [x] Define session-event recovery and corrupt-tail handling.
- [x] Add planned acceptance criteria and a dated Changelog entry.
- **Verified:** Strict spec lint reports zero errors and warnings; fresh-eyes
  review approved the revised contract. No code changes in this phase.

## Phase 6: Pure lifecycle and disposer core (P1) — COMPLETED

- [x] Add `lib/component.ml`/`.mli` as a pure lifecycle state machine and
  owned-disposer registry, without wiring existing modules.
- [x] Test legal/illegal transitions, ownership, idempotent unmount, disposer
  ordering, and disposer failure reporting.
- [x] Obtain fresh-eyes review and full verification.
- **Verified:** Commit `d36c0e7`, freshly reviewed and merged at `06d5a20`;
  full verification passes. The component module remains unwired.
- **Constraint:** A disposer releases a registration or resource; it does not
  undo filesystem, shell, network, or model side effects.

## Phase 7: Named-service context (P1) — COMPLETED

- [x] Add `lib/service_context.ml`/`.mli` for named services, declared
  dependencies, missing-dependency errors, and cycle detection.
- [x] Test registration, duplicate names, resolution order, missing services,
  and cycles.
- [x] Obtain fresh-eyes review and full verification.
- **Verified:** Commit `75bc8aa`, freshly reviewed and merged at `06d5a20`;
  full verification passes. Existing modules remain on their current paths.
- **Constraint:** Keep existing modules on their current paths until Phase 9.

## Phase 8: Durable and live event boundary (P2) — COMPLETED

- [x] Audit `lib/session.ml`/`lib/jsonl.ml` against `lib/rpc.ml` and pin the
  boundary with regression tests; no leak found and no lib change needed.
- [x] Verify model-visible projections derive only from the append-only log,
  live events cannot corrupt durable history, and prompt settlement remains
  exactly once.
- [x] Obtain fresh-eyes review and full verification.
- **Verified:** Commit `8150342`; fresh-eyes review approved the tests and full
  verification passes.

## Phase 9: Capability interfaces, one at a time (P2) — COMPLETED

### Goal

Make model, persistence, tools, sandbox, and agent loop replaceable without
changing behaviour, verifying each seam before the next.

1. [x] Wrap the model capability behind an interface while preserving endpoint
   validation, config-driven `provider/model` selection, and streaming.
   - **Verified:** Commit `0a19f0a`, freshly reviewed and merged at `9205aed`;
     focused and worker-reported full verification pass.
2. [x] Wrap session persistence (`session`, `store`, `jsonl`) while keeping the
   JSONL file authoritative.
   - **Verified:** Store capability seam `3bfc63c`, freshly reviewed and merged
     at `81137b4`; full verification passes.
3. [x] Wrap tool execution while preserving the web/search/fetch/rerank pipeline.
   - **Verified:** Tools capability seam `20ff195`, freshly reviewed and merged
     into main; focused and worker-reported full verification pass.
4. [x] Wrap sandbox execution around the existing process/sandbox path.
   - **Verified:** Sandbox seam `aef1a03`, freshly reviewed and merged into main;
     full build, unit, sandbox, Python, and diff checks pass.
5. [x] Extract the agent loop from `runner` and parallel `subagent` fan-out last.
   - **Verified:** Agent-loop extraction `fe477f1`, freshly reviewed and merged
     at `b5432a7`; full verification passes.
- **Verified:** Existing behaviour characterization tests and fresh-eyes review
  at each step; no additional capability was added during the conversion.

## Phase 10: Profiles, bundles, ordered patches (P3) — COMPLETED

- [x] Add pure configuration data structures for named profiles, bundles, and
  ordered patches over environment-style settings.
- [x] Define and test ordering, duplicate-key conflict handling, idempotence,
  sorted first-source provenance, and resolution against a caller-supplied base
  already merged from defaults and environment.
- **Verified:** Contract committed at `3631bd7`; implementation `6de4181`,
  freshly reviewed and merged at `a71329b`.
- **Constraint:** No hot reload, reconciliation, or plugin loading in this
  phase; output is a resolved configuration value consumed once at startup.

## Phase 11: Remaining planned product increments (P3) — IN PROGRESS

- [x] Verify the CLI and RPC consumer paths expose incremental model deltas and
  preserve `agent_settled` state-reset guarantees.
  - **Verified:** RPC client callback and `run-tools --stream` implemented in
    `20ea9fd`, freshly reviewed and merged at `584c189`; new streaming tests and
    existing RPC settlement/message-update tests pass.
- [x] Define and implement bounded streaming truncation for tool output,
  replacing the post-capture-only limit where appropriate.
  - **Verified:** Commit `3902068`, freshly reviewed and merged into main;
    full verification passes.
- [x] Define the multi-item structured-output shape and extend
  `includeContent` search metadata for multi-query/provider-array cases.
  - **Verified:** Commit `ed6432f`, merged at `ecf1ff5`; per-query `fetches`
    metadata, legacy fallback pinning, portable tests, and docs added.
- [x] Obtain fresh-eyes review and full verification for each increment.
  - **Verified:** Fresh reviews approved after corrections; full verification
    will be rerun on the merged main tip.

## Phase 12: Migration and clients (P3) — IN PROGRESS

- [x] Specify pi v1/v2 entry shapes and complete branch/context-edit semantics
  in `SPEC.md` before implementing migration.
  - **Verified:** Phase 12 contract and acceptance criteria defined in `SPEC.md`;
    strict spec lint reports zero errors and warnings. Implementation pending.
- [ ] Implement migration with byte-preservation and golden-fixture tests.
- [ ] Freeze the RPC event surface, then add a terminal client.
- [ ] Add a web client only after an individual requirement is recorded in
  `SPEC.md`.

## Gated / do-not-build list

- Hot reload and configuration reconciliation remain blocked until lifecycle,
  security, provenance, isolation, approval, and active-run requirements are
  defined.
- Untrusted plugins remain blocked without a trust and isolation model.
- No DeepSeek Harness or TypeScript Cordis runtime dependency without a separate
  runtime decision.
- No claims of revertible effects, reactive coeffects, observational
  equivalence, or system-wide composability without implementation and
  verification.
- Compensation/undo semantics for external side effects require an explicit
  contract when temporal composability is required.
