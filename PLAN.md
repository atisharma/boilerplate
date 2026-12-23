# PLAN — boilerplate

Use multiple local subagents in parallel for independent work; the model
server handles about four subagents per model. Isolate writers by file or
worktree, and require fresh-eyes review with a different local model family
before commits and merges.

## Current State

**Working:** The integration branch implements directed configuration changes,
TOML startup configuration without `/pi` or LLM endpoint defaults, optional
curl-based HTTP reranking with Python fallback, SSE event framing and incremental
delivery, signal status handling, a separate notty/zed full-screen TUI with safe
Markdown, asynchronous RPC, steering/image request shapes, cancellation, and
`/new`/`/resume` session switching, reranker provisioning policy, capability seams,
profile patches, bounded tool output, multi-item search metadata, pi
migration/context-edit semantics, persistent RPC, terminal client, durable usage
metrics, terminal colour/state labels, recoverable tool errors, explicit
read-write/read-only project attachment with canonical sandbox, session-directory
overlap checks, fork/import metadata, and `edit_file` confinement, atomic writes
with summaries, system prompts and early-context directories, named model/thinking
profiles, bounded nested subagents with depth/lineage controls and capability
metadata, graceful Ctrl-C generation cancellation for persistent RPC and terminal
clients, generic command web search with mwmbl, Mojeek, Kagi, command, and SearXNG
routing, the agentskills.io-aligned read-only skill catalogue using the
restricted YAML frontmatter subset, configurable
terminal prompts and multiline input, per-invocation subagent timeout overrides,
and confined model-facing memory tools with read-only session recall. Memory
supports read/write/search/edit/forget/delete and stable-ID scratchpad CRUD.
The stable skill catalogue is injected into CLI, RPC, and subagent system prompts.
Detailed model turns observe and durably store textual reasoning, emit RPC
thinking events, support terminal display toggles, and replay reasoning only when
registry compatibility requires it. The web surface is consolidated into
`web_search` and `fetch_content` with retained `responseId` retrieval. Automatic
and model-triggered compaction support registry context windows, `compact_context`,
RPC `compact`, `context_compacted`, and terminal `/compact`, with answer-only
estimates and summaries. Bounded multimodal content supports registry image
capabilities, RPC and terminal prompt images, safe projections, and the confined
`view_image` tool.

The persistent RPC server now supports bounded steering and follow-up queues,
active-run request handling, durable queued text/image delivery, queue clearing,
and cancellation cleanup. The full-screen TUI adds restrained role/layout
cues, an empty-state hint, streaming and scroll indicators, compact narrow
status, and pure offline LaTeX-to-Unicode fallback with source-preserving
malformed and code-boundary handling. The line terminal remains a simple
source-text prompt interface.

**Known broken:** None.

**Deferred:** Porting the pi judgement-based memory-maintenance prompt and
trigger remains deferred. Forgetting deletes entries directly, with recovery
from filesystem snapshots and Git history; automated TTL/expiry pruning and
dedicated audit records are intentionally not part of the design. Skill
resource restoration remains deferred; current skill reads are read-only
and report missing companions. Session tools remain separate. The web client
awaits an individual specification requirement. `@file` expansion and prompt
templates are skipped. Line-terminal Markdown rendering is future/deferred and
is not implemented; the line terminal currently renders text, readable
state/messages, and defensive JSON. The separate TUI renders Markdown. Pure
module wiring, configuration reconciliation, and hot reload are deliberately not
pursued: process restart is the reload mechanism, and the pure modules remain
tested prototypes.

**Tests:** Use the commands in `README.md`; do not maintain test-count indexes.

**Environment:** OCaml opam switch `default`. The 2026-12-22 quality-pass
integration branch is the merge source for `main`; `main` itself has not been
updated or pushed.

**Quality pass (2026-12-22):** The four reviewed branches are merged with
`--no-ff` on `feature/quality-integration-2026-12-22`. The full build, forced
OCaml tests, sandbox tests, Python unit tests, strict SPEC EARS lint,
shell/Python checks, and diff checks pass on the integration tip.

## Roadmap — planned, not implemented

The following items remain future work. Implemented system prompts, model and
thinking profiles, bounded nested subagents, skills, memory, and session recall
are not repeated here.

The early-context prompt directory and memory tools are implemented. Automatic
pi-mem daily-log and `contextMode` injection is intentionally outside the target;
no folder auto-scan parity with Pi core is claimed.

### Clients

- [ ] Line-terminal Markdown and math rendering remain deferred; the separate
  TUI renders both.
- [ ] Native Readline is not built in; external `rlwrap` remains optional.
- [ ] Add a web client only after an individual requirement is recorded in
  `SPEC.md`.

### Configuration lifecycle

- **Decision (2026-12-22):** Do not integrate the pure component,
  service-context, and profile-patch modules into the runtime, and do not add
  configuration reconciliation or hot reload. Process restart is already cheap
  and is the reload mechanism. The pure modules remain tested design prototypes;
  hot reload and untrusted plugins stay gated unless a concrete long-lived or
  plugin requirement defines provenance, isolation, approval, active-run
  coordination, and failure recovery.

### Deferred and optional work

- [ ] Port the pi judgement-based memory-maintenance prompt/skill and trigger
  later. Forgetting deletes entries directly, relying on filesystem snapshots
  and Git history for recovery; automated TTL or expiry-driven pruning and
  dedicated audit records are not part of the design. Optional frontmatter
  dates remain advisory if adopted, and the scratchpad remains flat.
- [ ] Skill resource restoration remains deferred; current skill reads are
  read-only and report missing companion resources.
- [ ] Session tools remain separate; optional consolidation is not implemented.
- [ ] `@file` expansion and prompt templates are skipped.

## Completed Goals

### Agent steering and follow-up — COMPLETED

- [x] Run RPC prompts on joined worker threads while preserving serialized
  output, run locking, cancellation, and single settlement.
- [x] Add bounded FIFO `steer`/`follow_up` queues, `clear_queue`, additive
  `streamingBehavior` prompt handling, and nested `pendingQueue` state.
- [x] Drain steering after tool and no-tool turns, defer follow-ups until pending
  work ends, and persist delivered text/images as durable user messages.
- [x] Reject active mutations and invalid images/models/queue overflow before
  acceptance; clear pending queues on cancellation or unwind.
- [x] Probe queued work atomically on the last allowed turn, returning an
  explicit max-turn error before persisting a reply or delivering queued input.
- [x] Make command-response write failures terminal and cover queue-state
  transitions with deterministic unit and threaded stress tests.
- **Verified:** Full build, forced OCaml tests including `test_steering_state`,
  sandbox tests, Python tests, strict EARS lint, and diff checks pass; the
  complete verification commands are listed in `README.md`.

### Multimodal images — COMPLETED

- [x] Parse registry `input` capabilities and reject image requests for text-only
  models before network execution.
- [x] Add bounded PNG/JPEG/WebP/GIF loading, canonical base64 validation,
  content-array persistence, safe projections, and base64-free compaction
  estimates and summaries.
- [x] Add RPC `images`, terminal and TUI `/image` staging/list/clear/pending
  behaviour, and the confined `view_image` tool with durable tool-result/image
  ordering.
- [x] Enforce tool allowlists for intercepted tools, validate context edits and
  content-valued appends, reject non-user images, and validate requests before
  automatic compaction as well as before model execution.
- **Verified:** Focused image, agent-loop, RPC, terminal, and real TUI vision
  tests pass; the complete verification commands are listed in `README.md`.

### Full-screen TUI — COMPLETED

- [x] Add the separate `tui` subcommand using notty 0.2.3 and zed 3.2.3 while
  preserving the simple line `terminal` behavior and existing RPC APIs.
- [x] Add safe Markdown/layout, a zed editor, asynchronous RPC reads, steering
  and follow-up requests, cancellation, bounded image staging, and session
  switching through `/new`, `/resume`, and `/compact`.
- [x] Add restrained transcript/editor/footer aesthetics, streaming and scroll
  cues, tiny-terminal clipping, and offline LaTeX rendering with documented
  currency and Unicode fallbacks.
- **Verified:** `dune build @all`, the full OCaml test suite including pure TUI,
  fake-RPC, and real-server integration tests, sandbox tests, Python unit tests,
  strict SPEC EARS lint, and `git diff --check` pass. The RPC server implements
  the shared vision and steering operations.

### Generation cancellation — COMPLETED

- [x] Add shared cancellation tracking and descendant termination for model,
  sandbox tool, and subagent children.
- [x] Cancel an active RPC prompt on SIGINT with exactly one aborted settlement
  whose error is `generation cancelled`; release the run lock and continue
  serving later requests.
- [x] Keep the persistent terminal alive on SIGINT, document `/help`, preserve
  valid partial JSONL state, and retain one-shot client signal behaviour.
- **Verified:** Process, RPC, and terminal regression tests pass, including
  model, tool, and subagent cancellation followed by a normal prompt. The
  terminal test covers survival and recovery; exact settlement counts are
  asserted by the RPC integration tests. Existing agent-loop and subagent
  suites, plus the full build, unit, sandbox, Python, strict EARS, and diff
  checks, also pass.

### Thinking observation and model-dependent replay — COMPLETED

- [x] Parse streaming and non-streaming reasoning separately from answer content,
  with thinking callbacks through detailed model, agent-loop, runner, and RPC
  paths.
- [x] Persist textual assistant reasoning additively, including tool-call turns,
  and replay it only for `requiresReasoningContentOnAssistantMessages`.
- [x] Add RPC `thinking_update`, additive `get_messages` reasoning metadata,
  terminal configuration/CLI/slash toggles, context-edit invalidation, and safe
  redacted/opaque handling.
- **Verified:** Focused parsing, replay, persistence, RPC, terminal, and review
  regression tests pass; the full verification commands are listed in README.md.

### Command-line search provider — COMPLETED

- [x] Add the operator-configured argv command provider with literal query and
  limit substitution, direct no-shell execution, bounded JSON results, and
  automatic, fan-out, and explicit provider routing.
- [x] Preserve mwmbl, Mojeek, Kagi, command, and SearXNG fallback order, include
  command in `all` when configured, and remove the provider-specific search
  integration.
- **Verified:** Command-provider, routing, configuration, and combined
  command-plus-HTTP-rerank tests pass.

### Report UX and skills — COMPLETED

- [x] Add configurable `> ` entry prompts, empty default assistant prefixes,
  multiline continuation, prompt-source state metadata, and updated tool-result
  summaries while retaining Ctrl-C and thinking controls.
- [x] Apply the reviewed skill diagnostics, project-based skill editing, and
  missing-memory-root behavior without adding a writable skill overlay.
- **Verified:** Prompt, skills, memory, terminal, RPC, and configuration tests
  pass.

### Per-call subagent timeout — COMPLETED

- [x] Validate positive per-invocation `timeout_seconds` overrides, keep them out
  of the process environment, and record the effective value in result details
  and summaries.
- **Verified:** Timeout, environment-isolation, tool-schema, profile, thinking,
  and combined subagent tests pass.

### Project attachment — COMPLETED

- [x] Add `--project DIR` and `--project-read-only DIR`, TOML/environment
  configuration, canonical validation, explicit CLI precedence, additive
  current-invocation metadata on create/fork/import, read-write/read-only
  sandbox binds, session-directory overlap rejection, project-aware `edit_file`
  confinement without a workspace requirement, and inherited RPC/subagent
  policy.
- [x] Preserve the isolated per-session workspace default and keep line-terminal
  Markdown deferred, the web client deferred, and pure module wiring and hot
  reload gated.
- **Verified:** Focused configuration, CLI, project, session, store, migration,
  tool, RPC/subagent inheritance, and real bubblewrap tests pass with the full
  verification suite.

### System prompts, profiles, subagent tools, and skills — COMPLETED

- [x] Add built-in/file-driven system prompts, deterministic early-context
  directories, and stable skill-catalogue injection into CLI, RPC, and subagent
  requests without durable system-message persistence.
- [x] Add named model/thinking profiles, default and CLI/RPC/subagent selection,
  strict registry thinking mapping, and durable effective usage/state metadata.
- [x] Add per-invocation subagent tool allowlists with default deny, filtered
  schemas, selected profiles, system prompts, and capability metadata.
- [x] Implement bounded nested subagent delegation with `max_depth`, strict
  lineage invariants, cycle rejection, fresh per-invocation timeout bounds at
  every level, descendant-tree TERM/KILL cleanup with process-group fallback,
  additive metadata, and depth-aware summaries.
- [x] Implement validated direct-directory and shared-tree symlink discovery,
  sorted catalogue entries with diagnostics, confined `SKILL.md` and resource
  reads, size bounds, and read-only `skill_list`/`skill_read` tools. The stable
  `Skills.catalogue_section` is included in system prompts; invalid-skill
  diagnostics remain available through `skill_list`.

### Memory management and session recall — COMPLETED

- [x] Implement confined model-facing memory read, write, search, exact edit,
  forget, confirmed delete, durable notes, and daily logs with missing-root
  initialization, confinement, per-target locking, atomic writes, and bounded
  summaries. Stale memory and scratchpad lock files require manual removal.
- [x] Implement read-only session list, search, and message recall across earlier
  sessions, subagent sessions, and workspace artifacts.
- **Verified:** Focused memory/recall, tool-schema, dispatch, summary, and
  combined integration tests pass with the full verification suite.

### Scratchpad CRUD — COMPLETED

- [x] Implement exactly `list`, `add`, `update`, and `remove` with stable IDs,
  generated IDs, field and position updates, single and bulk removal, and
  rejection of legacy actions.
- [x] Migrate legacy checkbox lines while preserving unrelated content, serialize
  cooperating processes with `.SCRATCHPAD.md.lock`, and write atomically.
  Stale lock files require manual removal; no automatic recovery is provided.
- **Verified:** Stable-ID, validation, missing-root, legacy, concurrent-process,
  schema, summary, and combined memory-dispatch tests pass.

### Web tool consolidation — COMPLETED

- [x] Keep exactly two model-facing web tools, `web_search` and `fetch_content`,
  with inline results and retained handles; remove `get_search_*` model tools.
- [x] Move retained search/fetch retrieval, pagination, and find modes into
  `fetch_content` through `responseId`, restore truncated handles, and preserve
  the human-facing CLI commands and schema-derived subagent allowlists.
- **Verified:** Focused tool, web, fetch, cache, summary, command-plus-rerank,
  retained-handle, and CLI compatibility tests pass.

### Automatic context compaction — COMPLETED

- [x] Add validated `contextWindow` registry metadata and automatic threshold
  compaction with `auto_compact`, `auto_compact_percent`, and
  `auto_compact_keep_user_turns` configuration.
- [x] Add unlocked compaction store operations, the model-facing `compact_context`
  tool, `context_compacted` RPC events, RPC `compact`, and terminal `/compact`.
- [x] Exclude assistant reasoning from estimates and summaries, preserve
  cancellation and thinking event ordering, and retain raw append-only history.
  Successful manual compaction also consumes the per-run automatic allowance.
- **Verified:** Focused compaction, thinking, RPC, terminal, store, configuration,
  and combined integration tests pass with the full verification suite.

### Rerank HTTP endpoint — COMPLETED

- [x] Add `[rerank] endpoint`, `endpoint_model`, and `endpoint_api_key` with
  environment mappings, curl request/response handling, validated
  loopback/private address pinning, bounded scores, and secret-safe temporary
  credential files.
- [x] Preserve the Python path when the endpoint is unset or empty, route web
  search through `Rerank.rank`, and cover endpoint and fallback behaviour with
  hermetic fake-curl tests.
- **Verified:** Focused rerank, web, and configuration tests pass; full
  verification commands are recorded in `README.md`.

### Directed configuration integration — COMPLETED

- [x] Absorb the directed model, turn-limit, and skills/memory changes into
  `SPEC.md` and integrate them into main.
- **Verified:** Main `bc884b9` passes the full verification suite.

### Configuration defaults cleanup — COMPLETED

- [x] Replace hard-coded `/pi` and LLM provider/model/endpoint defaults with a
  TOML configuration system, explicit model registry/model selection, and a
  testing binary copy.
- **Verified:** `Config` TOML parser/mapping/apply and CLI integration tests pass.
  Full build and tests pass: unit suite, sandbox tests, Python tests, strict spec
  lint, and diff checks. The testing copy `./boilerplate` will be created only
  after final verification and commit.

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
  `/tmp/boilerplate-process-fix`, `/tmp/boilerplate-sse-parse-fix`,
  `/tmp/boilerplate-sse-stream-fix`, and
  `/src/llms/boilerplate-worktree-b`.
- [x] Remove the obsolete `HANDOFF.md` entry from `.gitignore`.
- [x] Delete `/src/llms/boilerplate-coordination.md` and prune obsolete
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

## Phase 11: Remaining planned product increments (P3) — COMPLETED ON THE QUALITY-INTEGRATION BRANCH

- [x] Verify the CLI and RPC consumer paths expose incremental model deltas and
  preserve `agent_settled` state-reset guarantees.
  - **Verified:** RPC client callback and `run-tools --stream` implemented in
    `20ea9fd`, freshly reviewed and merged at `584c189`; new streaming tests and
    existing RPC settlement/message-update tests pass.
- [x] Define and implement bounded streaming truncation for tool output,
  replacing the post-capture-only limit where appropriate.
  - **Verified:** Commit `3902068`; integrated with the 2026-12-22 quality pass
    and covered by the full verification result above.
- [x] Define the multi-item structured-output shape and extend
  `includeContent` search metadata for multi-query/provider-array cases.
  - **Verified:** Commit `ed6432f`, merged at `ecf1ff5`; per-query `fetches`
    metadata, legacy fallback pinning, portable tests, and docs added.
- [x] Obtain fresh-eyes review and full verification for each increment.
  - **Verified on the integration branch:** Full build, forced OCaml tests,
    sandbox tests, Python tests, strict SPEC EARS lint, shell/Python checks,
    and `git diff --check` pass using the commands in `README.md`. The branch
    is the merge source for `main`; `main` remains unchanged until merge.
- [x] Add the optional operator-configured command-line search provider with
  JSON argv configuration, literal placeholders, bounded direct execution,
  JSON result parsing, and automatic, fan-out, and explicit routing.
  - **Verified on the integration branch:** Full build, forced unit suite,
    sandbox tests, Python script tests, strict SPEC lint, shell/Python checks,
    and diff checks pass with the quality-pass integration.

## Phase 12: Migration and clients (P3) — COMPLETED

- [x] Specify pi v1/v2 entry shapes and complete branch/context-edit semantics
  in `SPEC.md` before implementing migration.
  - **Verified:** Phase 12 contract and acceptance criteria committed at
    `bd9dcf7`; strict spec lint reports zero errors and warnings.
- [x] Implement migration with byte-preservation and golden-fixture tests.
  - **Verified:** Pure converter `6deed2e` with golden `v1_idless_dest_v1`
    and tracked fixtures `cd1ab00`; wiring/validation/guards/fork `dd8a7a3`
    and `67f5e1e`; context-edit operations `984bd6f`.
- [x] Freeze the RPC event surface, then add a terminal client.
  - **Verified:** Persistent RPC and terminal client `d992d33`, merged at
    `8156c20`; frozen request/event tests and terminal REPL tests pass.
- [ ] Add a web client only after an individual requirement is recorded in
  `SPEC.md`. Deferred: no such requirement exists, and the current scope
  explicitly keeps the web client out until one is written.

## Gated / do-not-build list

- Pure module wiring, configuration reconciliation, and hot reload are
  deliberately not pursued for the current process-restart architecture
  (2026-12-22). Hot reload remains blocked unless a concrete long-lived or
  plugin requirement defines lifecycle, security, provenance, isolation,
  approval, active-run coordination, and failure recovery.
- Untrusted plugins remain blocked without a trust and isolation model.
- No DeepSeek Harness or TypeScript Cordis runtime dependency without a separate
  runtime decision.
- No claims of revertible effects, reactive coeffects, observational
  equivalence, or system-wide composability without implementation and
  verification.
- Compensation/undo semantics for external side effects require an explicit
  contract when temporal composability is required.
