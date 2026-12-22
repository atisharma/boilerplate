# Specification: ocaml-agent

A file-backed OCaml agent CLI with inherited memory, local models, and Unix tools.

## Problem

### Context

The workspace needs an OCaml agent that inherits pi-style skills, pi-mem, and searchable sessions without cloning pi or writing to pi's stores.

### Impact

A custom runtime and storage format would lose existing memory and make context management and sandbox behavior harder to verify.

## Solution

### Approach

Use one authoritative JSONL file per session, a small Unix CLI, config-driven OpenAI-compatible model endpoints, read-only memory inputs, and per-session sandboxes. Markdown and model context are derived projections, never authoritative copies.

### Target component architecture

The from-scratch direction, adopted on 2026-12-21, uses a Cordis-style component architecture. DeepSeek Harness is built on Cordis and makes model adapters, tools, session persistence, sandboxes, and the agent loop replaceable plugins; this is rationale, not a dependency. The target uses explicit mount, activation, and unmount lifecycle states; a shared context of named services with declared dependencies; reversible registrations with owners and disposers; typed durable and live events; and declarative profiles, bundles, and ordered configuration patches.

Model, tool, session persistence, sandbox, and agent-loop capabilities are intended to be replaceable through capability interfaces. This is a target direction, not a claim that the current modules already provide lifecycle or composition mechanisms. The current JSONL session, derived context, and separate model, tool, storage, and sandbox modules remain the implementation baseline until a separately reviewed architecture change lands.

Agents may choose among these design features while preserving the invariants and recording every contract change in this specification. Configuration reconciliation is a gated target alongside hot reload; neither is enabled until lifecycle and security requirements are defined. Implementation uses the worktree, review, and commit process.

### Sources

- https://arxiv.org/abs/2608.25512
- https://github.com/deepseek-ai/deepseek-harness/
- https://github.com/deepseek-ai/deepseek-harness/blob/master/docs/architecture.md
- https://github.com/deepseek-ai/deepseek-harness/blob/master/docs/cordis-primer.md
- https://github.com/deepseek-ai/deepseek-harness/blob/master/SAFETY.md

### Key Concepts

- **Session**: one JSONL file with a versioned header and `id`/`parentId` entry tree.
- **Projection**: active-branch, compacted-context, and Markdown views derived from raw entries.
- **Workspace**: the only writable data tree for one session's tools.
- **Reranker**: a local cross-encoder loaded only from a configured weights directory, invoked once per non-empty web search.
- **Component**: a replaceable unit with an explicit lifecycle and owned registrations.
- **Service context**: named services with declared dependencies.
- **Disposer**: releases a registration or resource without implying undo of external side effects.
- **Durable event**: an append-only session event.
- **Live event**: a transient agent or capability event.
- **Profile or bundle**: declarative composition through ordered configuration patches.

### Alternatives Considered

- Incremental Cordis feature adoption was rejected because the from-scratch direction supersedes it.
- Depending on DeepSeek Harness or the TypeScript Cordis runtime was rejected without a separate runtime decision.
- Treating a disposer as an undo mechanism was rejected because external side effects require explicit compensation or undo semantics.

## Contract

### Interface

```text
ocaml-agent [--session-dir DIR] <command> ...
```

Commands include session creation, append/continue, model run and tool run, display/page/search, fork/rollback/compact, pi import, skill and pi-mem reads, and web search.

### Constraints

- The JSONL file is authoritative. Existing entries are never rewritten or deleted.
- Markdown is generated only for display and is never parsed back into a session.
- Skills and memory inputs are read-only. `OCAML_AGENT_SKILLS` and `OCAML_AGENT_MEMORY` select their roots, defaulting to `./skills` and `./memory`; `OCAML_AGENT_PI_MEM` is renamed to `OCAML_AGENT_MEMORY`.
- Existing pi JSONL inputs remain read-only, and paths are confined to their configured roots.
- Model selection is config-driven. `provider_model` must use `provider/model` format and name a configured provider and model. Model base URLs, including model-specific overrides, must resolve only to loopback or private-network addresses and are pinned to validated addresses at request time.
- `OCAML_AGENT_MAX_TURNS` configures the tool-loop turn limit. It defaults to 20 and must be a positive integer.
- Model requests use OpenAI-compatible SSE streaming (`stream: true`). Configured endpoints MUST terminate streams with a `[DONE]` data event, and each streamed choice MUST include a `delta` object. Text deltas emit live `message_update` events as they arrive; `message_end` carries the final assistant reply and is not emitted for intermediate tool-call turns; exactly one `agent_settled` ends a prompt.
- Credentials are never logged. Leading `!command` credentials run at request time with shell metacharacters rejected.
- The JSONL, read-only-input, workspace, network, credential, and endpoint constraints in this section remain invariant under the target architecture, except for a separately specified workspace exception or a deliberate endpoint-contract change.
- The target component architecture MUST define component ownership, dependency failure, teardown, active-run locking, and session-event recovery in the contract and tests before implementation.
- Durable session events and live agent or capability events MUST remain distinct. Model-visible context MUST be derived only from the append-only session log.
- A disposer MUST NOT be described as undoing filesystem, shell, network, or model side effects. External side effects require explicit compensation or undo semantics when temporal composability is required.
- The project MUST NOT depend on DeepSeek Harness or the TypeScript Cordis runtime without a separate runtime decision. Each product feature, such as the Web UI, MCP integrations, plugin marketplace, or approval flows, requires an individual requirement.
- Untrusted plugins and hot reload MUST NOT be enabled without provenance, isolation, approval, and active-run coordination.
- Configuration reconciliation and hot reload MUST NOT be enabled until lifecycle and security requirements are defined.
- The target architecture MUST NOT claim revertible effects, reactive coeffects, observational equivalence, or system-wide composability guarantees without implementation and verification.
- Compaction preserves raw history and changes only the model-visible projection.
- The `web_search` tool accepts either `query` or `queries` as an array of strings or a JSON array string. A JSON array string in `query` is expanded into multiple queries. `provider` accepts `auto`, `all`, one provider name, a comma-separated list, or a JSON array string. Multiple queries run sequentially and report errors per query; an empty query list is rejected. `numResults` defaults to 5 results and accepts values from 1 to 20. For provider `all`, the limit is applied after fan-out and URL deduplication. `domainFilter` accepts an array or JSON array string of domains, with exact-host and subdomain matching; a leading `-` excludes a domain. Invalid entries are ignored, matching pi’s domain normalization. SearXNG requests include corresponding `site:` and `-site:` query terms while reranking retains the original query. `recencyFilter` accepts `day`, `week`, `month`, or `year` only with explicit `provider=searxng`, and is sent as SearXNG’s `time_range` parameter; automatic routing rejects it explicitly, and other providers in a provider array report per-provider errors. Filtering is applied before fallback so an empty filtered result set can trigger the next provider. `provider` accepts `auto`, `all`, one of `mwmbl`, `mojeek`, `kagi`, `ddg`, and `searxng`, or an array of those names; `all` fans out to mwmbl, Mojeek and Kagi when their keys are configured, and SearXNG; DuckDuckGo is excluded as an explicit-only provider, and per-provider errors are retained; explicit selection does not fall back to an unlisted engine. Provider arrays fan out sequentially to every listed provider, and `auto` cannot be combined with provider names.
- Web search tries keyless mwmbl first, then Mojeek when `MOJEEK_API_KEY` is configured, then Kagi when `KAGI_API_KEY` is configured, then keyless DuckDuckGo, and finally SearXNG. Kagi is paid and is used only when explicitly configured; its bearer token is kept in a temporary curl config file rather than process arguments. Mojeek credentials are kept in a temporary curl config file rather than process arguments. DuckDuckGo HTML is normalized by `OCAML_AGENT_DDG_PYTHON` and `OCAML_AGENT_DDG_SCRIPT`. If either is unset, DDG is skipped with a `ddg: not configured` note; `OCAML_AGENT_DDG_TIMEOUT` defaults to 30 seconds. Web reranking uses the configured cross-encoder. `OCAML_AGENT_RERANKER_MODEL` names the local weights directory, defaulting to `./models/cross-encoder/ms-marco-MiniLM-L6-v2`; weights are provisioned into that directory by the separate manual script `scripts/fetch_rerank_model.py` and are never fetched during a search. Model-score order is primary, original position breaks ties, and lexical ranking is not a fallback.
- `web_search` supports `includeContent: true` for single or multiple queries and single or multiple providers. It fetches selected result URLs through the existing fetcher and appends retained content, with per-query and per-provider errors.
- `fetch_content` accepts either `url` or `urls` as an array of strings or a JSON array string. A JSON array string in `url` is also expanded. Multiple URLs are fetched sequentially and report errors per URL; an empty URL list is rejected. `Fetch.details` and `Fetch.details_for_results` expose pi-shaped response and per-URL metadata. `Fetch.combined_details_for_results` stores combined content and supplies a combined response ID. `Tools.combined_search_details` combines per-query results and errors with combined search and fetch IDs. `Tools.execute_with_models_detailed` aggregates metadata for multi-query and provider-array searches. Tool-result details are stored in session JSONL, included in RPC `get_messages`, and emitted as RPC `tool_result` events during prompts. Prompt execution converts exceptions into `agent_settled` errors, always resets prompt state, and emits at most one settlement event.
- Shell and file tools run in the session workspace with no shared network or host environment.
- Web search and fetching use an explicit network exception with query-only egress and no workspace data; runtime reranking uses only provisioned local weights and never downloads. Explicit reranker weight provisioning through `scripts/fetch_rerank_model.py` is a separate manual setup operation and may download weights into the configured local directory. Fetching accepts only public IPv4 destinations, pins curl to validated addresses, and rejects redirects in this checkpoint.
- The Python interpreter, reranker script, and weights directory are configurable and validated when reranking is invoked. Sandbox paths must be absolute and validated; the reranker weights directory is validated for weights. Timeouts and output limits apply.
- Malformed search entries are skipped with engine notes while raw JSONL is preserved.
- Expected input, I/O, model, and tool failures return explicit errors. Invalid invariants raise.

### Component lifecycle and ownership

These rules define the target component contract before implementation; the current flat modules remain the baseline until a separately reviewed implementation lands.

- Component states are exactly `unmounted`, `mounting`, `mounted`, `active`, `deactivating`, `unmounting`, and `failed`. Legal transitions are `unmounted -> mounting`, `mounting -> mounted`, `mounting -> failed`, `mounted -> active`, `mounted -> failed`, `mounted -> unmounting`, `active -> deactivating`, `deactivating -> mounted`, `failed -> unmounting`, `unmounting -> unmounted`, and `unmounting -> failed`. Any other transition, including direct `active -> unmounting`, `failed -> mounting`, or re-mounting an already mounted component, MUST raise as an invalid invariant. Deactivation performs no user work and releases no registrations; it cannot fail except through an invariant violation that raises, and it does not dispose owned registrations.
- A component owns only registrations and resources created during `mounting`, during an activation attempt, or while `active`; its parent or host owns the component. A component MUST NOT dispose another component's registrations. Registration and resource disposers MUST run in reverse registration order, exactly once per registration, during failed-mount rollback, failed-activation rollback, and unmounting. Once a disposer runs, that registration is marked disposed so a later `failed -> unmounting -> unmounted` transition does not run it again; a second unmount from `unmounted` is an invalid transition. A failed disposer MUST NOT stop remaining disposers. Report the first disposer error encountered in reverse execution order; for failed mount or activation, the original failure is primary and any disposer error is reported alongside it.
- A failed mount, failed activation, or completed unmount MUST release only resources owned by that component. It MUST NOT remove pre-existing files or registrations. A session creation, fork, or import that creates a new file and then fails MUST report the error and delete only the new file or directories proven created by that call; pre-existing session files and entries are never removed or rewritten.
- Mount MUST resolve declared dependencies in declared order before transitioning or registering its own services. A missing, failed, or non-`active` dependency MUST fail the mount before registration, leaving the component `unmounted`, without tearing down dependencies. If mounting fails after some registrations, only this component's registrations are rolled back and the component enters `failed`. Activation checks every dependency before running activation work or registering anything; an unavailable dependency leaves the component `mounted`. If activation's own work fails, roll back all registrations owned by this component in reverse order and enter `failed` through `mounted -> failed`. The host MUST deactivate or unmount dependents in reverse dependency order before unmounting their dependencies; a dependency MUST NOT be unmounted while an active dependent still declares it.
- `ID.jsonl.lock` is the only session lock file; `Store.with_lock` uses it for per-append locking, and `Store.with_run_lock` holds it with blocking `Unix.lockf F_LOCK`, releasing it in `finally`, as the cross-process active-run lock. `prompt_active` is an in-process display flag only. The runner holds the run lock through reads, model calls, tool execution, and unlocked appends; `*_unlocked` appends are only valid inside that lock. No timeout or try-lock policy is added without a separate contract change; the RPC pre-lock read remains advisory and prompt settlement remains exactly once.
- Durable events are JSONL entries appended through `Store`. Live event envelopes (`message_start`, `message_update`, `message_end`, RPC `tool_result`, `agent_settled`, `response`) are never persisted or replayed. A durable tool-result entry or assistant turn entry that carries the same payload is stored separately in JSONL and projected only from that log; the live `message_end` envelope does not itself persist.
- Session parsing is fail-closed: malformed lines, missing or duplicate ids, invalid headers, bad parents, cycles, and invalid rollback, compaction, or context-edit records MUST make the session unusable for reads and appends until explicit recovery. Components depending on a failed session store MUST remain unmounted or `failed` rather than activate with partial context. No recovery operation may silently skip lines, truncate a tail, or rewrite the original file; explicit recovery MUST preserve original bytes byte-for-byte, report the failing line and offset, and write any rebuilt session to a new file from a prefix that re-validates end to end. A failure in the header or first line means no valid prefix exists and recovery MUST report failure while leaving the original untouched.

### Profiles and ordered configuration patches

These rules define the target pure configuration layer; they do not add hot reload, configuration reconciliation, plugin loading, or process environment mutation.

- Profiles and bundles are pure declarative configuration data over environment-style key/value assignments. The module performs no process environment reads or writes and no I/O; a resolved configuration value is consumed once at startup by a later wiring phase.
- A profile is a named ordered patch of assignments. A bundle is a named ordered list of definition names referring to profiles or bundles. Profiles and bundles share one namespace. Names and profile patch keys are validated at definition time: empty or whitespace-only names, duplicate names, and keys that are empty, contain whitespace or control characters, or contain `=` MUST return explicit errors; defining a duplicate MUST leave the input registry unchanged. Within one profile, repeated assignments to the same key with identical values are allowed, while differing values MUST be rejected at definition time naming the key and profile without echoing values.
- Resolution takes a caller-supplied base assignment list, already merged from defaults and environment by the caller, and selected definition names. The layer does not own defaults or empty-string semantics. Base keys are validated before expansion; identical duplicate base entries deduplicate, while differing base values for one key MUST error naming the key without echoing values.
- Selection expands depth-first in declared order. Unknown definition names MUST error. Ancestor-stack cycles MUST error with the cycle path; diamond references are allowed and re-expand the shared definition. Each profile patch is applied in its validated assignment order without silently collapsing differing duplicate keys.
- Folding expanded assignments over the base: an absent key is inserted with source `Definition name`; an identical key/value keeps the existing first source; a differing value overrides a `Base` entry with the definition as source; differing values from two definitions MUST error naming the key and both definitions and MUST NOT include either value. Resolution errors and logs MUST NOT echo assignment values.
- Resolved entries are unique, sorted by key with `String.compare`, and carry first-source provenance. Repeated selection of the same profile and diamond expansion are idempotent when each repeated assignment has the same value; an empty selection, patch, or bundle returns the sorted deduplicated base. `get` and environment-list conversion are deterministic views of the resolved value.

### Streaming clients

- `Rpc.client_with_callback` invokes its `on_line` callback for each complete server output line as it is read, before the server process exits. Live callback delivery is uncapped; the returned transcript retains the 1 MiB cap and `\n[output truncated]` marker, and `check_response` validates that capped transcript. The existing `Rpc.client` signature and behaviour are preserved.
- The `rpc-client` CLI prints each callback line once with a newline and flush, and MUST NOT re-print the returned transcript after the client returns.
- `run-tools --stream` prints model text deltas as they arrive, flushing each delta, and MUST NOT print a second copy of the final reply; durable session appends, exit status, and error handling remain identical to non-streaming `run-tools`. Supplying `--stream` without id, provider model, and prompt is an explicit error. Non-streaming `run-tools` behaviour is unchanged.

### Bounded tool output

- Tool output capture bounds stdout and stderr independently to 1_048_576 bytes per stream. When a stream exceeds the bound, retain the first `1_048_576 - length(marker)` bytes cut back to a valid UTF-8 boundary and append `\n[output truncated]`, so the retained stream is at most the bound. Output exactly at the bound is not truncated.
- Truncation sets `Tool.output.truncated = true`, preserves the command's real exit status (including signal termination and timeout), returns `Ok`, and continues draining the child without killing it for output size alone. Aggregating tool surfaces propagate the truncated flag from their inputs and local bounds.

### Errors

Invalid paths, malformed JSONL or tool payloads, lock failures, model failures, reranker failures, and sandbox failures are reported to the caller. No partial result is presented as complete.

## Verification

### Acceptance Criteria

- Creating, appending, reading, forking, rolling back, and compacting a session preserves raw history and produces the expected active and model-visible projections.
- Existing pi JSONL input remains byte-for-byte unchanged during import.
- Skill and pi-mem reads reject lexical and symlink escapes.
- Each configured local model completes a chat turn and a model-driven shell/file tool turn.
- Web search applies endpoint validation, bounded result processing, and neural reranking without losing raw results. `Web.search_details` and `Tools.execute_with_models_detailed` expose pi-shaped `responseId`, `fetchId`, query, provider, and result metadata for detailed searches; Single `includeContent` searches populate `fetchId` with the combined retained content ID. Multi-query or provider-array `includeContent` details keep first-seen query order, execution-order results, sorted unique providers, and joined per-query errors; each query with at least one fetch attempt carries a `fetches` object built with `Fetch.combined_details_for_results` containing its per-URL content or error and `responseId`, while top-level `responseId` and `fetchId` remain unchanged and the single-query/single-provider `Web.search_details_with_fetch` shape is unchanged.
- Fetching downloads bounded HTML from public IPv4 destinations and converts it to plain text with pandoc. Redirects are rejected in this checkpoint.
- Search and fetch results are cached as JSON files under `OCAML_AGENT_SEARCH_CACHE`. Cache writes are best-effort and parent directories are created recursively. `get_search_results` retrieves a prior search, and `get_search_content` pages through or finds retained fetched text. Find mode honors offset and limit and supports `exact` and `case-insensitive` matching (the default), with ASCII case folding for case-insensitive mode. A limit of `0` means unlimited. Standalone search-attempt usage records include a UTC timestamp; aggregate search records retain their attempt details.
- Sandbox commands cannot write outside the workspace, read pi credentials, or inherit host environment variables.
- Model output streams incrementally: a delayed second SSE chunk is emitted as a `message_update` before the model process exits, and plain JSON responses remain accepted when the endpoint ignores the streaming request.
- RPC client callbacks receive complete lines before server exit, `rpc-client` prints callback lines once, and `run-tools --stream` prints deltas without duplicating the final reply while preserving durable history and errors.
- Bounded tool output retains at most 1_048_576 bytes per stream, appends the truncation marker and sets `truncated` on overflow, preserves real exit status, and continues draining the child.

### Target architecture acceptance criteria (planned)

- [ ] Given component lifecycle states, when mount, activation, deactivation, and unmount are exercised, then legal transitions, invalid-transition rejection, and non-failing deactivation are covered by tests.
- [ ] Given component ownership and disposers, when unmount or failed-mount or failed-activation rollback occurs, then reverse-order disposal, exactly-once disposal across subsequent unmount, ownership boundaries, and disposer-failure reporting with primary-error precedence are covered by tests.
- [ ] Given declared dependencies, when a dependency is missing, failed, or not `active`, then mount or activation fails before partial activation, leaves dependencies untouched, and rolls back only the failing component's registrations; active dependents are torn down before dependencies.
- [ ] Given a failed file creation or fork or import, when the new resource was created by that call, then only that newly created resource is removed and pre-existing session files are untouched.
- [ ] Given active runs and competing processes, when run locking or RPC prompt settlement is exercised, then the runner holds `ID.jsonl.lock` through reads, model calls, tool execution, and unlocked appends, `*_unlocked` is rejected or invalid outside the lock, and settlement occurs exactly once.
- [ ] Given a corrupt or torn session log, when a component reads or appends, then it fails closed, no partial context is activated, and explicit recovery preserves original bytes, reports the failing line and offset, and rebuilds only a re-validated prefix into a new file.
- [ ] Given durable and live events, when model context is projected, then the session log remains append-only and context is derived from it, while live event envelopes are not persisted or replayed.
- [ ] Given profiles and bundles, when definitions are registered or resolved, then invalid or duplicate names and keys, duplicate defines, intra-profile differing duplicate assignments, missing references, and cycles fail explicitly without changing the input registry or echoing values.
- [ ] Given profiles and bundles, when resolution succeeds, then base duplicates deduplicate or conflict on differing values, patches override base, sorted entries keep first-source provenance, empty selection or patch or bundle returns the sorted deduplicated base, and diamonds and repeated identical selections are idempotent.
- [ ] Given conflicting assignments across definitions, when resolution detects differing values, then the error names keys and definitions without echoing assignment values, and patches override base entries as specified.
- [ ] Given external side effects, when temporal composition is required, then explicit compensation or undo semantics are specified.
- [ ] Given untrusted plugins or hot reload, when provenance, isolation, approval, or active-run coordination is missing, then they are not enabled.

### Commands

```sh
opam exec --switch=default -- dune build @all
opam exec --switch=default -- dune runtest --force
./test/sandbox_test.sh
python3 -m unittest discover -s scripts -p 'test_*.py'
```

## Boundaries

In scope: config-driven OpenAI-compatible endpoints, skills and pi-mem as read-only inputs, JSONL sessions, local models and reranking, Unix tools, and per-session sandboxes.

Out of scope: MCP, interactive approval flows, cloud model providers, a complete pi clone, DeepSeek Harness or TypeScript Cordis runtime dependencies without a separate runtime decision, and untrusted plugins or hot reload without the required provenance, isolation, approval, and active-run coordination. Kagi support is available only when `KAGI_API_KEY` is explicitly configured.

## Changelog

- 2026-12-20: Initial specification.
- 2026-12-21: Absorbed the Cordis-style design direction into the target architecture and invariants. Marked lifecycle, composition, plugin, and hot-reload work as planned rather than implemented, and added planned acceptance criteria.
- 2026-12-21: Applied Ati's directives: removed the fixed model allowlist, added `OCAML_AGENT_MAX_TURNS`, and adopted the directed skills/memory defaults and `OCAML_AGENT_MEMORY` name. Endpoint restrictions and read-only-input requirements remain.
- 2026-12-21: Clarified that explicit reranker weight provisioning through `scripts/fetch_rerank_model.py` is a separate manual setup operation allowed to download weights, while runtime search and reranking remain local and never download.
- 2026-12-21: Recorded the SSE streaming contract, incremental `message_update` delivery, and configured-endpoint `[DONE]`/`delta` requirements. Documented the reranker weights directory default as cwd-relative with an environment override and repository ignore entry.
- 2026-12-21: Defined the target component lifecycle states and transitions, ownership and disposer rules, dependency rollback, `ID.jsonl.lock` active-run locking, and fail-closed session-event recovery before implementation.
- 2026-12-21: Refined the component contract after review: added `mounted -> failed` for activation rollback, defined deactivation as non-failing and registration-preserving, specified exactly-once disposer tracking and primary-error precedence, dependency teardown order, non-destructive recovery destination, and live/durable payload separation.
- 2026-12-21: Defined the pure profiles and ordered configuration patch contract: shared profile/bundle namespace, immutable definitions, caller-supplied base, depth-first expansion with cycles/diamonds, conflict and value-secrecy policy, sorted resolved entries, and idempotence. Hot reload, reconciliation, and plugin loading remain gated.
- 2026-12-21: Defined streaming RPC client callbacks and CLI `run-tools --stream`. Added replaceable in-process Model, Store, and Tools capability seams while preserving existing APIs and JSONL authority; JSONL remains the sole persistence implementation.
- 2026-12-22: Defined bounded per-stream tool-output capture with UTF-8-safe truncation markers, real exit-status preservation, and truncated-flag propagation across aggregating tools.
- 2026-12-22: Added per-query `fetches` metadata for multi-query/provider-array `includeContent` details while preserving top-level response/fetch IDs and the single-query shape.
