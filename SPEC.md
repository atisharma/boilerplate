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

### Errors

Invalid paths, malformed JSONL or tool payloads, lock failures, model failures, reranker failures, and sandbox failures are reported to the caller. No partial result is presented as complete.

## Verification

### Acceptance Criteria

- Creating, appending, reading, forking, rolling back, and compacting a session preserves raw history and produces the expected active and model-visible projections.
- Existing pi JSONL input remains byte-for-byte unchanged during import.
- Skill and pi-mem reads reject lexical and symlink escapes.
- Each configured local model completes a chat turn and a model-driven shell/file tool turn.
- Web search applies endpoint validation, bounded result processing, and neural reranking without losing raw results. `Web.search_details` and `Tools.execute_with_models_detailed` expose pi-shaped `responseId`, `fetchId`, query, provider, and result metadata for detailed searches; Single `includeContent` searches populate `fetchId` with the combined retained content ID; multi-item structured output remains a later increment.
- Fetching downloads bounded HTML from public IPv4 destinations and converts it to plain text with pandoc. Redirects are rejected in this checkpoint.
- Search and fetch results are cached as JSON files under `OCAML_AGENT_SEARCH_CACHE`. Cache writes are best-effort and parent directories are created recursively. `get_search_results` retrieves a prior search, and `get_search_content` pages through or finds retained fetched text. Find mode honors offset and limit and supports `exact` and `case-insensitive` matching (the default), with ASCII case folding for case-insensitive mode. A limit of `0` means unlimited. Standalone search-attempt usage records include a UTC timestamp; aggregate search records retain their attempt details.
- Sandbox commands cannot write outside the workspace, read pi credentials, or inherit host environment variables.

### Target architecture acceptance criteria (planned)

- [ ] Given component lifecycle states, when mount, activation, and unmount are exercised, then ownership, dependency failure, teardown, active-run locking, and session-event recovery are covered by tests.
- [ ] Given durable and live events, when model context is projected, then the session log remains append-only and context is derived from it.
- [ ] Given external side effects, when temporal composition is required, then explicit compensation or undo semantics are specified.
- [ ] Given untrusted plugins or hot reload, when provenance, isolation, approval, or active-run coordination is missing, then they are not enabled.

### Commands

```sh
opam exec --switch=default -- dune build @all
opam exec --switch=default -- dune runtest --force
./test/sandbox_test.sh
```

## Boundaries

In scope: config-driven OpenAI-compatible endpoints, skills and pi-mem as read-only inputs, JSONL sessions, local models and reranking, Unix tools, and per-session sandboxes.

Out of scope: MCP, interactive approval flows, cloud model providers, a complete pi clone, DeepSeek Harness or TypeScript Cordis runtime dependencies without a separate runtime decision, and untrusted plugins or hot reload without the required provenance, isolation, approval, and active-run coordination. Kagi support is available only when `KAGI_API_KEY` is explicitly configured.

## Changelog

- 2026-12-20: Initial specification.
- 2026-12-21: Absorbed the Cordis-style design direction into the target architecture and invariants. Marked lifecycle, composition, plugin, and hot-reload work as planned rather than implemented, and added planned acceptance criteria.
- 2026-12-21: Applied Ati's directives: removed the fixed model allowlist, added `OCAML_AGENT_MAX_TURNS`, and adopted the directed skills/memory defaults and `OCAML_AGENT_MEMORY` name. Endpoint restrictions and read-only-input requirements remain.
- 2026-12-21: Clarified that explicit reranker weight provisioning through `scripts/fetch_rerank_model.py` is a separate manual setup operation allowed to download weights, while runtime search and reranking remain local and never download.
