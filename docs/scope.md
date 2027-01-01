# Current scope

Implemented:

- JSONL parsing, session creation, append, active-branch display, and forking.
- Legacy session migration/import with deterministic ids, parent/reference conversion, parse-time graph validation, source-change detection, and read-only source preservation.
- Context edits, branch summaries, custom messages, and v1 read-only/mutation-guard semantics.
- Non-destructive rollback and deterministic extractive context compaction,
  including registry-threshold automatic compaction, the `compact_context` tool,
  RPC `compact`, `context_compacted` events, terminal `/compact`, summary lines
  carrying ` (entry <id>)` references, and a single recovery note pointing at
  raw-entry recall for omitted entries.
- Local model chat completion with compacted context messages, named
  model/thinking profiles, CLI/RPC/subagent selection, strict thinking validation,
  and effective usage/state metadata.
- Bounded multimodal user content with registry image capabilities, RPC and
  terminal prompt images, safe JSONL projections and compaction estimates, and
  the confined `view_image` tool for PNG, JPEG, WebP, and GIF inputs.
- Asynchronous RPC steering and follow-up queues with bounded FIFO delivery,
  durable text/image user messages, queue inspection and clearing, active-run
  mutation rejection, cancellation cleanup, and EOF worker joining.
- Built-in and file-driven system prompts with replacement/append precedence,
  bounded deterministic early-context loading, on-demand user documentation
  with a built-in read-only `/opt/boilerplate-docs` view and writable project or
  configured-mount paths, and the stable skill catalogue injected as an
  ephemeral system section on every model request.
- Model-driven shell and project/workspace file read/write/edit/search, and mwmbl → Mojeek →
  Kagi (opt-in) → configured command → SearXNG fallback web search with single
  or multiple queries, a bounded 20-turn loop, persisted tool results, recoverable
  tool errors, durable usage records, and configured HTTP endpoint reranking
  (Cohere/vLLM or DeepInfra).
- Bounded web fetching with pandoc HTML-to-text extraction, public-address
  validation, and redirect rejection.
- File-backed search and fetch caches with `fetch_content` `responseId`
  retrieval, paging, and find-text behaviour, plus human-facing CLI compatibility
  commands.
- Invocation-directory default project attachment with built-in
  read-write/read-only sandbox binds, explicit/config overrides, canonical
  host-side `edit_file` confinement, session-header metadata, and inherited
  CLI/RPC/subagent policy; direct library/sandbox use without an attachment
  retains the isolated workspace.
- A session-scoped bubblewrap wrapper with a session-scoped network policy (default off) and host environment isolation, plus
  captured shell execution with timeout and output limits.
- Parallel model subagents with bounded task execution, result aggregation,
  optional per-call timeout overrides with timeout-aware summaries, bounded
  nested delegation with depth and lineage controls, per-invocation tool
  allowlists with default deny, filtered
  schemas covering skills, memory,
  recall, files, shell, web, and permitted nested subagent tools, selected
  model/thinking profiles, system prompts, and capability/usage metadata.
- Agentskills.io-aligned skill discovery and validation using the restricted
  YAML frontmatter subset, sorted catalogues
  with diagnostics, confined instruction/resource reads, and the read-only
  `skill_list` and `skill_read` model tools. The stable catalogue is included in
  CLI, RPC, and subagent system prompts.
- Confined model-facing memory read/write/edit/forget/delete/search, including
  `subjects/` Markdown subject files, and stable-ID scratchpad CRUD tools, plus
  read-only session list/search/read recall across earlier and subagent
  sessions: raw session counts, SQLite FTS5 search over rendered entries and
  bounded workspace artifacts with incremental refresh, UTC `since`/`until`
  filters, reranking with a bounded recency boost, timestamped labels, and raw
  reads by offset or `entry_id`.
- A JSONL RPC server and persistent client with correlated errors, frozen mutation commands, and streaming tool-result events. Model output streams incrementally as `message_update` text deltas; thinking has a separate additive `thinking_update` event, compaction has `context_compacted`, `message_end` carries only the final reply text, and `agent_settled` ends the prompt. The RPC client emits complete server lines through `Rpc.client_with_callback`, and `run-tools --stream` prints model deltas without duplicating the final reply.
- Graceful Ctrl-C generation cancellation for the persistent RPC server and
  terminal, including model/tool/subagent tree termination, exact aborted
  settlement, partial-session preservation, lock release, and continued serving.
- A separate full-screen TUI using notty-community and zed, with safe cmarkit
  Markdown, asynchronous
  RPC events, steering/follow-up/clear-queue requests, bounded image staging,
  cancellation, and `/new`/`/resume` session switching. The line terminal remains
  simple, with explicit light/dark theme selection but no Markdown rendering.
- A terminal client using the persistent JSONL RPC surface, with configurable
  entry and assistant prompts, multiline input, optional reasoning display off
  by default, and `/thinking` plus CLI toggles. Both clients support explicit
  `/theme` selection. Tool-result notices
  show compact one-line summaries when available and retain the tool-name
  fallback for legacy events. `/compact [N]` and `context_compacted` notices are
  supported. `/state` renders readable state fields, `/cost` renders focused
  usage and cost sections, `/subagents` renders running-child activity,
  `/todo` renders session todo items, and `/messages` renders numbered messages;
  pretty JSON
  is a defensive fallback for malformed or unexpected data responses. `/state` labels
  the prompt flag
  as `prompt active`, reports `token streaming` as `enabled` or `disabled`, and
  shows prompt/completion/total/cached/cache-creation tokens, cache hit rate,
  model calls, context messages, session entries, usage records, system prompt
  source, and system prompt details. A float cache hit rate multiplies the
  numeric ratio by 100 and uses one decimal with a
  percent sign (`0.176` becomes `17.6%`); null renders as `n/a`.

The early-context prompt directory and memory tools are implemented. The
built-in system prompt instructs the model to append to `daily/YYYY-MM-DD.md`
through `memory_write(target="daily")` after meaningful interactions. Automatic
daily-log/`contextMode` injection is intentionally not part of the target;
folder auto-scan is not claimed.

Deferred, decided, or skipped:

- Line-terminal Markdown rendering remains deferred; the separate full-screen
  TUI renders Markdown.
- Native Readline is not built in; external `rlwrap` is optional. Image resizing
  and OCR remain outside the current scope.
- Web client beyond the CLI, terminal, and JSONL RPC client remains deferred
  until an individual specification requirement exists.
- Wiring of the pure component, service-context, and profile-patch modules into the runtime, configuration reconciliation, and hot reload are deliberately not pursued: process restart is the reload mechanism, and the pure modules remain tested prototypes. Hot reload and untrusted plugins remain gated unless a concrete long-lived or plugin requirement appears. Named model/thinking profiles are implemented separately.
- Memory maintenance remains judgement-based: the memory-maintenance prompt and trigger will be ported later. Forgetting deletes entries directly, with recovery from filesystem snapshots and Git history; automated TTL/expiry pruning and dedicated audit records are not part of the design. Optional frontmatter dates remain advisory if adopted, and the scratchpad remains a flat queue.
- Skill resource restoration remains deferred; current skill reads are read-only
  and report missing companion resources.
- Session tools remain separate; optional consolidation is not implemented.
- `@file` expansion and prompt templates are skipped.

The sandbox provides filesystem containment, not a hard security boundary. A fatal store,
model, usage-record, or tool-loop failure can leave a partial turn for inspection and resume.
Tool output capture is bounded to
1 MiB per stream; overflow is truncated with a marker, sets `truncated`, and preserves the
command exit status.
