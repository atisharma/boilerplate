# ocaml-agent

A small OCaml agent CLI with file-backed JSONL sessions, Unix tools, and local models.

For the system specification, see [SPEC.md](SPEC.md).

The authoritative session is one JSONL file per session. Markdown is generated only as a
view. Existing pi skills, pi-mem, and JSONL sessions are read-only inputs; the new system
does not write to pi's session store.

## Build and test

```sh
opam exec --switch=default -- dune build @all
opam exec --switch=default -- dune runtest --force
./test/sandbox_test.sh
python3 -m unittest discover -s scripts -p 'test_*.py'
```

The JSON dependency is `yojson` 3.0.0 (BSD-3-Clause), and URL parsing uses
`uri` 4.4.0 (ISC), installed in the default opam switch.

## Session layout

```text
SESSION_DIR/
  ID.jsonl             authoritative session entries
  ID.workspace/        writable workspace for one session
  ID.jsonl.lock        mutation lock
```

Sessions use versioned headers and `id`/`parentId` entry links. Rollback appends a custom
navigation marker instead of deleting history. Compaction appends a checkpoint and changes
the model-visible context projection without rewriting earlier entries.

## CLI examples

With the executable available as `ocaml-agent`:

```sh
export OCAML_AGENT_SANDBOX=/src/llms/ocaml-agent/sandbox.sh

ocaml-agent --session-dir ./sessions new demo
ocaml-agent --session-dir ./sessions append demo user 'hello'
ocaml-agent --session-dir ./sessions run demo ninfer-jupiter/nemochonk-nano 'hello'
ocaml-agent --session-dir ./sessions run-tools demo ninfer-jupiter/nemochonk-nano 'use the shell tool'
ocaml-agent --session-dir ./sessions compact-auto demo 1
ocaml-agent --session-dir ./sessions show demo
ocaml-agent --session-dir ./sessions show --context demo
ocaml-agent --session-dir ./sessions show demo | less
ocaml-agent --session-dir ./sessions shell demo 'printf hello > result.txt'
ocaml-agent web-search 'OCaml JSONL'
ocaml-agent get-search-results SEARCH_ID
ocaml-agent get-search-content RESPONSE_ID [OFFSET] [LIMIT] [FIND_TEXT]
```

`run` accepts a configured `provider/model`; model selection is config-driven.
Model-specific `baseUrl` overrides are supported. The default model registry is
`/pi/shared/models.json`; set `OCAML_AGENT_MODELS` to use another registry. Base URLs are
restricted to addresses that resolve only to loopback or private networks. Leading
`!command` credentials run at request time with shell metacharacters rejected. The registry
and its credential commands are trusted configuration. Web search uses
`OCAML_AGENT_SEARCH_URL` or `SEARXNG_URL` and sends only the query to that endpoint.
The `web_search` tool accepts either `query` or pi-style `queries` as an
array of strings. Multiple queries run sequentially and report errors per query.
`numResults` defaults to 5 results and accepts values from 1 to 20. For provider
`all`, the limit is applied after fan-out and URL deduplication.
`domainFilter` accepts an array or JSON array string of domains. Entries match
exact hosts and subdomains; a leading `-` excludes a domain. Invalid entries
are ignored, matching pi’s domain normalization. SearXNG requests also include
the corresponding `site:` and `-site:` query terms. `recencyFilter` accepts
`day`, `week`, `month`, or `year` only with `provider=searxng`, where it is sent
as SearXNG’s `time_range` parameter. Automatic routing rejects it explicitly;
other providers in a provider array report per-provider errors.
`queries` and `provider` also accept JSON array strings; `provider` accepts
comma-separated names. A JSON array string in `query` is expanded into
multiple queries. `provider` accepts `auto`, `all`, one of `mwmbl`, `mojeek`,
`kagi`, `ddg`, and `searxng`, or an array of those names. `all` fans out to mwmbl, Mojeek and Kagi when their keys are configured, and
SearXNG. DuckDuckGo is excluded as an explicit-only provider, and per-provider
errors are retained. An explicit provider does not fall back
to an unlisted engine. Provider arrays fan out sequentially to every listed
provider; `auto` cannot be combined with provider names.
Web search tries keyless mwmbl first, then Mojeek when `MOJEEK_API_KEY` is
configured, then Kagi when `KAGI_API_KEY` is configured, then keyless
DuckDuckGo, and finally SearXNG. Kagi is paid and is used only when explicitly
configured; its bearer token is kept in a temporary curl config file. Mojeek credentials are
kept in a temporary curl config file rather than process arguments. DuckDuckGo
HTML is parsed by `scripts/ddg_search.py` using `OCAML_AGENT_DDG_PYTHON` and
`OCAML_AGENT_DDG_SCRIPT`. If either is unset, DDG is skipped with a
`ddg: not configured` note; `OCAML_AGENT_DDG_TIMEOUT` defaults to 30 seconds. Reranking uses `OCAML_AGENT_RERANK`, `OCAML_AGENT_PYTHON`, and
`OCAML_AGENT_RERANKER_MODEL`; `OCAML_AGENT_RERANK_TIMEOUT` defaults to 30 seconds.
`OCAML_AGENT_RERANKER_MODEL` names the local weights directory, defaulting to
`./models/cross-encoder/ms-marco-MiniLM-L6-v2`. The runtime loads weights
only from that directory and never downloads. Provision it once per machine
with the separate manual script `<python> scripts/fetch_rerank_model.py`,
which is allowed to download weights into the configured location and is a
no-op when they are already present. Set `OCAML_AGENT_RERANKER_MODEL` to an
existing weights directory to override the working-directory default.
`web_search` accepts `includeContent: true` for single or multiple queries and
single or multiple providers. It fetches the selected result URLs through
`fetch_content` and appends their retained content, with per-query and
per-provider errors. Detailed web results expose pi-shaped response metadata
through `Web.search_details` and `Tools.execute_with_models_detailed`. Single
`includeContent` searches now populate `fetchId` with the combined retained
content ID; multi-query/provider-array searches include per-query `fetches`
metadata with per-URL content/error and response IDs while retaining top-level
response/fetch IDs. `fetch_content` accepts either
`url` or `urls`; `urls` can be an
array or a JSON array string, and a JSON array string in `url` is also expanded.
Multiple URLs are fetched sequentially with per-URL errors. `Fetch.details` and
`Fetch.details_for_results` expose pi-shaped response and per-URL metadata.
`Fetch.combined_details_for_results` also stores combined content and supplies
a combined response ID. `Tools.combined_search_details` combines per-query
results and errors with combined search and fetch IDs. `Tools.execute_with_models_detailed`
also aggregates metadata for multi-query and provider-array searches. Tool-result
details are stored in session JSONL, included in RPC `get_messages`, and emitted
as RPC `tool_result` events during prompts. Prompt execution converts exceptions
into `agent_settled` errors, always resets prompt state, and emits at most one
settlement event.
Search and fetch results are cached as JSON files under `OCAML_AGENT_SEARCH_CACHE`
(default `./search-cache`) so retrieval works across CLI invocations. Cache writes
are best-effort and parent directories are created recursively. For find-only use,
pass `0 0 FIND_TEXT`. `findMode` accepts `exact` or `case-insensitive` (the
default). Find mode honors offset and limit and uses ASCII case-insensitive
matching unless `exact` is selected. A limit of `0` means unlimited.
Standalone search-attempt usage records include a UTC timestamp; aggregate
search records retain their attempt details.
The interpreter, script, and model directory are validated when reranking is
invoked and remain configurable. Web search and fetching have an explicit network exception with query-only egress
and no workspace data; shell and file tools remain no-network. Reranker weight
provisioning is an explicit manual setup step through `scripts/fetch_rerank_model.py`;
runtime search and reranking use the provisioned local directory only. Fetching accepts
only public IPv4 destinations, pins curl to validated addresses, and does not
follow redirects in this checkpoint. Malformed search
entries are skipped with engine notes while raw JSONL is preserved.

## Current scope

Implemented:

- JSONL parsing, session creation, append, active-branch display, and forking.
- Read-only pi JSONL import with source-change detection.
- Non-destructive rollback and deterministic extractive context compaction.
- Local model chat completion with compacted context messages.
- Model-driven shell, workspace file read/write/search, and mwmbl → Mojeek →
  Kagi (opt-in) → DuckDuckGo → SearXNG fallback web search with single or
  multiple queries, a bounded 20-turn loop, persisted tool results, and CPU
  MiniLM reranking.
- Bounded web fetching with pandoc HTML-to-text extraction, public-address
  validation, and redirect rejection.
- File-backed search and fetch caches with result retrieval, paging, and find-text
  commands.
- A session-scoped bubblewrap wrapper with no shared network or host environment, plus
  captured shell execution with timeout and output limits.
- Parallel model subagents with bounded task execution and result aggregation.
- A JSONL RPC server and client with correlated errors and streaming tool-result events. Model output streams incrementally as `message_update` text deltas; `message_end` carries the final reply text and `agent_settled` ends the prompt. The RPC client emits complete server lines through `Rpc.client_with_callback`, and `run-tools --stream` prints model deltas without duplicating the final reply.

Planned, not yet implemented:

- Full pi v1/v2 migration and complete branch/context-edit semantics.
- Terminal and web clients beyond the current CLI and JSONL RPC client.
- Cordis-style component architecture: explicit lifecycle, named-service context with declared dependencies, owned disposers, durable and live events, and declarative profiles, bundles, and patches. Configuration reconciliation and hot reload remain gated; untrusted plugins are not enabled.

The sandbox provides filesystem containment, not a hard security boundary. It does not
mount pi's credential store or shared model registry into the workspace. A failed tool
step can leave a partial turn for inspection and resume. Tool output capture is bounded to
1 MiB per stream; overflow is truncated with a marker, sets `truncated`, and preserves the
command exit status.
