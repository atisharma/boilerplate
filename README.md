# ocaml-agent

A small OCaml agent CLI with file-backed JSONL sessions, Unix tools, and local models.

For the system specification, see [SPEC.md](SPEC.md).

The authoritative session is one JSONL file per session. Markdown is generated only as a
view. Existing pi skills and JSONL sessions are read-only inputs. Memory is writable
only through the confined memory and scratchpad tools.

## Build and test

```sh
opam exec --switch=default -- dune build @all
cp _build/default/bin/main.exe ./ocaml-agent
opam exec --switch=default -- dune runtest --force
./test/sandbox_test.sh
python3 -m unittest discover -s scripts -p 'test_*.py'
python3 -I /pi/nereus/skills/spec-authoring/scripts/ears-lint.py --strict SPEC.md
git diff --check
```

Skill tests use checked-in frontmatter fixtures by default. To also validate a
local skill corpus, set `OCAML_AGENT_SKILLS_CORPUS` to its root when running
`test_skills`; no external corpus is required by the default test suite.

The JSON dependency is `yojson` 3.0.0 (BSD-3-Clause), and URL parsing uses
`uri` 4.4.0 (ISC), installed in the default opam switch.

## Session layout

```text
SESSION_DIR/
  ID.jsonl             authoritative session entries
  ID.workspace/        isolated workspace used when no project is attached
  ID.jsonl.lock        mutation lock
```

Sessions use versioned headers and `id`/`parentId` entry links. Rollback appends a custom
navigation marker instead of deleting history. Compaction appends a checkpoint and changes
the model-visible context projection without rewriting earlier entries. An attached project
is recorded additively as `projectDir` and `projectReadOnly` in the session header; the
header's `cwd` remains the process working directory.

Session-using commands create a missing session directory. `rpc` and `terminal` create an
absent bound session file and workspace on the server; existing corrupt files are not
overwritten and still report parse errors. The terminal client still performs no direct
session-file operations; the RPC server creates the absent session file and workspace.

## Configuration

Configuration is TOML. There is no built-in `/pi` path or LLM provider, model,
registry, or `baseUrl` default. Fixed public web-search provider endpoints for
mwmbl, Mojeek, DuckDuckGo, and Kagi are exceptions, as is the relative reranker
weights default `./models/cross-encoder/ms-marco-MiniLM-L6-v2`. SearXNG uses the
endpoint selected by `[search] url`, `OCAML_AGENT_SEARCH_URL`, or `SEARXNG_URL`.
Select a configuration file with `--config FILE`,
`OCAML_AGENT_CONFIG=FILE`, or the standard user path
`$XDG_CONFIG_HOME/ocaml-agent/config.toml` (falling back to
`$HOME/.config/ocaml-agent/config.toml`). An explicitly selected missing file
is an error; an absent default file leaves environment variables in effect.

`ocaml-agent.example.toml` documents every supported key. Config values are applied
to the process environment only when the corresponding environment variable is
absent or empty, so explicit environment variables keep precedence. Unknown keys,
duplicate keys, invalid TOML, and invalid value types fail closed. See the file for
`[agent]` (`session_dir`, `project_dir`, `project_read_only`, `max_turns`,
`system_prompt_file`, `append_system_prompt_file`, `context_dir`), `[models]` (`registry`, `default`,
`profile`, timeout settings), named `[profiles.<name>]` (`provider`, `model`,
`thinking`), `[sandbox]` (`wrapper`, tool timeout), `[search]`, `[rerank]`
(`script`, `python`, `model_dir`, `timeout_seconds`, `threads`), `[runtime]`
(`curl`, `pager`), `[inputs]` (`skills`, `memory`), `[subagent]`, `[rpc]`, and
`[terminal]` (`color`) keys.

`[subagent] max_depth` / `OCAML_AGENT_SUBAGENT_MAX_DEPTH` is a positive
integer and defaults to `1`. The root has depth `0`, and the internal
`OCAML_AGENT_SUBAGENT_DEPTH` defaults to `0`. An invocation requires current
depth below the maximum. An allowlist may include `subagent` only when
`current_depth + 1 < max_depth`; the default therefore preserves non-nested
children. Each forked child receives the next depth and a comma-separated full
lineage in `OCAML_AGENT_SUBAGENT_LINEAGE`. The root has an empty lineage; at
positive depth it contains exactly `depth + 1` ids and ends at the current
parent. Malformed or cyclic lineages are rejected before forking.

The configured subagent timeout is a fresh per-invocation bound at each nesting
level, not a global budget shared with ancestors. On timeout or abort, Linux
procfs descendant discovery signals the process tree leaf-first with TERM then
KILL, with a `kill -pid` fallback when procfs discovery is unavailable. Children
retain `setsid` isolation. A timeout does not abort unrelated siblings. Result
details record depth, lineage, parent, allowed tools, maximum depth, and
timeout; summaries include current and maximum depth.

System prompts are assembled after configuration by `Prompt_runtime`. The
`[agent] system_prompt_file` / `OCAML_AGENT_SYSTEM_PROMPT_FILE` setting replaces
the built-in base prompt. `[agent] append_system_prompt_file` /
`OCAML_AGENT_APPEND_SYSTEM_PROMPT_FILE` appends its file after a blank line.
Both files must be non-empty and are limited to 1 MiB. Unset or empty settings
are ignored; an explicitly configured replacement or append file that is missing,
unreadable, non-regular, empty, or oversized is an error.

`[agent] context_dir` / `OCAML_AGENT_CONTEXT_DIR` selects an early-context
directory. It includes all non-hidden regular files, skips directories and
symlinks, and rejects filenames containing a newline or carriage return. It
sorts filenames with `String.compare`, trims content, and skips empty or
whitespace-only files. Numeric prefixes are ordered lexically, so zero-pad them
when numeric order is intended. Entries use `## FILENAME`, a blank line, and
trimmed content, joined by blank lines under `## Early context`. If no entries
remain, the section is omitted. The 1 MiB limit is independent per file; there
is no aggregate limit on the assembled prompt.

The valid skill catalogue is appended as its own stable `## Skills` section
containing only names and descriptions. An absent implicit `./skills` root is
ignored during normal prompt assembly. An explicitly configured unreadable root
is an error; invalid skills are skipped with diagnostics available through
`skill_list`, not included in the prompt.

CLI `run`, `run-tools`, and `run-tools --stream` load this prompt after config.
`Rpc.serve` loads it once at server startup and snapshots it for all prompts in
that server session; `rpc-client` and `terminal` use the spawned server's
snapshot. Prompt loading failures prevent direct CLI model commands and RPC
server startup; `rpc-client` and `terminal` surface the spawned server's startup
or connection failure to their caller. Subagent children load the same settings
in their own processes and return loading failures through the subagent error
path. The prompt is prepended as one ephemeral `system` message on every model
request, including tool continuation turns. It is never persisted in session
JSONL or durable context projections. Persisted `role:"system"` entries are
filtered only from model-call messages; durable projections retain them.

Capability-based `*_with_system_prompt` APIs are an explicit exception: a
`Model.capability` has no effective metadata, so capability chat writes no usage
record and capability tools write usage without `model` metadata. Provider-model,
RPC, CLI, and subagent paths remain metadata-aware.

`[inputs] skills` / `OCAML_AGENT_SKILLS` selects the read-only skills root and
defaults to `./skills`. Direct skill directories and per-skill symlinks into a
shared tree are supported. Each skill requires a validated `SKILL.md`; resource
reads stay inside the resolved skill directory. `skill_list` reports an unreadable
root as an error, while invalid skills are skipped with diagnostics.

`[terminal] color` / `OCAML_AGENT_COLOR` accepts `auto` (default), `always`,
and `never`, with `true`/`on`/`yes` and `false`/`off`/`no` aliases. `always`
enables ANSI styling and `never` disables it. In `auto`, styling requires a
TTY on stdout, a `TERM` other than `dumb`, and no non-empty `NO_COLOR`; output
piped to a file or test harness remains plain. When terminal styling is enabled
and stdin is a TTY, the prompt is green/bold `you> `. With `color=never`, or
with `auto` disabled by non-TTY stdout, `TERM=dumb`, or non-empty `NO_COLOR`, an
interactive prompt is plain `you> `. Styled assistant turns get an `agent> `
prefix, coloured one-line tool notices, and red errors. No prompt is printed for
piped stdin.

Set `[models] default = "provider/model"` and `[models] registry = "./models.json"`
for the RPC and terminal clients, or pass `--provider-model` and `--models-path`.
A named profile is declared as `[profiles.routine]` with required string `provider`,
`model`, and `thinking` keys; select it with `--profile routine` or the
`[models] profile = "routine"` setting. Profile names are 1-64 lowercase
alphanumeric/hyphen characters with no leading, trailing, or consecutive hyphens.
Unknown keys, invalid types, unknown selected
profiles/models, and unsupported thinking levels fail closed. A valid selected
profile is ignored only when explicit provider/model selection wins; invalid or
unknown profiles still error. Explicit `--thinking` overrides the profile's
thinking value. The remaining selection order is explicit `--profile`, configured
default profile, then `[models] default`. The normalized profile map is exposed
as `OCAML_AGENT_PROFILES`, and the default name as `OCAML_AGENT_PROFILE`.
`models.example.json` shows the registry shape, including `reasoning`, a complete
`thinkingLevelMap`, and `compat.supportsReasoningEffort`; those fields are
supported registry metadata, not additional TOML profile keys.

Thinking accepts `off`, `minimal`, `low`, `medium`, `high`, `xhigh`, and `max`.
Non-reasoning models accept only `off`. A registry `thinkingLevelMap` must map
requested non-`off` levels to strings; missing or null mappings are errors. With
`compat.supportsReasoningEffort`, requests send `reasoning_effort`; chat-template
compat sends `chat_template_kwargs` with the declared thinking variables. Other
unsupported formats are rejected rather than silently downgraded. Usage records
and `/state` include effective provider, model, profile, and thinking metadata,
including `lastModel` for the latest durable usage entry. The legacy
`Model.load_capability` API remains a direct provider/model loader and does not
consult profiles; profile-aware callers use `Model.load_selected_capability`.
Base URLs must resolve only to loopback or private networks. Leading `!command` credentials run at request time
with shell metacharacters rejected. The registry and its credential commands are
trusted configuration. Web search uses `[search] url` (or
`OCAML_AGENT_SEARCH_URL` / `SEARXNG_URL`) and sends only the query to that endpoint.

## Project attachment

Use `--project DIR` for an explicit read-write project or
`--project-read-only DIR` for a read-only project. The options are mutually
exclusive, may appear anywhere in the global command line, and may each be
specified at most once; duplicate same-mode options are rejected. They override
`[agent] project_dir` and `project_read_only`, including a configured read-only
value. Without either CLI option, the environment/config values apply.
`OCAML_AGENT_PROJECT_DIR` selects the directory. `OCAML_AGENT_PROJECT_READ_ONLY`
accepts `true`/`false` or `1`/`0`, case-insensitively and with surrounding
whitespace; unset or empty values default to read-write. The normalized
environment value is `true` or `false`. Invalid read-only values are errors even
without a project directory, including for non-session commands, unless an
explicit CLI project option replaces them.

The project directory must exist, be a directory, and is canonicalized with
`realpath`. The filesystem root is rejected. CLI project paths are validated
for every command. For session commands, the canonical session directory must
be outside the attached project: equality and a project that is an ancestor of
the session directory are rejected, while project descendants, including the
session workspace itself, are allowed. Configured project paths are validated
for session commands; non-session commands such as `web-search` and `skills-list`
do not fail solely because a configured project path is missing or invalid.
This exemption covers path validation only. Malformed TOML, wrong value types,
an explicitly empty `project_dir`, and invalid read-only values remain
configuration errors.

Project metadata is per invocation. `Store.create`, fork, and import record the
current `Project.of_env` attachment as `projectDir` and `projectReadOnly`; they
do not restore an attachment from a source header. A later invocation without a
project uses the isolated workspace even when an older header contains project
fields.

When attached, `sandbox.sh` binds the canonical project at `/workspace` instead
of the session workspace. Read-write mode uses a writable bind and
`HOME=/workspace`; read-only mode uses `--ro-bind` and `HOME=/tmp`. Commands
start in `/workspace`, network and host environment isolation remain in force,
and no additional host data tree is mounted. New session workspaces are still
created, but project file, shell, search, lint, and `edit_file` operations do not
require the canonical session workspace to exist. The host-side `edit_file`
confinement uses the same canonical root and rejects `project is read-only`
before writing. Subagent children and spawned RPC or terminal servers inherit
the project environment and policy.

Attaching system directories, home directories, or other sensitive trees is an
explicit operator choice; only the filesystem root is rejected automatically.
Canonicalization and subsequent bind or edit operations are separate steps, so
path replacement between them remains a TOCTOU residual. Bubblewrap is
filesystem containment, not a hard security boundary.

Without a project attachment, the existing isolated per-session workspace
behavior is unchanged.

## CLI examples

After building with the commands above, the executable is
`_build/default/bin/main.exe`. Create or refresh the testing copy at
`./ocaml-agent` with `cp _build/default/bin/main.exe ./ocaml-agent`:

```sh
./ocaml-agent --session-dir ./sessions new demo
./ocaml-agent --session-dir ./sessions append demo user 'hello'
./ocaml-agent --session-dir ./sessions run demo provider/model 'hello'
./ocaml-agent --session-dir ./sessions run --profile routine demo 'hello'
./ocaml-agent --session-dir ./sessions run-tools demo provider/model 'use the shell tool'
./ocaml-agent --session-dir ./sessions compact-auto demo 1
./ocaml-agent --session-dir ./sessions show demo
./ocaml-agent --session-dir ./sessions show --context demo
./ocaml-agent --session-dir ./sessions show demo | less
./ocaml-agent --session-dir ./sessions shell demo 'printf hello > result.txt'
./ocaml-agent --session-dir ./sessions --project ./project new project-demo
./ocaml-agent --session-dir ./sessions --project-read-only ./project shell project-demo 'dune build'
./ocaml-agent web-search 'OCaml JSONL'
./ocaml-agent get-search-results SEARCH_ID
./ocaml-agent get-search-content RESPONSE_ID [OFFSET] [LIMIT] [FIND_TEXT]
```

Use `ocaml-agent.example.toml` as a starting point, or pass `--config` to select
it. It is intentionally incomplete: the model, sandbox, search, rerank, and optional
input-root fields needed to enable those integrations are commented, so copying it
unchanged does not enable them. `run` accepts a configured `provider/model`; model selection is
config-driven. Model-specific `baseUrl` overrides are supported.
The `edit_file` tool replaces exact text in an attached project or isolated
workspace file using `path`,
`oldText`, and `newText`, with optional `replaceAll` and a post-edit sandboxed
`lint` command. The aliases `old_string`, `new_string`, and `replace_all` are
also accepted. Writes are atomic and preserve permissions; a lint failure is
reported without rolling back the edit. Its one-line RPC/terminal summary
includes the path, options, and replacement count when available, never the
edited content.

The read-only `skill_list` tool returns the sorted skill catalogue and
invalid-skill diagnostics. `skill_read` accepts required `name` and optional
`path`, defaulting to `SKILL.md`, and reads only confined regular resources.
Skills' `allowed-tools` field accepts either a space-separated scalar string or
a scalar sequence of strings. Skills and their scripts are never executed
automatically. The legacy
`skills-list` and `skill` CLI commands remain human-facing and are not
frontmatter-aware catalogue interfaces. `Skills.catalogue_section` supplies the
stable name/description section that `Prompt_runtime` appends to CLI, RPC, and
subagent system prompts.

### Memory and session recall

The model-facing `memory_read`, `memory_write`, `memory_search`, and `scratchpad`
tools use `[inputs] memory` / `OCAML_AGENT_MEMORY`, defaulting to `./memory`.
`MEMORY.md` holds curated long-term memory, `SCRATCHPAD.md` holds checkbox action
items, `daily/YYYY-MM-DD.md` holds daily logs, and `notes/` holds notes. Daily
logs use UTC dates unless an explicit valid date is supplied. Writes are bounded
and atomic, and paths are confined to the memory root. Memory search recursively
reads non-hidden Markdown files with bounded input and results, using
case-insensitive ASCII whole-word matching with simple `s`/`es` stemming.
Reads, lists, and searches require an existing memory root; writes and mutating
scratchpad actions create missing roots and directories. Relative and symlinked
roots are canonicalised before confinement checks. A final symlink is followed
only when its target remains a regular file inside the root; escaping and
dangling final symlinks are rejected rather than replaced. Directory enumeration
and metadata failures during memory traversal are fatal, while individual file
read failures during search are diagnosed and skipped. Atomic replacement uses
temporary-file rename without fsync, so crash durability is not guaranteed. Write
confirmations and summaries report input content bytes, excluding append
separators, rather than resulting file size.

`session_list`, `session_search`, and `session_read` provide read-only recall
across session JSONL files and per-session workspace artifacts, including
subagent sessions. Listing and search report corrupt or header-mismatched
sessions with diagnostics and bound files, bytes, and results. `session_read`
pages through active-context messages by zero-based offset with role labels and
bounded output.

Failed tool executions are returned to the model as failed tool results so the
agent can retry or recover. Fatal store, model, usage-record, and tool-loop
errors still abort. Model requests use SSE streaming with
`stream_options.include_usage=true`; each tool run with a model call appends an
aggregate durable usage record.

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
`OCAML_AGENT_DDG_SCRIPT`, or `[search] ddg_python` and `[search] ddg_script`.
If either is unset, DDG is skipped with a `ddg: not configured` note;
`OCAML_AGENT_DDG_TIMEOUT` / `[search] ddg_timeout_seconds` defaults to 30
seconds. Reranking uses `OCAML_AGENT_RERANK`, `OCAML_AGENT_PYTHON`, and
`OCAML_AGENT_RERANKER_MODEL`, or `[rerank] script`, `python`, and `model_dir`;
`OCAML_AGENT_RERANK_TIMEOUT` / `[rerank] timeout_seconds` defaults to 30
seconds. `OCAML_AGENT_RERANKER_MODEL` / `[rerank] model_dir` names the local
weights directory, defaulting to `./models/cross-encoder/ms-marco-MiniLM-L6-v2`.
The runtime loads weights only from that directory and never downloads.
Provision it once per machine with the separate manual script
`<python> scripts/fetch_rerank_model.py`, which is allowed to download weights
into the configured location and is a no-op when they are already present.
Set `OCAML_AGENT_RERANKER_MODEL` or `[rerank] model_dir` to an existing weights
directory to override the working-directory default. The standalone
`scripts/fetch_rerank_model.py` reads `OCAML_AGENT_RERANKER_MODEL` from its
environment, or uses the relative default; it does not read TOML. Export the same
value when using `[rerank] model_dir`.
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
(or `[search] cache_dir`, default `./search-cache`) so retrieval works across CLI invocations. Cache writes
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
- Pi v1/v2/v3 migration/import with deterministic ids, parent/reference conversion, parse-time graph validation, source-change detection, and read-only source preservation.
- Context edits, branch summaries, custom messages, and v1 read-only/mutation-guard semantics.
- Non-destructive rollback and deterministic extractive context compaction.
- Local model chat completion with compacted context messages, named
  model/thinking profiles, CLI/RPC/subagent selection, strict thinking validation,
  and effective usage/state metadata.
- Built-in and file-driven system prompts with replacement/append precedence,
  bounded deterministic early-context loading, and the stable skill catalogue
  injected as an ephemeral system section on every model request.
- Model-driven shell and project/workspace file read/write/edit/search, and mwmbl → Mojeek →
  Kagi (opt-in) → DuckDuckGo → SearXNG fallback web search with single or
  multiple queries, a bounded 20-turn loop, persisted tool results, recoverable
  tool errors, durable usage records, and CPU MiniLM reranking.
- Bounded web fetching with pandoc HTML-to-text extraction, public-address
  validation, and redirect rejection.
- File-backed search and fetch caches with result retrieval, paging, and find-text
  commands.
- Optional explicit project attachment with read-write/read-only sandbox binds,
  canonical host-side `edit_file` confinement, session-header metadata, and
  inherited CLI/RPC/subagent policy, while preserving the isolated default.
- A session-scoped bubblewrap wrapper with no shared network or host environment, plus
  captured shell execution with timeout and output limits.
- Parallel model subagents with bounded task execution, result aggregation,
  bounded nested delegation with depth and lineage controls, per-invocation
  tool allowlists with default deny, filtered schemas covering skills, memory,
  recall, files, shell, web, and permitted nested subagent tools, selected
  model/thinking profiles, system prompts, and capability/usage metadata.
- Agentskills.io-compliant skill discovery and validation, sorted catalogues
  with diagnostics, confined instruction/resource reads, and the read-only
  `skill_list` and `skill_read` model tools. The stable catalogue is included in
  CLI, RPC, and subagent system prompts.
- Confined model-facing memory read/write/search and scratchpad tools, plus
  read-only session list/search/read recall across earlier and subagent sessions.
- A JSONL RPC server and persistent client with correlated errors, frozen mutation commands, and streaming tool-result events. Model output streams incrementally as `message_update` text deltas; `message_end` carries the final reply text and `agent_settled` ends the prompt. The RPC client emits complete server lines through `Rpc.client_with_callback`, and `run-tools --stream` prints model deltas without duplicating the final reply.
- A terminal client using the persistent JSONL RPC surface. Tool-result notices
  show compact one-line summaries when available and retain the tool-name
  fallback for legacy events. `/state` renders readable state fields and
  `/messages` renders numbered messages; pretty JSON is a defensive fallback
  for malformed or unexpected data responses. `/state` labels the prompt flag
  as `prompt active`, reports `token streaming` as `enabled` or `disabled`, and
  shows prompt/completion/total/cached/cache-creation tokens, cache hit rate,
  model calls, context messages, session entries, and usage records. A float
  cache hit rate multiplies the numeric ratio by 100 and uses one decimal with a
  percent sign (`0.176` becomes `17.6%`); null renders as `n/a`.

The early-context prompt directory and memory tools are implemented. Automatic
pi-mem daily-log/`contextMode` injection is intentionally not part of the target;
no folder auto-scan parity with Pi core is claimed.

Planned, not yet implemented:

- Terminal Markdown rendering (deferred).
- Web client beyond the CLI, terminal, and JSONL RPC client (requires an individual specification requirement).
- Integration/wiring of the pure component, service-context, and profile-patch modules into the runtime; configuration reconciliation and hot reload remain gated; untrusted plugins are not enabled. Named model/thinking profiles are implemented separately.

The sandbox provides filesystem containment, not a hard security boundary. A fatal store,
model, usage-record, or tool-loop failure can leave a partial turn for inspection and resume.
Tool output capture is bounded to
1 MiB per stream; overflow is truncated with a marker, sets `truncated`, and preserves the
command exit status.
