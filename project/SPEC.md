# Specification: boilerplate

A file-backed OCaml agent CLI with inherited memory, local models, and Unix tools.

## Problem

### Context

DeepSeek Harness, pi, and Mistral Vibe collectively show how a compact agent runtime can combine model access, tool execution, session persistence, and confined memory. This project builds the same capabilities in OCaml as a file-backed CLI: JSONL sessions with derived context projections, confined memory and scratchpad tools, read-only skill catalogues, bounded nested subagents, per-session sandboxes, an RPC surface, and a full-screen TUI client.

### Impact

A custom runtime and storage format that fails to preserve session history and memory across restarts would break the derived projections and recall tools that depend on that continuity, leaving context management and sandbox behaviour unverifiable.

## Solution

### Approach

Use one authoritative JSONL file per session, a small Unix CLI, config-driven OpenAI-compatible model endpoints, confined memory and recall tools, and per-session sandboxes. Markdown and model context are derived projections, never authoritative copies.

### Target component architecture

The from-scratch direction, adopted on 2026-12-21, uses a Cordis-style component architecture. DeepSeek Harness is built on Cordis and makes model adapters, tools, session persistence, sandboxes, and the agent loop replaceable plugins; this is rationale, not a dependency. The target uses explicit mount, activation, and unmount lifecycle states; a shared context of named services with declared dependencies; reversible registrations with owners and disposers; typed durable and live events; and declarative profiles, bundles, and ordered configuration patches.

Model, tool, session persistence, sandbox, and agent-loop capabilities are intended to be replaceable through capability interfaces. This is a target direction, not a claim that the current modules already provide lifecycle or composition mechanisms. The current JSONL session, derived context, and separate model, tool, storage, and sandbox modules remain the implementation baseline until a separately reviewed architecture change lands.

Agents may choose among these design features while preserving the invariants and recording every contract change in this specification. Configuration reconciliation and hot reload are not pursued for the current process-restart architecture (2026-12-22): restart is the reload mechanism, and the pure component, service-context, and profile-patch modules remain tested design prototypes. Hot reload and untrusted plugins remain blocked unless a concrete long-lived or plugin requirement defines lifecycle, provenance, isolation, approval, active-run coordination, and failure recovery. Implementation uses the worktree, review, and commit process.

### Sources

- https://arxiv.org/abs/2608.25512
- https://github.com/deepseek-ai/deepseek-harness/
- https://github.com/deepseek-ai/deepseek-harness/blob/master/docs/architecture.md
- https://github.com/deepseek-ai/deepseek-harness/blob/master/docs/cordis-primer.md
- https://github.com/deepseek-ai/deepseek-harness/blob/master/SAFETY.md
- https://github.com/earendil-works/pi
- https://github.com/mistralai/mistral-vibe

### Key Concepts

- **Session**: one JSONL file with a versioned header and `id`/`parentId` entry tree.
- **Projection**: active-branch, compacted-context, and Markdown views derived from raw entries.
- **Workspace**: the isolated per-session data tree used when no project is attached; an explicitly attached project replaces it at `/workspace` in the sandbox.
- **Reranker**: a configured HTTP reranker (Cohere/vLLM or DeepInfra), invoked once per non-empty web search when an endpoint is configured.
- **Component**: a replaceable unit with an explicit lifecycle and owned registrations.
- **Service context**: named services with declared dependencies.
- **Disposer**: releases a registration or resource without implying undo of external side effects.
- **Durable event**: an append-only session event.
- **Live event**: a transient agent or capability event.
- **Profile or bundle**: declarative composition through ordered configuration patches.

### Versioning

- `VERSION` at the repository root is the single source of the application version (read that file for the current number). Dune generates `lib/version.ml` from it; `boilerplate --version` prints it before loading configuration, and RPC `get_state` plus `/state` report it as `version`. See `docs/versioning.md` for the full policy.
- The scheme is `MAJOR.MINOR.PATCH` semantic versioning over declared compatibility surfaces: session JSONL header and entry schema, RPC request/response/event envelope, TOML configuration keys and environment variables, CLI commands and global flags, model registry schema, and sandbox wrapper and network policy contract. While `0.x`, MINOR may carry a breaking change and PATCH alters no contract; from `1.0.0`, breaking any surface requires MAJOR. Prereleases use `~` (`0.2.0~rc1`) because opam's Debian-derived ordering places `-` above the release.
- The integer `version` in a session JSONL header (currently `3`) is a data format version separate from the application version; it changes only when the on-disk session format requires migration or explicit compatibility handling.

### Alternatives Considered

- Incremental Cordis feature adoption was rejected because the from-scratch direction supersedes it.
- Depending on DeepSeek Harness or the TypeScript Cordis runtime was rejected without a separate runtime decision.
- Treating a disposer as an undo mechanism was rejected because external side effects require explicit compensation or undo semantics.

## Contract

### Interface

```text
boilerplate [--config FILE] [--session-dir DIR] [--project DIR | --project-read-only DIR] [--network MODE] [--secrets-mount DIR ...] <command> ...
```

Commands include session creation, append/continue, model run and tool run, display/page/search, fork/rollback/compact, pi import, skill discovery, confined memory reads/writes, and web search.

`--help`, `--help=FORMAT`, and `-h` are accepted before or after a command, as
in `boilerplate --help run` and `boilerplate run --help`. They do not provide
per-command help. Before the payload delimiter, every `--help` or
`--help=FORMAT` token is normalised to `--help=plain`; after the delimiter,
option-like tokens are literal payload. To pass a literal `-h` or `--help`
payload word, put `--` before it; otherwise the CLI displays help. Command
execution rejects a `--` before the command; the delimiter only delimits
payload after the command. Help flags retain their normal precedence over
command validation.

The CLI uses a flat Cmdliner term with custom pre-normalisation and post-parse
validation. Per-command Cmdliner subcommands are not used; the normalisation
layer preserves free-form payload boundaries.

For `run` and `run-tools`, declared value options and flags valid for the
command remain options after the session id. Use `--` before literal
option-like payload words. `context-edit` accepts either `ID TARGET FILE` or
`ID TARGET --delete`; combining a replacement file with `--delete` is a usage
error.

In the separate-value form, a value-taking option consumes the following token
only when that token is not option-like. A token starting with `-` is
option-like except a bare `-`; use `--option=value` to pass a value that starts
with `-`.

### Configuration

- `--config` and `--session-dir` may each be specified at most once; duplicates are usage errors.
  `--network MODE` and repeatable `--secrets-mount DIR` are global options.
  Global options are accepted before the command. Commands without a free-form
  payload also accept them after the command. Apart from help handling, option
  parsing stops at the command's payload boundary; later option-like words are
  payload. Use an explicit `--` for literal help tokens. For `run` and
  `run-tools`, declared options may also appear after the session id until the
  first payload word.
- `PAGER` supports quoted and escaped words and is executed directly without a shell; malformed quoting and an empty value are errors. The `list` command prints only valid session ids.
- Settings are loaded from an optional TOML file selected by `--config FILE`, `BOILERPLATE_CONFIG`, or the standard user path `$XDG_CONFIG_HOME/boilerplate/config.toml` (falling back to `$HOME/.config/boilerplate/config.toml`). An explicitly selected missing file is an error; an absent default file is allowed.
- Supported tables are `[agent]` (`session_dir`, `project_dir`, `project_read_only`, `max_turns`, `output_limit_retries`, `max_identical_tool_failures`, `auto_compact`, `auto_compact_percent`, `auto_compact_keep_user_turns`, `auto_compact_max_tokens`, `system_prompt_file`, `append_system_prompt_file`, `context_dir`, `docs_dir`), `[models]` (`registry`, `default`, `profile`, `connect_timeout_seconds`, `timeout_seconds`), named `[profiles.<name>]` (`provider`, `model`, `thinking`), `[sandbox]` (`wrapper`, `env_file`, `tool_timeout_seconds`, `network`, `read_only_mounts`, `read_write_mounts`, `secrets_mounts`, `path_prepend`), `[search]` (`url`, `cache_dir`, `stats_path`, `command`, `command_timeout_seconds`, `kagi_api_key`, `mojeek_api_key`, `session_index.candidate_limit`, `session_index.recency_weight_percent`, `session_index.half_life_days`, `session_index.busy_timeout_seconds`), `[rerank]` (`endpoint`, `endpoint_model`, `endpoint_api_key`, `format`, `timeout_seconds`), `[runtime]` (`curl`, `pager`), `[inputs]` (`skills`, `memory`), `[subagent]` (`timeout_seconds`, `max_depth`), `[rpc]` (`binary`), `[terminal]` (`color`, `input_prompt`, `agent_prefix`, `show_thinking`), named `[subagents.<name>]` (`profile`, `thinking`, `tools`, `system_prompt_file`), and named `[validation.<name>]` (`stdin`, `block`, `timeout_seconds`, `extensions`, `command`). Unknown keys, duplicate keys, malformed TOML, and wrong types or invalid integers fail closed without echoing values.
- Named `[validation.<name>]` tables configure host-side pre-write and pre-edit validators. Rule names use `Model_profile.valid_name`; each rule requires a non-empty `extensions` string array and `command` string array. Extensions start with `.` and contain no slash or NUL. The executable is non-empty, and `stdin=false` requires a `{file}` placeholder in an argument after argv[0]. Optional `stdin` defaults to `false`, `block` defaults to `true`, and `timeout_seconds` is a positive integer defaulting to `30`. Unknown fields, duplicate assignments or rule names, empty named tables, invalid names, wrong types, and missing placeholders fail closed without echoing command values. A leading `~/` in the first executable expands using `HOME` for both TOML and `BOILERPLATE_VALIDATION` environment JSON; missing `HOME` is an error.
- Named `[subagents.<name>]` tables define reusable subagent roles. Role names use `Model_profile.valid_name`; every role requires at least one of the optional `profile`, `thinking`, `tools`, and `system_prompt_file` fields. Profiles resolve at runtime against `BOILERPLATE_PROFILES`, thinking uses `Model_profile.valid_thinking`, tools are non-empty strings without NUL and are checked by existing capability validation, and prompt paths expand a leading `~/` using `HOME` or remain relative to the process working directory. Unknown fields, duplicate assignments/tables/roles, wrong types, empty tables, and invalid values fail closed without echoing invalid values. Roles normalize into `BOILERPLATE_SUBAGENTS`; an absent or empty environment value is not an override, so a TOML mapping applies when present and no roles are configured when no mapping exists. A non-empty environment value overrides TOML.
- The current non-empty environment override and prospective TOML validation assignment are validated before `Config.apply` mutates any environment mapping. Validation rules are normalized into the JSON object in `BOILERPLATE_VALIDATION`; the effective value is parsed strictly on every content-validation call. The current non-empty `BOILERPLATE_SUBAGENTS` override and prospective TOML role assignment are validated before the same mutation boundary, and both effective values are parsed again after apply. An absent or empty validation environment value is not an override: a TOML mapping applies when present, and no rules are configured when no mapping exists. Matching uses `Filename.check_suffix` and rules execute in deterministic name order. The proposed content is written to a cleaned temporary file using the matched rule extension, including compound suffixes and dotfiles. Every `{file}` occurrence after argv[0] is replaced with that path. With `stdin=true`, the file is connected to validator stdin; otherwise stdin is `/dev/null`. Execution uses direct argv under `/usr/bin/timeout --kill-after=5 TIMEOUT`, with approximately 8 KiB bounded stdout and stderr diagnostics and UTF-8-safe truncation markers.
- A blocking validator failure returns `validation NAME failed: DIAGNOSTIC` and leaves the target untouched. For every rule, timeout, launch/exec failure (including timeout statuses 125, 126, and 127), and malformed configuration return an error even when `block=false`. Only an ordinary nonzero exit from a non-blocking validator returns `validation warning NAME: DIAGNOSTIC` and permits the write. Empty validator output includes the exit status. `write_file` validates before its existing sandbox write; `edit_file` validates the simulated update before `write_atomic`. Successful write output includes a line-count confirmation only when the exit code is 0 and the previous line count is known, using exactly `wrote <path>: +<added>/<removed>` (no minus sign on the removed count); unknown counts omit the confirmation line. Edit confirmations retain their existing behaviour, with warnings appended and explicit lint unchanged. Subagent file tools inherit the same dispatcher behaviour.
- Text entering durable storage or returned to a model is guarded by the shared
  `Hidden_unicode` helper. Malformed UTF-8 sequences are replaced with U+FFFD
  by `Hidden_unicode.clean`, JSONL reads and writes, byte-range reads, and model
  request construction. Only Unicode tag-block characters U+E0000-U+E007F
  are stripped, on both ingest and read. Zero-width/format characters, bidi
  controls, soft hyphen, BOM, and C0/C1 controls other than tab, LF, and CR are
  reported but preserved. Reports are bounded and contain class counts, code
  points, and original byte offsets; decoded hidden text is never included in
  tool output, diagnostics, or session records. Existing files are not mass
  rewritten: read-side cleaning protects already-poisoned files, sessions,
  retained fetch/search entries, and memory without destroying the evidence.
  This applies to file writes and edits, session JSONL and recall, `get_messages`,
  fetch and retained-content reads, memory operations, and search results.
- Every successful `write_file` returns one bounded stats line naming `created`
  or `overwrote`, with `lines=N`, `characters=N` (UTF-8 code points), and
  `bytes=N`. It never echoes `content` in `Tool.stdout`, `Tool.stderr`, or
  persisted tool-result details. The existing `wrote <path>: +<added>/<removed>`
  line is retained when the previous line count is known, and validation
  warnings are retained with any supplied content redacted from diagnostics.
- `[terminal] color` maps to `BOILERPLATE_COLOR` and accepts `auto` (the default), `always`, and `never`; `true`/`on`/`yes` and `false`/`off`/`no` are accepted aliases. `always` enables ANSI styling, `never` disables it, and `auto` enables it only when stdout is a TTY, `TERM` is not `dumb`, and `NO_COLOR` is absent or empty. Non-TTY output remains plain in the default mode. This colour-emission setting does not select a theme.
- Both interactive clients start in the dark theme. `/theme` reports the current theme, `/theme light` selects light, and `/theme dark` selects dark. Theme selection is in-memory only: there is no automatic terminal/theme detection, persistence, configuration option, or environment variable for it. The line terminal prints theme reports and updates in plain form.
- `[terminal] input_prompt` maps to `BOILERPLATE_INPUT_PROMPT` and defaults to `> `
  including the trailing space. `[terminal] agent_prefix` maps to
  `BOILERPLATE_AGENT_PREFIX` and defaults to the empty string. The default entry
  prompt is `> ` and the default reply has no `agent> ` prefix. Setting
  `input_prompt = "you> "` and `agent_prefix = "agent> "` restores the previous
  labels. ANSI styling applies to configured prompts when enabled, while
  tool-result and error styling is unchanged.
- `[terminal] show_thinking` maps to `BOILERPLATE_SHOW_THINKING`, accepts a TOML Boolean, and defaults to `false`. The terminal command accepts `--show-thinking` and `--hide-thinking`, and `/thinking on|off` toggles the current client. Enabled reasoning uses a distinct `thinking> ` prefix, dim/magenta in the dark theme and magenta in the light theme when styling is active; disabled output retains the existing answer-only terminal behaviour. RPC thinking events are independent of this setting.
- The TOML parser uses Otoml 2.0.0 (MIT), which implements TOML 1.0.0 (not
  1.1). It accepts TOML 1.0.0 multiline basic and literal strings, full escape
  sequences, quoted and dotted keys, underscores in numbers, inline comments,
  and single-line or multiline arrays with trailing commas. Values are limited
  to strings, integers, booleans, and arrays of those scalars; floats, dates and
  times, arrays of tables, nested arrays, inline tables, and tables nested
  inside arrays fail closed. Ordinary tables are flattened to dotted keys. The
  parser rejects duplicate keys and tables, flattened key collisions, invalid
  named-table shapes, and empty named tables; schema validation still rejects
  unknown keys, invalid types and named-table names, and invalid values. Otoml rejects duplicate keys and tables;
  syntax diagnostics include line and column information without echoing
  credential values (see `Config`).
- Non-empty environment variables override the corresponding TOML value; config values apply to the process environment only when that variable is absent or empty. `--config` takes precedence over `BOILERPLATE_CONFIG` and the standard user path. Configuration is loaded once at startup; hot reload and reconciliation remain gated.
- Path-valued configuration entries (agent session/project/prompt/context/docs paths, model registry, sandbox wrapper/env_file/mounts/path_prepend, search cache/stats and command executable, inputs roots, RPC binary, and runtime curl) expand a leading `~` or `~/` using `HOME`; missing `HOME` with a matching path is an explicit error. TOML values and existing environment overrides receive the same expansion. Relative paths remain relative to the process working directory, including prompt-file paths (not the configuration file directory).
- `[rerank] endpoint` maps to `BOILERPLATE_RERANK_URL`; `[rerank] endpoint_model` maps to `BOILERPLATE_RERANK_MODEL`; `[rerank] endpoint_api_key` maps to `BOILERPLATE_RERANK_API_KEY`; `[rerank] format` maps to `BOILERPLATE_RERANK_FORMAT` and accepts `auto` (default), `cohere`, or `deepinfra`. CURL is validated with `Util.validate_executable` as an absolute existing executable before use. Cohere/vLLM requests contain `query`, `documents` (title plus newline plus content), `top_n`, and optional `model`, and responses contain a `results` or `data` array with finite `relevance_score` or `score` per deduplicated document and unique in-range `index` values. DeepInfra requests contain `queries` (one-element array) and `documents`, and responses contain a `scores` array in document order; `auto` selects DeepInfra for `deepinfra` hosts or `/v1/inference/` paths. The API key is sent only as an Authorization bearer token in a temporary mode-0600 curl config file, never in command arguments or logs. Endpoint URLs must use HTTP or HTTPS, reject query/fragment components, and resolve to IPv4 addresses pinned with curl `--ipv4 --resolve`; HTTPS may use public or loopback/private addresses, while HTTP is limited to loopback/private addresses. Connection and total timeouts use `[rerank] timeout_seconds` / `BOILERPLATE_RERANK_TIMEOUT` (default 30 seconds), and responses are bounded to 1 MiB. When the endpoint is unset or empty, ranking preserves deduplicated provider order without reranking; no local Python runtime or weights path exists.
- There is no built-in LLM provider, model, registry, or `baseUrl`
  default. Fixed public web-search provider endpoints for mwmbl, Mojeek, and
  Kagi are explicit exceptions. The optional command provider uses only the
  operator-configured executable. SearXNG uses
  its configured endpoint. Model selection and registry location must be
  configured explicitly or supplied on the command line. Model registry format
  remains JSON with a top-level `providers` object.

### Project attachment

- `[agent] project_dir` maps to `BOILERPLATE_PROJECT_DIR`; `[agent] project_read_only`
  maps to `BOILERPLATE_PROJECT_READ_ONLY` as the Boolean environment strings
  `true` or `false`. The environment accepts `true`/`false` and `1`/`0`,
  case-insensitively and with surrounding whitespace. Unset or empty values
  default to read-write, and normalized output is `true` or `false`. Invalid
  read-only values are errors even when no project directory is present. An
  explicitly empty TOML `project_dir` is an error. Non-empty environment values
  retain the normal configuration precedence over TOML.
- Global `--project DIR` selects an explicit read-write attachment and
  `--project-read-only DIR` selects an explicit read-only attachment. The
  options are mutually exclusive, may appear before the command, and may each
  be specified at most once; duplicate same-mode options are rejected.
  Fixed-argument commands also accept trailing global options. For
  prompt-bearing commands, use the global-option-before-command form; words
  after the payload begins are not consumed as global options. They override
  both configuration values. Thus `--project`
  explicitly selects read-write access even when configuration says read-only;
  with neither option, the environment/config values apply; if neither
  `project_dir` nor a CLI project option is set, session commands default to the
  invocation directory (`Sys.getcwd ()`) in the configured read-only mode
  (read-write unless `project_read_only` / `BOILERPLATE_PROJECT_READ_ONLY`
  selects read-only).
- CLI project paths are validated for every command. Project and session
  directories must exist, be directories, and be canonicalized with `realpath`;
  the project may be `/`. For session commands, the session directory may equal,
  contain, or sit inside the attached project, and no project/session relationship
  is rejected. The invocation-directory default has no separate marker or path
  exclusion. Configured project paths are validated for session commands;
  non-session commands such as `web-search` and `skills-list` do not fail solely
  because a configured project path is missing or invalid. This exemption covers
  path validation only. Malformed TOML, wrong value types, explicitly empty
  `project_dir`, and invalid read-only values remain configuration errors. Empty,
  nonexistent, and non-directory paths are rejected. The canonical directory and
  normalized read-only mode are written back to the process environment after
  `Config.apply`, so RPC servers, terminal clients, shell execution, and subagent
  children inherit them.
- `Store.create`, `Store.fork_jsonl`, and pi import additively record the current
  `Project.of_env` attachment as `projectDir` and `projectReadOnly` in new
  version-3 headers. `Pi_migration.convert` uses the same current invocation
  environment, with an optional explicit attachment for callers that supply
  one. Header parsing ignores and preserves unknown fields, and headers created
  without a project retain their previous shape. Metadata is per invocation:
  a later invocation uses its own resolved project (or invocation-directory
  default) and does not restore an attachment from an older or source header.
  The header `cwd` remains the process working directory; project attachment
  and network policy are separate metadata. `Store.create`, fork, and pi import
  record the current effective `network` string as well as the project fields.
- When `BOILERPLATE_PROJECT_DIR` is set, `sandbox.sh` validates and
  canonicalizes that directory and binds it at `/workspace` instead of the
  session workspace. The session directory is canonicalized, but no
  session-directory tmpfs is added and no project/session relationship is
  rejected. Read-write mode uses `--bind` and `HOME=/workspace`; read-only mode
  uses `--ro-bind` and `HOME=/tmp`. The command starts in `/workspace`, host
  environment isolation remains in force, network access follows the configured
  [`sandbox`] network policy, and no host data tree beyond the project, resolved
  documentation, and explicitly configured sandbox mounts is mounted. Direct
  callers without a project retain the session workspace bind and
  `HOME=/workspace` behavior. Project mode does not require the canonical session
  workspace to exist.
- `Docs.resolve` selects the documentation directory from
  `BOILERPLATE_DOCS_DIR` / `[agent] docs_dir` when set, otherwise the resolved
  executable's sibling `docs/` directory when it contains a readable regular
  `index.md`. Executable resolution uses `/proc/self/exe` when available and
  otherwise PATH lookup for a bare executable name, so a relative
  `Sys.executable_name` never resolves docs from the current working directory.
  An explicit path must exist, be canonicalized with `realpath`, and be a
  readable directory with a regular, readable `index.md`; a missing, unreadable,
  non-directory, or invalid explicit path returns an error. An absent or invalid
  default directory yields no documentation and no prompt pointer. The documentation root may be `/` and may
  overlap the project, session directory, system paths, or
  `/opt/boilerplate-docs`; no documentation or mount path-relationship refusal
  applies. When resolved,
  `sandbox.sh` binds the directory read-only at `/opt/boilerplate-docs` inside
  the sandbox without modifying the host workspace, and `read_file` and
  `search_files` translate the reserved `.boilerplate-docs/` path prefix to
  `/opt/boilerplate-docs/`. Documentation can be edited through a writable
  configured mount at its host path. The
  built-in `/opt/boilerplate-docs` bind is a read-only view; a configured mount
  at that destination takes precedence as described below. When resolved, a
  workspace entry named `.boilerplate-docs` is rejected explicitly before sandbox
  execution because it collides with the virtual documentation path; without
  resolved documentation the prefix is not translated.
- `[sandbox] read_only_mounts`, `read_write_mounts`, and `path_prepend` map to
  JSON-array environment variables `BOILERPLATE_SANDBOX_READ_ONLY_MOUNTS`,
  `BOILERPLATE_SANDBOX_READ_WRITE_MOUNTS`, and
  `BOILERPLATE_SANDBOX_PATH_PREPEND`. Each mount path expands a leading `~/`
  from `HOME`, must be absolute, and canonicalizes with `realpath` to an existing
  regular file or directory; `/` is allowed. Mounts are bound at the same
  absolute path inside the sandbox (read-only or read-write). `path_prepend`
  entries must canonicalize to configured mounted directories and are prepended
  to the sandbox `PATH` in order. These are operator configuration, never model
  tool arguments.
- Built-in system, project/workspace, results, and documentation mounts are
  applied first. Configured read-only, secrets, and read-write mounts follow
  in canonical destination depth order, ancestors first. Among configured
  mounts only, deeper paths win; at identical canonical paths, read-only mounts
  precede read-write mounts, so the writable mount wins deterministically.
  Configured ancestors can shadow deeper built-in destinations: `/` or `/opt`
  can hide `/workspace`, `/opt/boilerplate-docs`, `/opt/boilerplate-results`,
  or `/tmp`. A `/` mount can leave `/workspace` absent, so `--chdir /workspace`
  may fail. Configured mounts may overlap the project, session directory,
  documentation, system paths, or one another; session-directory exposure and
  `/` mounts are also trusted operator choices, not automatic refusals.
  Configuration and sandbox mounts are trusted operator policy, not a security
  boundary.
- `[sandbox] env_file` maps to the optional string environment variable
  `BOILERPLATE_SANDBOX_ENV_FILE`; missing or empty values disable it. The path
  expands a leading `~` or `~/` using `HOME`, remains relative to the process
  working directory when relative, and must name an existing regular file.
  `sandbox.sh` canonicalizes it with `realpath` and appends a read-only bind at
  `/opt/boilerplate-env` after configured mounts. The file is sourced inside
  the sandbox after `--clearenv` with `set -a`, so all its variables are
  exported to the requested sandboxed command and arbitrary argv is preserved.
  Missing or non-regular files are rejected, and a non-zero final status from
  sourcing fails the command; commands inside the env file retain normal shell
  semantics. The file can override wrapper defaults such as HOME, PATH, and
  LANG. Without an environment file, the existing direct `-- "$@"` behavior is
  unchanged.
  This is an internal execution mount and is not included in visible mounts.
- `[sandbox] network` maps to `BOILERPLATE_SANDBOX_NETWORK` and defaults to
  `off` when unset or empty. Values are validated and normalized through
  `Network_policy.parse`; the global `--network MODE` option overrides TOML and
  inherited environment values and follows the existing global-option placement
  rules. Startup validates the effective value before session creation and writes
  the normalized mode to the process environment for runtime child processes
  and sessions and passes it to the sandbox wrapper. New, forked, and imported
  version-3 headers record the effective policy string as `network`; older
  headers without the field remain valid. `off` runs an isolated network
  namespace with sandbox loopback only; `loopback` also permits loopback
  addresses (`127.0.0.0/8` and `lo`) through a filtered `pasta` namespace
  (the filter alone does not prove reachability of a specific host-loopback
  service); `lan` permits loopback and RFC1918 IPv4
  while blocking public IPv4, with DNS (UDP/TCP port 53) permitted only to
  private/loopback resolvers; `public` permits loopback and public IPv4 while
  blocking private/LAN, link-local, CGNAT, multicast, documentation, and all
  other IANA special-purpose ranges matching `Net.is_public_ipv4`, with an
  explicit DNS exception allowing UDP/TCP port 53 to the host's configured IPv4
  nameservers even when they are private; `all` shares the host network
  unfiltered. Filtered modes require `pasta` and `nft`, fail explicitly when
  unavailable, and are IPv4-only. No mode grants credentials, SSH keys, or
  forwarded agents.
- `[sandbox] secrets_mounts` maps to the JSON-array environment variable
  `BOILERPLATE_SANDBOX_SECRETS_MOUNTS` and defaults to an empty list. This is a
  config-only variable: it is excluded from sandbox wrapper environments, and
  secrets are included in the wrapper's read-only mount list. The repeatable
  global `--secrets-mount DIR` option collects multiple directories
  and replaces the configured list when supplied. Secrets paths use the same
  expansion, canonicalization, and structural validation as other mounts and are
  passed to the sandbox wrapper as additional read-only mounts. They participate
  in the configured-mount precedence ordering and are never enabled by a
  non-empty default.
- Read-only secrets mounts are opt-in credential capabilities. Mounting an
  encrypted store or keyring read-only still exposes its contents and
  decryption to sandboxed shell commands; it is not a confidentiality boundary.
  This is a lower-risk credential capability alternative to broader credential
  access and is not enabled by default. The prompt warns when secrets mounts are
  active while network policy is not `off`.
- Workspace `shell`, `read_file`, `write_file`, `search_files`, and post-edit
  lint execution use the project bind. These tools accept optional positive
  `timeout_seconds` overriding `[sandbox] tool_timeout_seconds` /
  `BOILERPLATE_TOOL_TIMEOUT` for one call (schema default 30 seconds); the
  `subagent` tool's optional `timeout_seconds` defaults to 600 seconds. Host-side
  `edit_file` confinement uses the same canonical project root or a configured
  read-write mount, rejects traversal and symlink escapes, and returns
  `project is read-only` before
  writing when read-only mode is active. Session-directory paths within the
  project are not separately excluded from host-side file or image operations.
  New session workspaces are still created, but project edits and other
  project-mode tools do not require a missing workspace to be recreated.
  Subagent children inherit the same project mount and read-only policy while
  retaining distinct session workspaces.
- Attaching system directories, home directories, sensitive trees, session
  directories, explicitly overlapping mounts, or `/` is an operator choice;
  structural validation still applies. Canonicalization and subsequent bind or
  edit operations are separate steps, so path replacement between them remains a
  TOCTOU residual. Bubblewrap is filesystem containment, not a hard security
  boundary, and configuration and sandbox mounts are trusted operator policy.

### System prompts and early context

- The embedded base prompt states the harness role, workspace/read-only path boundaries, `/workspace` shell isolation, relative file-tool paths and absolute paths inside configured mounts, the built-in read-only documentation mount, schema-driven tool use, skill loading with `skill_read`, read-only skill resources, memory/scratchpad distinction, the daily-log rule (write `daily/YYYY-MM-DD.md`
through `memory_write(target="daily")` after meaningful interactions with a
summary and a pointer to the durable record), task discipline (read before
editing, smallest coherent change, verify with tests/commands and report what
was run, change strategy or report the blocker after two failed attempts,
delegate parallel/self-contained work to subagents, and respect
path/permission errors), truthful/verified reporting, error handling, and
concise responses with paths. A replacement file replaces this base while the documentation section remains appended when documentation resolves.
- `Prompt_runtime.load` assembles the built-in base prompt, an optional replacement file, an optional append file, and an optional early-context directory after configuration is applied. Replacement takes precedence over the base; append follows a blank line. Explicitly configured missing, unreadable, non-regular, empty, or oversized prompt files and unreadable context directories return errors. Each prompt file has an independent 1 MiB read bound.
- When a documentation directory resolves, `Prompt_runtime` appends a `## Documentation` section pointing at `.boilerplate-docs/index.md` and instructs the agent to read the relevant page on demand with `read_file` or `search_files`. The pointer is appended even when a replacement system prompt is configured. A missing or invalid explicit docs directory returns an error; an absent default directory omits the section.
- The context directory includes non-hidden regular files in `String.compare` filename order, skips directories, symlinks, and whitespace-only files, rejects newline-bearing filenames, and formats entries under `## Early context`. Empty directories omit the section. The assembled prompt is deterministic while its inputs are unchanged.
- The valid skill catalogue is appended as a separate stable `## Skills` section containing only skill names and descriptions. An absent implicit `./skills` root is ignored; an explicitly configured unreadable root returns an error. Invalid-skill diagnostics are excluded from the prompt and remain available through `skill_list`.
- CLI model commands load the assembled prompt after configuration. RPC loads it once at server startup and reuses that snapshot for every prompt; spawned RPC clients and terminal sessions use the server snapshot. Subagent children load the same settings in their own processes. Prompt loading failures propagate through the CLI, RPC startup, or child error path.
- `Prompt_runtime.load_detailed` retains source labels alongside the prompt. RPC `get_state` exposes `systemPromptSource` as a label summary and `systemPromptDetails` as structured kind/path records. The built-in source is `embedded`; replacement, append, and each included context file are identified by path. A non-empty skill catalogue also identifies its resolved root; an empty catalogue adds no skills source. A resolved documentation directory adds a `docs` source identified by path. Prompt contents are not exposed in either field, and the labels remain fixed for the server snapshot.
- `Prompt_runtime.load_detailed` appends a compact `## Environment` section to
  CLI, RPC, and subagent prompts. `Runtime_visibility` reports the effective
  network mode and description, credentials granted `false`, sandbox-visible
  mounts with access and kind, and reranker status. State and RPC use the same
  projection; invalid mount configuration produces `valid:false` and an explicit
  error rather than a state or prompt crash.
- Each model request, including tool continuation turns and subagent requests, contains one ephemeral leading `system` message with the assembled prompt and catalogue. The prompt is never appended to session JSONL or durable context projections. Persisted `role:"system"` entries are filtered only from model-call messages; durable projections retain persisted system entries. Callbacks, streaming deltas, tool results, and durable usage records retain their existing behaviour. Before model token estimation and model request construction, the agent loop applies `Context.compact_old_tool_results ~keep_recent_turns:3` to the durable projection: tool results before the last three user turns have only `content` replaced by a one-line UTF-8-safe summary of at most 300 characters, derived from `details.summary` when non-empty or from the tool name and first content line otherwise. The last three user turns and everything after them stay verbatim; with fewer user messages, the first user message is the boundary, and with no user messages all tool results are eligible. `role`, `tool_call_id`, `tool_name`, `tool_calls`, `details`, and assistant `thinking`/reasoning replay are preserved. `Context.messages` and RPC `get_messages` remain unchanged, compaction planning uses the durable projection, and durable JSONL is not rewritten.
- Capability-based `*_with_system_prompt` APIs are an explicit exception: a `Model.capability` has no effective metadata, so capability chat writes no usage record and capability tools write usage without `model` metadata. Provider-model, RPC, CLI, and subagent paths remain metadata-aware.

### Constraints

- The JSONL file is authoritative. Existing entries are never rewritten or deleted.
- Markdown is generated only for display and is never parsed back into a session.
- Skill discovery and existing pi JSONL inputs are read-only. `[inputs] skills` (or `BOILERPLATE_SKILLS`) selects the skills root, defaulting to `./skills`. A skill directory attached as a project uses the normal project write tools; there is no writable skill overlay or skill-write tool.
- `[inputs] memory` (or `BOILERPLATE_MEMORY`) selects the memory root, defaulting to `./memory`; `BOILERPLATE_PI_MEM` is renamed to `BOILERPLATE_MEMORY`. Memory file contents are writable only through the confined `memory_write`, `memory_edit`, `memory_forget`, `memory_delete`, and `scratchpad` tools. `memory_read`, `memory_search`, the CLI `memory` command, and session recall do not write memory file contents, but read/list/search/scratchpad operations create a missing configured root for first use. Model memory paths are confined to the configured root and reject absolute paths, traversal, symlink escapes, and non-regular files.
- Existing pi JSONL inputs remain read-only; `import-pi` takes an explicit read-only source path with change detection, while skill and memory paths are confined to their configured roots. Skill resources are confined to each skill's resolved directory, which permits per-skill symlinks into a shared tree.
- Model selection is config-driven. `provider_model` must use `provider/model` format, splitting at the first slash and permitting further slashes in the model id, and name a configured provider and model. HTTP model base URLs, including model-specific overrides, must resolve only to loopback or private-network addresses; HTTPS model base URLs from the trusted registry may resolve to public IPv4 addresses. Link-local and special-purpose addresses are rejected, and validated addresses are pinned at request time. The registry (with its credential commands) is trusted operator configuration. No LLM provider, model id, registry, or `baseUrl` has a built-in default.
- A model registry entry MAY declare `input` as an array containing the strings `text` and `image`. A missing `input` field means text-only. The loader exposes whether `image` is present as `Model.config.supports_images`; a non-array value, a non-string element, or an unknown capability is a fail-closed registry error.
- Pi-compatible OpenAI-completions registry fields are respected fail-closed: effective `api` is model `api` overriding provider `api`, defaulting to `openai-completions`, and any other effective API errors while malformed provider/model `api` declarations also error; `maxTokens` is a positive integer sent through `compat.maxTokensField` (`max_tokens` or `max_completion_tokens`, defaulting to `max_tokens` only for Pi-detected legacy providers/URLs: chutes.ai, DeepSeek, Moonshot, Cloudflare AI Gateway, Together, NVIDIA, Ant-ling, and Z.ai, otherwise `max_completion_tokens`); `samplingParams` is an object merged into the request body and `samplingParamsByThinkingLevel` maps valid thinking levels to objects whose fields override it for the selected thinking level; sampling parameters are applied after named thinking fields so they win on conflicts. `compat.supportsDeveloperRole` (boolean, default true only for provider `openai` or a base URL containing `api.openai.com`) sends system messages with the `developer` role for reasoning models when true; `compat.supportsUsageInStreaming` (boolean, default true) omits `stream_options` when false. Existing `supportsReasoningEffort`, `thinkingFormat`, and `chatTemplateKwargs` rules remain; `requiresReasoningContentOnAssistantMessages` defaults to auto-detected true for provider `deepseek` or base URLs containing `deepseek.com`, and otherwise defaults to false. Metadata fields `name`, `inputLimits`, `promptCache`, `supportsStore`, `supportsLongCacheRetention`, `sendSessionAffinityHeaders`, `sessionAffinityFormat`, `headers`, and `modelOverrides` are ignored; `$NAME` API-key interpolation is unsupported (`!command` and literal keys remain).
- `[agent] max_turns` (or `BOILERPLATE_MAX_TURNS`) configures the tool-loop turn limit. It defaults to 1000 and must be a positive integer.
- `[agent] output_limit_retries` (or `BOILERPLATE_OUTPUT_LIMIT_RETRIES`) defaults to `6`, and `[agent] max_identical_tool_failures` (or `BOILERPLATE_MAX_IDENTICAL_TOOL_FAILURES`) defaults to `0` (disabled). Both must be non-negative integers; invalid environment values fail tool-run validation.
- A model registry entry MAY declare `cost` as an object with exactly four
  finite, non-negative USD-per-million rates: `input`, `output`, `cacheRead`,
  and `cacheWrite`. A present object MUST contain all four fields; unknown,
  duplicate, partial, or malformed fields are registry errors. Missing or null
  `cost` means the model is unpriced. The basic implementation supports only
  the existing OpenAI-compatible path and does not fetch prices.
- For a priced model, response usage MUST be normalized into disjoint
  uncached-input, output, cache-read, and cache-write buckets before applying
  rates. For the existing pi-compatible OpenAI-completions path, absent
  cache-write fields are defined as zero, and an absent cache-read field is also
  zero unless the cache-miss derivation below applies, following pi commit
  `d5c6ac0` (`parseChunkUsage` in `packages/ai/src/api/openai-completions.ts`):
  https://github.com/earendil-works/pi/blob/d5c6ac060b2949b62a0ff274da7e27fb10ed0cbb/packages/ai/src/api/openai-completions.ts
  Other provider contracts must define their own omission policy. Malformed or
  negative provider counts are errors for every model, while legacy stored JSON
  remains readable. If cache counts
  are included in `prompt_tokens`, uncached input is `prompt_tokens` minus
  both cache counts. Negative or inconsistent results, including a reported
  `total_tokens` inconsistent with prompt plus completion tokens, are errors.
  Missing prompt or output counts produce an unknown per-call cost. When
  prompt and cache-miss counts are present but cache-read is absent, cache-read
  is derived by subtracting cache-miss and cache-write from `prompt_tokens`,
  using zero for an omitted cache-write under the policy above; this derivation
  overrides the zero default for cache-read. The same
  zero-default applies when reconstructing prompt totals. Reasoning
  tokens remain included in output and are not priced separately.
- Every new model call persists a `usage.cost` summary in the existing usage
  JSON record; unpriced or incomplete calls contain JSON `null` entries.
  It contains `input`, `output`, `cacheRead`, `cacheWrite`,
  `subtotal`, `total`, `complete`, and `calls`. Category fields and `subtotal`
  contain the known USD subtotal or null; `total` is numeric only when every
  call is priced and complete, otherwise null. `calls` contains one cost object
  or null per model call. Each non-null entry has numeric `input`, `output`,
  `cacheRead`, `cacheWrite`, and `total` fields in USD, with `total` equal to
  their sum within floating-point tolerance. `complete` is a Boolean, true only
  when `calls` is
  non-empty and every entry is a valid cost object; otherwise it is false. An
  unpriced or incomplete per-call entry is represented by JSON `null`, and
  summary fields without a known subtotal are also null. Legacy entries without
  `usage.cost` remain readable
  and contribute an unknown call when aggregated. A stored summary whose call
  count disagrees with `modelCalls` contributes an unknown call and no trusted
  subtotal. Cost is calculated
  from final cumulative streaming usage, not by adding stream chunks.
- A model registry entry MAY declare `contextWindow` as an optional positive integer. Missing or null values disable automatic compaction; wrong types, zero, and negative values are fail-closed registry errors. `maxTokens` does not participate in compaction decisions.
- `[agent] auto_compact` maps to `BOILERPLATE_AUTO_COMPACT` and defaults to `true`. `[agent] auto_compact_percent` maps to `BOILERPLATE_AUTO_COMPACT_PERCENT`, defaults to `85`, and must be an integer from 1 through 99. `[agent] auto_compact_keep_user_turns` maps to `BOILERPLATE_AUTO_COMPACT_KEEP_USER_TURNS`, defaults to `1`, and must be a non-negative integer; zero permits compacting all retained user turns. `[agent] auto_compact_max_tokens` maps to `BOILERPLATE_AUTO_COMPACT_MAX_TOKENS`, defaults to `0`, and must be a non-negative integer; when positive, the auto-compaction threshold is `min(percent/100 * contextWindow, auto_compact_max_tokens)`, and `0` disables the cap. Invalid values are errors.
- When automatic compaction is enabled and `contextWindow` is known, the agent shall estimate usage before every chat or tool model call, including tool continuation turns. For each message, the estimate uses UTF-8 byte lengths of answer content JSON with image payloads replaced by bounded placeholders (including tool-call blocks), optional details JSON, and tool-call/tool-result ids and names. Assistant reasoning and base64 image data are excluded from the estimate and from compaction summaries. Each message and the aggregate are capped at 16 MiB of characters; the capped sum is divided by four and rounded up. The ephemeral system prompt is included. Within a run, the newest response's provider `prompt_tokens` is used when present. Across runs, only the newest usage record representing one model call (or no `modelCalls` field) can supply that fallback; aggregate multi-call records are ignored. The largest of the estimate and available provider count is compared with the configured percentage, capped by `auto_compact_max_tokens` when that value is positive. A threshold crossing shall ask the active model to rewrite the draft summary into a concise structured handoff brief under 14,000 characters (preserving exact paths, commands, identifiers, errors, numbers, unfinished goals, and the next step), falling back to the bounded deterministic extractive summary on failure, empty output, or cancellation. Finalized summaries, including the appended recovery note, are capped at 16,000 UTF-8-safe characters. The deterministic fallback keeps only the last 8 user lines and 40 transcript lines, clips message text to 200 characters per line, caps other previous-summary text to a 4,000-character UTF-8-safe head/tail excerpt with an omitted-middle marker, replaces prior extractive sections instead of accumulating them, and keeps repeated compaction bounded. It shall append the checkpoint through `Store.compact_auto_with_summary_unlocked` (the fallback may use `compact_auto_unlocked`), count the summary model call in run usage, re-read the session, and use the compacted projection for the next model turn. Raw history remains unchanged.
- When automatic compaction finds no compactable context, including a store result of `nothing to compact`, it shall continue without appending an entry. Each agent run permits at most one successful automatic compaction; failed or no-op attempts do not consume that limit. A successful manual `compact_context` compaction also consumes this per-run allowance, so no later automatic compaction occurs in that run. Automatic compaction does not require a provider usage record.
- The model-facing `compact_context` tool accepts optional non-negative integer `keep_user_turns`, defaulting to `1`. The agent loop shall intercept it in tool-call order after appending the current prompt and assistant tool-call entries, ask the active model for the same structured handoff summary with deterministic fallback, and append the checkpoint through `Store.compact_auto_with_summary_unlocked`; `keep_user_turns` includes the in-flight prompt. The compaction event is emitted after the compact tool result is durable. Success returns the entry id and before/after message counts, while invalid arguments or `nothing to compact` produce a failed tool result and the loop continues; other store or projection failures remain fatal. The tool is included in default and subagent schema/allowlist catalogues.
- The deterministic draft summary used for model handoff and as fallback keeps the existing `[User Messages]` and `[Transcript]` sections and format, appending ` (entry <id>)` to user-message and transcript lines when the source entry has an id. A non-empty final summary shall end with exactly one recovery note stating that `session_search` and `session_read` retrieve raw entries omitted by compaction and that entry ids identify raw session entries; repeated compactions shall strip the trailing note from the previous summary before merging and append it once. The model handoff brief uses concise headings for Goals, Done and Working (Do Not Redo), Tried and Rejected (Do Not Retry), Findings, Files and State, and Next Step, preserving exact values and unfinished goals.
- Successful automatic or model-requested compaction shall emit the additive RPC event `context_compacted` with exactly `type`, `entryId`, `keepUserTurns`, `beforeMessages`, and `afterMessages`. Message counts describe durable projected context messages. RPC accepts `compact` with optional non-negative integer `keepUserTurns`, defaulting to `1`; terminal `/compact [N]` uses the same operation. The terminal displays a one-line compaction notice.
- Model requests use OpenAI-compatible SSE streaming (`stream: true`) and request usage with `stream_options: {include_usage: true}` unless the selected model sets `compat.supportsUsageInStreaming = false` (default true). Configured endpoints MUST terminate streams with a `[DONE]` data event, and each streamed choice MUST include a `delta` object. Text deltas emit live `message_update` events as they arrive; reasoning deltas emit the additive `thinking_update` event with exactly `type` and `text` fields; a transient retry emits a `request_error` event with the error message before the retried deltas; `message_end` carries only the final assistant reply and is not emitted for intermediate tool-call turns; exactly one `agent_settled` ends a prompt.
- Model-request transport retries are confined to `Model.complete_detailed_with_config`: curl exit statuses `7`, `18`, `28`, `35`, `52`, `55`, and `56` are transient, as is exit `22` when stderr contains `returned error: 429`, `500`, `502`, `503`, or `504`.
  At most three retries are allowed (four attempts total), with backoff delays of `0.25s`, `0.5s`, and `1.0s`.
  Before each attempt, the response buffer, stream parser, and parse error are reset; request, header, and error temp files are reused.
  A transient failure is retried after cancellable backoff whether or not any non-empty text or thinking delta was already emitted; cancellation returns `generation cancelled` without another attempt.
  Before each retry the process-wide attempt-error listener is called with the error message. The RPC server surfaces it as a `request_error` event and command-line frontends print it. A client treats the current assistant message as ended when it receives `request_error`, so the retried stream starts a new assistant message; text already displayed or printed remains visible, and only the completed response is persisted.
  Other curl statuses fail immediately with the existing `model request failed with status N: ...` message, and parse errors after a successful curl exit remain fatal without retry.
- Model responses expose `finish_reason : string option`. Non-streaming choices accept a non-empty string, null/absent/empty values produce `None`, and other types are errors. Streaming choices retain the last non-empty string; null, absent, and empty values leave the previous value unchanged, including usage-only events, and other types are errors.
- In tool runs, a `length` or `max_tokens` finish reason (case-insensitive) discards the response without persisting its text/tool calls or executing them when the per-run output-limit retry budget remains and more than one loop turn remains. Usage and model-call counts still include the discarded response. The next request gets tailored ephemeral user feedback (never persisted), and accepted responses clear it. Exhausted budgets and the last turn retain the existing acceptance behavior.
- A response with no structured tool calls whose visible prose outside fenced/inline code contains textual tool-call syntax, or an offered tool name followed by a JSON object/array, is discarded and retried with ephemeral feedback requiring one valid JSON object matching the tool input schema, or a code block for displayed syntax. At most three consecutive text recoveries are allowed; accepted responses reset the count. Code examples and ordinary prose do not trigger it.
- When a response carries structured tool calls and its visible prose outside
  fenced/inline code also contains tool-call markup (`[TOOL_CALLS]...[ARGS]...[/ARGS]...[/TOOL_CALLS]`,
  `<tool_call>...</tool_call>`, `<function=name>...</function>`,
  `<function_calls>...</function_calls>`, `<invoke name="...">...</invoke>`,
  `<|tool_call...>`, fullwidth `｜tool_call` / `tool_call｜` markers, or an
  offered tool name followed by a JSON object/array), the structured calls are
  the sole disposition: the markup is stripped from the persisted assistant text
  and is never executed. Fenced code blocks, inline code spans, and surrounding
  prose are preserved unchanged, and markup inside them is left untouched.
  Closing tags and `[ARGS]` are recognised within the current line only; a JSON
  payload may span lines while its brackets balance. A `[TOOL_CALLS]` block
  without a closing `[/TOOL_CALLS]` is stripped through its bracket-balanced JSON
  payload after `[ARGS]`, or to the end of its line when no balanced payload
  follows. Multi-line non-JSON payloads (e.g. `<invoke>` with `<parameter>`
  children) degrade to per-line marker removal.
- Each tool run with at least one model call appends one durable `type:"usage"` entry after its model turns, containing the aggregate `modelCalls` and a `usage` object with `promptTokens`, `completionTokens`, `totalTokens`, `cachedPromptTokens`, and `cacheCreationTokens` when reported, plus a `cost` summary for every new call; legacy records may omit it. Usage entries are excluded from the model-visible active path but remain in raw
  session history. Each model call's usage is recorded only in the session that
  made it; no child usage record is copied into the parent. `get_state` follows
  subagent tool-result child references recursively
  and includes descendant usage without copying records into the parent. A failed tool execution, including an unknown tool, execution error, or nonzero exit, is returned to the model as a failed tool result and the loop continues; only fatal store, model, usage-append, or tool-loop errors abort the run. With `max_identical_tool_failures > 0`, consecutive failures with identical tool name, canonical JSON arguments, and result text stop at the limit with exactly `Stopped this turn because the same tool call failed repeatedly. Send a new message to try a different approach.` Success or any different failure resets the count.
- The model-facing `shell` tool, CLI `shell` command, and `edit_file` post-edit `lint` command execute commands through non-interactive bash with profiles, rc files, and `BASH_ENV` disabled (`/usr/bin/env -u BASH_ENV /bin/bash --noprofile --norc -c COMMAND`). Fixed internal helpers for `write_file` and paged reads remain POSIX `/bin/sh`; validation commands execute directly without a shell.
- The `edit_file` tool accepts required string `path`, `oldText`, and `newText`, optional boolean `replaceAll` (default `false`), and optional string `lint`. The aliases `old_string`, `new_string`, and `replace_all` are accepted. It replaces exact, non-overlapping occurrences in a regular file in the attached project or isolated workspace, requires a unique match unless `replaceAll` is true, rejects empty search text and unsafe paths, and writes through a temporary file plus atomic rename while preserving permissions. Files are limited to 16 MiB. A non-empty `lint` command runs after the edit in the same project or session sandbox; lint failure is reported with the edit retained and does not roll back the write. A read-only project rejects the edit with `project is read-only`.
- When `edit_file` finds zero exact `oldText` occurrences, it returns the
  existing error heading followed by a JSON recovery payload capped at 3,600
  UTF-8 characters. The payload has a `status` of `candidate_found`,
  `ambiguous`, `no_candidate`, or `budget_exceeded`, and up to two candidates
  with line ranges and exact `actualText` preserving indentation and line
  endings. Candidate matching tolerates leading/trailing whitespace, blank
  lines, and LF/CRLF differences while remaining case-sensitive. Searches over
  40 lines or 8,000 characters, files over 1,000,000 characters, exhausted
  comparison bounds, and payload overflow return `budget_exceeded`. Failed
  calls write nothing and never apply a fuzzy edit.
- The `read_file`, `write_file`, `edit_file`, and `search_files` tools MAY accept `.` components such as `./note.txt` and `a/./b` in relative paths, canonicalised within the attached project or workspace; relative `..`, empty components, backslashes, NUL, and symlink escapes are rejected. They also accept absolute paths canonicalised inside a configured sandbox mount: `read-write` mounts for `write_file` and `edit_file`, and any configured `read-only`, `secrets`, or `read-write` mount for `read_file` and `search_files`. Absolute paths reject `..`, empty components, backslashes, NUL, symlink escapes, dangling final symlinks, and locations outside the configured mounts; the deepest matching canonical mount determines the effective access, with read-write winning at identical paths. A read-only project attachment still rejects relative project edits; absolute
paths inside configured read-write mounts are unaffected.
- `read_file` accepts optional zero-based non-negative `offset` (default 0) and `limit` (1..2000). Supplying either pages whole lines with default limit 400, no line-number prefixes, and a final `[read_file truncated: total_lines=N; next_offset=M]` trailer plus `truncated=true` when later lines exist. Offset at or beyond EOF is an explicit error (empty files allow offset 0 only); invalid types and bounds are errors. Omitting all paging options retains whole-file reads. For long single lines, `read_file` also accepts optional zero-based non-negative `byteOffset` (default 0) and `byteLimit` (1..1000000, default 8000); supplying either pages raw bytes and cannot be combined with `offset`/`limit`. Byte paging uses the trailer `[read_file truncated: total_bytes=N; next_offset=M]` with `truncated=true` when later bytes exist, rejects an offset at or beyond EOF with `offset N is beyond end of file (total M bytes)`, and may split a UTF-8 code point. Line paging does not split lines, so retrieving the middle of a line longer than the per-stream capture bound requires byte paging.
- Repeating `read_file` for the same canonical target, paging mode and range,
  modification time, and size returns a one-line `[file: ... already in
  context ...]` stub only while the original result remains in the
  model-visible conversation. A changed file or a different range returns the
  body again. Tracking is per session and subagent, resolves symlink targets,
  and is invalidated by compaction or message eviction, session resume or new
  RPC connections, and process/configuration restart. `.boilerplate-results/`
  reads and `fetch_content` `responseId` retrieval keep returning their bodies.
- `search_files` accepts optional boolean `regex` (default `false`), `mode`
  (`content`, `files_with_matches`, or `count`; default `content`), `contextLines`
  (0..5, content mode only), non-empty NUL-free `glob`, `limit` (1..200, default
  100), non-negative `offset` (default 0), and optional `maxColumns` (1..500).
  With only `pattern` and `path`, the argv remains
  `/usr/bin/rg --fixed-strings --line-number -- <pattern> <path>`. `regex=true`
  omits `--fixed-strings`; the non-content modes use `-l` and `-c`; context uses
  `-C N`; globs use `-g <glob>`; and column bounds use
  `--max-columns N --max-columns-preview`. After execution, stdout lines are
  sliced by `offset` and `limit`; when another page remains, the deterministic
  one-line marker `... truncated after N results; use offset M to continue.` is
  appended, where N is the number of results on the page and M is the next
  offset, and `truncated=true`. Pagination slices the full rg output rather
  than passing `-m`, which is per file and would hide matches beyond the page.
  The real rg exit status, including exit 1 for no matches, and the existing
  path/mount validation are preserved; a non-string `path` is rejected. Invalid
  option values, including any `contextLines` outside content mode, return
  explicit errors without echoing the rejected value.
- A tool whose combined `output_text` exceeds 16000 characters is saved in full
  under `<session_dir>/<id>.results/` using a unique mode-0600 file in a lazily
  created mode-0700 directory. Inline stdout contains only a notice with the
  virtual `.boilerplate-results/<filename>` path, original size, and a UTF-8-safe
  head/tail excerpt (2000 characters each, with the omitted middle marked); exit
  code is preserved, stderr is empty, and `truncated=true`. Save failure returns
  the original output unchanged, and outputs at or below the threshold are
  unchanged. `fetch_content` calls with a non-empty `responseId` and `read_file`
  calls on `.boilerplate-results/` paths are exempt from offloading because they
  are the retained full-text retrieval paths; a direct read of a notice path
  returns the saved text without creating another result file. `.boilerplate-results/`
  translates to the validated read-only `/opt/boilerplate-results/` mount for
  `read_file` and `search_files`. Byte paging retrieves middle sections of longer
  results in bounded slices, while each output stream remains subject to the
  per-stream capture bound.
- `memory_read` supports long-term, scratchpad, daily, note, subject, arbitrary root-file, and listing targets. Explicit `path` is accepted for note/file/subject targets and rejected for fixed long-term, scratchpad, daily, and list targets. `memory_write` supports long-term, daily, note, and subject targets with append or atomic overwrite; note paths are relative to `notes/`; subject paths are relative to `subjects/` and must use the `.md` extension. Explicit `path` is accepted for note and subject targets and is rejected for long-term and daily targets. Daily logs use UTC dates by default and accept explicit valid `YYYY-MM-DD` dates. Appends preserve blank-line separation, writes are bounded, and atomic replacement preserves permissions.
- `memory_edit` and `memory_forget` accept long-term, daily, note, or subject targets with optional `date` and, for note and subject targets, `path`, required non-empty `oldText`, and optional `replaceAll` (default `false`). Edit requires string `newText`; forget replaces the match with an empty string. A unique match is required unless `replaceAll` is true. `memory_delete` accepts the same target selection, with `path` allowed for note and subject targets, and requires boolean `confirm = true`; it deletes the whole confined file. All three require an existing target and preserve permissions through atomic replacement.
- Relative and symlinked memory roots and the `subjects/` target root are canonicalised before confinement checks; a symlinked `subjects/` root itself is rejected. A final memory symlink is followed only when its target is a regular file inside the configured root or, for subject targets, inside `subjects/`; writes replace that target and leave the symlink in place, while escaping and dangling final symlinks are rejected rather than replaced. Atomic replacement uses a temporary file and rename but does not fsync the file or containing directory, so crash durability is not guaranteed. Read, list, search, and scratchpad operations create a missing memory root and treat it as an empty store. Long-term and scratchpad reads return empty output when `MEMORY.md` or `SCRATCHPAD.md` is absent; other missing files return `not found`. Writes and mutating scratchpad actions create missing roots and directories. Scratchpad `list` creates an empty `SCRATCHPAD.md` when the root is new; memory edit, forget, and delete require an existing target. Directory enumeration and collection-time metadata failures during memory traversal are fatal and returned as errors; candidate resolution and individual file read failures during search are diagnosed and skipped. Search re-resolves each candidate immediately before reading; an untrusted writer can still replace a path after that check, so this narrows but does not eliminate the TOCTOU window. `memory_write` confirmations and tool-result summaries report input content bytes, excluding append separators, rather than resulting file size. Subject house-style filename and title checks are warnings in `stderr`, not errors.
- `memory_search` recursively searches non-hidden Markdown files with bounded
  reads and results, including symlink candidates that resolve to regular files
  inside the configured root. It uses case-insensitive ASCII whole-word matching
  with simple `s`/`es` stemming. Escaping, dangling, and unreadable candidates
  are diagnosed in `stderr` and skipped. The scratchpad contract is defined below.
- `session_list`, `session_search`, and `session_read` are read-only recall
  tools over session JSONL and per-session workspace artifacts, including
  subagent sessions. `session_list` shall list at most 50 sessions, newest
  first, counting raw entries for valid sessions regardless of file size;
  corrupt or unreadable sessions show `?` and report diagnostics on `stderr`.
- `session_search` shall use a persistent SQLite FTS5 index under
  `<search.cache_dir>/session-index/`. The index shall contain rendered
  entries from every valid session JSONL file, regardless of file size. Message
  entries with missing or empty content shall be skipped without an index
  document or source diagnostic. The index shall also contain bounded workspace
  artifacts (at most 100 artifact sources, 1 MiB per artifact,
  and 16 MiB aggregate artifact reads), and shall refresh incrementally when
  sources change. Its required non-empty `query` shall be whitespace-tokenised
  into quoted terms. The optional `mode` shall select `or` (the default, any
  term), `and` (all terms), or `phrase` (the exact term sequence); invalid modes
  shall return an error. Optional `since` and `until` shall be UTC bounds, with
  `since` inclusive and `until` exclusive. Invalid timestamps or `since >= until`
  shall return an error. FTS5 BM25 shall select at most K candidates, with K
  defaulting to 50, and total matches shall be counted before the candidate
  cap. `limit` shall remain the page size (1..20, default 5), and `page` shall
  be 1-based (default 1). All retained candidates shall be passed in one
  `rank_documents` call when a reranker is configured. The single final order
  shall combine the reranker score with a bounded recency boost, with
  `w = 0.10` and a 30-day half-life by default, and ties shall be broken by
  `doc_id`. If reranking fails, the whole candidate list shall use normalised
  BM25 plus the same recency boost and report
  `reranker unavailable; results ordered by BM25 + recency`; if reranking is
  disabled, the same BM25 ordering shall be used without that failure diagnostic.
  Every successful search output shall include `Total matches: <n>` and the
  requested `Page <page>`, with both as a header before normal result lines.
  Session labels shall use `session:<id> entry=<id> offset=<n>` and workspace
  labels shall use `workspace:<id>/<relative>:<line>`, followed by
  `ts=<UTC timestamp>`. Snippets shall be centred around the best query-term
  match. Zero-match, beyond-range, and cap-unavailable pages shall retain
  explicit messages. Incomplete sources, artifact bounds, candidate caps, and
  refresh problems shall report diagnostics on `stderr` and set `truncated`.
  The index shall use SQLite WAL so readers can use the current database during
  a refresh. If the refresh cannot acquire the write lock within the configured
  busy timeout, search shall serve the current index with the warning
  `index refresh busy; showing current index`. SQLite or libsqlite3 with FTS5
  shall be required; unavailability shall be an error, with no fallback to the
  previous search implementation.
  Optional `session_id` accepts one session id or a non-empty array of session
  ids. It restricts both session entries and workspace artifacts belonging to
  those sessions. The selector is applied before match counting, candidate
  caps, reranking, and pagination, and combines with `since` and `until`.
  Selector ids that match no session or workspace produce a diagnostic; an
  existing session with no matching documents retains the ordinary zero-match
  result.
- On the final corpus measured 2026-12-30 (382,684 documents from 2,674 session
  sources), a no-change refresh took 129-215 ms, a query with reranking disabled
  took 151-268 ms, a query with the configured local reranker took 1.12-1.15 s,
  and a full rebuild took 105 s. The operational targets are: p95 at most
  500 ms for a query without reranking and for a small incremental refresh,
  p95 at most 3 s for a query with the configured reranker, and at most
  3 minutes for a full rebuild.
- `session_read` shall read raw entries via `Store.read`, not the compacted
  active context, with no whole-file 16 MiB rejection: required valid `id`;
  optional `entry_id` selecting exactly one entry and not combinable with
  `offset` or `limit`; optional `offset` (zero-based raw entry index, default
  0) and `limit` (1..50, default 20); optional `tail`, selecting the last
  entry of kind `message` and not combinable with `entry_id`, `offset`, or
  `limit`. Output shall include raw offset, entry
  id, kind, and rendered message/tool-call/tool-result content (thinking
  excluded), bounded per entry (16 KiB) and in total (1 MiB).
- The model-facing read-only `state` tool takes no arguments and returns bounded JSON with `sessionId`, `sessionName`, effective `model` (`provider`, `modelId`, `profile`, `thinking`), top-level `profile` and `thinking`, `systemPromptSource` (source kinds only), `contextMessages`, `sessionEntries`, `contextCompacted`, `modelCalls`, and `usage`. It also exposes `network`, `sessionNetwork`, `mounts`, `rerank`, `valid`, `error`, and `credentialsGranted:false`. Mount entries identify sandbox-visible paths, access, kind/source, and read-only status; secrets entries use kind/source `secrets` and access `read-only`. Agent-loop calls use the running model's effective metadata and current-run usage; direct capability calls fall back to latest durable usage metadata or null. It exposes no prompt contents, prompt source file paths, arbitrary RPC response fields, or reranker API key values.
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
- The `web_search` tool accepts either `query` or `queries` as an array of strings or a JSON array string. A JSON array string in `query` is expanded into multiple queries. `query` and `queries` are mutually exclusive. `provider` accepts `auto`, `all`, one provider name, a comma-separated list, or a JSON array string. Multiple queries run sequentially and report errors per query; an empty query list is rejected. `numResults` defaults to 5 results and accepts values from 1 to 20. For provider `all`, the limit is applied after fan-out and URL deduplication. `domainFilter` accepts an array or JSON array string of domains, with exact-host and subdomain matching; a leading `-` excludes a domain. Invalid entries are ignored, matching pi’s domain normalization. SearXNG requests include corresponding `site:` and `-site:` query terms while reranking retains the original query. `recencyFilter` accepts `day`, `week`, `month`, or `year` only with explicit `provider=searxng`, and is sent as SearXNG’s `time_range` parameter; automatic routing rejects it explicitly, and other providers in a provider array report per-provider errors. Filtering is applied before fallback so an empty filtered result set can trigger the next provider.
- `provider` accepts `auto`, `all`, one of `mwmbl`, `mojeek`, `kagi`, `command`, and `searxng`, or an array of those names. `all` fans out to mwmbl, Mojeek and Kagi when their keys are configured, `command` when configured, and SearXNG. Per-provider errors are retained. Explicit selection does not fall back to an unlisted engine. Provider arrays fan out sequentially to every listed provider, and `auto` cannot be combined with provider names.
- Web search tries keyless mwmbl first, then Mojeek when `MOJEEK_API_KEY` (or `[search] mojeek_api_key`) is configured, then Kagi when `KAGI_API_KEY` (or `[search] kagi_api_key`) is configured, then `command` when configured, and finally SearXNG. An unconfigured command stage adds a `command: not configured` note. Kagi is paid and is used only when explicitly configured; its bearer token is kept in a temporary curl config file rather than process arguments. Mojeek credentials are kept in a temporary curl config file rather than process arguments.
- Kagi and Mojeek keys are escaped or percent-encoded in curl configuration and
  NUL-containing keys are rejected. Kagi status errors redact the key and are
  capped at 1 MiB; Mojeek errors redact both raw and encoded keys. Kagi responses
  are capped at 1 MiB. Search-attempt records, including SearXNG endpoint
  failures, are best-effort JSONL.
- `[search] command` maps to `BOILERPLATE_SEARCH_COMMAND` as a JSON array string and requires a non-empty array of strings with a non-empty executable. Arguments support literal `{query}` and `{limit}` substitution; if no argument contains `{query}`, the query is appended as the final argument. Unknown placeholders remain literal. The executable is never interpolated. The provider executes argv directly without a shell, connects stdin to `/dev/null`, and wraps execution with `/usr/bin/timeout --kill-after=5`. `BOILERPLATE_SEARCH_COMMAND_TIMEOUT` / `[search] command_timeout_seconds` is a positive integer defaulting to 30 seconds. Stdout is captured with a 1 MiB bound, while stderr uses a mode-0600 temporary file that is removed after execution. The operator selects and trusts the executable, and only JSON output is accepted. The command provider itself requires no Python interpreter or script.
- Command stdout must be either an array of result objects or an object containing a `results` array. Each result requires `title` and an HTTP(S) `url`; content may use `content`, `snippet`, or `abstract`. Malformed entries are skipped with engine notes. Invalid JSON, a missing results array, nonzero status, timeout, and oversized output return explicit errors. Command results use the existing domain filtering, deduplication, configured reranking, and result-limit pipeline. Recency filtering remains exclusive to SearXNG.
- When `[rerank] endpoint` / `BOILERPLATE_RERANK_URL` is non-empty, reranking uses that HTTP endpoint with Cohere/vLLM or DeepInfra format selected by `[rerank] format` / `BOILERPLATE_RERANK_FORMAT` (`auto`, `cohere`, or `deepinfra`). CURL is validated with `Util.validate_executable` as an absolute existing executable before use. Cohere/vLLM sends the documented `query`/`documents`/`top_n`/optional `model` request and parses `results` or `data`; DeepInfra sends `queries`/`documents` and parses `scores` in document order. `[rerank] endpoint_api_key` / `BOILERPLATE_RERANK_API_KEY` is sent as an Authorization bearer token through a temporary mode-0600 curl config file. Endpoint URLs must use HTTP or HTTPS, must not contain a query or fragment, resolve to IPv4 addresses pinned with `--ipv4 --resolve`, and allow public HTTPS or loopback/private HTTP/HTTPS. Connection and total timeouts use `BOILERPLATE_RERANK_TIMEOUT` / `[rerank] timeout_seconds` (default 30 seconds); responses are bounded to 1 MiB. Every deduplicated document must have one finite score, with model-score order primary and original position breaking ties.
- `Rerank.status_json` reports reranker status without an HTTP request or API-key
  disclosure. It includes `enabled`, `endpoint` only when configured and valid,
  `endpointModel`, `configuredFormat`, `effectiveFormat`, `timeoutSeconds`,
  `apiKeyConfigured`, `validity` (`disabled`, `valid`, or `invalid`), and an
  explicit `error` for invalid endpoint, format, model, or timeout configuration.
  Validation reuses the ranking endpoint syntax, format selection, and IPv4
  address-resolution policy. An unset or empty endpoint is disabled even when
  model or format values are present, but invalid timeout/model/API-key
  configuration is still reported as `error`. Invalid endpoints omit the
  `endpoint` field so userinfo and credential-bearing URLs are never echoed.
  State, RPC, and the prompt environment expose this status; API-key values and
  key-containing diagnostics are redacted.
- When the endpoint is unset or empty, search results retain deduplicated provider order with no reranking; there is no local Python reranker, weights
  directory, or provisioning script. If a configured reranker fails, web search
  shall immediately fall back to that deduplicated provider order without
  retrying and add `reranker unavailable; results not reranked: <error>` to
  `search.notes`, rendered in `Engine notes`. A successful reranker retains
  score ordering.
- `web_search` supports `includeContent: true` for single or multiple queries and single or multiple providers. It fetches selected result URLs through the existing fetcher and appends retained content, with per-query and per-provider errors.
- The model-facing web surface contains exactly two web-related tools: `web_search` and `fetch_content`. Subagent allowlists derive from the remaining schemas and cannot grant removed retrieval tools.
- `fetch_content` accepts URL input (`url` or `urls`, as an array of strings or a JSON array string) or an optional `responseId`; the retained-ID form cannot be combined with URL input. URL input also rejects simultaneous `url` and `urls`. A `responseId` resolves either retained cache kind across the shared unique ID namespace. With `responseId` and no `findText`, optional non-negative `offset` and `limit` values page through stored text. With `responseId` and `findText`, the whole retained text is searched for all non-empty occurrences in ascending 0-based Unicode scalar order, including overlapping matches; the result reports the matched source text (clipped to 200 bytes with an ellipsis when longer), its position, and bounded context of up to 200 preceding and 500 following bytes (UTF-8-aligned, control characters escaped, ellipses when clipped), and `offset`/`limit` page over matches rather than source text. `findMode` applies only with `findText`, requires it, and accepts `exact` or `case-insensitive` (the default, ASCII folding). A limit of `0` returns all remaining bytes without `findText` or requests all matches subject to page bounds with `findText`; a find page contains at most 50 matches and 65,536 bytes, and cap truncation appends `Output truncated after match B of T; use offset B to continue.` An empty `findText` matches nothing; no matches returns `Content not found.`; an offset past the match count returns `No matches in requested range (offset N, total M).`; match pages start with `Showing matches A-B of T.` followed by `[i] position P: <matched>` and `    context: <context>` blocks. Negative offsets or limits, unknown or invalid IDs, and absent `responseId` with these options return explicit errors. A JSON array string in `url` is also expanded. Multiple URLs are fetched sequentially and report errors per URL; an empty URL list is rejected. `Fetch.details` and `Fetch.details_for_results` expose pi-shaped response and per-URL metadata. `Fetch.combined_details_for_results` stores combined content and supplies a combined response ID. `Tools.combined_search_details` combines per-query results and errors with combined search and fetch IDs. `Tools.execute_with_models_detailed` aggregates metadata for multi-query and provider-array searches. Tool-result details are stored in session JSONL, included in RPC `get_messages`, and emitted as RPC `tool_result` events during prompts. Prompt execution converts exceptions into `agent_settled` errors, always resets prompt state, and emits at most one settlement event.
- Shell and workspace file tools run in the attached project or isolated session workspace with host-environment isolation and the configured session-scoped sandbox network policy (default `off`). The built-in read-only project mount rejects project writes; configured mounts can take precedence under the ordering above. CLI session commands default the project to the invocation directory; direct no-project callers retain the isolated workspace. Sandbox-backed tools accept optional positive `timeout_seconds` per call, overriding the configured 30-second default.
- Web search, fetching, and trusted-registry public HTTPS model endpoints use explicit network exceptions with no workspace data. A configured rerank endpoint receives the query and result documents over its validated IPv4 path (public HTTPS or loopback/private HTTP/HTTPS) and never downloads weights. Fetching resolves IPv4 addresses only, requires every resolved IPv4 address to be public and rejects private, loopback, special-purpose, and other non-public ranges. It pins curl to those addresses, rejects IPv6-only hosts, and rejects redirects in this checkpoint.
- Rerank requests require only curl; no Python environment or weights directory is used. Timeouts and output limits apply to rerank HTTP requests.
- Malformed search entries are skipped with engine notes while raw JSONL is preserved.
- Expected input, I/O, model, and tool failures return explicit errors. Invalid invariants raise.

### Persistent shell processes

- The `shell` tool accepts optional Boolean `persistent` and string `id`
  fields. The default is one-shot execution with its existing configured or
  default timeout. A persistent call requires a non-empty `id`; supplying `id`
  for a one-shot call, a non-Boolean `persistent` value, or a model-supplied
  `pid` is an explicit error.
- A persistent call starts one command in its own `sandbox.sh` worker and
  returns immediately with a JSON handle containing `id`, `status`,
  `exit_code`, and `timeout_seconds`. The worker uses the same workspace,
  mounts, environment, network policy, and Bubblewrap isolation as a one-shot
  call. It does not expose host PIDs or provide interactive stdin or a TTY;
  stdin is EOF.
- The separate `process` tool accepts only `action` and `id`. Its actions are
  `status`, `output`, and `stop`. Statuses are `running`, `exited`,
  `timed_out`, and `stopped`. Unknown IDs, duplicate IDs, invalid actions, and
  invalid fields are errors. IDs are scoped to the canonical session directory
  and owning session ID; model callers cannot supply or address worker PIDs.
- The in-process registry retains at most eight entries per session. Starting
  a ninth entry evicts the oldest terminal entry; a capacity error is returned
  only when all eight entries are running. A failed start does not evict an
  existing entry. Workers last only in the owning agent process and session.
  There is no daemon, shared supervisor, cross-restart registry, or persistent
  registry after the owning process exits.
- For a persistent call, omitted `timeout_seconds` means no total-runtime
  deadline. A supplied positive value bounds total runtime and produces
  terminal `timed_out` state. One-shot timeout behaviour is unchanged.
- `process output` returns a JSON snapshot with bounded `stdout` and `stderr`,
  `truncated`, and retained `stdout_bytes` and `stderr_bytes` counts. Capture
  retains the first 1,048,576 bytes per stream and continues draining output;
  the counts are the retained bytes before the truncation marker. Output
  paging is not part of this interface, and existing large-result offloading
  rules still apply to the tool envelope.
- `process stop` terminates the command's sandbox process tree and returns its
  final snapshot with `alreadyFinished`. Stopping an already terminal command
  returns its snapshot with `alreadyFinished=true`.
- Prompt cancellation does not stop persistent commands. The `process` tool
  and persistent shell calls are excluded from subagent tool schemas and
  execution; subagents retain one-shot shell calls only.

Requirement R149 [state]:
  While a persistent command is owned by an agent process and session, the
  dispatcher shall preserve its stable ID, bounded output, terminal state, and
  explicit stop control without transferring ownership to another session.
  Because workers are process-local sandbox children rather than durable
  services.

  Verify persistent-lifecycle:
    Given a persistent command started by one dispatcher call.
    When status, output, stop, timeout, duplicate-ID, and later-session calls
    are made.
    Expect stable session-scoped handles, bounded snapshots, terminal
    `timed_out` or `stopped` states, explicit errors for invalid ownership or
    IDs, and no effect from prompt cancellation.

### Multimodal images

- User messages retain legacy string content or use an additive content array with
  `{"type":"text","text":"..."}` and
  `{"type":"image","mimeType":"image/png","data":"<base64>"}` blocks. RPC `prompt`
  accepts an optional `images` array whose entries have exactly `type`, `data`, and
  `mimeType` fields. The selected model must declare `image` in registry `input`;
  otherwise an image request fails explicitly before any model network request.
- PNG (`image/png`), JPEG (`image/jpeg`), WebP (`image/webp`), and GIF
  (`image/gif`) are accepted by magic-byte sniffing. The raw bound is 4,194,304
  bytes per image, the canonical base64 bound is 5,592,408 bytes, and the count
  bounds are four images per message and eight images per outgoing request.
  Validation checks base64 alphabet, padding, canonical encoding, decoded size,
  MIME agreement, and image count. There is no full image decode, resizing, or
  OCR; a valid magic prefix is not a claim of decoder-level validation.
- Local image reads require a regular file and a canonical target inside the
  selected root. `view_image` requires a relative path and uses the attached
  project or the session workspace, rejecting traversal, absolute paths, symlink
  escapes, directories, unsupported formats, and oversized files. Terminal
  `/image PATH...` uses the attached project directory, or the terminal process
  working directory when no project is attached; absolute paths are allowed only
  inside that root. Session-directory paths inside that root are not separately
  excluded from `view_image` or terminal image loading. `/image` lists pending
  attachments and `/image clear` clears them. Pending attachments are sent with
  the next prompt and are cleared only after successful prompt settlement;
  rejection leaves them pending with the error visible to the user.
- Durable JSONL user entries contain the base64 image data, so session files grow
  by approximately the base64 expansion factor. Session Markdown, RPC
  `get_messages`, recall, compaction summaries, and terminal message rendering
  replace image payloads with placeholders such as `[image: image/png, N bytes]`.
  Compaction token estimates likewise exclude base64 payloads. Model requests
  convert durable user image blocks to OpenAI `image_url` data URIs alongside
  text. Ordinary assistant, tool-result, and compaction behaviour is unchanged,
  but image blocks are accepted only in user content; non-user, nested, or
  malformed image objects are rejected during projection and request validation.
- `context_edit` replacements for message entries require string or array
  content and use the same per-message image validation as projections. For
  regular messages, other top-level JSON types are rejected consistently during
  append, projection, and request validation. Valid user image arrays are allowed; assistant and other
  non-user image blocks and malformed images are rejected before the edit is
  appended. Custom messages retain arbitrary non-image JSON content, but
  image-bearing arrays and image objects are rejected, including through custom
  context edits. Hidden `custom_message` entries with `display:false` are omitted
  from Markdown projections without extra blank separators. `compact_context`
  and `view_image` interception
  occurs only when the tool is present in the capability's allowed schemas;
  excluded calls use the normal allowlist-enforcing executor. Image capability
  and aggregate count validation runs before automatic compaction and again on
  the assembled messages after compaction, so rejection cannot append a compaction
  checkpoint or emit its event.
- The model-facing `view_image` tool requires string `path`. The agent loop
  intercepts it under the session run lock, persists the text tool result before
  a durable user image message, and includes that image in the next model request.
  A missing, invalid, escaping, unsupported, or model-incompatible image produces
  a failed tool result rather than an image message. Its summary is
  `view_image "pixel.png" (ok)` on success for that path.

Requirement R20 [event]:
  When a model registry entry contains an invalid input capability,
  the model loader shall reject the registry entry.
  Because image capability cannot be inferred safely.

  Verify invalid-input:
    Given a registry entry whose input array contains a non-string value.
    When the model loader reads the entry.
    Expect the model loader to return an explicit error.

Requirement R21 [event]:
  When a model request contains an image, the agent shall require selected-model
  image capability.
  Because a text-only endpoint cannot receive an image part.

  Verify unsupported-model:
    Given a valid image and a selected model without image input.
    When the model request is prepared.
    Expect the request preparation to fail before network execution.

Requirement R22 [event]:
  When an RPC prompt contains images, the RPC server shall validate them before
  accepting the prompt.
  Because invalid attachments must not create a partial user turn.

  Verify invalid-rpc-image:
    Given an RPC prompt with malformed base64 image data.
    When the RPC server receives the prompt.
    Expect the prompt to be rejected before its started response.

Requirement R23 [event]:
  When the agent loop receives view_image, the agent loop shall confine the read
  to the attached project or session workspace.
  Because model tool calls must not expose files outside the readable root.

  Verify view-image-confinement:
    Given a view_image path that resolves outside the readable root.
    When the agent loop receives the tool call.
    Expect the tool result to report a confinement error.

### Agent steering and follow-up

- The RPC server runs an accepted prompt on a worker thread and continues reading
  requests. While that prompt is active, it accepts `steer`, `follow_up`,
  `clear_queue`, `prompt` with `streamingBehavior`, `get_state`, `get_messages`,
  and SIGINT cancellation. It rejects `rollback`, `context_edit`, `compact`,
  and `set_name` instead of racing them with the active run. RPC stdout lines are serialized,
  session reads and appends are synchronized, and EOF joins the prompt worker
  before server exit. The worker emits `started` and later prompt events
  asynchronously, so they may appear after responses to other in-flight
  requests. `started` is not an ordering barrier; clients correlate responses
  by request id and use `agent_settled` for prompt completion.
- `steer` and `follow_up` requests have the shape
  `{"id"?,"type":"steer"|"follow_up","message":string,"images"?}`.
  Their successful responses use the existing response envelope with
  `command:"steer"` or `command:"follow_up"` and
  `data:{"disposition":"queued"}`. A request without an active prompt returns
  an explicit error. Message and image validation, including selected-model
  image capability and the aggregate request image bound, finishes before the
  queued response is accepted. A transport failure while writing a command
  response is terminal for that command; the dispatcher does not emit a second
  response for the same request id.
- Each pending queue is FIFO and holds at most 32 messages. An additional
  message for a full queue returns an explicit overflow error. Queued messages
  and images remain memory-only until delivery. `clear_queue` returns
  `data:{"steering":[message strings],"followUp":[message strings]}` and clears
  both queues; queued images are discarded and are not returned.
- `prompt` accepts optional `streamingBehavior:"steer"` or
  `streamingBehavior:"followUp"`. While a prompt is active, omitting the field
  is an error and a valid field enqueues the message with the prompt response
  command and `data:{"disposition":"queued"}`. While idle, a valid field is
  accepted and the request starts a normal prompt with the existing
  `data:{"disposition":"started"}` response. Any other value is an explicit
  validation error.
- `get_state` additively contains exactly
  `pendingQueue:{"steer":int,"followUp":int}`. The nested object is the TUI
  contract; no top-level pending-count aliases are required.
- After a tool-call turn has persisted its tool results, and after an assistant
  response without tool calls has persisted, the agent loop drains pending
  steering messages in order before the next model call. Each delivered message
  is appended as a durable user content value, including validated text and
  image blocks, through the unlocked store operation under the run lock. The
  context is then re-read for the next model request. Steering is also drained
  after a no-tool response so it can guide another response instead of being
  discarded at settlement.
- Follow-up messages are drained only after an assistant response without tool
  calls and only when the steering queue is empty. The loop continues until both
  queues are empty and the model ends. The final empty drain closes queue
  acceptance before settlement, preventing a newly accepted message from being
  stranded. On the last allowed model turn, the agent loop checks for queued
  work without delivering it. If work remains, it returns the explicit
  `tool loop exceeded N model turns` error before persisting that reply or
  delivering queued messages, matching the tool-call branch. If no work remains,
  it closes acceptance and preserves the successful final reply. RPC unwind
  clears pending queues; earlier durable turns and usage records remain intact.
  Max-turn limits, usage aggregation, compaction, thinking, window validation,
  cancellation, and single settlement retain their existing rules.
- Cancellation or any other prompt unwind clears both pending queues so stale
  messages cannot leak into a later prompt. Messages already delivered and
  persisted remain in the append-only session. The line terminal intentionally
  remains a simple prompt interface without active-run steering controls; the
  RPC surface provides steering to persistent clients and the TUI.

Requirement R24 [event]:
  When an RPC steer or follow_up request arrives while a prompt is active, the RPC server shall return a queued disposition.
  Because active clients need to redirect or extend the current run.

  Verify active-queue:
    Given an active RPC prompt.
    When the RPC server receives a steer request with a message string.
    Expect the RPC server to return a queued disposition.

Requirement R25 [unwanted]:
  If an RPC steer or follow_up request arrives without an active prompt, then the RPC server shall reject it with an explicit error.
  Because queued input has no run to consume it.

  Verify idle-queue-rejected:
    Given no active RPC prompt.
    When the RPC server receives a steer request.
    Expect the RPC server to return an explicit error.

Requirement R26 [state]:
  While an RPC prompt is active, the RPC server shall reject a prompt request that omits streamingBehavior.
  Because an active prompt cannot be started as a second run.

  Verify active-prompt-behavior:
    Given an active RPC prompt.
    When the RPC server receives another prompt without streamingBehavior.
    Expect the RPC server to return an explicit error.

Requirement R27 [event]:
  When the agent loop finishes a turn with another model turn available, the agent loop shall drain pending steering messages before the next model call.
  Because steering must affect the next response rather than wait for settlement.

  Verify steering-drain:
    Given a persisted tool result and a pending steering message.
    When the agent loop prepares its next model request.
    Expect the next model request to contain the durable steering user message.

Requirement R28 [state]:
  While the steering queue is empty and an assistant response has no tool calls, the agent loop shall drain pending follow-up messages before continuing.
  Because follow-up input belongs after pending tool work.

  Verify follow-up-drain:
    Given an empty steering queue, a pending follow-up message, and a no-tool assistant response.
    When the agent loop prepares its next model request.
    Expect the next model request to contain the durable follow-up user message.

Requirement R29 [event]:
  When an RPC clear_queue request arrives, the RPC server shall clear both pending queues.
  Because clients need to inspect and discard queued input without returning image payloads.

  Verify clear-queue:
    Given pending steering and follow-up messages with images.
    When the RPC server receives clear_queue.
    Expect both pending queues to be empty.

Requirement R30 [unwanted]:
  If a pending steering or follow-up queue contains 32 messages, then the RPC server shall reject another message for that queue.
  Because queued input must remain bounded.

  Verify queue-overflow:
    Given a pending queue at the 32-message bound.
    When the RPC server receives another message for that queue.
    Expect the RPC server to return an overflow error.

Requirement R31 [event]:
  When an RPC prompt is cancelled or unwinds, the RPC server shall clear its pending queues.
  Because stale input must not leak into a later prompt.

  Verify cancel-clears-queue:
    Given an active prompt with pending steering and follow-up messages.
    When the prompt is cancelled.
    Expect both pending queues to be empty after settlement.

Requirement R32 [state]:
  While an RPC prompt is active, the RPC server shall reject rollback, context_edit, and compact requests.
  Because those mutations must not race the active run.

  Verify active-mutation-rejected:
    Given an active RPC prompt.
    When the RPC server receives a compact request.
    Expect the RPC server to return an explicit error.

Requirement R33 [state]:
  While the agent loop has queued work on its last allowed turn, the agent loop shall return a max-turn error before delivery.
  Because another model call would exceed the configured turn bound.

  Verify final-turn-queue:
    Given the last allowed model turn and a pending steering message.
    When the agent loop finishes a no-tool response.
    Expect the agent loop to return a max-turn error.
    Expect no queued message to be delivered.

### Scratchpad CRUD

- The model-facing `scratchpad` tool MUST accept exactly the action values `list`,
  `add`, `update`, and `remove`. Legacy `done`, `undo`, and `clear_done` actions
  are rejected rather than aliased.
- `list` requires only `action`. It returns each item's stable ID, completion
  state, and text. `add` requires non-empty, single-line string `text` and accepts
  an optional unique string `id`; generated IDs are stable after persistence.
- `update` requires string `id` and accepts optional non-empty, single-line
  `text`, Boolean `done`, and non-negative integer `position`. `remove` accepts
  exactly one of string `id` or a non-empty array `ids` of unique strings.
- Items are stored as `- [ ] <!-- scratchpad:ITEM_ID --> text` or the checked
  equivalent. Legacy checkbox lines receive deterministic stable IDs on the first
  successful list or mutation; unrelated Markdown content is preserved.
- Every scratchpad read-modify-write cycle holds `.SCRATCHPAD.md.lock` in the
  canonical memory root. The lock uses exclusive file creation with a five-second
  timeout and is released by Fun.protect on normal and error exits. Writes use a
  temporary file and atomic rename, preserving permissions and preventing lost
  updates between cooperating scratchpad processes. Locks coordinate cooperating
  processes only and have no stale-lock recovery: a crash or kill can leave a
  lock file that the operator must remove manually before retrying. Memory
  mutations use per-target lock files with the same timeout and atomic rename
  and the same manual stale-lock limitation.
- A missing memory root is initialized as an empty store. Scratchpad `list`
  creates an empty `SCRATCHPAD.md`; other missing memory files retain their
  documented `not found` behaviour. All paths remain confined to the memory root.

### Session-scoped todo tool

- The model-facing `todo` tool MUST accept exactly the action values `list`,
  `add`, `update`, and `remove`. It stores a per-session todo list as durable
  session JSONL entries of kind `todo`, so the list survives compaction and
  remains retrievable through `session_read` raw-entry reads and
  `session_search`.
- `list` requires only `action`. It returns each active item's stable ID,
  status, and text. Cancelled items are hidden from `list`.
- `add` requires non-empty, single-line string `text` (max 4096 bytes, not
  whitespace-only) and accepts an optional unique string `id` (max 256 bytes,
  single-line, not whitespace-only). It does NOT accept `status` or `done`;
  items always start as `pending`. Generated IDs are stable after persistence.
  The maximum active (non-cancelled) item count is 200.
- `update` requires string `id` and accepts optional non-empty, single-line
  `text`, optional status, and optional Boolean `done` (a convenience alias for
  setting status to `completed` or `pending`). `status` and `done` are
  mutually exclusive. An update that changes nothing is rejected.
  Valid statuses are `pending`, `in_progress`, `completed`, and `cancelled`.
- `remove` accepts exactly one of string `id` or a non-empty array `ids` of
  unique strings (each validated as an id). It marks items as `cancelled`
  rather than deleting them; already-cancelled items are skipped. The original
  text is preserved in the cancelled entry.
- Each todo item is stored as a `todo` session entry with fields: `id`,
  `parentId`, `timestamp`, `todoId` (the stable item ID), `text`, `status`, and
  `sequence` (a monotonically increasing integer for ordering). Updates append
  a new `todo` entry with the same `todoId` and a higher `sequence`; readers
  reconstruct the current state by taking the highest-sequence entry per
  `todoId`. The todo tool reads items from `Session.active_path`, which keeps
  pre-compaction entries and excludes abandoned branches.
- The todo list is session-scoped: it belongs to one session JSONL file and is
  not shared across sessions. The memory-root scratchpad (`SCRATCHPAD.md`) is
  cross-session and confined to the memory root. The two are independent: the
  todo tool does not read or write `SCRATCHPAD.md`, and scratchpad items do not
  appear in the todo list.
- When compaction runs, open todo items (status `pending` or `in_progress`)
  MUST be included in the compaction handoff brief as an `## Open Todo Items`
  section. The section is capped at 4000 bytes; items beyond the cap are
  omitted with a truncation note. Completed and cancelled items are omitted
  from the brief but remain in the raw session entries. The todo section is
  derived from the active session path (latest entry per `todoId`), not from
  raw entries on abandoned branches. Any existing `## Open Todo Items` section
  in the previous summary is stripped before re-rendering, preventing
  duplication across successive compactions.
- The `todo` tool schema MUST be included in the default schema list and
  dispatchable through the standard tool capability. Subagent capabilities may
  restrict it by name.

### Skills and read-only tools (restricted YAML subset)

- The catalogue follows agentskills.io conventions only for the restricted YAML
  frontmatter subset implemented here. Full YAML support or unqualified
  agentskills.io compliance is not claimed.

- The skills root is `[inputs] skills` / `BOILERPLATE_SKILLS`, defaulting to
  `./skills`. This setting points at the directory for discovery and validation.
  There is no writable skill overlay or skill-write tool. A skill directory is a
  normal project directory attached with `--project` and edited with the standard
  project shell/read_file/write_file/edit_file/search_files tools. A shared
  skills tree elsewhere on disk is only a testing example and is not a code
  default. `Skills.list`,
  `Skills.read`, and `Skills.catalogue_section` report a missing or unreadable
  root as an explicit error. Prompt assembly ignores only an absent implicit
  default root; an explicitly configured unreadable root remains an error.
  Direct child directories and per-skill symlink directories are discovered;
  each candidate skill must contain a regular, confined `SKILL.md` no larger
  than 4 MiB. Root entries without `SKILL.md`, including `.git`, `bugs`, and other
  ordinary directories, are skipped silently.
- `Skills.list` returns valid entries sorted by name and diagnostics only for
  candidate entries with a `SKILL.md` that fails resolution or validation.
  Invalid skills are skipped without invalidating other entries.
  `Skills.read_detailed ~name ?path ()` returns content and sorted warnings;
  `Skills.read ~name ?path ()` remains the content-only compatibility wrapper.
  Both return `SKILL.md` by default or a relative regular resource inside the
  resolved skill directory. Absolute paths, `..` components, non-regular files,
  oversized files, and symlink escapes are rejected. Files have a 4 MiB read
  bound. Frontmatter has a 64 KiB bound including its delimiters and line endings.
- Markdown reads perform at most 128 qualified reference checks. The scanner
  covers qualified relative Markdown links, explicit local inline-code paths,
  existing `references/` or `scripts/` directories, and strong companion or
  canonical-list prose. It ignores absolute paths, URLs, fenced commands,
  traversal targets, hidden filenames, and ordinary prose filename mentions.
  Missing referenced paths are returned as warnings and `skill_read` appends
  `Incomplete skill resources: PATH, ...` to the output. Restoring a referenced
  file removes its warning.
- `SKILL.md` starts with YAML frontmatter delimited by `---` lines. Required
  `name` is 1-64 lowercase alphanumeric/hyphen characters with no leading,
  trailing, or consecutive hyphen and must match the parent directory name.
  Required `description` is 1-1024 characters. Optional `license` is a string,
  `compatibility` is 1-500 characters, `metadata` is a mapping, and
  `allowed-tools` accepts either a space-separated scalar string or a scalar
  sequence of strings. The restricted parser supports
  plain, single-quoted, and double-quoted scalars with common single-character
  escapes, literal and folded blocks, nested mappings, and scalar sequences.
  Sequences may be indented below their key or at the key's indentation, as in
  `allowed-tools:\n- Read\n- Write`. Flow collections, anchors, tags, Unicode
  escape sequences, and multiline quoted scalars are unsupported. Missing or
  malformed frontmatter is an error, and YAML diagnostics use `SKILL.md` line
  numbers.
- The read-only model tools are `skill_list` (no arguments) and `skill_read`
  (required string `name`, optional string `path`). They return text catalogue
  entries, diagnostics, instructions, or resources; they do not execute skill
  scripts. `skill_read` uses the detailed result and appends any incomplete
  companion warning to its text output. Tool-result summaries report
  `skill_list count=N (ok)` and `skill_read "name:path" (ok)`, using `SKILL.md`
  as the default path, with the corresponding exit status. When a catalogue
  exceeds the inline output threshold, its detailed result includes `skillCount`
  with the full valid-entry count so replay summaries do not count the excerpt.
- `Skills.catalogue_section` returns a stable `## Skills` section containing only
  valid names and descriptions. `Prompt_runtime` appends that section to CLI,
  RPC, and subagent system prompts; invalid-skill diagnostics are not included.
  The existing `skills-list` and `skill` CLI commands remain human-facing legacy
  commands and are not frontmatter-aware catalogue interfaces.

### Subagent tool capabilities

- The `subagent` tool accepts optional `action` values `run`, `start`, `resume`, `status`,
  `steer`, `cancel`, `read`, `wait`, and `roles`, defaulting to `run`. `tasks` is required only for `run`,
  `start`, and `resume`; `run` retains blocking batches while `start` and `resume` accept one through
  four tasks and return handles without waiting. The existing `tools`,
  `profile`, `thinking`, and `timeout_seconds` fields apply to execution actions
  (`timeout_seconds` also sets the `wait` deadline).
  The optional `agent` string selects a named role for `run` and `start` and is
  rejected for other actions. For `resume`, omitted `agent`, `tools`, `profile`,
  and `thinking` fields inherit the source child's persisted values; explicit
  call fields override those values field by field. For other execution actions,
  explicit call fields override role defaults field by field; an omitted field
  inherits the role value when present, and an explicit `tools=[]` overrides the
  role allowlist to empty. When no effective allowlist exists, the `subagent` tool
  defaults to every standard model-facing tool except `subagent` and `process`;
  persistent shell calls are rejected as well. With no role, omitted `tools`
  gets that default. The public `Subagent.execute` compatibility path retains
  its tool-less default and existing model-selection behaviour. `timeout_seconds` is an optional positive
  integer set by the parent for this invocation. It overrides
  `[subagent] timeout_seconds` and `BOILERPLATE_SUBAGENT_TIMEOUT` for that call;
  when omitted, the configured or environment value is validated and defaults
  to 600 seconds. Zero, negative, floating-point, and other non-integer values are
  rejected explicitly. Tool-enabled child runs use
  `BOILERPLATE_SUBAGENT_MAX_TURNS`, falling back to `BOILERPLATE_MAX_TURNS`,
  with a default of 250 turns when both are absent; invalid values are errors.
- For `run` and `start`, optional `resume_from` names a previous child session
  owned by the calling parent. The source is validated under a non-blocking lock
  before children are spawned and again while creating the new child. The new
  child receives a fresh id and the normal parent/depth header, and is seeded
  with every non-usage entry from the source transcript before the new task
  starts; usage entries are excluded so their metrics are not counted twice. If
  the copied active transcript has unmatched tool calls, the new child records
  an error result for each before continuing. The source session remains
  unchanged; an active, invalid, or unrelated source returns an error.
  `resume_from` is rejected for other actions. The `resume` action instead requires
  `id` and a continuation `tasks` array; it starts a background child from that
  session with a fresh deadline. Each child header records its effective `agent`,
  `allowed_tools`, `profile`, and `thinking` in the `subagent` object. Legacy
  headers without those fields retain the existing default-resolution behaviour.
  The `resume` action reads the validated source header before resolving role
  defaults, and the new child persists the effective values including overrides.
  Timeout terminates the old process tree but
  retains its JSONL transcript so a later invocation can resume it. A blocking
  `run` timeout error includes `sessionId=<child id>` for use as `resume_from`.
  The default timeout remains 600 seconds.
- `status` returns process-scoped children owned by the calling parent session,
  optionally filtered by child id or session id. `steer` requires `id` and a
  non-empty message of at most 4096 bytes and queues at most 32 messages for a
  running child. `cancel` requires `id` and terminates only that child's process
  tree. Unknown ids and non-running steering are errors. Cancelling an already
  terminal child returns its snapshot with `alreadyFinished=true`.
  `steer` returns `steerQueued` and the 0-based `steerSequence` of the
  enqueued message. `cancel` accepts an optional `reason` of at most 256
  bytes; it is recorded as `cancelReason` only when the child was still
  running and is not recorded for an already-finished child.
- `read` requires `id` and returns a bounded page of a child's transcript
  through the same `Recall.read_session` core as `session_read`: optional
  `entry_id`, `offset` (default 0), `limit` (1 through 50, default 20),
  and `tail`, which selects the last entry of kind `message`. `entry_id`
  cannot combine with `offset` or `limit`, and `tail` cannot combine with
  any of them. Tracked children are read in their own session directory;
  untracked ids fall back to the parent's session directory only when the
  session header records the calling parent as the subagent parent.
- `wait` requires `id` and blocks until a tracked child reaches a terminal
  status or the wait deadline passes. The deadline is now plus
  `timeout_seconds` when supplied, otherwise the child's own deadline,
  which `wait` never mutates. Expiry returns the current snapshot with
  `waitedTimedOut=true` and `waitedSeconds` instead of an error, and
  `wait` returns a status snapshot only; the full final reply comes from
  `read`.
- `roles` takes no parameters and lists the configured named roles read-only,
  one line per role with profile, thinking, tools (`unset`, `none` for an
  explicit empty allowlist, or a comma-separated list), and prompt
  presence. Malformed role configuration is an error, not an empty list.
- Child control is limited to the current process and parent session. Status
  entries contain bounded ids, session ids, status, phase, elapsed/update ages,
  last text, last tool and summary, and terminal result previews or errors.
  Atomic progress sidecars retain at most 2 KiB of last text; tool summaries,
  previews, errors, and stdout are bounded with explicit truncation markers.
  The registry retains at most 16 children. Control directories are removed
  after terminal settlement or eviction, and parent exit terminates and reaps
  tracked children. Child steering uses durable user content in the child agent
  loop and is separate from parent RPC `steer` and `follow_up` commands.
- `[subagent] max_depth` / `BOILERPLATE_SUBAGENT_MAX_DEPTH` is a positive
  integer and defaults to `1`. The root has depth `0`; the internal
  `BOILERPLATE_SUBAGENT_DEPTH` defaults to `0`.
- An allowlist is derived from the current tool schemas. Skill, memory, recall,
  file, shell, web, and bounded nested `subagent` tools can be granted when the
  depth rule permits them. Unknown names return explicit errors. A non-empty
  child request contains only the allowed schemas, and dispatch rejects calls
  outside the allowlist.
- A tool allowlist may include `subagent` only when `current_depth + 1 <
  max_depth`. Invocation is allowed only when `current_depth < max_depth`.
  Exhausted depths return a depth-limit error before model loading or spawning.
- Each forked child receives `depth + 1` in `BOILERPLATE_SUBAGENT_DEPTH` and a
  comma-separated full ancestry in `BOILERPLATE_SUBAGENT_LINEAGE`, including
  the child session. The child inherits the parent's global timeout environment;
  a per-call override is invocation state and is never written with `putenv`.
  The effective timeout applies to every batch in that invocation. Each nesting
  level resolves its own per-call argument or environment/config default
  independently; deadlines are not shared with ancestors and are not a global
  tree budget. Expiry of a parent invocation still terminates its descendants.
- On timeout or abort, Linux procfs descendant discovery walks the process tree
  leaf-first, sends TERM then KILL, and falls back to signalling `-pid` when
  procfs discovery is unavailable. Children retain `setsid` isolation. A
  timeout does not abort unrelated siblings; spawn-failure cleanup uses the
  same tree termination for already-started siblings.
- The root has depth zero and an empty lineage. At positive depth, lineage
  contains exactly `depth + 1` ids and ends at the current parent. The root's
  first child transition explicitly adds the parent and child ids. Empty or
  wrong-length positive-depth lineages, duplicate ids, non-leaf parents, and
  child re-entry are rejected before `Unix.fork`.
- Profile and thinking selection uses the same validation as parent model
  selection, including effective role values, for parent metadata and child
  request/usage metadata. Each child loads `Prompt_runtime`, including the
  stable skill catalogue, and retains distinct sessions and workspaces. The
  Tools dispatcher resolves each role and loads its optional prompt once, then
  passes effective fields and caller-supplied prompt text to Subagent; Subagent
  does not resolve roles, merge defaults, or load prompt files. The prompt is
  raw Markdown from a regular non-blocking file of at most 1 MiB with
  non-whitespace content, then appended after the loaded prompt as
  `\n\n## Subagent role: <name>\n\n<role prompt>`; YAML frontmatter is not
  parsed. Missing, empty, whitespace-only, non-regular, and oversized prompt
  files fail before spawning.
- A successful result preserves the existing `children` details array and adds
  depth, full lineage, parent, allowed tools, maximum depth, timeout, and
  `agent` metadata. Top-level and each child `timeout_seconds` record the
  effective value for that invocation, and top-level and each child `agent`
  contain the role name or null. Tool-result summaries include bounded tool
  names, current and maximum depth, `agent=<name>` for a valid supplied role,
  and `timeout=Ns` when an explicit per-call value was supplied; an invalid
  supplied value is shown as `timeout=invalid`.
- A child that cannot write its result file exits with an error and writes a
  `subagent could not write child result` diagnostic to its error channel when
  possible. The parent propagates that failure instead of returning a successful
  result.

Requirement R1 [ubiquitous]:
  The subagent configuration shall use a maximum depth of one when the setting is absent.
  Because the default preserves non-nested delegation.

  Verify default-depth:
    Given no maximum depth environment value.
    When the subagent policy is loaded.
    Expect the maximum depth to be one.

Requirement R2 [event]:
  When an allowlist includes subagent, the dispatcher shall require current depth plus one to be below max_depth.
  Because nested capabilities need a strict depth bound.

  Verify nested-allowlist-accepted:
    Given current depth zero and maximum depth two.
    When an allowlist includes subagent.
    Expect the allowlist to be accepted.

  Verify nested-allowlist-rejected:
    Given current depth zero and maximum depth one.
    When an allowlist includes subagent.
    Expect the allowlist to be rejected.

Requirement R3 [unwanted]:
  If current depth is greater than or equal to max_depth, then the dispatcher shall reject invocation before spawning.
  Because exhausted depths must not create another process.

  Verify exhausted-depth:
    Given current depth two and maximum depth two.
    When a subagent invocation is requested.
    Expect the invocation to be rejected.
    Expect no child process to be spawned.

Requirement R4 [event]:
  When a child process is forked, the child environment shall receive depth and lineage settings while retaining the configured timeout default.
  Because every nesting level needs the same bounded policy and per-call overrides remain invocation-scoped.

  Verify child-environment:
    Given a parent session at depth zero and a configured timeout of ten seconds.
    When a child session is forked.
    Expect the child depth to be one.
    Expect the child lineage to contain the parent.
    Expect the child environment to retain ten seconds.

Requirement R5 [unwanted]:
  If a child id or parent lineage indicates re-entry, then the dispatcher shall reject the cycle.
  Because generated session ids must not re-enter an ancestor.

  Verify cycle-rejection:
    Given a proposed child id equal to its parent.
    When child context is validated.
    Expect the cycle to be rejected.

Requirement R6 [event]:
  When a subagent result is produced, the details shall record child depth, parent, lineage, and allowed tools.
  Because callers need bounded capability metadata.

  Verify result-metadata:
    Given a child at depth one with read_file allowed.
    When the subagent result is produced.
    Expect the child details to record depth one.
    Expect the child details to record its parent.
    Expect the child details to record its lineage.
    Expect the child details to record allowed tools.

Requirement R7 [event]:
  When a subagent result summary is emitted, the summary shall include current depth and maximum depth.
  Because summaries expose the active nesting bound.

  Verify summary-limits:
    Given current depth zero and maximum depth two.
    When a subagent result summary is emitted.
    Expect the summary to include depth zero.
    Expect the summary to include maximum depth two.

Requirement R8 [event]:
  When a nested invocation starts, the dispatcher shall apply a fresh timeout bound at that level.
  Because each level has an independent per-invocation budget.

  Verify per-level-timeout:
    Given a parent invocation with a configured timeout.
    When a grandchild invocation starts.
    Expect the grandchild to receive a fresh timeout bound.

Requirement R9 [event]:
  When a child times out or is aborted, the dispatcher shall terminate its descendant process tree.
  Because nested processes must not survive their parent.

  Verify kill-tree:
    Given a child with a living grandchild.
    When the child times out.
    Expect the grandchild to be terminated.
    Expect no descendant process to survive.

Requirement R10 [state]:
  While a subagent context is validated, the dispatcher shall require lineage length to match the current depth.
  Because malformed ancestry must fail before spawning.

  Verify lineage-invariant:
    Given positive depth with an empty lineage.
    When the context is validated.
    Expect the malformed lineage to be rejected.

Requirement R11 [event]:
  When SIGINT arrives while an RPC prompt is active, the RPC server shall terminate the active model, tool, or subagent process tree.
  Because terminal and RPC server processes share the foreground process group.

  Verify cancel-process-tree:
    Given an active prompt with a running model, tool, or subagent child.
    When the RPC server receives SIGINT.
    Expect the active child process tree to be terminated.

Requirement R12 [event]:
  When a prompt is cancelled, the RPC server shall emit exactly one `agent_settled` record with `aborted:true` and error `generation cancelled`, then continue serving later requests.
  Because clients must observe one terminal outcome and the server must remain usable.

  Verify cancel-settlement:
    Given an active prompt.
    When the prompt is cancelled.
    Expect exactly one aborted settlement with error `generation cancelled`.
    Expect a subsequent prompt to complete normally.

Requirement R13 [state]:
  While a prompt is cancelled, the runner shall release the session run lock and preserve a readable append-only session.
  Because partial durable entries must remain inspectable without blocking the next run.

  Verify cancel-session-state:
    Given cancellation during a model or tool turn.
    When the cancelled prompt unwinds.
    Expect the session run lock to be released.
    Expect the JSONL session to remain readable with its partial entries preserved.

Requirement R14 [event]:
  When SIGINT arrives while no RPC prompt is active, the RPC server shall ignore the signal and remain in its input loop.
  Because an idle server must not exit because of terminal Ctrl-C.

  Verify idle-sigint:
    Given an RPC server with no active prompt.
    When the server receives SIGINT.
    Expect the server to remain available for a later request.

Requirement R15 [event]:
  When the terminal receives SIGINT, the terminal client shall ignore the signal.
  Because the terminal and RPC server share the foreground process group.

  Verify terminal-sigint:
    Given a terminal waiting for a generation.
    When the terminal receives SIGINT.
    Expect the terminal to remain running.

Requirement R16 [ubiquitous]:
  The dispatcher shall use a positive per-invocation timeout_seconds value instead of the configured or environment default for that invocation.
  Because a parent can bound one invocation without changing global policy.

  Verify per-call-precedence:
    Given a configured timeout of ten seconds.
    When a subagent invocation supplies timeout_seconds five.
    Expect the effective timeout to be five.

Requirement R17 [unwanted]:
  If timeout_seconds is supplied and is not a positive integer, then the dispatcher shall reject the invocation.
  Because invalid deadlines must not be silently replaced by a default.

  Verify invalid-per-call-timeout:
    Given a subagent invocation with timeout_seconds zero.
    When the invocation is validated.
    Expect the invocation to be rejected with a positive-integer error.

Requirement R18 [event]:
  When a subagent result is produced, the dispatcher shall record the effective timeout in top-level and child result details.
  Because callers need accurate invocation metadata.

  Verify effective-timeout-metadata:
    Given a subagent invocation with an explicit timeout of five seconds.
    When the subagent result is produced.
    Expect result details to record timeout_seconds five.

Requirement R19 [event]:
  When a subagent result summary is emitted, the dispatcher shall include an explicit per-call timeout.
  Because summaries expose the invocation bound.

  Verify explicit-timeout-summary:
    Given a subagent invocation with an explicit timeout of five seconds.
    When a subagent result summary is emitted.
    Expect the summary to include timeout five seconds.

Requirement R117 [event]:
  When a start action is requested, the dispatcher shall return bounded child handles without waiting for completion.
  Because callers need live handles while children continue running.

  Verify start-handles:
    Given a child that is still running.
    When the start action returns.
    Expect the handles to include a child id.
    Expect the handles to include a session id.
    Expect the handles to report running status.

Requirement R118 [state]:
  While a status action is requested, the dispatcher shall return bounded progress for tracked children of the calling parent.
  Because retrospective session discovery does not provide live control.

  Verify status-progress:
    Given a running child with partial model text.
    When the status action is requested.
    Expect the child status to be running.
    Expect the child progress excerpt to contain the partial text.

Requirement R119 [event]:
  When a steer action is requested for a running child, the dispatcher shall enqueue the message for that child only.
  Because child steering must not alter parent RPC queues.

  Verify steer-delivery:
    Given a running child.
    When a steering message is accepted.
    Expect the next child model request to contain durable user steering content.

Requirement R120 [unwanted]:
  If the selected child is not running, then the dispatcher shall reject a steering request.
  Because finished children cannot receive new control input.

  Verify steer-rejected:
    Given a finished child.
    When a steering request is made.
    Expect the request to be rejected.

Requirement R121 [event]:
  When a cancel action is requested, the dispatcher shall terminate only the selected child process tree.
  Because sibling children and the parent must remain independent.

  Verify cancel-target:
    Given running target and sibling children.
    When the target is cancelled.
    Expect the target status to be cancelled.
    Expect the sibling status to remain running.

Requirement R122 [state]:
  While a background child exceeds its deadline, the dispatcher shall enforce the deadline and reap the child.
  Because background execution needs the same lifecycle bound as blocking execution.

  Verify background-timeout:
    Given a background child that exceeds its timeout.
    When the deadline is enforced.
    Expect the child status to be timed_out.
    Expect the child process to be terminated.

Requirement R123 [unwanted]:
  If a start action requests more than four tasks, then the dispatcher shall reject the invocation.
  Because background fan-out is explicitly bounded.

  Verify start-bound:
    Given a start action with five tasks.
    When the invocation is validated.
    Expect the invocation to be rejected.
    Expect no child process to be spawned.

Requirement R124 [event]:
  When the parent process exits with tracked background children, the dispatcher shall terminate and reap those children.
  Because process exit must not leave orphaned running children.

  Verify exit-cleanup:
    Given a tracked background child at parent exit.
    When exit cleanup runs.
    Expect the child process to be terminated.
    Expect no child process to remain running.

Requirement R125 [event]:
  When a control result is produced, the dispatcher shall include child ids, session ids, status, and progress in details JSON.
  Because model callers need bounded live handles and progress.

  Verify control-details:
    Given a start or status result.
    When control details are produced.
    Expect the details to contain child ids.
    Expect the details to contain session ids.
    Expect the details to contain status fields.
    Expect the details to contain progress fields.

### Component lifecycle and ownership

These rules define the target component contract before implementation; the current flat modules remain the baseline until a separately reviewed implementation lands.

- Component states are exactly `unmounted`, `mounting`, `mounted`, `active`, `deactivating`, `unmounting`, and `failed`. Legal transitions are `unmounted -> mounting`, `mounting -> mounted`, `mounting -> failed`, `mounted -> active`, `mounted -> failed`, `mounted -> unmounting`, `active -> deactivating`, `deactivating -> mounted`, `failed -> unmounting`, `unmounting -> unmounted`, and `unmounting -> failed`. Any other transition, including direct `active -> unmounting`, `failed -> mounting`, or re-mounting an already mounted component, MUST raise as an invalid invariant. Deactivation performs no user work and releases no registrations; it cannot fail except through an invariant violation that raises, and it does not dispose owned registrations.
- A component owns only registrations and resources created during `mounting`, during an activation attempt, or while `active`; its parent or host owns the component. A component MUST NOT dispose another component's registrations. Registration and resource disposers MUST run in reverse registration order, exactly once per registration, during failed-mount rollback, failed-activation rollback, and unmounting. Once a disposer runs, that registration is marked disposed so a later `failed -> unmounting -> unmounted` transition does not run it again; a second unmount from `unmounted` is an invalid transition. A failed disposer MUST NOT stop remaining disposers. Report the first disposer error encountered in reverse execution order; for failed mount or activation, the original failure is primary and any disposer error is reported alongside it.
- A failed mount, failed activation, or completed unmount MUST release only resources owned by that component. It MUST NOT remove pre-existing files or registrations. A session creation, fork, or import that creates a new file and then fails MUST report the error and delete only the new file or directories proven created by that call; pre-existing session files and entries are never removed or rewritten.
- Mount MUST resolve declared dependencies in declared order before transitioning or registering its own services. A missing, failed, or non-`active` dependency MUST fail the mount before registration, leaving the component `unmounted`, without tearing down dependencies. If mounting fails after some registrations, only this component's registrations are rolled back and the component enters `failed`. Activation checks every dependency before running activation work or registering anything; an unavailable dependency leaves the component `mounted`. If activation's own work fails, roll back all registrations owned by this component in reverse order and enter `failed` through `mounted -> failed`. The host MUST deactivate or unmount dependents in reverse dependency order before unmounting their dependencies; a dependency MUST NOT be unmounted while an active dependent still declares it.
- `ID.jsonl.lock` is the only session lock file; `Store.with_lock` uses it for per-append locking with blocking `Unix.lockf F_LOCK`, and `Store.with_run_lock` holds it with non-blocking `Unix.lockf F_TLOCK`, releasing it in `finally`, as the cross-process active-run lock. When another process holds the run lock, `Store.with_run_lock` returns `session <id> is already active in another process; launch a new session with /new or a different --id` without invoking its callback; other lock acquisition failures retain their path/error message. The per-append and run locks use this same file and MUST NOT be nested; locked appends hold it across state-dependent read, validation, and append, while pure content-shape checks may occur before acquisition. `prompt_active` is synchronized in-process RPC state; the run lock remains the cross-process active-run lock. The runner holds the run lock through reads, model calls, tool execution, queue delivery, and unlocked appends; `*_unlocked` appends are only valid inside that lock. The RPC pre-lock read remains advisory and prompt settlement remains exactly once.
- Durable events are JSONL entries appended through `Store`. Live event envelopes (`message_start`, `message_update`, `message_end`, RPC `tool_result`, `agent_settled`, `response`) are never persisted or replayed. A durable tool-result entry or assistant turn entry that carries the same payload is stored separately in JSONL and projected only from that log; the live `message_end` envelope does not itself persist.
- Session parsing is fail-closed: malformed lines, missing or duplicate ids, invalid headers, bad parents, cycles, invalid reference targets, and invalid rollback, compaction, or context-edit records MUST make a version 2/3 session unusable for reads and appends until explicit recovery. Version 1's explicit id-omission and file-order rules in the migration contract are the only exception; duplicate ids still fail, and every reference field and malformed record is validated at parse time for versions 2 and 3. Components depending on a failed session store MUST remain unmounted or `failed` rather than activate with partial context. No recovery operation may silently skip lines, truncate a tail, or rewrite the original file; explicit recovery MUST preserve original bytes byte-for-byte, report the failing line and offset, and write any rebuilt session to a new file from a prefix that re-validates end to end. A failure in the header or first line means no valid prefix exists and recovery MUST report failure while leaving the original untouched.

### Profiles and ordered configuration patches

These rules define the target pure configuration layer; they do not add hot reload, configuration reconciliation, plugin loading, or process environment mutation.

- Profiles and bundles are pure declarative configuration data over environment-style key/value assignments. The module performs no process environment reads or writes and no I/O. It remains a tested design prototype with no runtime integration, as decided on 2026-12-22.
- A profile is a named ordered patch of assignments. A bundle is a named ordered list of definition names referring to profiles or bundles. Profiles and bundles share one namespace. Names and profile patch keys are validated at definition time: empty or whitespace-only names, duplicate names, and keys that are empty, contain whitespace or control characters, or contain `=` MUST return explicit errors; defining a duplicate MUST leave the input registry unchanged. Within one profile, repeated assignments to the same key with identical values are allowed, while differing values MUST be rejected at definition time naming the key and profile without echoing values.
- Resolution takes a caller-supplied base assignment list, already merged from defaults and environment by the caller, and selected definition names. The layer does not own defaults or empty-string semantics. Base keys are validated before expansion; identical duplicate base entries deduplicate, while differing base values for one key MUST error naming the key without echoing values.
- Selection expands depth-first in declared order. Unknown definition names MUST error. Ancestor-stack cycles MUST error with the cycle path; diamond references are allowed and re-expand the shared definition. Each profile patch is applied in its validated assignment order without silently collapsing differing duplicate keys.
- Folding expanded assignments over the base: an absent key is inserted with source `Definition name`; an identical key/value keeps the existing first source; a differing value overrides a `Base` entry with the definition as source; differing values from two definitions MUST error naming the key and both definitions and MUST NOT include either value. Resolution errors and logs MUST NOT echo assignment values.
- Resolved entries are unique, sorted by key with `String.compare`, and carry first-source provenance. Repeated selection of the same profile and diamond expansion are idempotent when each repeated assignment has the same value; an empty selection, patch, or bundle returns the sorted deduplicated base. `get` and environment-list conversion are deterministic views of the resolved value.

### Model and thinking profiles

- Named `[profiles.<name>]` tables require string `provider`, `model`, and `thinking` fields. `[models] profile` selects a default; a `[profiles.default]` table is selected automatically when no explicit or configured default profile is present and `BOILERPLATE_PROFILE` is unset/empty, before `[models] default` provider/model fallback; CLI/RPC `--profile` and `--thinking` select per invocation, and subagent calls accept the same fields. Profile names are 1-64 lowercase
alphanumeric/hyphen characters with no leading, trailing, or consecutive hyphens.
- Selection validates unknown profiles, unknown models, invalid names, and unsupported thinking levels explicitly, including when an explicit `provider_model` is present. A valid selected profile may be superseded by explicit provider/model selection, but invalid or unknown selections are not ignored. Explicit `--thinking` overrides the profile value; otherwise selection proceeds through the explicit profile, non-empty `BOILERPLATE_PROFILE` (including mapped `[models] profile`), implicit `[profiles.default]`, and then `[models] default` when no default profile exists.
- Thinking accepts `off`, `minimal`, `low`, `medium`, `high`, `xhigh`, and `max`.
  Non-reasoning models accept only `off`. Registry `thinkingLevelMap` entries
  must represent requested non-`off` levels as strings; missing or null mappings
  and unsupported request formats fail rather than silently downgrading. An
  `off` mapping may be a provider-minimum string or null to omit reasoning.
  `compat.supportsReasoningEffort` and chat-template compatibility metadata
  determine the request representation.
- Effective provider, model, profile, and thinking metadata is recorded in durable usage entries and exposed through RPC `get_state`, `lastModel`, and terminal `/state` labels. `Model.load_capability` remains the direct provider/model loader; profile-aware callers use `Model.load_selected` or `Model.load_selected_capability`.
- Detailed response parsing keeps reasoning separate from answer content. The first non-empty `reasoning_content` field takes precedence, then `reasoning`, then textual `thinking`/`reasoning` content blocks in order. Empty and malformed values are ignored and empty reasoning becomes `None`. Streaming and non-streaming detailed calls expose thinking through the thinking-aware callback API; the legacy string `run_chat`/`Model.complete` path does not observe or persist it.
- Detailed assistant chat and tool-loop entries durably store textual reasoning as `message.reasoning_content`, including tool-call turns, independently of display and replay. RPC `get_messages` additively exposes assistant `reasoning_content`; `message_update` and `message_end` remain answer-only. Context edits remove stale `reasoning_content` and `reasoning` fields from the projected message, and compaction uses answer-only content while raw history remains append-only.
- Stored reasoning is replayed as OpenAI `reasoning_content` for assistant messages whenever the selected model has `reasoning: true`, including plain assistant messages and tool-call continuation turns, matching Pi's default replay behaviour; non-reasoning models do not receive stored reasoning. `compat.requiresReasoningContentOnAssistantMessages` controls only the empty-field case: when true, or when omitted for provider `deepseek` or a base URL containing `deepseek.com`, assistant messages without reasoning also receive an empty `reasoning_content` field; explicit false omits it. The flag does not gate replay of non-empty reasoning. Boilerplate does not store per-message model identity, so replay follows the current model and switching between reasoning models can replay earlier reasoning. `chatTemplateKwargs.preserve_thinking` does not independently enable replay.
- Redacted/opaque `redacted_thinking` blocks are excluded from answer text, string reasoning, callbacks, and replay rather than flattened into plain `reasoning_content`. Imported raw JSON remains unchanged; newly generated durable entries do not preserve opaque payloads. Reasoning may contain sensitive data, so local durable storage and RPC/terminal observation must be treated as sensitive; outbound replay follows the current model's `reasoning` setting.
- The pure profile-patch module remains a separate target configuration layer. Hot reload, configuration reconciliation, and plugin loading remain gated.

### Streaming clients

- `Rpc.client_with_callback` invokes its `on_line` callback for each complete server output line as it is read, before the server process exits. Live callback delivery is uncapped; the returned transcript retains the 1 MiB cap and `\n[output truncated]` marker, and `check_response` validates that capped transcript. The existing `Rpc.client` signature and behaviour are preserved.
- The `rpc-client` CLI prints each callback line once with a newline and flush, and MUST NOT re-print the returned transcript after the client returns.
- `run-tools --stream` prints model text deltas as they arrive, flushing each delta, and MUST NOT print a second copy of the final reply; durable session appends, exit status, and error handling remain identical to non-streaming `run-tools`. Supplying `--stream` without id, provider model, and prompt is an explicit error. Non-streaming `run-tools` behaviour is unchanged.

### Bounded tool output

- Tool output capture bounds stdout and stderr independently to 1_048_576 bytes per stream. When a stream exceeds the bound, retain the first `1_048_576 - length(marker)` bytes cut back to a valid UTF-8 boundary and append `\n[output truncated]`, so the retained stream is at most the bound. Output exactly at the bound is not truncated.
- Truncation sets `Tool.output.truncated = true`, preserves the command's real exit status (including signal termination and timeout), returns `Ok`, and continues draining the child without killing it for output size alone. Aggregating tool surfaces propagate the truncated flag from their inputs and local bounds.
- The 1 MiB per-stream capture bound remains the safety limit for non-model consumers. Model-visible output above 16000 characters uses the `.boilerplate-results` offload contract above.

### Pi migration and branch/context-edit contract

- Versioned session headers 1, 2, and 3 are accepted. A valid session id is non-empty and uses only ASCII letters, digits, `-`, `_`, and `.`, excluding `.` and `..`. Version 1 entries may omit ids and its active path is all entries in file order. Version 1 parse validation is structural only (header, entry type, id/parentId JSON types, duplicate ids including header id); v1 parent links and reference fields are not graph-validated because parentId is ignored and replaced by import file-order chaining. Versions 2 and 3 require unique string ids on every entry; an entry id equal to the header id is a duplicate. For v2/v3, every non-null `parentId` must name an existing entry and parent links must be acyclic; graph and reference validation runs on parse for every read, append, and import before mutation or projection. Dangling references fail v2/v3 parse: `firstKeptEntryId` on compaction must be empty or name an existing entry; rollback custom entries must have object `data` with string `targetId` naming an existing entry; context-edit entries must have string `targetId` naming an existing entry and a `replacement` field that is null or an object with `content`. Duplicate ids, including entry id equal to header id, fail for every version. Raw preservation is the per-type shape policy: version-specific message/tool/unknown entry fields are preserved as parsed JSON without field transformation beyond id, parent, and reference changes described below.
- `import-pi` migrates an explicit read-only source path (versions 1, 2, or 3) into a new version-3 file without writing the source. The destination must be a valid new id, must not already exist (exclusive creation), must not equal any copied, preserved, or generated entry id, and its canonical intended path must not equal the canonical source path; if workspace creation fails after the new file was written, only the file created by this call is removed. The new header carries the requested id, version 3, the source header timestamp when it is a non-empty string (otherwise a fresh timestamp), cwd from the source cwd or process cwd, and `parentSession` equal to the source path; other source header fields are dropped. The destination file's access and modification times are copied from the source file. The source signature is the OS dev/inode/size/mtime/ctime tuple and is checked before reading, after parsing/conversion, and immediately before writing; any change fails. Conversion and graph/reference validation run in memory before creating the destination file or workspace; failure leaves no destination file. The source bytes remain unchanged.
- Blank source lines are dropped. Entries needing no id, parent, or reference changes are copied byte-for-byte from original raw lines. Entries that need rebuilding preserve all parsed fields, though JSON key order, whitespace, and escaping may change. For version 1, all existing entry ids are pre-scanned together with the header id (duplicates fail); each id-less entry at 1-based source entry position `n` receives `imported-<n>` (header and blank lines excluded), trying `imported-<n>-2`, `-3`, ... until the id is absent from source entry ids, the header id, the destination id, and previously assigned ids. Existing ids are preserved. Version 1 parents are replaced by file-order chaining: first parent null, each later parent equals the previous entry's effective id. A v1 `firstKeptEntryId` equal to the empty string stays empty; otherwise reference fields (`firstKeptEntryId`, rollback `data.targetId`, and context-edit `targetId`) map through the original-to-effective entry id map; a reference naming a missing id, the header id, or an unmapped id-less entry fails the import. Malformed reference fields fail import before write: non-string/missing `firstKeptEntryId` on compaction; rollback custom entries without an object `data` containing string `targetId`; context-edit entries without string `targetId` or with missing/invalid `replacement`. Version 2 and 3 entries keep ids and parents unchanged and are copied raw only after full graph and reference validation (ids, header-id collision, parents, cycles, reference field shapes) passes in memory.
- Version 1 reads (`show`, active-path and context projections) remain available. Every mutation path MUST reject version 1 with a migrate-first error: locked and unlocked message, turn, tool-call, tool-result, and tool-result-with-details appends; compact, compact-unlocked, compact-auto, and compact-auto-unlocked; rollback; fork; context-edit, branch-summary, and custom-message appends; RPC `compact`; and RPC `prompt`. RPC `prompt` checks session mutability in the pre-start validation before emitting `started`, `message_start`, or invoking the model; it returns `success:false` with no settlement or model call. `import-pi` is the migration path and is allowed. The migrate-first error text is `version 1 sessions must be migrated with import-pi before mutation`. A shared guard helper is called from both `Store.append_with` and the `append_turn` implementation body, and from `fork`; every listed mutation path must route through one of those guarded paths, and the guard must run before argument-specific validation such as empty compact/rollback targets or unsupported roles so version 1 always returns the migrate-first error.
- Active path for versions 2 and 3 scans entries in file order with state `(leaf, rollback_active)` starting `(none, false)`. A rollback custom entry (`type:custom`, `customType:boilerplate.rollback`, `data.targetId`) resets `leaf` to that target entry and sets `rollback_active=true` regardless of the rollback entry's own parent. For a non-rollback entry: if a leaf exists and `rollback_active` is true, an entry whose `parentId` equals the current leaf advances the leaf while keeping the flag true, and any other entry is ignored; otherwise an entry with an id becomes the leaf and sets the flag false. A child of a rollback entry itself is ignored after the rollback because its parent is not the target leaf. At the end, the active path is the ancestor chain from the final leaf through parent links; missing parents or cycles error. Superseded entries stay in raw history.
- Fork accepts versions 2 and 3 and rejects version 1 with the shared migrate-first error. It copies the ancestor chain to the requested entry byte-for-byte from raw lines into a new version-3 file with header id `new_id`, fresh timestamp, source or process cwd, and `parentSession` equal to the source path. The destination must be a valid new id, must not exist (exclusive creation), must not equal any copied entry id or the fork marker id, and its canonical intended path must not equal the canonical source path; workspace failure removes only the new file created by this call. The source is unchanged. A missing requested entry or empty path fails without creating a destination. Fork evaluates active-path rules only over the copied ancestor-chain lines with the new header; a rollback target outside the copied chain, missing parent, or cycle makes the prefix unevaluable and fails without creating a destination. If the prefix evaluates to a leaf other than the requested entry, fork appends a rollback `type:"custom"` entry whose id is fresh and unique against all copied entry ids and the new header id, with `parentId` equal to the requested entry, fresh timestamp, `customType:boilerplate.rollback`, and `data.targetId` equal to the requested entry, so the forked active leaf is the fork point.
- Context edits have the durable entry shape `{type:"context_edit", id, parentId, timestamp, targetId, replacement}` and are appended through Store to the current active leaf using the same per-append lock as other locked Store appends; the new locked appends join the Store capability record and legacy top-level functions delegate to it, and no unlocked variant is required initially. Parse-time checks cover global target existence and replacement shape; selected-context precedence is checked at projection. Validation before append computes the selected context from the active path only: when no compaction exists, the whole active path; otherwise the last compaction wins and produces its checkpoint plus the retained range from `firstKeptEntryId` up to the compaction (with system messages filtered from that retained range) plus entries after the compaction; an empty `firstKeptEntryId` or one equal to the compaction id yields just the checkpoint plus entries after it. A non-empty `firstKeptEntryId` that is not on the active path or not before its compaction is an explicit selected-context error; context-edit append fails before mutation on this error, while reads/projections fail closed. The target must exist in that selected context and precede the edit in selected-context order, be kind `message` or `custom_message`, and the replacement must be `null` or an object containing `content`. A target in the compaction-dropped prefix is absent and fails. Replacement application replaces only `message.content` for message entries (preserving role and other message fields) or top-level `content` for custom_message entries, with assistant/tool-result string wrapping only at projection. The last edit in selected-context order wins; an edit may target an entry deleted by an earlier edit; inactive-branch and dropped-prefix edits are ignored by projection, and context-edit entries are invisible to model context. Raw JSONL entries are never rewritten.
- Branch summary entries have shape `{type:"branch_summary", id, parentId, timestamp, summary}` with string summary. Custom message entries have shape `{type:"custom_message", id, parentId, timestamp, content}` with arbitrary non-image JSON content; image-bearing arrays and image objects are rejected. Both are explicit locked Store append operations to the current active leaf (no unlocked variants required initially) and join the Store capability record with top-level delegating functions. CLI commands `branch-summary ID SUMMARY...` (joined words as a non-empty summary; empty summary errors without appending) and `custom-message ID FILE` (file must contain exactly one JSON content value; read, JSON, or trailing-data errors fail without appending) expose them. Rollback and fork never invoke a model to create summaries automatically; projection uses the existing user-message wrappers.
- Session display names use additive `session_info` records `{type:"session_info", id, parentId, timestamp, name}` appended through the locked Store capability. Names are whitespace-normalized, bounded to 256 bytes, and may be empty to clear an explicit name. `Session.display_name` returns the latest non-empty explicit name on the active path, otherwise a normalized, clipped first user message; `Session.explicit_name` returns the last explicit value. `session_info` entries are skipped by model context and Markdown views. Session IDs, headers, workspaces, locks, and references are unchanged by naming. TUI `/name` displays or sets the name while idle through RPC `set_name`; RPC rejects `set_name` during an active prompt and `get_state` reports `sessionName`.
- When `--id` is omitted by `rpc`, `rpc-client`, `terminal`, or `tui`, the session id is derived from the canonical invocation directory (`Project.canonical_directory (Sys.getcwd ())`): a lowercase ASCII slug of the full canonical path, with non-alphanumeric runs collapsed to single `-` separators and trimmed, capped at 80 bytes (fallback `root` when empty), followed by `-` and the first 8 hex digits of `Digest.to_hex (Digest.string canonical_path)`. Explicit `--id` overrides the derivation; existing session files are not renamed or migrated and `--id default` remains explicitly selectable. Other CLI commands retain explicit ids.
- `import-pi` takes an explicit read-only source path selected by the caller
  (no additional root confinement beyond process file permissions). Memory
  paths remain confined to their configured root; skill resources are confined
  to each skill's resolved directory, permitting per-skill symlinks into a
  shared tree.

### RPC surface and terminal client

- The existing frozen RPC requests are `get_state`, `get_messages`, `prompt` (`message` must be a string; empty string is accepted), `rollback` (`targetId` non-empty string), `context_edit` (`targetId` non-empty string; `replacement` null or object with `content`), and `compact` (optional non-negative integer `keepUserTurns`, default `1` when omitted; explicit null, string, float, or negative values are rejected), using the existing request/response envelope. The additive `steer`, `follow_up`, and `clear_queue` requests and the optional prompt `streamingBehavior` field are defined in Agent steering and follow-up. Every `response` has `type:"response"`, `command` (request type string, `"parse"` for malformed JSON, or `"unknown"` for missing/unknown type), `success`, and either `data` or `error`; a string request `id` is echoed only on `response`, non-string/missing ids are omitted, and live event records have no request id. `prompt` requires string `message` and in the pre-start check rejects a version 1 session or a held cross-process run lock with `success:false` before `started`, `message_start`, settlement, or model execution; the lock check is a non-blocking probe, and a race after the probe is handled by the runner's non-blocking run lock with one `agent_settled` `aborted:true` carrying the busy error. On success it carries `data:{disposition:"started"}` and streams events until `agent_settled`. The `rollback`, `context_edit`, and `compact` success responses carry `data:{entryId}`; `set_name` requires a string `name` while idle and returns `data:{entryId,sessionName}`; all four route through the same Store validation and locking as CLI mutations. `get_messages` retains its existing `data:{messages:[...]}` envelope and additively includes assistant `reasoning_content` when present and tool-message `toolCallId` and `toolName` when present. `get_state` retains `sessionId`, `sessionFile`, `model`, and `isStreaming` (whether a prompt is currently active), and additively includes `version` (the application version from `VERSION`, distinct from the session header integer version), `sessionName`, `projectDir`, `profile`, `thinking`, `lastModel`, `tokenStreaming:true`, `modelCalls`, `promptTokens`, `completionTokens`, `totalTokens`, `cachedPromptTokens`, `cacheCreationTokens`, `cacheHitRate`, `cost`, `costSubtotal`, `contextMessages`, `contextTokens`, `contextWindow`, `sessionEntries`, `usageRecords`, `activeSubagents`, `systemPromptSource`, `systemPromptDetails`, and `pendingQueue`, plus the subagent breakdown fields described below. `contextTokens` is the bounded `Agent_loop.estimate_tokens` estimate for the projected context plus the server system prompt; `contextWindow` is the selected registry model's `contextWindow` or null when unknown. The prompt-source fields identify the immutable startup snapshot as `embedded` or by replacement/append/context-file/skill-root kind and path; they do not contain prompt contents. Profile and thinking fields describe the selected invocation, while `lastModel` contains effective provider/model/profile/thinking metadata from the latest durable usage entry. Token and call metrics aggregate every raw `type:"usage"` entry in the session and its referenced subagent descendants, including entries outside the active path; absent counts are zero. For each session, `totalTokens` is derived from prompt plus completion tokens when no total was recorded and both are known; the inclusive rollup sums those session totals. `cacheHitRate` is the float `cachedPromptTokens / promptTokens` for the session's own usage when prompt tokens are positive and cached data was reported, otherwise it is null. `cost` is the cumulative USD total or null when any contributing call is unknown or legacy; `costSubtotal` is the known USD subtotal or null when no priced call is known. These values aggregate per-call cost summaries rather than treating missing costs as zero. `contextMessages` counts the projected context messages; projection errors fail the get_state request instead of being masked as zero. `sessionEntries` counts all raw entries, `usageRecords` counts all usage entries, and `activeSubagents` is the process-scoped number of currently active child subagents. The server remains bound to one session id and provider/model; `fork` and `import-pi` remain CLI-only, while `compact` is available through RPC and the terminal. Unknown commands, invalid payloads, and mutation errors use `success:false` with an error string.
- Subagent usage rollup is reference-based. `get_state` follows
  `subagent` tool-result `details.children[].id` or `sessionId` references
  recursively, de-duplicates visited session ids, and caches each descendant's
  own metrics by path, modification time, and size. Existing `modelCalls`,
  token, `cost`, `costSubtotal`, and `usageRecords` fields are inclusive totals.
  The `Own` and `Subagents` suffixes add own and descendant components for
  `modelCalls`, prompt, completion, total, cached-prompt, and cache-creation
  tokens, `cost`, `costSubtotal`, and `usageRecords` (for example `costOwn`
  and `costSubagents`). Each session's `totalTokens` uses the recorded-total or
  prompt-plus-completion derivation above; the inclusive value is the sum of
  own and descendant totals. `cacheHitRate` and `contextTokens` remain
  parent-only. A missing or unreadable referenced child contributes unknown
  cost and sets `subagentUsageUnknown:true`. Its token and call fields are
  unavailable, so numeric subagent and inclusive token/call sums are partial
  while that flag is true; known cost subtotals remain available. A readable
  child with no usage entries adds no unknown call; its component cost remains
  null under the existing no-cost-information rule.
  Forks copy raw entries, so a fork can report the same child spend as its
  source. Corpus accounting must distinguish forks by `parentSession` and must
  not sum a parent with its descendants. The model-facing `state` tool retains
  its current-run usage projection; these rollups belong to RPC `get_state`
  and terminal `/state`.
- RPC `get_cost` returns a focused usage and cost response with `own` and
  `inclusive` metric objects and a `models` array. Each metric object contains
  model calls, prompt/completion/total/cached-prompt/cache-creation tokens,
  usage records, cost, known cost subtotal, and cache hit rate. Model entries
  are grouped by provider and model id, with missing or invalid metadata in an
  `unknown` entry; descendant usage follows the same reference-based rollup and
  unknown-cost rules as `get_state`. The TUI and line terminal `/cost` commands
  send `get_cost` and render these sections without changing `/state`.
- `get_state` additively includes `todoCount` and `todoItems`. The items are
  reconstructed from `Session.active_path` by taking the highest-sequence entry
  per `todoId`, then cancelled items are omitted and the remaining items are
  ordered by sequence. Each item contains `todoId`, `text`, `status`, and
  `sequence`. `todoCount` counts only items whose status is `pending` or
  `in_progress`; completed items remain in `todoItems` but do not contribute to
  the count.
- RPC `get_subagents` returns `data:{children:[...]}` for the running child
  subagents owned by the bound parent session. Each child snapshot includes its
  id, phase, last tool, and partial text when available. The full-screen TUI and
  line terminal `/subagents` commands request this snapshot on demand and render
  one line per running child, showing the current phase and tool or partial text.
  The existing `subagent_count` event continues to drive the footer count; no
  continuous per-child event stream is introduced.
- Session-using CLI commands create the resolved session directory when it is
  missing, including missing parent directories. Commands that do not use
  sessions do not create it. Before the RPC input loop, `Rpc.serve` creates an
  absent bound session through `Store.create`, including its header and
  workspace. Existing session files are left untouched; corrupt files still
  report parse errors and require explicit recovery. `terminal` still performs
  no direct session-file operations; the RPC server creates the absent session
  file and workspace.
- Frozen event records remain `response`, `message_start`, `message_update`, `message_end`, `tool_result`, `context_compacted`, and `agent_settled` with their current field shapes. `context_compacted` has the additive shape `{type:"context_compacted", entryId, keepUserTurns, beforeMessages, afterMessages}`. The additive `thinking_update` record has exactly `type:"thinking_update"` and string `text`; it is emitted for each non-empty thinking delta and is never included in `message_update` or `message_end` text. The additive `request_error` record has exactly `type:"request_error"` and string `error`; it is emitted when a transient model request failure is about to be retried, and clients show the error and end the current assistant message so the retried stream starts a new assistant message. A `tool_result` event MAY additionally include an optional string `summary` as described below. Prompt settlement occurs exactly once and durable/live separation is unchanged. A prompt is complete for a client when its `agent_settled` record arrives. Once prompt activation begins, a failed start response or `message_start` write still causes one settlement attempt; a broken transport can prevent its delivery, and the settlement guard prevents a duplicate fallback.
- SIGINT while an RPC prompt is active cancels that generation. The server terminates the active model, sandbox tool, or subagent process tree, unwinds the model or tool call as an error, and emits exactly one `agent_settled` record with `aborted:true` and error text exactly `generation cancelled`. It then releases the Store run lock, clears pending steering and follow-up queues, resets prompt and cancellation state, and continues serving subsequent requests. SIGINT while no prompt is active is ignored and the input loop continues. The previous SIGINT disposition is restored when the server exits. Linux procfs descendant discovery is re-collected immediately before SIGKILL and during the bounded wait; known isolated subagent process groups retain the `-pid` fallback when procfs is unavailable, while ordinary `Process.run` children sharing the server group rely on procfs traversal for descendants.
- Cancellation preserves the append-only JSONL history. Entries already appended remain readable, including any partial user/tool-call entries and the aggregate usage entry required by the existing error path; no final assistant reply is presented as complete after cancellation. A cancelled tool turn does not append a tool result for the killed execution. The next prompt starts with a fresh cancellation flag and can acquire the released run lock.
- The persistent terminal ignores SIGINT while interacting or generating, allowing the RPC server in the same foreground process group to perform cancellation. Its `/help` output includes `Ctrl-C - cancel the current generation and return to the prompt`, and an aborted settlement returns to the prompt. One-shot `rpc-client` and direct CLI model commands retain their existing default signal behaviour; the persistent terminal/RPC cancellation contract does not add a new one-shot cancellation API.
- `tool_result` events retain `type`, `toolCallId`, `toolName`, and `details`
  unchanged. When a summary can be derived, the event MAY include an optional
  string `summary`; legacy and fake events without it remain valid. The summary
  is one line, uses compact escaping and bounded argument values, reports
  `(ok)` or `(exit N)`. Timeout-capable display tools include a final duration
  inside that token, as in `(ok 2s)` or `(exit 1 2s)`; other tools retain the
  form without a duration. The summary contains only argument-specific metadata such as
  paths, byte counts, query/URL counts, search/response IDs, task counts,
  bounded subagent tool allowlists with profile/thinking metadata, skill catalogue
  counts and confined read paths, plus output truncation state. A single quoted
  argument omits its key, as in `shell "printf hello" (ok 2s)`; multi-field
  summaries retain their keys. `skill_read` uses one quoted `name:path`
  argument and defaults `path` to `SKILL.md`. For `read_file`, `bytes` is the
  returned-output byte count (the captured `stdout`, including a truncation
  marker when present), and `truncated=true` is included when
  `output.truncated` is true. For `write_file`, `bytes` is the input content
  byte count, and when its confirmation line is present a line delta is
  appended as `+A/-R` (`A` added lines, `R` removed lines); its status follows
  the same optional-duration rule. For `edit_file`, the summary includes the quoted path,
  `replaceAll=true` when requested, a non-empty quoted lint command, and
  `+A/-R` only when the matching edit confirmation count and string old/new
  texts are present. It MUST NOT include old text, new text, file contents,
  lint output, or web response bodies.
- Timeout-capable display tools are `shell`, `read_file`, `write_file`,
  `search_files`, and `subagent`; `edit_file` is excluded because its timeout
  applies only to the post-edit lint command. The agent loop measures the final
  duration from just before `on_tool_call` to just before `tool_result_summary`.
  Below 60 seconds, elapsed values use the nearest whole second. At 60 seconds
  or above and below one hour, they use minutes plus the remaining seconds
  (`2m23s`); at one hour or above, they use hours, minutes, and seconds
  (`1h2m3s`). Values at or above 60 seconds are rounded to the nearest whole
  second before decomposition, with ties rounded up. Completed timeout-capable
  summaries and their persisted `details.replaySummary` include the final
  duration inside the status token. Other tools retain `(ok)` or `(exit N)`
  without a duration.
- Before executing a tool call, the RPC server emits an additive
  `tool_call_start` event with `type`, `toolCallId`, `toolName`, and `summary`.
  For timeout-capable display tools, the event also carries numeric `startedAt`
  so the TUI can compute live elapsed time at each redraw. The summary uses the
  same compact argument-only formatting as `tool_result` without output-derived
  fields or status. On completion, the matching `tool_result` event carries the
  full summary. The TUI renders the in-flight call as one `> `-prefixed line
  with a live ` (<elapsed>)` suffix and replaces that line with the completed
  `tool_result` summary when the matching result arrives; streaming tool-result
  lines retain the Tool tone without italics. Abort or
  settlement marks remaining in-flight entries non-streaming and forgets their
  call ids. These live-only entries are not written to session JSONL, so
  reloaded sessions show only tool results.
- The compact tool-result summary is persisted in `details.replaySummary` for
  replay, separately from the model-facing `details.summary` field.
  Subagent run/start summaries include the first task's sanitized text and
  applicable tool, timeout, depth, and selection metadata; `steer` summaries
  include the steering message.
- Whenever the number of active subagent children changes, the RPC server emits
  an additive `subagent_count` event with `type` and non-negative integer
  `active`. The TUI updates `active_subagents` from this event and from
  `get_state`; the footer renders `subagents:N` in medium and wide layouts and
  `a:N` for a positive count in the narrow layout. The spinner does not render
  the active-subagent count, and the RPC event and state field are unchanged. The TUI requests a fresh `get_state` on this event so inclusive usage and footer cost update when a child settles.
- `Rpc` exposes persistent connection operations with this contract: `type connection`; `open_connection : session_dir:string -> id:string -> provider_model:string -> models_path:string -> (connection, string) result` spawns one server process; `send_request : connection -> Yojson.Basic.t -> (unit, string) result` writes one JSON line and flushes; `read_line : connection -> (string option, string) result` returns `Ok (Some line)` for one complete line without its newline, `Ok None` at EOF, or `Error` for transport failure; `close_connection : connection -> (unit, string) result` closes stdin and reaps the process. One-shot client functions are wrappers that close stdin after the prompt, read to EOF, retain the 1 MiB capped transcript and marker with `check_response` validation, and preserve per-line callback delivery before process exit. Persistent connections do not cap across requests; each read returns one line before parsing.
- The global `--version` option prints the application version from `VERSION` before
  loading configuration and is pre-command only. `--help` and `-h` are accepted
  before or after a command.
- The `terminal` command accepts the global `--session-dir` plus the same `--id`, `--provider-model`, and `--models-path` options as `rpc-client`, and accepts `--show-thinking`/`--hide-thinking` overrides. It opens one persistent RPC connection and uses no direct session file operations. It reads stdin lines: blank lines outside a continuation are ignored; `/quit` or stdin EOF closes the connection cleanly; an unknown slash command prints an error and continues; other input sends a prompt with a monotonically increasing unique string request id (`terminal-<n>`).
- A line ending in a backslash continues on the next line with the `... ` prompt. The backslash is removed, lines are joined with a literal newline, and one RPC prompt is sent. A blank line inside a continuation is retained. EOF with an open continuation returns `unterminated multi-line input` and sends nothing. `/help` and the interactive startup hint describe the shortcut. Native Readline is not built in; optional external `rlwrap` provides Readline editing and its multi-line/prompt substitution facilities.
- The interactive entry prompt defaults to `> ` including the trailing space, configured by `[terminal] input_prompt` / `BOILERPLATE_INPUT_PROMPT`. The assistant prefix defaults to empty, configured by `[terminal] agent_prefix` / `BOILERPLATE_AGENT_PREFIX`; setting them to `you> ` and `agent> ` restores the previous presentation. Piped stdin prints no entry prompt.
- Terminal prompt display prints `message_update` text deltas to stdout as they arrive and flushes. When `show_thinking` is enabled, `thinking_update` text is printed separately with a `thinking> ` prefix and distinct styling; when disabled, those events produce no terminal output. It tracks whether deltas arrived in the final model turn, resetting that flag on prompt start, on each `tool_result`, and on each `request_error`; `message_end` text is printed only when that final-turn delta flag is false, avoiding duplication while preserving replies from turns that streamed no deltas. `tool_result` prints `tool_result: <summary>` when a non-empty summary is present, otherwise it retains the `tool_result: <toolName>` fallback; `context_compacted` prints `context_compacted: <entryId> keepUserTurns=N messages=B->A`; controls are escaped so each notice stays on one line. A `request_error` event closes the current output line, resets the final-delta flag and agent prefix, and prints its `error` as an error. An aborted `agent_settled` prints its error and returns to the prompt. When terminal styling is enabled, the interactive stdin TTY entry prompt is the configured `input_prompt` in green/bold in the dark theme and blue/bold in the light theme (default `> `), and a non-empty configured `agent_prefix` is emitted once per assistant turn in cyan in dark and blue in light (default empty). Light continuation prompts use blue instead of dim. The prefix resets on each tool result and new prompt, tool-result labels and statuses are coloured, and errors are red. Piped or non-TTY stdin never prints an entry prompt; plain mode retains the existing text and newline behaviour without ANSI escapes. The terminal waits for `agent_settled` before reading the next stdin line, except that a `success:false` response for a prompt ends that prompt read with its error and returns to stdin without waiting for settlement. Server EOF or transport errors end the client with an error.
- Terminal slash commands are `/state` (sends `get_state`, prints readable key/value fields, pretty JSON for malformed data, or error), `/cost` (sends `get_cost` and prints the focused own/inclusive and per-model usage and cost response), `/subagents` (sends `get_subagents` and prints one line per running child), `/todo` (sends `get_state` and prints current todo items), `/messages` (sends `get_messages`, prints numbered readable messages, `No messages.` for an empty list, or pretty JSON for malformed data). `/state` labels `isStreaming` as `prompt active`, `tokenStreaming` as `token streaming` with `enabled`/`disabled` wording, and the usage fields as `session name`, `project`, `profile`, `thinking`, `last model`, `prompt tokens`, `completion tokens`, `total tokens`, `cached prompt tokens`, `cache creation tokens`, `cache hit rate`, `cost (USD)`, `cost subtotal (USD)`, `model calls`, `context messages`, `context tokens`, `context window`, `session entries`, `usage records`, `system prompt source`, and `system prompt details`. A float cache hit rate is a numeric ratio; terminal output multiplies it by 100 and formats it with `%.1f%`, so `0.176` renders as `17.6%`. A null value renders as `n/a`; null cost and subtotal values render as `unknown`. Cost amounts are formatted in USD with six decimal places; unknown keys retain the generic key/value fallback. `Own` and `Subagents` fields use own/subagent labels and the same USD formatting for cost fields; `subagentUsageUnknown` is rendered as a boolean. Styled dark mode may dim state keys and use bold/cyan role headers, while plain output remains unstyled. Light mode avoids bright/light ANSI slots, yellow, and dim: it uses base blue for tool labels, notices, headers, agent prefixes, and prompt accents, red for errors, green for ok, magenta for thinking, and bold instead of dim for state labels. `/rollback <entry-id>` (sends `rollback`), `/context-edit <target> <file>` (reads only the external replacement file as exactly one JSON value with no trailing non-whitespace data, requiring null or an object with `content`, then sends `context_edit`), `/context-edit --delete <target>` (sends null replacement), `/compact [N]` (sends `compact` with optional non-negative `keepUserTurns`, default `1`, and prints the returned entry id), `/thinking on|off` (toggles reasoning display), `/image PATH...` (stages prompt images), `/image` (lists pending images), `/image clear` (clears pending images), `/theme` (reports the current theme), `/theme light|dark` (selects a theme), `/fork [ENTRY_ID [NEW_ID]]` (forks the current session and prints the new session ID), `/scratchpad` (prints `SCRATCHPAD.md` from the configured memory root, stripping stable-ID metadata comments from valid checkbox item lines and printing `Scratchpad is empty.` when the file is empty or missing), `/help` (prints commands, including Ctrl-C cancellation, multiline input, thinking display, and theme selection), and `/quit`. Wrong slash-command arity, replacement-file read/JSON/validation errors print an error and continue without sending a request. Pretty-printed JSON is a defensive fallback for malformed or unexpected data responses; `/state`, `/cost`, `/subagents`, and `/messages` are the data-response slash commands. Mutation responses print the returned entry id or error.

### Full-screen TUI client

- The separate `tui` command uses the same global configuration, project
  attachment, session directory, and RPC model/profile/thinking options as
  `terminal`. It requires a TTY on stdin and stdout and an ANSI `TERM`; the
  existing line `terminal` command keeps its simple input and output behavior.
- The `tui` command accepts `--resume` and `-r` to open the session resume
  selector immediately after startup; without either flag it starts in the main
  chat view.
- Both the full-screen TUI and the line `terminal` client set the terminal
  window title with OSC 2 to the active session's display name, falling back
  to the session id when unnamed. ASCII C0 controls, DEL, and UTF-8-encoded
  C1 controls and malformed UTF-8 sequences are stripped, and the title is
  truncated at a UTF-8 character boundary within 256 bytes; the sequence is
  written to stdout only when
  stdout is a TTY, `TERM` is not `dumb`, and the sanitised title differs from
  the last title set in that process. The TUI updates the title on session
  state and `set_name` responses; the line client sets the session id at
  startup and then updates to `sessionName` from its initial `get_state`
  response. Both clients emit an empty OSC 2 title during cleanup and clear
  the cached title so a subsequent `set` can emit again.
- The full-screen display uses notty-community 0.2.4 and zed 3.2.3. Enter
  submits a prompt while idle and sends `steer` while generation is active.
  Ctrl-F sends
  `follow_up` while active and is ignored while idle. Alt-Enter inserts a
  newline. Up/Down move within the editor; Ctrl-P and Ctrl-N recall previous
  and next user entries from the current session, preserving the current draft
  until navigation moves past the newest entry. Editing a recalled entry ends
  history browsing and drops the stashed draft, and switching sessions clears
  that browsing state. Ctrl-Up/Ctrl-Down and PageUp/PageDown scroll the transcript. Home/End and
  Ctrl-A/Ctrl-E move within a line, Ctrl-B moves left, and Ctrl-Home/Ctrl-End
  move to the buffer boundaries. Bracketed paste inserts a newline on Enter while
  active. Ctrl-C or Esc cancels an active generation and clears an idle editor.
  Ctrl-D quits, Ctrl-T toggles thinking, F1 shows help, Ctrl-L redraws, and
  Ctrl-Z undoes an editor action. The footer
  labels the queue as `pending` and attachments as `image count`; the first
  line shows the session id, attached project directory (agent working path,
  with `HOME` shortened to `~` and long paths clipped to a trailing `...`
  fragment), then profile, model, and thinking values separated by ` • ` with
  no `session:`, `project:`, `profile:`, `model:`, or `thinking:` labels; the
  thinking value carries ` (show)` or ` (hide)` for the current reasoning
  display state, and Ctrl-T or `/thinking on|off` updates that indicator
  without adding a transcript notice. The second line
  shows cumulative input/output tokens as `↑`/`↓`, current estimated context
  usage as `<percent>%/<window>` when both values are known, cache hit rate,
  pending work, and image count. The context percentage is rounded to the
  nearest whole percent with ties rounded up; zero renders as `0%`, and
  over-window usage is not capped at 100%. The `context:`
  label is omitted. Known tokens with an unknown window keep the bare compact
  token count; unknown tokens with a known window show `?%/<window>`; when
  both are unknown, the existing message-count fallback is retained. Wide and
  medium second lines also show `subagents:N`, including zero; narrow second
  lines keep `q:` and `i:` first, show `a:N` only when the count is positive,
  and include the context readout after those fields. Wide footers show inclusive cost as
  `cost:<USD>` with two decimal places, rounded to the nearest cent, or
  `cost:unknown` when the cumulative total is unknown.
  Medium and narrow footers omit cost to preserve their compact status fields.
  The footer does not display the separate known subtotal or own/subagent breakdown; `/state` exposes them.
  Total cumulative tokens are retained in `get_state` but not shown as a footer
  token claim. The framed editor uses one content row when idle. Wrapping
  defaults to on; logical lines wrap visually at the terminal width without
  changing submitted text, and input grows to at most eight content rows before
  scrolling to keep the cursor visible. `/wrap` toggles this at runtime.
  `/wrap on` and `/wrap off` set it explicitly. With wrapping off, editor lines clip
  and input retains a two-content-row cap. The setting is in-memory and no
  additional keybinding is assigned to the wrap toggle. Footer token totals,
  prompt tokens, and completion tokens show exact values
  below 1000, compact `K` values rounded to one decimal with a trailing `.0`
  omitted from 1000 upward, and `M` values from 1,000,000 upward (for example
  `1M` and `1.5M`); `/state` keeps exact integers. Input/output footer values
  are cumulative across the session and referenced descendants; the separate context readout shows the estimated
  current context against the model context limit. The
  context and inclusive usage readouts refresh from a fresh `get_state` after
  `agent_settled`, `context_compacted`, or `subagent_count` events and after a
  successful `compact` or `rollback` response;
  intermediate message and tool events do not trigger state requests. Typing and
  slash commands request a redraw, and submitting a slash command clears the
  editor.
- The full-screen TUI and line terminal `/todo` commands request `get_state`
  and render its non-cancelled `todoItems` as id, status, and text lines, or
  `Todo list is empty.` when there are none. The footer shows `todo:N` in every
  width tier, with N equal to `todoCount`: pending and in-progress items only.
  Wide and medium footers place it immediately after `subagents:N`; narrow
  footers place it after the optional `a:N` field. The count updates whenever
  the TUI applies a fresh `get_state` response, including the refreshes after
  settlement, compaction, and subagent count events.
- The transcript parses Markdown with cmarkit (`strict:false`) and renders
  CommonMark headings, emphasis, strong text, inline code, fenced/indented code
  blocks, nested/ordered/task lists, blockquotes, links, autolinks,
  strikethrough, footnotes, and pipe tables with column alignment using
  restrained notty-community attributes. Raw HTML is displayed literally after
  terminal sanitisation. Pipe tables require leading and trailing `|` on each
  row and a
  separator row; when a terminal width is supplied, table columns are
  constrained and cell contents wrap to fit it while preserving inline styling
  and alignment; widths too narrow for padding and separators fall back to
  ordinary line wrapping without column alignment. Tool-result entries render
  as indented code blocks without
  Markdown interpretation. Historical `get_messages` replay uses a stored
  `details.replaySummary`, or `details.summary` for older sessions, when present.
  For legacy results without one, it derives an arguments-only summary from the
  matching tool call when available; otherwise
  it retains the single-line `<toolName>: <first line>` fallback (truncated to
  120 bytes plus `...`). Summaries are normalized to one line, and replay does
  not alter stored or model-visible messages. The editor renders without a
  prompt prefix. Intraword
  underscores remain literal, so identifiers such as `memory_delete` are not
  emphasized; underscore emphasis and strong delimiters apply only at word
  boundaries. User, assistant, tool-result, and notice entries omit header rows
  and rely on tone colours and blank entry separators between entries, with no
  separator between consecutive tool results; thinking and error
  entries keep explicit labels. An in-flight timeout-capable tool call appears
  as one `> `-prefixed line with a live ` (<elapsed>)` suffix, recomputed on
  redraw, and becomes the completed tool-result line when its result arrives.
  Streaming tool-result lines retain the Tool tone without italics. Heading
  markers, indented code, U+2500 box-drawing editor/footer dividers, an
  empty-state hint, a single ASCII streaming hint in the transcript, and a
  scrolled-transcript indicator provide non-colour cues; the footer has no
  duplicate streaming indicator. The spinner does not append an active-subagent
  count; `footer_lines` is the only TUI surface that renders it. Narrow footers
  use compact status fields, and resize redraws within the available rows.
  Control characters, malformed UTF-8, and oversized glyphs are sanitised,
  clipped, or replaced before display. This Markdown behavior is specific to
  `tui`; it is not added to the line `terminal` command.
- Inline math uses `$...$`; display math uses `$$...$$` or fenced `math`
  blocks. The pure offline renderer translates plain groups and scripts, common
  Greek letters, operators, relations, arrows, sets, logic, fractions, square
  roots, safe Unicode scripts, text-style groups, spacing commands, and display
  row separators. Environments, delimiter pairs, accents, optional root
  arguments, and unknown commands remain source text. Display math is indented
  and its delimiters are removed. Malformed or mismatched input remains source
  text. Single-dollar math without a letter, command, or operator, such as
  `$5$`, remains source
  text. Fenced code, inline code, and escaped `\$` are excluded from math
  recognition. The pure LaTeX API also accepts `\(...\)` and `\[...\]`; the TUI Markdown
  parser treats those forms as ordinary text because cmarkit recognises dollar
  math only. Unicode font coverage is a terminal limitation; unsafe scripts use
  `^{...}` or `_{...}` notation. Nested group parsing is capped at 64 levels and
  deeper input remains source text. Direct callers of the pure LaTeX API MUST
  sanitise terminal controls and malformed UTF-8 before use; the TUI sanitises
  before rendering. The line `terminal` remains source text without Markdown or
  math rendering.
- The TUI uses the existing `[terminal] color` / `BOILERPLATE_COLOR` policy.
  In `auto`, non-empty `NO_COLOR` suppresses colour and text-style attributes;
  `never` also suppresses them and `always` retains the explicit override.
  Invalid values are rejected by the `tui` command with the same error as
  `terminal`. Direct embedders of `Tui.create_runtime` must validate the
  variable themselves; that low-level constructor defaults invalid values to
  `auto`. Plain mode keeps all labels, markers, dividers, and status cues.
  The TUI starts in the dark theme and preserves its existing dark palette.
  `/theme [light|dark]` explicitly switches the in-memory theme; `/theme`
  reports it as `theme: light` or `theme: dark`. There is no automatic
  detection, persistence, configuration option, or environment variable for
  theme selection. The light palette uses blue headings/links, red errors,
  cyan tools, magenta thinking/math/code, blue user text, and default
  assistant foreground, with a base-black quote tone; it avoids yellow and
  other bright slots while retaining bold/italic handling.
- `/new` creates a fresh session id and reconnects a new single-session RPC
  server child. `/resume` opens a keyboard selector with two-column rows:
  session id then display name (explicit name or first user message). Each row
  is clipped to the terminal width and never wraps; Up/Down or j/k chooses,
  n starts a new session, PageUp/PageDown scrolls, Enter reconnects, and Esc
  cancels. A switch during generation cancels the old
  generation before closing its connection. The target connection is opened
  before the old connection is closed so an open failure leaves the current
  session connected.
- `/state`, `/cost`, `/subagents`, `/todo`, `/messages`, `/compact [N]`, `/thinking on|off` (footer indicator only),
  `/wrap [on|off]`, `/theme [light|dark]`, `/image`, `/image PATH...`, `/image clear`, `/scratchpad`, `/fork [ENTRY_ID [NEW_ID]]`, `/rollback [ENTRY_ID]`, `/new`, `/resume`, `/name [NAME]`, `/help`, and `/quit` are
  available. `/theme` without an argument reports the current theme; setting
  it reports `theme: light` or `theme: dark`. `/scratchpad` reads `SCRATCHPAD.md`
  from the configured memory root as a notice without locking or rewriting the
  file, strips stable-ID metadata comments from valid checkbox item lines, and
  prints `Scratchpad is empty.` when the file is empty or missing. A missing
  memory root is created. `/name` without arguments shows the current name; `/name NAME`
  sends `set_name` while idle and reports the normalized result or RPC error. `/state` prints all
  readable `get_state` fields as a notice using the shared terminal state labels
  and value formatting. `/cost` sends `get_cost` and prints the focused own,
inclusive, and per-model usage and cost sections. `/image PATH...` stages
  regular PNG, JPEG, GIF, or WebP files, with at most 5 MiB per file, eight
  pending files, and 16 MiB total. `/image` lists pending files. Staged images
  are sent in the additive `images` array using objects with exactly `type`
  (`image`), base64 `data`, and `mimeType` fields on prompt, steer, and follow-up
  requests. With an attached project, relative TUI paths resolve beneath that
  project and root escapes are rejected. The RPC server validates those images
  and implements the steering operations; the line terminal remains a simple
  prompt interface.
- `/fork` and `/rollback` share an idle-only entry picker built from the
  active path of the current session file (`Store.read` and
  `Session.active_path`), listing user and assistant entries in order with
  single-line text previews and entry IDs. The picker folds by turn: user prompts
  are collapsible roots with their assistant
  replies as children, and turns start collapsed. Tool calls and other
  non-message entries are not fork points. Up/Down (or j/k), PageUp, and
  PageDown navigate; Right expands the selected turn; Left collapses it; Enter
  selects an entry; Esc closes the picker. Selecting an entry forks or rolls back at
  that entry. With an explicit `ENTRY_ID` the picker is skipped; `/fork` also
  accepts an optional `NEW_ID` and otherwise generates one with
  `Tui_sessions.fresh_id`. `/fork` cancels and settles any active generation
  before calling `Store.fork` on the source session, then switches the TUI into
  the new session through the existing `switch_plan` machinery; the source
  session is unchanged. `/rollback` sends the RPC `rollback` command with
  `targetId` set to the chosen entry and reports the target on success or the
  RPC error on failure. A successful rollback reloads state and messages so the
  transcript reflects the new active path; responses are correlated by request
  id so concurrent rollbacks report their own targets. Both commands reject
  invalid arguments and entry picker reads or RPC failures as notices without
  altering the session.
- The line terminal client additionally supports `/fork [ENTRY_ID [NEW_ID]]`,
  mirroring the TUI: it forks the current session (defaulting to the active
  leaf) and prints the new session ID. It rejects extra arguments and checks
  `isStreaming` from `get_state`, refusing to fork while a prompt is active.
- The TUI reads RPC output through nonblocking descriptor reads in its event
  loop and serializes request writes. It drains all available RPC lines and
  stderr chunks per iteration. Stderr EOF stops selecting stderr while stdout
  EOF remains fatal. Existing blocking `Rpc` functions remain available
  unchanged. Terminal release and signal-handler restoration happen on normal
  exit, errors, and caught termination signals.
- A rejected prompt, steer, or follow-up response restores that request's text
  and staged images unless the request was accepted or cancelled. An accepted
  steer or follow-up response echoes that submission's text as a user transcript
  entry. Responses are correlated by request id so concurrent and sequential
  requests do not restore one another's input or echo the wrong text.

Requirement R101 [unwanted]:
  If stdin or stdout is not a TTY, then the TUI client shall reject startup with a clear error.
  Because full-screen terminal ownership requires an interactive terminal.

  Verify tui-non-tty:
    Given a TUI invocation with piped stdin.
    When startup is attempted.
    Expect a clear non-TTY error.

Requirement R102 [state]:
  While the TUI is idle and Enter is pressed, the TUI client shall send a prompt request.
  Because idle submission starts a new generation.

  Verify tui-idle-submit:
    Given an idle TUI with text in the editor.
    When Enter is pressed.
    Expect a prompt request.

Requirement R103 [state]:
  While generation is active and Enter is pressed, the TUI client shall send a steer request.
  Because active submission adds steering input.

  Verify tui-active-steer:
    Given an active generation with text in the editor.
    When Enter is pressed.
    Expect a steer request.

Requirement R104 [state]:
  While generation is active and Ctrl-F is pressed, the TUI client shall send a follow_up request.
  Because follow-up input has a distinct additive RPC operation.

  Verify tui-follow-up:
    Given an active generation with text in the editor.
    When Ctrl-F is pressed.
    Expect a follow_up request.

Requirement R105 [event]:
  When a session switch is requested during generation, the TUI client shall cancel the old generation before closing its connection.
  Because the old server must settle before its connection is closed.

  Verify tui-switch-cancel:
    Given an active generation and a requested session switch.
    When the switch is requested.
    Expect cancellation before old-connection closure.

Requirement R106 [ubiquitous]:
  The TUI transcript renderer shall sanitise control characters and malformed UTF-8 before display.
  Because model output must not inject terminal controls.

  Verify tui-sanitise:
    Given transcript text containing ANSI controls and malformed UTF-8.
    When the renderer processes it.
    Expect safe readable text without raw controls.

Requirement R107 [event]:
  When images are staged, the TUI client shall attach the additive images array to the next prompt, steer, or follow_up request.
  Because the TUI uses the server vision contract.

  Verify tui-image-shape:
    Given a staged PNG image and a subsequent prompt.
    When the request is constructed.
    Expect image objects have a type field.
    Expect image data is present.
    Expect image objects have a mimeType field.

Requirement R108 [event]:
  When Ctrl-C or Esc is pressed during generation, the TUI client shall send clear_queue before requesting server cancellation.
  Because queued follow-up input must be cleared before generation is interrupted.

  Verify tui-cancel-order:
    Given an active generation and queued input.
    When Ctrl-C is pressed.
    Expect clear_queue before server SIGINT.

Requirement R109 [event]:
  When `/resume` is invoked, the TUI client shall present a keyboard session selector.
  Because the single-session RPC server cannot list other sessions itself.

  Verify tui-resume-selector:
    Given existing session files and a `/resume` command.
    When the selector opens.
    Expect session ids are listed.
    Expect readable metadata is shown.
    Expect keyboard navigation is available.

Requirement R110 [state]:
  While generation is active, the TUI client shall display a streaming indicator.
  Because active generation needs a visible state without relying on colour.

  Verify tui-streaming-indicator:
    Given an active TUI generation.
    When the transcript is rendered with a spinner frame.
    Expect a streaming indicator.
    Expect a steering hint.
    Expect no active-subagent count in the spinner; the footer retains it.

Requirement R111 [event]:
  When the event loop polls while generation is active, the TUI client shall request a redraw
  at a fixed 0.12-second deadline cadence rather than once per RPC event batch.
  Because the streaming indicator must advance without terminal input.

  Verify tui-streaming-redraw:
    Given an active generation and no terminal input.
    When the event loop completes a poll.
    Expect a redraw request.

Requirement R112 [unwanted]:
  If math delimiters occur in fenced or inline code, then the TUI renderer shall preserve them as code.
  Because code spans must remain literal.

  Verify tui-math-code-boundary:
    Given inline code and a fenced block containing math delimiters.
    When the TUI renderer processes the Markdown.
    Expect the code contents to remain unchanged.

Requirement R113 [ubiquitous]:
  The TUI math renderer shall translate recognised LaTeX into readable Unicode or ASCII fallback text.
  Because transcripts need offline math without a TeX engine.

  Verify tui-math-translation:
    Given inline and display math containing common commands.
    When the TUI renderer processes the text.
    Expect readable symbols.
    Expect fraction notation.

  Verify tui-math-unsupported-subset:
    Given a matrix environment.
    When the TUI renderer processes the text.
    Expect the original matrix source to remain unchanged.

Requirement R114 [unwanted]:
  If math input is malformed or mismatched, then the TUI renderer shall preserve the original source text.
  Because invalid input must not disappear or crash the client.

  Verify tui-math-malformed:
    Given unclosed, unbalanced, or mismatched math delimiters and braces.
    When the TUI renderer processes the text.
    Expect the original source text.

Requirement R115 [state]:
  While the transcript is scrolled away from the bottom, the TUI client shall display a scroll indicator.
  Because the viewport position must be visible without colour.

  Verify tui-scroll-indicator:
    Given a transcript with more rows above the viewport.
    When the viewport is rendered with a scroll offset.
    Expect a non-colour scroll indicator.

Requirement R116 [unwanted]:
  If a glyph is wider than the available terminal width, then the TUI renderer shall replace or clip it within that width.
  Because tiny terminals must retain safe layout.

  Verify tui-tiny-glyph:
    Given a wide glyph and a one-column wrapping width.
    When the TUI renderer wraps the line.
    Expect the resulting row to fit the available width.

Requirement R126 [event]:
  When validation configuration is malformed, the configuration loader shall reject it before applying mappings.
  Because invalid rules must not become active.

  Verify validation-config-error:
    Given a validation table with an unknown field.
    When configuration mappings are constructed.
    Expect an explicit configuration error.

  Verify validation-config-atomicity:
    Given a malformed non-empty validation environment override.
    When Config.apply is called with another environment mapping.
    Expect the environment to remain unchanged.

Requirement R127 [event]:
  When a file tool receives proposed content, the tool dispatcher shall validate matching rules before the existing write operation.
  Because rejected content must not reach the target.

  Verify validation-before-write:
    Given a blocking rule matching the target extension.
    When write_file receives rejected content.
    Expect the target to remain absent.

Requirement R128 [unwanted]:
  If a matching blocking validator fails, then the file tool shall leave the target unchanged.
  Because a rejected edit must not replace existing bytes.

  Verify validation-edit-preservation:
    Given an existing target with original content.
    When edit_file proposes content rejected by a blocking rule.
    Expect the original content to remain unchanged.

Requirement R129 [event]:
  When a matching non-blocking validator exits with an ordinary nonzero status, the validation runner shall return a warning.
  Because advisory validators must report their diagnostics.

  Verify validation-warning:
    Given a non-blocking rule whose validator exits with an ordinary nonzero status.
    When proposed content is validated.
    Expect a warning naming the rule.

Requirement R130 [event]:
  When a non-blocking warning is returned, the file tool shall permit the write.
  Because advisory validation must not block the target update.

  Verify validation-warning-write:
    Given a non-blocking warning for proposed content.
    When write_file completes.
    Expect the proposed content to be written with the warning in stdout.

Requirement R131 [event]:
  When a configured validator cannot be launched or returns a launch/exec status, the validation runner shall return an error even when the rule is non-blocking.
  Because an unavailable validator cannot provide an advisory result.

  Verify validation-launch-error:
    Given a non-blocking rule with a missing executable.
    When a matching path is validated.
    Expect an explicit launch error.

Requirement R132 [state]:
  While multiple rules match a path, the validation runner shall execute them in deterministic rule-name order.
  Because validator side effects and diagnostics must be reproducible.

  Verify validation-rule-order:
    Given two matching non-blocking rules supplied in reverse name order.
    When proposed content is validated.
    Expect validation in ascending rule-name order.

Requirement R133 [event]:
  When validator output exceeds the diagnostic bound, the validation runner shall truncate it at a UTF-8 character boundary with a marker.
  Because diagnostics must remain bounded and readable.

  Verify validation-diagnostic-bound:
    Given a validator that emits output beyond the diagnostic bound.
    When the validator fails.
    Expect a bounded diagnostic containing the truncation marker.

Requirement R134 [event]:
  When a validator times out or returns a timeout status, the validation runner shall return an error even when the rule is non-blocking.
  Because an incomplete validation cannot authorize a write.

  Verify validation-timeout-error:
    Given a non-blocking rule whose validator exceeds its timeout.
    When proposed content is validated.
    Expect an explicit timeout error.

Requirement R135 [event]:
  When a named subagent role table is parsed, the configuration loader shall normalize it into `BOILERPLATE_SUBAGENTS`.
  Because roles need a runtime JSON representation.

  Verify subagent-role-normalization:
    Given a `[subagents.reviewer]` table with profile, thinking, tools, and prompt fields.
    When configuration mappings are constructed.
    Expect a `BOILERPLATE_SUBAGENTS` JSON mapping containing `reviewer`.

Requirement R136 [unwanted]:
  If a role table is empty or contains an unknown, duplicate, or invalid field, then the configuration loader shall reject it without echoing invalid values.
  Because invalid roles must not become active or disclose field values.

  Verify subagent-role-config-error:
    Given a role with an invalid profile value.
    When configuration mappings are constructed.
    Expect an explicit error that does not contain the invalid value.

Requirement R137 [event]:
  When `Config.apply` receives a malformed non-empty `BOILERPLATE_SUBAGENTS` override and another environment mapping, the configuration loader shall reject it before mutating environment mappings.
  Because invalid role configuration must not partially change process state.

  Verify subagent-role-apply-atomicity:
    Given a malformed role environment override and a valid agent mapping.
    When `Config.apply` is called.
    Expect the other environment mapping to remain unchanged.

Requirement R138 [event]:
  When the `subagent` tool receives `agent` for `run` or `start`, the tool dispatcher shall apply role defaults and explicit call fields field by field.
  Because callers need reusable roles without losing per-call control.

  Verify subagent-role-precedence:
    Given a role with a tool allowlist and an explicit call with `tools=[]`, a different profile, and a different thinking level.
    When the subagent tool parses the call.
    Expect the explicit empty allowlist to be effective.
    Expect the explicit profile to be effective.
    Expect the explicit thinking level to be effective.

Requirement R139 [unwanted]:
  If role resolution or prompt loading fails, then the subagent dispatcher shall reject the call before spawning a child.
  Because invalid role state must not start model execution.

  Verify subagent-role-pre-spawn-error:
    Given a role with a missing prompt file and a fake curl executable.
    When the subagent tool is called with that role.
    Expect the fake curl executable not to run.

Requirement R140 [event]:
  When a child uses a role with a prompt file, the child shall append the loaded raw Markdown after `Prompt_runtime.load` under the role heading.
  Because the base harness and role instructions must both remain present.

  Verify subagent-role-prompt-append:
    Given a base system prompt and a raw Markdown role prompt.
    When the child model request is constructed.
    Expect the system message to contain the base prompt.
    Expect the system message to contain the role heading.
    Expect the system message to contain the raw role marker.

Requirement R141 [state]:
  While a role prompt file is missing, empty, whitespace-only, non-regular, or larger than 1 MiB, the role prompt loader shall return an explicit error.
  Because prompt input must remain bounded and readable.

  Verify subagent-role-prompt-bounds:
    Given a regular role prompt file larger than the specified 1 MiB bound.
    When the role prompt is loaded.
    Expect an explicit oversized-file error.

Requirement R142 [event]:
  When a subagent result is produced for a valid role, the result details shall include the role name at top level and on each child.
  Because callers need to identify the role used for execution.

  Verify subagent-role-details:
    Given a successful run with a named role.
    When result details are produced.
    Expect the top-level `agent` field to contain the role name.
    Expect each per-child `agent` field to contain the role name.

Requirement R143 [event]:
  When a subagent result is produced for a valid role, the tool result summary shall include `agent=<name>`.
  Because summaries need to identify role-based execution.

  Verify subagent-role-summary:
    Given a successful run with a valid role name.
    When the tool result summary is constructed.
    Expect a summary containing `agent=<name>`.

Requirement R144 [event]:
  When a role selects a profile or thinking level, `Model.load_selected` shall use the effective values for parent and child metadata.
  Because role-based model selection must be visible in request and usage metadata.

  Verify subagent-role-model-metadata:
    Given a role selecting a profile and thinking level.
    When the child completes a model turn.
    Expect durable usage metadata to contain the effective profile.
    Expect durable usage metadata to contain the effective thinking level.

Requirement R145 [state]:
  When a subagent child session is created, its version-3 header shall record an optional `subagent` object with `parentId` and `depth`, and parsing shall reject malformed markers.
  Because resume grouping needs a durable parent link that child ids alone do not carry.

  Verify session-header-subagent-marker:
    Given `Store.create_subagent` with a parent id and depth.
    When the child header is written and read.
    Expect `Session.subagent` to return the parent id and depth.
    Expect a malformed `subagent` header value to fail parsing.
    Expect ordinary headers to omit the field and stay byte-identical.

  Verify subagent-child-header:
    Given a spawned subagent child session.
    When the child session header is read.
    Expect the marker parent id to equal the spawning session id.
    Expect depth 1 for a first-level child.

Requirement R146 [event]:
  When `/resume` lists sessions, the selector shall list ordinary sessions newest first and nest subagent children under their parent rows, collapsed until expanded, with a trailing unparented group.
  Because subagent runs are details of a parent session, not peer conversations.

  Verify tui-resume-subagent-grouping:
    Given ordinary sessions and marked, legacy, and unparented subagent children.
    When the selector opens and Right or Left is pressed.
    Expect children hidden until their parent row is expanded.
    Expect legacy foreground ids to nest under an existing parent and missing-parent children under the trailing unparented group.
    Expect Enter on the unparented group row to toggle expansion without reconnecting.
    Expect a current child session to open with its ancestors expanded.

Requirement R147 [event]:
  When the TUI successfully switches sessions through `/resume` or `/new`, it
  shall add a notice showing the launch project, including read-only mode, and
  launch network.
  If the target session header records a different project or network, the TUI
  shall also add a warning naming the recorded values and stating that launch
  settings are in use. Missing header fields shall not cause a warning.
  Unreadable or malformed header metadata shall produce an explicit warning
  alongside the effective sandbox notice. The notices shall remain visible when
  session messages are loaded. The launch environment remains authoritative;
  the notices shall not change it.

  Verify tui-resume-sandbox-notices:
    Given a target session whose header records a different project and network
    from the launch environment.
    When the switch completes.
    Expect the transcript to show the effective project and network and a
    warning containing the recorded values.
    Given matching metadata, expect only the effective sandbox notice.
    Given missing header fields, expect no mismatch warning.
    Given malformed metadata, expect the effective sandbox notice plus an
    explicit metadata warning.

Requirement R148 [event]:
  When an `agent_settled`, `context_compacted`, or `subagent_count` event arrives,
  or a `compact` or `rollback` response succeeds, the TUI client shall request a
  fresh `get_state` so the footer context and inclusive usage readouts reflect
  the updated state.
  Because the footer must not remain stale after a turn, compaction, rollback,
  or subagent settlement.

  Verify tui-footer-context-refresh:
    Given a TUI session with a known context readout.
    When an `agent_settled`, `context_compacted`, or `subagent_count` event arrives.
    Expect a fresh `get_state` request and updated footer state.
    When a successful `compact` or `rollback` response arrives.
    Expect a fresh `get_state` request.
    When a failed `compact` or `rollback` response or an intermediate message
    event arrives.
    Expect no state request.

### Errors

Invalid paths, malformed JSONL, structurally invalid model responses, lock failures,
model failures, reranker failures, and sandbox failures are reported to the caller.
A structurally valid tool call whose string `arguments` field is not valid JSON is
instead retained as a per-call argument failure: its arguments fall back to `{}`,
the call is not executed, and a failed tool result is persisted and returned to the
model. Response text and valid sibling tool calls are preserved, and the loop
continues so the model can retry. Other tool execution failures follow the same
failed-result path. Missing `id`, `function`, `name`, or `arguments` fields,
non-array `tool_calls`, empty ids or names, and duplicate ids remain fatal model
errors. Fatal store, model, usage-append, and tool-loop failures still abort with
an explicit error. SIGINT cancellation uses the explicit error `generation cancelled`.
No partial result is presented as complete.

## Verification

### Acceptance Criteria

- Creating, appending, reading, forking, rolling back, and compacting a session preserves raw history and produces the expected active and model-visible projections.
- Existing pi JSONL input remains byte-for-byte unchanged during import.
- Skill and confined memory reads/writes reject lexical and symlink escapes. The
  agentskills.io-aligned catalogue validates names, descriptions, frontmatter,
  size bounds, and confined resources using the restricted YAML frontmatter
  subset; non-skill root entries are silent, invalid candidates
  produce diagnostics without hiding valid entries, and `skill_list`/`skill_read`
  expose the read-only catalogue and files. Missing qualified companion resources
  produce warnings and restored files clear them.
- Confined memory read, write, append, overwrite, exact edit, forget, confirmed delete, daily, note, subject, list, search, and stable-ID scratchpad CRUD operations pass focused tests, including bounds, atomic writes and locking, legacy migration, first-use missing roots, empty missing long-term/scratchpad files, other missing paths, traversal, confined and escaping symlink search behavior with diagnostics, the remaining TOCTOU window, and combined memory/scratchpad dispatch.
- Session list, SQLite FTS5 session search, and read recall shall pass focused
  tests with JSONL sessions, workspace artifacts, subagent ids, corrupt-session
  diagnostics, and bounded output. Coverage shall include raw entry counts
  regardless of file size, incremental refresh, UTC bounds, candidate caps with
  total-match reporting before the cap, reranker and BM25 fallback ordering with
  recency, timestamped labels, WAL busy warnings, and raw reads by offset or
  `entry_id`.
- Each configured local model completes a chat turn and a model-driven shell/file tool turn.
- Web search applies endpoint validation, bounded result processing, and neural reranking without losing raw results. Credential escaping, NUL rejection, bounded and redacted provider errors, response limits, and best-effort attempt statistics pass focused hermetic tests. The HTTP rerank endpoint passes hermetic fake-curl tests for Cohere/vLLM and DeepInfra request shapes, score ordering/ties, deduplication, credentials and cleanup, malformed/missing/duplicate/out-of-range scores, HTTP/timeout failures, public HTTPS and private URL policy, response bounds, and unranked fallback when no endpoint is configured or when a configured endpoint fails with an `Engine notes` diagnostic; web search uses the same dispatcher. `Web.search_details` and `Tools.execute_with_models_detailed` expose pi-shaped `responseId`, `fetchId`, query, provider, and result metadata for detailed searches; Single `includeContent` searches populate `fetchId` with the combined retained content ID. Multi-query or provider-array `includeContent` details keep first-seen query order, execution-order results, sorted unique providers, and joined per-query errors; each query with at least one fetch attempt carries a `fetches` object built with `Fetch.combined_details_for_results` containing its per-URL content or error and `responseId`, while top-level `responseId` and `fetchId` remain unchanged and the single-query/single-provider `Web.search_details_with_fetch` shape is unchanged.
- Command-provider results use the same `Rerank.rank` HTTP endpoint pipeline as other providers; a combined hermetic test verifies the command arguments, endpoint request, score ordering, and retained `fetch_content` `responseId` retrieval.
- Automatic and model-triggered compaction pass focused tests for registry thresholds, answer-only estimates and summaries with assistant reasoning, one-attempt behaviour, compact-tool ordering, combined thinking/compaction callbacks, RPC `compact`, `context_compacted`, terminal `/compact`, cancellation settlement, summary entry-id references, and the single recovery note across repeated compactions.
- Multimodal tests cover registry input parsing, magic-byte and base64 validation, image bounds and confinement, scalar and unsupported top-level content rejection, custom-message image rejection and arbitrary non-image JSON, hidden-entry Markdown spacing, legacy and array content projections, multimodal request serialisation, safe compaction estimates and summaries, RPC persistence/replay/rejection, terminal staging and pending retention, and `view_image` dispatch, ordering, durability, and failures.
- Fetching downloads bounded HTML from public IPv4 destinations and converts it to plain text with pandoc. IPv4-only resolution, public-address checks, IPv6-only rejection, curl pinning, and redirect rejection are covered; redirects are rejected in this checkpoint.
- Search and fetch results are cached as JSON files under `BOILERPLATE_SEARCH_CACHE`. Cache writes are best-effort and parent directories are created recursively. `fetch_content` with `responseId` retrieves either retained kind and applies the same offset, limit, and find behaviour to stored search output or fetched text. The human-facing CLI retains the `get-search-results` and `get-search-content` compatibility commands. Find mode searches the whole retained text, honors offset and limit as match pagination, and supports `exact` and `case-insensitive` matching (the default), with ASCII case folding for case-insensitive mode. A limit of `0` means unlimited. Standalone search-attempt usage records include a UTC timestamp; aggregate search records retain their attempt details.
- By default, sandbox commands retain the attached-project or isolated-workspace boundary, do not read pi credentials, and do not inherit host environment variables; trusted-operator configured mounts can explicitly expose additional paths. Project read-write and read-only binds, canonical `edit_file` confinement, current-invocation metadata on create/fork/import, project/session relationship handling, missing-workspace project edits, CLI precedence, and inherited subagent/RPC policy pass focused tests; the no-project default remains isolated.
- Optional sandbox environment files pass focused TOML type, environment override, tilde/relative path, real-bwrap export and argv, read-only mount, missing/non-regular file, and disabled-behavior tests. The file is sourced after `--clearenv`, and all its variables reach sandboxed commands.
- Pre-write and pre-edit validation passes focused configuration, pre-mutation apply, strict JSON/environment, TOML/environment tilde expansion, real-process placeholder/stdin, matched-suffix and cleanup, UTF-8 truncation, empty-status, ordering, missing-executable, non-blocking timeout/launch-error, bounded-diagnostic, blocking, warning, tool integration, and subagent inheritance tests. Blocking writes leave targets absent or unchanged, ordinary non-blocking warnings preserve writes and explicit lint, and timeout/launch/configuration errors fail closed for every rule.

- Model output streams incrementally: a delayed second SSE chunk is emitted as a `message_update` before the model process exits, and plain JSON responses remain accepted when the endpoint ignores the streaming request.
- RPC and terminal SIGINT tests cancel model, sandbox-tool, and subagent child trees, assert one exact aborted settlement, verify dead descendants and a released run lock, and complete a normal prompt afterwards. A streamed thinking delta is delivered before cancellation without a final `message_end`. Idle server SIGINT and terminal survival are covered without leaking signal handlers.
- RPC client callbacks receive complete lines before server exit, `rpc-client` prints callback lines once, and `run-tools --stream` prints deltas without duplicating the final reply while preserving durable history and errors.
- Bounded tool output retains at most 1_048_576 bytes per stream, appends the truncation marker and sets `truncated` on overflow, preserves real exit status, and continues draining the child.
- Persistent shell lifecycle tests cover schema and field validation, stable
  session-scoped IDs, duplicate and unknown IDs, cross-session isolation,
  bounded output and retained counts, EOF stdin, stop and already-finished
  snapshots, explicit deadlines, omitted deadlines, prompt-cancellation
  independence, the eight-entry cap, terminal-entry eviction, failed-start
  preservation, and subagent exclusion. One-shot sandbox
  behaviour and Bubblewrap isolation remain covered by the existing sandbox
  tests.
- Tool-result events include summaries when arguments permit them, and the terminal renders those summaries as one-line notices while preserving the legacy tool-name fallback for events without a summary. Failed tool execution results are returned to the model and the loop continues unless a fatal store, model, usage-append, or loop error occurs.
- `get_state` reports zeroed usage metrics and a null cache hit rate for a session without usage records, aggregates own and referenced descendant raw usage entries with parent-only cache-rate, inclusive total-token, and cost/subtotal derivation (including legacy and mixed unknown-cost records), and exposes `tokenStreaming:true` alongside the existing prompt-active flag. Embedded, file, multiple, and skill-catalogue prompt sources have consistent `systemPromptSource` and `systemPromptDetails` snapshots without prompt contents.
- Terminal colour modes produce ANSI styling only when enabled, preserve plain non-TTY auto output, and render the documented state labels, cache-rate formatting, default and configured assistant prefixes, and one-line tool notices without duplicate streamed text. Dark output remains byte-identical; explicit light-theme tests cover slash reporting, base-colour accents, non-dim state labels, and light ANSI output.
- TUI input tests cover Ctrl-P/Ctrl-N recall order, current-session user entries, draft restoration, edit termination, session-switch reset, unchanged Up/Down editor movement, visual wrapping and cursor scrolling, clipping with wrapping off, `/wrap` runtime forms, help text, and exact submitted text without visual newline insertion.
- Multiline continuation submits one RPC message with literal newlines, preserves blank continuation lines, reports unfinished EOF without sending, and appears in `/help`. `/image PATH...`, `/image`, and `/image clear` stage, list, and clear bounded prompt images; rejected prompts retain pending images. The TUI uses the same RPC image and steering surface while the line terminal remains simple. Typing and slash commands request a redraw through the preserved `redraw_requested`/`mark_drawn` API.
- `edit_file` summaries contain only validated path/option metadata and a parsed replacement count, including correct exit status for lint failures and no summary when the path is missing or invalid.
- Prompt and skill configuration keys coexist with named profile keys. The assembled prompt and stable skill catalogue reach the model as one ephemeral system message without durable persistence.
- CLI and RPC selected-profile runs carry the same prompt snapshot and catalogue as effective model/thinking metadata in durable usage records and state.
- A subagent with an allowlist, selected profile/thinking, system prompt, skill catalogue, and per-call timeout uses only the granted schemas and records capability, usage, profile, thinking, and effective-timeout metadata; when `tools` is omitted without a role allowlist the tool dispatcher grants all standard tools except `subagent` and `process`, and rejects persistent shell calls, while explicit `tools=[]` and the public `Subagent.execute` compatibility path remain tool-less. Child result-write failure is propagated as an observable error.
- Named subagent roles pass strict parser/environment tests, TOML and environment tilde expansion, apply atomicity and precedence, fake-curl foreground/background prompt and tool-allowlist tests, explicit field and empty-tools overrides, pre-spawn failure checks, bounded prompt-file tests, details and summary checks, and effective profile/thinking usage metadata tests.
- Bounded nested delegation passes scripted root, child, and grandchild tests
  with Tools-level depth exhaustion, strict lineage validation, cycle rejection,
  real descendant timeout termination, custom capability guards, capability
  metadata, and summary checks; the default maximum depth remains one.
- Live subagent control passes deterministic fake-curl tests for prompt start
  return, partial progress, completion, durable child steering, targeted
  cancellation with sibling isolation, background timeout, validation, schema
  compatibility, bounded output, and process-exit cleanup.

### Named subagent role acceptance checklist

- [x] Given valid named role tables, when mappings and environment JSON are normalized, then all fields round-trip and prompt paths expand correctly.
- [x] Given malformed role tables or environment JSON, when configuration is applied or a role is selected, then the operation fails without partial environment mutation or child execution.
- [x] Given explicit call fields and an explicit empty tool list, when a role is selected, then call fields override role defaults and omitted fields inherit them.
- [x] Given foreground and background role calls, when requests and result details are produced, then prompts, tools, model metadata, agent details, and summaries match the contract.

### Target architecture acceptance criteria

- [ ] Given component lifecycle states, when mount, activation, deactivation, and unmount are exercised, then legal transitions, invalid-transition rejection, and non-failing deactivation are covered by tests.
- [ ] Given component ownership and disposers, when unmount or failed-mount or failed-activation rollback occurs, then reverse-order disposal, exactly-once disposal across subsequent unmount, ownership boundaries, and disposer-failure reporting with primary-error precedence are covered by tests.
- [ ] Given declared dependencies, when a dependency is missing, failed, or not `active`, then mount or activation fails before partial activation, leaves dependencies untouched, and rolls back only the failing component's registrations; active dependents are torn down before dependencies.
- [ ] Given a failed file creation or fork or import, when the new resource was created by that call, then only that newly created resource is removed and pre-existing session files are untouched.
- [x] Given active runs and competing processes, when run locking or RPC prompt settlement is exercised, then the runner holds `ID.jsonl.lock` through reads, model calls, tool execution, and unlocked appends, busy run-lock acquisition fails fast with the new-session error and no callback, RPC prompt pre-check rejects a held lock before `started`, `*_unlocked` is rejected or invalid outside the lock, and settlement occurs exactly once.
- [ ] Given a corrupt or torn session log, when a component reads or appends, then it fails closed, no partial context is activated, and explicit recovery preserves original bytes, reports the failing line and offset, and rebuilds only a re-validated prefix into a new file.
- [x] Given durable and live events, when model context is projected, then the session log remains append-only and context is derived from it, while live event envelopes are not persisted or replayed.
- [ ] Given profiles and bundles, when definitions are registered or resolved, then invalid or duplicate names and keys, duplicate defines, intra-profile differing duplicate assignments, missing references, and cycles fail explicitly without changing the input registry or echoing values.
- [ ] Given profiles and bundles, when resolution succeeds, then base duplicates deduplicate or conflict on differing values, patches override base, sorted entries keep first-source provenance, empty selection or patch or bundle returns the sorted deduplicated base, and diamonds and repeated identical selections are idempotent.
- [ ] Given conflicting assignments across definitions, when resolution detects differing values, then the error names keys and definitions without echoing assignment values, and patches override base entries as specified.
- [x] Given v1, v2, and v3 pi fixtures, when imported, then source is unchanged, destination is absent on malformed input, signature change, or workspace failure cleanup, v3 header fields and valid ids are checked, blank lines are dropped, unchanged lines stay byte-identical, v1 ids/parents/reference fields convert deterministically with collision suffixes, header-id/destination-id checks, and malformed-reference rejection, and v2/v3 ids, parents, raw lines, unknown types, header-id/destination-id collisions, malformed references, and cycles fail or survive through full parse-time graph validation before write.
- [x] Given v2/v3 sessions with dangling references, malformed reference records, bad parents, cycles, or header-id collisions, when parsed by any read or append, then validation fails closed before mutation or projection; v1 parse is structural only; import checks the source signature at all three points and rejects destination/source path overlap, header-id/destination-id entry collisions, or pre-existing destination paths.
- [x] Given a v1 session, when any append, compact, compact-unlocked, compact-auto, compact-auto-unlocked, rollback, fork, new-entry append, RPC compact, or RPC prompt path is attempted, then it fails with the shared migrate-first error while reads and active-path projection still work; import-pi accepts an explicit source path without additional root confinement.
- [x] Given v2/v3 active paths with pre-rollback entries, rollback resets, branches, and children of rollback entries, then the file-order leaf rules are pinned; fork with a rollback prefix lands on the requested entry leaf, copies path lines byte-for-byte, rejects missing entries/unevaluable prefixes/header-id collisions, creates unique marker ids, cleans newly created files on workspace failure, and leaves the source unchanged.
- [x] Given context-edit, branch-summary, and custom-message appends, when validated and projected, then entry shapes, active-path selected-context and precedence rules (including no-compaction behavior, firstKeptEntryId ordering/membership, and projection-time stored-edit precedence), kind/content/replacement validation, compaction boundaries, inactive branches, selected-order last-edit wins, deletion, assistant/tool-result wrapping only at projection, invisibility to context, CLI surfaces including empty-summary/trailing-data errors, capability-record parity, and raw-history immutability hold.
- [x] Given frozen RPC requests and terminal operations, when exercised, then exact command/response/event shapes including parse/unknown commands, prompt disposition, and empty-message acceptance, string-id echo only on responses, entryId only on rollback/context-edit/compact, pre-start v1 and busy-lock prompt rejection before model/started, shared Store validation, single settlement, server session binding, exact persistent Rpc connection signatures/EOF handling, one-shot wrapper cap/callback/check_response, terminal command handling/errors/trailing-data rejection/unique request ids, final-turn delta display without duplication, early error-response termination, waiting for agent_settled, aborted settlement behavior, server EOF/error handling, and RPC-only session access (external replacement file read excepted) hold.
- [x] Given default session derivation and competing processes, when `--id` is omitted the four RPC clients derive the canonical-pwd slug/hash id, explicit `--id` overrides it, and a held run lock is rejected with the new-session guidance before prompt activation while the active run completes and releases the lock.
- [ ] Given external side effects, when temporal composition is required, then explicit compensation or undo semantics are specified.
- [ ] Given untrusted plugins or hot reload, when provenance, isolation, approval, or active-run coordination is missing, then they are not enabled.

### Decided continuity scope

The early-context prompt directory and memory tools are implemented. The
built-in system prompt instructs the model to append to `daily/YYYY-MM-DD.md`
through `memory_write(target="daily")` after meaningful interactions.

### Planned roadmap (not implemented)

These checklists describe proposed future behaviour only. Implemented system
prompts, model/thinking profiles, bounded nested subagents, skills, memory, and
session recall are not repeated here.

#### Clients

- [ ] Native Readline is not built in, and external `rlwrap` remains optional.
- [ ] Add a web client only after an individual requirement is recorded in this
  specification.

#### Configuration lifecycle

- **Decision (2026-12-22):** Do not integrate the pure component,
  service-context, and profile-patch modules into the runtime, and do not add
  configuration reconciliation or hot reload. Process restart is cheap and is
  the reload mechanism; the pure modules remain tested design prototypes.
- [ ] Untrusted plugins or hot reload remain blocked unless provenance,
  isolation, approval, active-run coordination, and failure-recovery
  requirements are defined for a concrete long-lived or plugin requirement.

#### Deferred and optional work

- Automated TTL or expiry-driven pruning and dedicated audit records are not
  part of the design. Forgetting deletes memory entries directly, with recovery
  from filesystem snapshots and Git history; optional frontmatter expiry or
  review dates remain advisory if adopted, and the scratchpad remains flat.
- [ ] Skill resource restoration remains deferred; current skill reads are
  read-only and report missing companion resources.
- [ ] Session tools remain separate; optional consolidation is not implemented.
- [ ] `@file` expansion and prompt templates are skipped.

### Commands

```sh
opam switch create boilerplate 5.3.0
opam install --switch=boilerplate yojson uri zed uucp notty-community cmarkit dune sqlite3
opam exec --switch=boilerplate -- dune build @all
cp _build/default/bin/main.exe ./boilerplate
opam exec --switch=boilerplate -- dune runtest --force
./test/sandbox_test.sh
python3 -m unittest discover -s scripts -p 'test_*.py'
python3 -m py_compile scripts/*.py
shellcheck sandbox.sh sandbox-network.sh test/sandbox_test.sh
git diff --check
```

For NixOS builds with the system OCaml compiler, see the NixOS subsection of
"Build and test" in `README.md`.

The commands above create a `boilerplate` switch; substitute any existing
switch name for `boilerplate` in the `opam exec` commands. The EARS lint is
an optional project-specific check, not part of the public required path:
when an `ears-lint.py` script is available locally, run it as
`python3 -I /path/to/ears-lint.py --strict project/SPEC.md`.

## Boundaries

In scope: config-driven OpenAI-compatible endpoints, read-only skills and pi JSONL inputs, confined memory read/write/edit/forget/delete and scratchpad CRUD, JSONL sessions, local models and configured HTTP endpoint reranking, Unix tools, and per-session sandboxes.

Out of scope: MCP, interactive approval flows, cloud model providers, a complete pi clone, DeepSeek Harness or TypeScript Cordis runtime dependencies without a separate runtime decision, native Readline, image resizing and OCR, a writable skill overlay or skill-write tools, `@file` expansion and prompt templates (skipped), and untrusted plugins or hot reload without the required provenance, isolation, approval, and active-run coordination. Kagi support is available only when `KAGI_API_KEY` is explicitly configured.
