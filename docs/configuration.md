# Configuration

Configuration is TOML. There is no built-in LLM provider, model, registry, or
`baseUrl` default. Fixed public web-search provider endpoints for mwmbl,
Mojeek, and Kagi are exceptions. The optional command provider uses only the
executable configured by the operator. SearXNG uses the endpoint selected by
`[search] url`, `BOILERPLATE_SEARCH_URL`, or `SEARXNG_URL`. Select a
configuration file with `--config FILE`, `BOILERPLATE_CONFIG=FILE`, or the
standard user path `$XDG_CONFIG_HOME/boilerplate/config.toml` (falling back to
`$HOME/.config/boilerplate/config.toml`). An explicitly selected missing file
is an error; an absent default file leaves environment variables in effect.
`--config` and `--session-dir` may each be specified at most once; duplicates
are usage errors. `--network MODE` and repeatable `--secrets-mount DIR` are
also global options and override their corresponding configuration values.
Global options are accepted before the command. Fixed-argument commands also
accept them in trailing option positions. For prompt-bearing commands, use the
global-option-before-command form; words after the payload begins are not
consumed as global options.

`--help` and `-h` are accepted before or after a command, as in
`boilerplate --help run` and `boilerplate run --help`. They do not provide
per-command help; use [CLI and sessions](cli.md) for command documentation.
`--version` is a pre-command only global option.

`boilerplate.example.toml` documents every supported key. Config values are applied
to the process environment only when the corresponding environment variable is
absent or empty, so non-empty explicit environment variables keep precedence.
An absent or empty environment value does not override a TOML mapping. Unknown keys,
duplicate keys, invalid TOML, and invalid value types fail closed. See the file for
`[agent]` (`session_dir`, `project_dir`, `project_read_only`, `max_turns`,
`output_limit_retries`, `max_identical_tool_failures`, `auto_compact`, `auto_compact_percent`, `auto_compact_keep_user_turns`, `auto_compact_max_tokens`,
`system_prompt_file`, `append_system_prompt_file`, `context_dir`, `docs_dir`), `[models]` (`registry`, `default`,
`profile`, timeout settings), named `[profiles.<name>]` (`provider`, `model`,
`thinking`), named `[validation.<name>]` (`stdin`, `block`,
`timeout_seconds`, `extensions`, `command`), `[sandbox]` (`wrapper`, `env_file`,
`tool_timeout_seconds`, `network`,
`read_only_mounts`, `read_write_mounts`, `secrets_mounts`, `path_prepend`), `[search]` (`url`,
`cache_dir`, `stats_path`, `command`, `command_timeout_seconds`, `kagi_api_key`,
`mojeek_api_key`, `session_index.candidate_limit`,
`session_index.recency_weight_percent`, `session_index.half_life_days`,
`session_index.busy_timeout_seconds`), `[rerank]` (`endpoint`, `endpoint_model`, `endpoint_api_key`,
`format`, `timeout_seconds`), `[runtime]` (`curl`, `pager`),
`[inputs]` (`skills`, `memory`), `[subagent]`, named
`[subagents.<name>]` (`profile`, `thinking`, `tools`, `system_prompt_file`),
`[rpc]`, and `[terminal]` (`color`, `input_prompt`, `agent_prefix`, `title_prefix`,
`show_thinking`) keys.

### Session index search

Within `[search]`, these dotted keys configure the SQLite FTS5 session index.
Each has an environment equivalent; a non-empty environment value takes
precedence over the TOML value.

- `session_index.candidate_limit` /
  `BOILERPLATE_SESSION_INDEX_CANDIDATES` defaults to `50` and accepts 1..1000.
  It sets the maximum number K of FTS5 candidates retained for reranking.
- `session_index.recency_weight_percent` /
  `BOILERPLATE_SESSION_INDEX_RECENCY_WEIGHT_PERCENT` defaults to `10` and
  accepts 0..100, giving a recency weight `w = 0.10` at 10.
- `session_index.half_life_days` /
  `BOILERPLATE_SESSION_INDEX_HALF_LIFE_DAYS` defaults to `30` days and accepts
  1..36500.
- `session_index.busy_timeout_seconds` /
  `BOILERPLATE_SESSION_INDEX_BUSY_TIMEOUT` defaults to `5` seconds and accepts
  1..3600. It bounds the wait for the SQLite write lock during an index refresh.

`[agent] max_turns` / `BOILERPLATE_MAX_TURNS` defaults to `1000` and must be a positive integer.
`[agent] output_limit_retries` / `BOILERPLATE_OUTPUT_LIMIT_RETRIES` defaults to `6` and must be a non-negative integer; it bounds output-limit recovery retries in each tool run. `[agent] max_identical_tool_failures` / `BOILERPLATE_MAX_IDENTICAL_TOOL_FAILURES` defaults to `0` (disabled) and must be a non-negative integer; positive values enable the repeated-identical-failure guard. See [Tools, images, and context](tools.md#model-response-recovery-in-tool-runs) for recovery behavior.
`[agent] auto_compact_max_tokens` / `BOILERPLATE_AUTO_COMPACT_MAX_TOKENS` defaults to `0` and must be a non-negative integer. When positive, the auto-compaction threshold is `min(percent/100 * contextWindow, auto_compact_max_tokens)`; `0` (the default) disables the cap and uses only the percent threshold.

Example local registry profile: set `contextWindow` to `1048576`, `reasoning` to `true`, `thinkingLevelMap` to map `low`/`high`/`max` (with `off` mapping to `low` if a minimum is required), and `compat.supportsReasoningEffort` to `true`. For local vLLM, use `samplingParams` `temperature: 1.0`, `top_p: 1.0`, and `min_p: 0.005`; on a hosted API, omit `temperature`/`top_p` so the API picks its own. Stored thinking is replayed automatically for models with `reasoning: true`; `compat.requiresReasoningContentOnAssistantMessages` only controls whether assistant messages without thinking receive an empty `reasoning_content` field (explicit false disables that empty field).

`[subagent] max_depth` / `BOILERPLATE_SUBAGENT_MAX_DEPTH` is a positive
integer and defaults to `1`. The root has depth `0`, and the internal
`BOILERPLATE_SUBAGENT_DEPTH` defaults to `0`. An invocation requires current
depth below the maximum. An allowlist may include `subagent` only when
`current_depth + 1 < max_depth`; the default therefore preserves non-nested
children. Each forked child receives the next depth and a comma-separated full
lineage in `BOILERPLATE_SUBAGENT_LINEAGE`. The root has an empty lineage; at
positive depth it contains exactly `depth + 1` ids and ends at the current
parent. Malformed or cyclic lineages are rejected before forking.

`BOILERPLATE_SUBAGENT_MAX_TURNS` sets the subagent tool-loop turn limit. When
both it and `BOILERPLATE_MAX_TURNS` are unset, the limit is `250`; otherwise
`BOILERPLATE_SUBAGENT_MAX_TURNS` takes precedence over `BOILERPLATE_MAX_TURNS`.
It must be a positive integer.

The configured subagent timeout is a fresh per-invocation bound at each nesting
level, not a global budget shared with ancestors. The `subagent` tool accepts an
optional positive integer `timeout_seconds` argument. For `run` and `start`
it overrides `[subagent] timeout_seconds` and `BOILERPLATE_SUBAGENT_TIMEOUT`
for that call; when omitted, the configured or environment value is validated
and defaults to 600 seconds. The effective value applies to every batch in
the invocation. For `wait`, `timeout_seconds` instead sets the wait deadline
(now plus that many seconds); when omitted, the child's own deadline applies
and no config or environment lookup happens. Nested calls resolve their own
argument or environment/config default, and expiry of a parent still
terminates its descendants. An override is invocation state only; it is not
written to the parent or child environment with `putenv`.

On timeout or abort, Linux procfs descendant discovery signals the process tree
leaf-first with TERM then KILL, with a `kill -pid` fallback when procfs discovery
is unavailable. Children retain `setsid` isolation. A timeout does not abort
unrelated siblings. Result details record depth, lineage, parent, allowed tools,
maximum depth, and the effective timeout at top level and for each child.
Summaries include current and maximum depth and `timeout=Ns` for an explicit
per-call value. A child that cannot write its result file exits with an error
and writes a `subagent could not write child result` diagnostic to its error
channel when possible; the parent propagates that failure instead of returning
a successful result.

Path-valued configuration entries expand a leading `~` using `HOME` (missing
`HOME` is an error); this applies consistently to prompt files, context and
documentation roots, session/project/model/input paths, sandbox mounts,
env files, secrets mounts and `path_prepend`, search paths, and the search command
executable. Environment overrides of path entries receive the same expansion. Relative paths remain
relative to the process working directory unless a setting states otherwise.

### Named subagent roles

Named `[subagents.<name>]` tables configure reusable roles for the `subagent`
tool's `run` and `start` actions. Role names use the same 1-64 character
lowercase alphanumeric/hyphen rules as model profiles. Every field is optional,
but a role must have at least one field; an empty table is rejected. The fields
are `profile`, `thinking`, `tools`, and `system_prompt_file`. `profile` is a
model-profile name resolved at runtime against `BOILERPLATE_PROFILES`, and
`thinking` uses the standard thinking vocabulary. `tools` is an array of
non-empty strings without NUL bytes and is checked by the existing subagent
capability validation. `system_prompt_file` is a non-empty path; a leading `~/`
expands using `HOME`, and a relative path resolves from the process working
directory.

Roles are normalized into the JSON object in `BOILERPLATE_SUBAGENTS`. Unknown
fields, duplicate assignments, tables, or roles, wrong types, and invalid names
or values fail closed without echoing invalid field values. `[subagents]`,
wrong-shaped tables such as `[subagents.a.b]`, duplicate tables, and empty role
tables are parse errors. An absent or empty environment value is not an
override: the TOML mapping applies when present, and with no TOML mapping no
roles are configured. A non-empty environment value overrides the TOML
mapping. `Config.apply`
validates both the current non-empty environment override and the prospective
TOML assignment before mutating environment mappings, then validates the
effective value again.

For `run` and `start`, the optional `agent` argument selects a role. Explicit
`tools`, `profile`, and `thinking` call fields override role defaults
field by field. An omitted call field uses the role value when the role sets
one. Presence matters for `tools`: an explicit `tools=[]` overrides a role
allowlist and grants no tools, while an omitted field inherits the role
allowlist when present and otherwise defaults to all standard model-facing
tools except `subagent`. Without a role, `profile` and `thinking` retain their
existing defaults, omitted `tools` grants that standard tool set, and explicit
`tools=[]` remains tool-less. Unknown roles, malformed role environment JSON,
unknown role profiles, and invalid prompt files fail before a child is spawned.

The Tools dispatcher resolves the role and loads its optional prompt once,
then passes the effective fields and loaded text to Subagent. Subagent does
not resolve roles or load prompt files again. The prompt uses the same bounded
file rules as other prompt files. The file is opened non-blocking, must be regular, and is
limited to 1 MiB. Missing, empty, whitespace-only, non-regular, and oversized
files are explicit errors; the loader does not modify or clean up the file.
Prompt contents are raw Markdown instructions, not YAML frontmatter.
After the child's normal `Prompt_runtime.load`, the role prompt is appended as
`\n\n## Subagent role: <name>\n\n<role prompt>`, preserving the base harness,
skills, documentation, and environment instructions.

### Pre-write and pre-edit validation

Named `[validation.<name>]` tables configure host-side validators for proposed
`write_file` and `edit_file` content. Rule names use the same 1-64 character
lowercase alphanumeric/hyphen rules as model profiles. Each table requires
`extensions`, a non-empty array of filename suffixes, and `command`, a non-empty
argv array with a non-empty executable. Every extension must start with `.` and
must not contain a slash or NUL. Optional `stdin` defaults to `false`, `block`
defaults to `true`, and `timeout_seconds` defaults to `30` and must be a positive
integer. Unknown fields, duplicate assignments or rules, invalid names, wrong
types, and invalid commands fail closed without echoing command values.

With `stdin=false`, an argument after the executable must contain `{file}`.
Every occurrence in arguments after argv[0] is replaced with the path of a
temporary file containing the proposed content and using the matched rule extension.
With `stdin=true`, that temporary file is connected to the validator's stdin
instead of `/dev/null`. Commands run directly on the host without a shell under
`/usr/bin/timeout --kill-after=5 TIMEOUT`. Stdout and stderr diagnostics are
bounded to approximately 8 KiB each with UTF-8-safe truncation markers. A
leading `~/` in the first command executable expands from `HOME` for both TOML
and `BOILERPLATE_VALIDATION` environment JSON; missing `HOME` is an error.

A matching blocking validator's ordinary nonzero exit rejects the tool call
before the target changes. For every rule, timeout, launch/exec failure, and
configuration error returns an error even when `block=false`. Only an ordinary
nonzero exit from a non-blocking validator returns
`validation warning NAME: DIAGNOSTIC` and permits the write. Rules run in
deterministic name order, and rules whose extensions do not match the target are
skipped. The normalized rule object is exposed as `BOILERPLATE_VALIDATION`. A
non-empty environment value overrides the TOML mapping. The current non-empty
environment override and prospective TOML validation assignment are validated
before `Config.apply` mutates the process environment, and the effective value
is parsed again whenever content is validated. An absent or empty environment
value is not an override: the TOML mapping applies when present, and with no
TOML mapping no rules are configured.

System prompts are assembled after configuration by `Prompt_runtime`. The
`[agent] system_prompt_file` / `BOILERPLATE_SYSTEM_PROMPT_FILE` setting replaces
the built-in base prompt. `[agent] append_system_prompt_file` /
`BOILERPLATE_APPEND_SYSTEM_PROMPT_FILE` appends its file after a blank line.
Both files must be non-empty and are limited to 1 MiB. Unset or empty settings
are ignored; an explicitly configured replacement or append file that is missing,
unreadable, non-regular, empty, or oversized is an error. Prompt-file paths
expand a leading `~` using `HOME`; relative prompt-file paths resolve against
the process working directory, not the directory containing the configuration
file.

`[agent] context_dir` / `BOILERPLATE_CONTEXT_DIR` selects an early-context
directory. It includes all non-hidden regular files, skips directories and
symlinks, and rejects filenames containing a newline or carriage return. It
sorts filenames with `String.compare`, trims content, and skips empty or
whitespace-only files. Numeric prefixes are ordered lexically, so zero-pad them
when numeric order is intended. Entries use `## FILENAME`, a blank line, and
trimmed content, joined by blank lines under `## Early context`. If no entries
remain, the section is omitted. The 1 MiB limit is independent per file; there
is no aggregate limit on the assembled prompt.

`[agent] docs_dir` / `BOILERPLATE_DOCS_DIR` selects the documentation
directory. When unset, the sibling `docs/` directory of the executable is used
if it contains a readable regular `index.md`. The directory is canonicalized
with `realpath`; it must exist, be a readable directory, and contain a regular,
readable `index.md`. An explicitly configured missing, unreadable, non-directory,
or invalid path (including a missing, unreadable, or non-regular `index.md`) is
an error; if no valid default directory exists, the pointer is omitted. The
documentation root may be `/` and may overlap the project, session directory,
system paths, or `/opt/boilerplate-docs`; no documentation or mount
path-relationship refusal applies. When available, the built-in directory is
mounted read-only at `/opt/boilerplate-docs` inside every sandbox, and the system prompt
points the agent at `.boilerplate-docs/index.md` for on-demand reading. The
`read_file` and `search_files` tools resolve the `.boilerplate-docs/` prefix to
the mounted directory; shell commands use `/opt/boilerplate-docs/`. The pointer
is added even when a replacement system prompt is configured. Documentation can
be edited through the writable project path `/workspace` or a writable configured
mount at its host path. The built-in `/opt/boilerplate-docs` bind is a read-only
view; a configured mount at that destination takes precedence as described below.
When documentation is resolved, a project or workspace entry named
`.boilerplate-docs` collides with the virtual path and tool execution returns an
explicit error; without resolved documentation the path is not translated and
remains an ordinary workspace path.

### Sandbox mounts

`[sandbox] read_only_mounts`, `read_write_mounts`, and `secrets_mounts` expose
host files or directories at the same absolute path inside the sandbox. Paths
expand a leading `~/` using `HOME`, must be absolute, and are canonicalized with
`realpath` to existing regular files or directories; `/` is allowed.
`path_prepend` must name configured mounted directories and is prepended to
`PATH` in order.

Built-in system, project/workspace, results, and documentation mounts are
applied first. Configured read-only, secrets, and read-write mounts follow
in canonical destination depth order, ancestors first. An optional environment
file bind is appended after the configured mounts. Among configured
mounts only, deeper paths win; at identical canonical paths, read-only mounts
precede read-write mounts, so the writable mount wins deterministically.
Configured ancestors can shadow deeper built-in destinations: `/` or `/opt`
can hide `/workspace`, `/opt/boilerplate-docs`, `/opt/boilerplate-results`,
or `/tmp`. A `/` mount can leave `/workspace` absent, so `--chdir /workspace`
may fail.

Configured mounts may overlap the project, session directory, documentation,
system paths, or one another. Session-directory exposure and `/` mounts are
trusted operator choices, not automatic refusals. Configuration and sandbox
mounts are trusted operator policy, not a security boundary.

The file tools use the configured mount list as their path boundary. Relative
paths stay relative to the attached project or session workspace. Absolute
paths are canonicalized with `realpath` and accepted only inside a granted
mount: `read_file` and `search_files` accept configured read-only, secrets,
and read-write mounts; `write_file` and `edit_file` accept configured
read-write mounts. Traversal, backslashes, NUL, symlink escapes, and paths
outside the granted mounts are rejected. A read-only project attachment still
rejects relative project edits; absolute paths inside granted read-write mounts
are unaffected.

### Sandbox environment files

`[sandbox] env_file` / `BOILERPLATE_SANDBOX_ENV_FILE` optionally selects a
shell environment file. Missing or empty values disable it. The value must be
a string and name an existing regular file. Leading `~` or `~/` expands using
`HOME`; relative paths remain relative to the process working directory. The
wrapper canonicalizes the path with `realpath` and adds a read-only bind at
`/opt/boilerplate-env` after the configured mounts. This is an internal
execution mount and is not added to the visible mount list.

When enabled, the file is sourced inside the sandbox after `--clearenv`, with
`set -a` so all its variables are exported to the requested sandboxed command.
The requested argv and quoting are preserved. A missing or non-regular file is
rejected, and a non-zero final status from sourcing fails the command; commands
inside the file retain normal shell semantics. The file can override wrapper
defaults such as HOME, PATH, and LANG. Without an environment file, command
execution is unchanged. The file is trusted operator shell input; sourcing it
does not make it a confidentiality boundary.

### Wayland passthrough

When the host environment sets `WAYLAND_DISPLAY`, the default sandbox wrapper
mounts that display's socket into the sandbox and sets `WAYLAND_DISPLAY`,
`XDG_RUNTIME_DIR`, and `XDG_SESSION_TYPE` inside it. The sandbox receives a
private writable `XDG_RUNTIME_DIR` at `/tmp/wayland-runtime` with mode `0700`;
only the display socket is mounted from the host, so other host runtime
sockets are not exposed. An absolute `WAYLAND_DISPLAY` path is mounted under
its basename in that private directory. A relative `WAYLAND_DISPLAY` requires
`XDG_RUNTIME_DIR` on the host, and the wrapper fails with an explicit error if
that socket is missing. The wrapper also sets `GDK_BACKEND=wayland`,
`QT_QPA_PLATFORM=wayland`, `SDL_VIDEODRIVER=wayland`, and
`MOZ_ENABLE_WAYLAND=1` unless the host already set those variables, so toolkit
applications choose the Wayland backend.

When the host also sets a local `DISPLAY` of the form `:<number>`, the wrapper
mounts `/tmp/.X11-unix/X<number>` read-only at the same path and passes
`DISPLAY` into the sandbox, along with `XAUTHORITY` if that file exists. This
supports X11 applications through `xwayland-satellite` without exposing other
sockets in the host runtime directory; a missing X11 socket is an explicit
error. X11 has no per-client isolation, so mounting the X11 socket lets the
agent capture the display and inject input into it. This lets applications
launched by the agent display through remote
Wayland proxies such as Waypipe. For a step-by-step remote setup, see
[Run boilerplate with remote Wayland windows](waypipe-remote.md).

### Sandbox network and secrets mounts

`[sandbox] network` / `BOILERPLATE_SANDBOX_NETWORK` selects the sandbox
network policy. It accepts `off` (the default), `loopback`, `lan`, `public`,
and `all`, plus the aliases implemented by `Network_policy.parse`. Values are
normalized and validated at startup before session creation. The normalized
value is written to `BOILERPLATE_SANDBOX_NETWORK` for runtime child processes,
passed to the sandbox wrapper, and recorded as `network` in newly created,
forked, and imported session headers.
Existing headers without that field remain valid.

Mode semantics: `off` runs an isolated network namespace with only sandbox
loopback available; `loopback` additionally permits loopback addresses
(`127.0.0.0/8` and `lo`) through a `pasta` network namespace plus `nft`
output filtering (the filter alone does not prove reachability of a specific
host-loopback service); `lan` permits loopback
and private IPv4 LAN ranges (10/8, 172.16/12, 192.168/16) while blocking public
IPv4, and allows DNS only to private/loopback resolvers; `public` permits
loopback and public IPv4 while blocking private/LAN, link-local, CGNAT,
multicast, documentation, and other IANA special-purpose ranges matching
`Net.is_public_ipv4`. `public` mode explicitly allows UDP/TCP port 53 to the
host's configured IPv4 nameservers even if a resolver is private. `all` shares
the host network without filtering. `loopback`, `lan`, and `public` require
executable `pasta` and `nft` and fail explicitly when unavailable; they read
nameservers from `/etc/resolv.conf` (or `BOILERPLATE_SANDBOX_RESOLV_CONF` when
set). Filtered modes are IPv4-only. No mode grants SSH keys, forwarded agents,
stored credentials, or administrative access.

`[sandbox] secrets_mounts` / `BOILERPLATE_SANDBOX_SECRETS_MOUNTS` is a string
array of additional read-only mounts and defaults to empty. Paths receive the
same `~` expansion and absolute/canonical path rules as the other mount arrays.
The repeatable global `--secrets-mount DIR` option collects multiple paths and
replaces the configured list when supplied. These mounts are combined with the
read-only mount channel passed to the sandbox wrapper and retain kind `secrets`
in state and prompt output. They never default to a non-empty list.

**Security:** mounting an encrypted store or keyring read-only exposes its
contents and decryption capability to sandboxed shell commands. It is an
opt-in, lower-risk credential capability alternative to broader credential
access, not a confidentiality boundary, and is not enabled by default. When
any secrets mount is active while network policy is not `off`, the prompt
includes a warning that mounted credentials may be readable by shell tools.

### Runtime visibility

`Prompt_runtime.load_detailed` appends a compact `## Environment` section to
CLI, RPC, and subagent prompts. It lists the network mode and description,
credentials granted `false`, sandbox-visible mounts with `RO`/`RW` and
`read-only`/`read-write` access, their kind and source, and reranker status.
The read-only `state` tool and RPC `get_state` expose the same information as
JSON fields. Mount
entries use sandbox-visible paths; invalid mount configuration produces
`valid: false` and an explicit error instead of a state or prompt crash.
`Rerank.status_json` reports `enabled`, optional `endpoint`, `endpointModel`,
`configuredFormat`, `effectiveFormat`, `timeoutSeconds`, `apiKeyConfigured`,
`validity`, and `error` without an HTTP request or API-key disclosure.

The valid skill catalogue is appended as its own stable `## Skills` section
containing only names and descriptions. An absent implicit `./skills` root is
ignored during normal prompt assembly. An explicitly configured unreadable root
is an error; invalid skills are skipped with diagnostics available through
`skill_list`, not included in the prompt.

CLI `run`, `run-tools`, and `run-tools --stream` load this prompt after config.
`Rpc.serve` loads it once at server startup and snapshots it for all prompts in
that server session; `rpc-client`, `terminal`, and `tui` use the spawned server's
snapshot. Prompt loading failures prevent direct CLI model commands and RPC
server startup; `rpc-client`, `terminal`, and `tui` surface the spawned server's startup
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

`[inputs] skills` / `BOILERPLATE_SKILLS` selects the skills directory used for
discovery and validation and defaults to `./skills`. Direct skill directories and
per-skill symlinks into a shared tree are supported. Each candidate skill requires
a validated `SKILL.md`; resource reads stay inside the resolved skill directory.
Root entries without `SKILL.md`, including hidden directories and ordinary
directories such as `bugs`, are ignored silently. Candidate entries with a
`SKILL.md` that cannot be resolved or validated are excluded with diagnostics.
`skill_list` reports an unreadable root as an error.

There is no writable skill overlay and no skill-write tool. A skill directory is a
normal project directory: attach it with `--project` and edit it with the standard
`shell`, `read_file`, `write_file`, `edit_file`, and `search_files` tools. The
`[inputs] skills` setting points at that directory for discovery and validation.
A shared skills tree elsewhere on disk is only a testing example; the code has
no built-in skills-tree default beyond `./skills`.

Markdown reads perform a bounded, conservative companion check (at most 128
references). It checks qualified relative Markdown links, explicit local inline-code
paths, existing `references/` or `scripts/` directories, and strong companion prose.
Absolute paths, URLs, fenced commands, traversal targets, and ordinary prose filename
mentions are ignored. Missing paths are appended as
`Incomplete skill resources: PATH, ...`; restoring the files removes the warning.
The compatibility `Skills.read` API returns content only, while `skill_read` uses
the detailed result and includes the warning.

`[terminal] color` / `BOILERPLATE_COLOR` accepts `auto` (default), `always`,
and `never`, with `true`/`on`/`yes` and `false`/`off`/`no` aliases. `always`
enables ANSI styling and `never` disables it. In `auto`, styling requires a
TTY on stdout, a `TERM` other than `dumb`, and no non-empty `NO_COLOR`; output
piped to a file or test harness remains plain. This setting controls colour
emission only; it does not select a light or dark theme.

Both interactive clients start in the dark theme. `/theme` reports the current
theme, `/theme light` selects light, and `/theme dark` selects dark. The line
terminal prints these reports and updates in plain form. Theme selection is
in-memory only, with no automatic detection, persistence, configuration option,
or environment variable. Light line-terminal output avoids bright/light ANSI
slots, yellow, and dim; state labels use bold instead of dim.

`[terminal] input_prompt` / `BOILERPLATE_INPUT_PROMPT` defaults to `> ` including
the trailing space. `[terminal] agent_prefix` / `BOILERPLATE_AGENT_PREFIX` defaults
to empty, so replies have no `agent> ` prefix. An interactive TTY entry prompt is
green/bold in the dark theme and blue/bold in the light theme when styling is
enabled; a custom assistant prefix is cyan in dark and blue in light.
`[terminal] title_prefix` / `BOILERPLATE_TITLE_PREFIX` defaults to empty; when set,
its trimmed value prefixes the terminal window title set for the active session,
separated by a space and sanitised like the title. Tool-result
labels, statuses, and errors retain their styling. No input prompt is printed for
piped stdin. To restore the previous presentation, use:

```toml
[terminal]
input_prompt = "you> "
agent_prefix = "agent> "
```

A line ending in a backslash continues on the next line with the `... ` prompt.
The backslash is removed and the lines are joined with a literal newline before one
RPC prompt is sent. Blank lines outside a continuation are ignored; a blank line
inside a continuation is retained. EOF with an open continuation reports
`unterminated multi-line input` and sends nothing. `/help` and the interactive
startup hint describe the shortcut. Native Readline is not built in; optional
external `rlwrap` can provide Readline editing and its multi-line/prompt
substitution facilities (`rlwrap --help`).
