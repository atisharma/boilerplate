# CLI and sessions

## Version

`boilerplate --version` prints the application version from `VERSION` before
loading any configuration. `--version` is a pre-command global option. `--help`,
`--help=FORMAT`, and `-h` are accepted before or after a command and do not
provide per-command help. Before the payload delimiter, every `--help` or
`--help=FORMAT` token is handled as plain top-level help so Cmdliner cannot
invoke a pager. After the delimiter, option-like tokens are literal payload.
The same version appears as `version` in RPC `get_state` and `/state`.
See [docs/versioning.md](versioning.md) for the version scheme.

## Parser architecture

Cmdliner parses a flat option term. A small pre-normalisation layer preserves
free-form payload boundaries and help handling. Per-command Cmdliner subcommands
are not used; this hybrid is a known limitation of the replacement.

For `run` and `run-tools`, declared value options and flags valid for the
command remain options after the session id. To pass a literal option-like
payload word, including `-h` or `--help`, put `--` before it; otherwise help
is displayed. Command execution rejects a `--` before the command; the
delimiter only delimits payload after the command. Help flags retain their
normal precedence over command validation.

## Option reference

Global options are accepted before the command. Commands without a free-form
payload also accept them after the command. Apart from help handling, option
parsing stops at the command's payload boundary; later option-like words are
payload. Use an explicit `--` for literal help tokens. For `run` and
`run-tools`, declared options may also appear after the session id until the
first payload word.

| Option | Commands or scope | Description |
| --- | --- | --- |
| `--config FILE` | Global | Select a TOML configuration file. |
| `--session-dir DIR` | Global | Select the session directory. |
| `--project DIR` | Global | Attach a read-write project. |
| `--project-read-only DIR` | Global | Attach a read-only project. |
| `--network MODE` | Global | Set the sandbox network policy. |
| `--secrets-mount DIR` | Global, repeatable | Add a read-only secrets mount. |
| `--help`, `-h` | Before or after a command | Show the CLI usage text; this is not per-command help. |
| `--version` | Global, before the command | Print the application version. |
| `--id ID` | `rpc`, `rpc-client`, `terminal`, `tui` | Select the session id. |
| `--provider-model PROVIDER/MODEL` | `rpc`, `rpc-client`, `terminal`, `tui`, `run`, `run-tools` | Select the provider and model. |
| `--models-path FILE` | `rpc`, `rpc-client`, `terminal`, `tui`, `run`, `run-tools` | Select the model registry. |
| `--profile NAME` | `rpc`, `rpc-client`, `terminal`, `tui`, `run`, `run-tools` | Select a named profile. |
| `--thinking LEVEL` | `rpc`, `rpc-client`, `terminal`, `tui`, `run`, `run-tools` | Set `off`, `minimal`, `low`, `medium`, `high`, `xhigh`, or `max`. |
| `--stream` | `run-tools` | Stream tool-run output. |
| `--show-thinking`, `--hide-thinking` | `terminal`, `tui` | Show or hide thinking output. |
| `--resume`, `-r` | `tui` | Open the session resume screen at startup. |
| `--context` | `show` | Show the rendered session context. |
| `--delete` | `context-edit` | Delete the targeted context entry. |

`context-edit` takes either `ID TARGET FILE` or `ID TARGET --delete`. Combining
a replacement file with `--delete` is a usage error.

## Session layout

```text
SESSION_DIR/
  ID.jsonl             authoritative session entries
  ID.workspace/        isolated workspace for direct no-project callers (CLI session commands default to invocation directory)
  ID.jsonl.lock        mutation lock
  .resume-cache.json   regenerable TUI /resume metadata cache
  .session-index/      regenerable SQLite FTS5 session search index
```

Sessions use versioned headers and `id`/`parentId` entry links. Session display
names are additive `session_info` entries; when no non-empty name is set, the
first user message is used for `/resume` and state display. Names do not change
the session ID or files. Rollback appends a custom
navigation marker instead of deleting history.
`/fork [ENTRY_ID [NEW_ID]]` forks the current session at an entry, defaulting
to the active leaf and generating a new session id when omitted.
`import-pi SOURCE_PATH NEW_ID` migrates a pi session JSONL of version 1, 2, or
3 into a new version-3 boilerplate session. The source is opened read-only;
see the [migration contract](../project/SPEC.md#pi-migration-and-branchcontext-edit-contract)
for the full contract.
Compaction appends a checkpoint and changes
the model-visible context projection without rewriting earlier entries. An attached project
is recorded additively as `projectDir` and `projectReadOnly` in the session header; the
header's `cwd` remains the process working directory. New headers also record the
effective `network` policy string; older headers without it remain valid.
Subagent child sessions record an additive `subagent` header field with
`parentId` (the parent session id) and `depth` (an integer of at least 1);
ordinary sessions omit it. Older child sessions without the marker remain
readable and `/resume` classifies them from the legacy foreground
(`<parent>-sub-<n>-<hex>`) and background (`sub-<pid>-<hex>-<n>-<hex>`) id
shapes. Migrated and forked destinations drop the marker because they are
ordinary sessions.

Session-using commands create a missing session directory. `rpc`, `terminal`, and `tui` create an
absent bound session file and workspace on the server; existing corrupt files are not
overwritten and still report parse errors. The line terminal client performs no direct
session-file operations; the RPC server creates the absent session file and workspace.
The TUI additionally uses local session metadata for `/new` and `/resume`.

When `--id` is omitted by `rpc`, `rpc-client`, `terminal`, or `tui`, the
session id is derived from the canonical working directory. Its readable part
is a lowercase ASCII slug of the full path with non-alphanumeric runs collapsed
to single `-` separators, truncated to 80 bytes, followed by an 8-character hex
digest of the canonical path; for example `/path/to/boilerplate` maps to
`path-to-boilerplate-<8-hex-digest>`. Explicit `--id` overrides the derivation,
including `--id default` for older sessions. Deriving an id does not rename or
migrate existing sessions.

The session `<id>.jsonl.lock` file also serves as the cross-process active-run
lock. Run-lock acquisition is non-blocking: when another process holds it, the
new run fails immediately with an error telling the reader to launch a new
session with `/new` or a different `--id`. For RPC clients the prompt is
rejected before activation, and the TUI restores the unsent editor contents.

## Project attachment

Use `--project DIR` for an explicit read-write project or
`--project-read-only DIR` for a read-only project. The options are mutually
exclusive, may appear before the command, and may each be specified at most
once; duplicate same-mode options are rejected. Fixed-argument commands also
accept trailing global options. For prompt-bearing commands, use the
global-option-before-command form; words after the payload begins are not
consumed as global options. They override `[agent] project_dir` and
`project_read_only`, including a configured read-only value. Without a CLI
project option, `BOILERPLATE_PROJECT_DIR` / `[agent] project_dir` applies; if
neither is set, CLI session commands attach the invocation directory (`PWD`) as
the default project; it is read-write unless `project_read_only` / `BOILERPLATE_PROJECT_READ_ONLY` selects read-only.
`BOILERPLATE_PROJECT_DIR` selects the directory. `BOILERPLATE_PROJECT_READ_ONLY`
accepts `true`/`false` or `1`/`0`, case-insensitively and with surrounding
whitespace; unset or empty values default to read-write. The normalized
environment value is `true` or `false`. Invalid read-only values are errors even
without a project directory, including for non-session commands, unless an
explicit CLI project option replaces them.

The project directory must exist, be a directory, and is canonicalized with
`realpath`; `/` is allowed. Project and session directories must exist and be
directories. CLI project paths are validated for every command. For session
commands, the canonical session directory may equal, contain, or sit inside the
attached project, and no project/session relationship is rejected. The
invocation-directory default has no separate marker or path exclusion. Host-side
`edit_file`, `view_image`, and terminal image loaders do not separately exclude
session-directory paths. Configured project paths are validated for session
commands; non-session commands such as `web-search` and `skills-list` do not fail
solely because a configured project path is missing or invalid. This exemption
covers path validation only. Malformed TOML, wrong value types, an explicitly
empty `project_dir`, and invalid read-only values remain configuration errors.

Project and network metadata are per invocation. `Store.create`, fork, and import record the
current `Project.of_env` attachment as `projectDir` and `projectReadOnly`, and record the
current effective network mode as `network`; they do not restore either value from a source
header. A later CLI invocation
without an explicit project uses its own invocation directory even when an
older header contains project fields. Direct library or `sandbox.sh` callers
with no attachment still use the isolated `<session_dir>/<id>.workspace`.
The TUI session-switch flow (`/resume` and `/new`) keeps the current launch
attachment and network. After switching, it reports those effective values and
warns when the target header records different ones.

When attached, `sandbox.sh` binds the canonical project at `/workspace` instead
of the session workspace. Read-write mode uses a writable bind and
`HOME=/workspace`; read-only mode uses `--ro-bind` and `HOME=/tmp`. Commands
start in `/workspace`, host environment isolation remains in force, network access follows the configured sandbox network policy,
and only the project, resolved documentation, and explicitly configured sandbox
mounts are mounted. No session-directory tmpfs is added. New session workspaces
are still created, but project file, shell, search, lint, and `edit_file`
operations do not require the canonical session workspace to
exist. The host-side `edit_file` confinement uses the same canonical root and
rejects `project is read-only` before writing. Subagent children and spawned RPC
or terminal servers inherit the project environment and policy. A resolved
documentation directory also has a built-in read-only bind at
`/opt/boilerplate-docs`; it does not alter the host workspace. The agent's `.boilerplate-docs/` reads resolve
there, so a project or workspace entry with that name is rejected explicitly as
a collision with the virtual documentation path.

Attaching system directories, home directories, sensitive trees, session
directories, explicitly overlapping mounts, or `/` is an operator choice;
structural validation still applies. Canonicalization and subsequent bind or edit
operations are separate steps, so path replacement between them remains a
TOCTOU residual. Bubblewrap is filesystem containment, not a hard security
boundary, and configuration and sandbox mounts are trusted operator policy.

The `shell`, `read_file`, `write_file`, `edit_file` (post-edit lint), and
`search_files` tools accept an optional positive `timeout_seconds` argument to
override `[sandbox] tool_timeout_seconds` / `BOILERPLATE_TOOL_TIMEOUT` for that
call; the tool schemas state the built-in 30-second default. The `subagent`
tool similarly exposes optional `timeout_seconds` (default 600 seconds).

`sandbox.read_only_mounts` and `sandbox.read_write_mounts` add explicit host
directory/file mounts at the same absolute path inside the sandbox. Leading `~/`
is expanded from `HOME`; paths must be absolute and canonicalize with `realpath`
to existing regular files or directories; `/` is allowed. `sandbox.path_prepend`
lists mounted directories to prepend to the sandbox `PATH` in order. Built-in
mounts are applied first. Configured read-only, secrets, and read-write mounts
follow in canonical destination depth order, ancestors first. Among configured
mounts only, deeper paths win; at identical canonical paths, read-only mounts
precede read-write mounts, so the writable mount wins deterministically.
Configured ancestors can shadow deeper built-in destinations: `/` or `/opt`
can hide `/workspace`, `/opt/boilerplate-docs`, `/opt/boilerplate-results`,
or `/tmp`. A `/` mount can leave `/workspace` absent, so `--chdir /workspace`
may fail. Configured mounts may overlap the project, session directory,
documentation, system paths, or one another; session-directory exposure and `/`
mounts are operator responsibility. These mounts are trusted operator policy,
not a security boundary; the file tools accept absolute paths inside granted
mounts. See [Configuration](configuration.md#sandbox-mounts).

`[sandbox] env_file` / `BOILERPLATE_SANDBOX_ENV_FILE` optionally selects a
shell environment file. Missing or empty values disable it; a configured path
must be an existing regular file. Leading `~` or `~/` expands using `HOME`, and
relative paths remain relative to the process working directory. The wrapper
canonicalizes it with `realpath` and adds a read-only bind at
`/opt/boilerplate-env` after configured mounts. The file is sourced inside the
sandbox after `--clearenv`, and all its variables are exported to sandboxed
commands while the requested argv is preserved. It is an internal execution
mount, not a visible mount. Missing or non-regular files are rejected, and a
non-zero final status from sourcing fails the command; commands inside the env
file retain normal shell semantics. The file can override wrapper defaults
such as HOME, PATH, and LANG. Without an environment file, behavior is
unchanged.

## Sandbox network and visibility

`--network MODE` is a global option and accepts the `Network_policy` modes
`off`, `loopback`, `lan`, `public`, and `all`, including the documented aliases.
The default is `off` when the setting is unset or empty. TOML uses
`sandbox.network`; the environment equivalent is
`BOILERPLATE_SANDBOX_NETWORK`. The value is validated and normalized before
session creation, and the normalized value is written for runtime child
processes and new sessions and passed to the sandbox wrapper. CLI values override TOML and inherited environment values. Global
options follow the same placement rules as `--project`.

Modes: `off` gives an isolated namespace with sandbox loopback only;
`loopback` also permits loopback addresses (`127.0.0.0/8` and `lo`) through a
filtered `pasta` namespace (the filter alone does not prove reachability of
a specific host-loopback service);
`lan` allows loopback and RFC1918 IPv4 while blocking public IPv4, allowing DNS
only to private/loopback resolvers; `public` allows loopback and public IPv4
while blocking private/LAN, link-local, CGNAT, multicast, documentation, and
other IANA special-purpose ranges matching `Net.is_public_ipv4`, with an
explicit UDP/TCP port 53 exception to the host's configured IPv4 nameservers;
`all` shares the host network unfiltered. `loopback`, `lan`, and `public`
require `pasta` and `nft` and fail explicitly when unavailable (IPv4-only); no
mode grants credentials, SSH keys, or forwarded agents.

`--secrets-mount DIR` is repeatable and adds an explicit read-only mount at the
same absolute sandbox path. TOML uses `sandbox.secrets_mounts`, an array of
paths, and the environment equivalent is the JSON array
`BOILERPLATE_SANDBOX_SECRETS_MOUNTS`. Supplying CLI secrets mounts replaces the
configured list; with no CLI option and no configuration, the list is empty.
Secrets mounts use the same path and structural validation as other mounts and
participate in the same configured-mount precedence ordering.

Read-only secrets mounts are opt-in. Mounting an encrypted store or keyring
read-only still lets sandboxed shell commands read it and request decryption;
it is not a confidentiality boundary. This is a lower-risk credential
capability alternative to broader credential access, not a default setting.
A warning is included when secrets mounts are active while network policy is
not `off`.

The read-only `state` tool, RPC `get_state`, and the prompt's `## Environment`
section report the effective network mode and description, credentials granted
`false`, sandbox-visible mounts with access and kind, and reranker status.
Mount entries use `/workspace`, `/opt/boilerplate-docs` when present, and the
configured absolute mount paths; host-only project and documentation paths are
not added. Invalid mount configuration is reported as a runtime error rather
than crashing state or prompt generation.

The `read_file`, `write_file`, `edit_file`, and `search_files` tools accept `.`
path components such as `./note.txt` and `a/./b` in relative paths,
canonicalised within the attached project or workspace. They also accept
absolute paths canonicalised inside a granted sandbox mount: `read-write`
mounts for writes and edits, and any configured `read-only`, `secrets`, or
`read-write` mount for reads and searches. Traversal, empty components,
backslashes, NUL, symlink escapes, and paths outside the granted mounts are
rejected. See [Configuration](configuration.md#sandbox-mounts).

## CLI examples

Build the executable with `dune build @all` (see
[Build and test](../README.md#build-and-test)); it is produced at
`_build/default/bin/main.exe`. Create or refresh the testing copy at
`./boilerplate` with `cp _build/default/bin/main.exe ./boilerplate`:

```sh
./boilerplate --session-dir ./sessions new demo
./boilerplate --session-dir ./sessions append demo user 'hello'
./boilerplate --session-dir ./sessions import-pi /path/to/pi-session.jsonl imported-id
./boilerplate --session-dir ./sessions run demo provider/model 'hello'
./boilerplate --session-dir ./sessions run --profile routine demo 'hello'
./boilerplate --session-dir ./sessions run-tools demo provider/model 'use the shell tool'
./boilerplate --session-dir ./sessions compact-auto demo 1
./boilerplate --session-dir ./sessions show demo
./boilerplate --session-dir ./sessions show --context demo
./boilerplate --session-dir ./sessions show demo | less
./boilerplate --session-dir ./sessions shell demo 'printf hello > result.txt'
./boilerplate --session-dir ./sessions --project ./project new project-demo
./boilerplate --session-dir ./sessions --project-read-only ./project shell project-demo 'dune build'
./boilerplate web-search 'OCaml JSONL'
./boilerplate session-index rebuild
./boilerplate get-search-results SEARCH_ID
./boilerplate get-search-content RESPONSE_ID [OFFSET] [LIMIT] [FIND_TEXT] [FIND_MODE]
```

Use `boilerplate session-index rebuild` to delete and rebuild the SQLite FTS5
session index at `SESSION_DIR/.session-index/index.sqlite3` from the current
eligible sources. The command can be scheduled with cron; normal searches
refresh changed sources incrementally.

The `shell` command runs its argument through the same non-interactive bash
invocation as the model shell tool; see
[Tools](tools.md#shell-execution).

`PAGER` supports quoted and escaped words and is executed directly without a
shell; malformed quoting and an empty value are errors. The `list` command
prints only filenames that are valid session ids.

Use `boilerplate.example.toml` as a starting point, or pass `--config` to select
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

`write_file` and `edit_file` also evaluate configured `[validation.<name>]`
rules before changing the target. Blocking failures leave the target absent or
unchanged; ordinary non-blocking failures append warnings to successful output.
Timeout, launch/exec, and configuration errors fail closed even for non-blocking
rules. The
rules and `BOILERPLATE_VALIDATION` JSON override are documented in
[Configuration](configuration.md#pre-write-and-pre-edit-validation). Validation
uses the host, the sandboxed write location remains unchanged, and the
optional post-edit lint uses the bash invocation documented in
[Tools](tools.md#shell-execution). Subagent file tools use the same dispatcher
and rules.

For `subagent` `run` and `start` calls, the optional `agent` argument selects a
named role from `BOILERPLATE_SUBAGENTS`. Explicit `tools`, `profile`, and
`thinking` fields override role defaults, including an explicit empty tool
allowlist. Omitted `tools` inherits the role allowlist when present and
otherwise defaults to all standard tools except `subagent`. Role prompts are
appended to the normal child system prompt as raw Markdown. See
[Tools](tools.md#subagent-control) and
[Configuration](configuration.md#named-subagent-roles) for precedence, prompt
bounds, result metadata, and failure behaviour.

The read-only `skill_list` tool returns the sorted skill catalogue and
invalid-skill diagnostics. `skill_read` accepts required `name` and optional
`path`, defaulting to `SKILL.md`, and reads only confined regular resources.
Its detailed read result appends missing companion warnings without changing the
requested resource content. Skills' `allowed-tools` field accepts either a space-separated scalar string or
a scalar sequence of strings. Skills and their scripts are never executed
automatically. The legacy
`skills-list` and `skill` CLI commands remain human-facing and are not
frontmatter-aware catalogue interfaces. Both follow skill-directory symlinks;
the `SKILL.md` file must resolve within the resolved skill directory.
`Skills.catalogue_section` supplies the
stable name/description section that `Prompt_runtime` appends to CLI, RPC, and
subagent system prompts.

## Model requests and failures

Failed tool executions are returned to the model as failed tool results so the
agent can retry or recover. Fatal store, model, usage-record, and tool-loop
errors still abort. Model requests use SSE streaming with
`stream_options.include_usage=true`; each tool run with a model call appends an
aggregate durable usage record. Every new model call persists per-call cost
entries in `usage.cost`, with JSON `null` entries for unpriced or incomplete
calls. Each model call's usage is recorded only in the session that made it;
no child usage record is copied into the parent. RPC `get_state` follows
subagent child references and reports inclusive `cost` and known `costSubtotal`
in USD, using `null` for an unknown total or subtotal. The `Own` and `Subagents`
fields expose the own and descendant components for `/state`.
`subagentUsageUnknown:true` marks a missing or unreadable child; numeric token
and call sums are partial in that case. Terminal `/state` displays cost values
as USD amounts or `unknown`; old usage records without cost remain readable and
make the cumulative total unknown. RPC `get_cost` and the terminal and TUI
`/cost` commands provide a focused own, inclusive, and per-model usage and cost
response without changing `/state`.
RPC `get_subagents` and the terminal and TUI `/subagents` commands provide
on-demand snapshots of running children, including their current phase and last
tool or partial text.

RPC `get_state` also includes `todoCount` and `todoItems`, reconstructed from
the session's active path with cancelled items omitted. `todoCount` includes
only pending and in-progress items. The terminal and TUI `/todo` commands use
that response to list item ids, statuses, and text.
