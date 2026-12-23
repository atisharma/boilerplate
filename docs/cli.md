# CLI and sessions

## Session layout

```text
SESSION_DIR/
  ID.jsonl             authoritative session entries
  ID.workspace/        isolated workspace for direct no-project callers (CLI session commands default to invocation directory)
  ID.jsonl.lock        mutation lock
```

Sessions use versioned headers and `id`/`parentId` entry links. Session display
names are additive `session_info` entries; when no non-empty name is set, the
first user message is used for `/resume` and state display. Names do not change
the session ID or files. Rollback appends a custom
navigation marker instead of deleting history. Compaction appends a checkpoint and changes
the model-visible context projection without rewriting earlier entries. An attached project
is recorded additively as `projectDir` and `projectReadOnly` in the session header; the
header's `cwd` remains the process working directory. New headers also record the
effective `network` policy string; older headers without it remain valid.

Session-using commands create a missing session directory. `rpc`, `terminal`, and `tui` create an
absent bound session file and workspace on the server; existing corrupt files are not
overwritten and still report parse errors. The line terminal client performs no direct
session-file operations; the RPC server creates the absent session file and workspace.
The TUI additionally uses local session metadata for `/new` and `/resume`.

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
`realpath`. The filesystem root is rejected. CLI project paths are validated
for every command. For session commands, the canonical session directory cannot
equal the attached project. For explicit or configured projects, a project that
is an ancestor of the session directory is rejected, while project descendants,
including the session workspace itself, are allowed. The default invocation-
directory project is the exception: its nested session directory is allowed and
is masked inside the sandbox with an empty tmpfs and rejected by host-side
`edit_file` and `view_image` path checks. Configured project paths are validated
for session commands; non-session commands such as `web-search` and `skills-list`
do not fail solely because a configured project path is missing or invalid.
This exemption covers path validation only. Malformed TOML, wrong value types,
an explicitly empty `project_dir`, and invalid read-only values remain
configuration errors.

Project and network metadata are per invocation. `Store.create`, fork, and import record the
current `Project.of_env` attachment as `projectDir` and `projectReadOnly`, and record the
current effective network mode as `network`; they do not restore either value from a source
header. A later CLI invocation
without an explicit project uses its own invocation directory even when an
older header contains project fields. Direct library or `sandbox.sh` callers
with no attachment still use the isolated `<session_dir>/<id>.workspace`.

When attached, `sandbox.sh` binds the canonical project at `/workspace` instead
of the session workspace. Read-write mode uses a writable bind and
`HOME=/workspace`; read-only mode uses `--ro-bind` and `HOME=/tmp`. Commands
start in `/workspace`, host environment isolation remains in force, network access follows the configured sandbox network policy,
and only the project, resolved documentation, and explicitly configured sandbox
mounts are mounted. A nested session directory in the
default project is masked with an empty tmpfs so session files are not visible
or writable inside the sandbox. New session workspaces are still created, but
project file, shell, search, lint, and `edit_file` operations do not require the
canonical session workspace to exist. The host-side `edit_file` confinement uses
the same canonical root and rejects `project is read-only` before writing.
Subagent children and spawned RPC or terminal servers inherit the project
environment and policy. A resolved documentation directory is also bound
read-only at `/opt/boilerplate-docs`; it does not alter the host workspace. The
agent's `.boilerplate-docs/` reads resolve there, so a project or workspace
entry with that name is rejected explicitly to avoid shadowing.

Attaching system directories, home directories, or other sensitive trees is an
explicit operator choice; only the filesystem root is rejected automatically.
Canonicalization and subsequent bind or edit operations are separate steps, so
path replacement between them remains a TOCTOU residual. Bubblewrap is
filesystem containment, not a hard security boundary.

The `shell`, `read_file`, `write_file`, `edit_file` (post-edit lint), and
`search_files` tools accept an optional positive `timeout_seconds` argument to
override `[sandbox] tool_timeout_seconds` / `BOILERPLATE_TOOL_TIMEOUT` for that
call; the tool schemas state the built-in 30-second default. The `subagent`
tool similarly exposes optional `timeout_seconds` (default 60 seconds).

`sandbox.read_only_mounts` and `sandbox.read_write_mounts` add explicit host
directory/file mounts at the same absolute path inside the sandbox. Leading `~/`
is expanded from `HOME`; paths must be absolute and canonicalise to a regular
file or directory. Mounts must not overlap the attached project, session
directory, system mount points, or one another. `sandbox.path_prepend` lists
mounted directories to prepend to the sandbox `PATH` in order. These mounts are
trusted operator policy and are not exposed as model tool arguments.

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
Secrets mounts use the same path, overlap, project, session, system, and
documentation validation as other mounts.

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
path components such as `./note.txt` and `a/./b`. They remain relative and are
canonicalised within the attached project or workspace. Absolute paths, `..`,
empty components, backslashes, NUL, and symlink escapes are rejected.

## CLI examples

Build the executable with `dune build @all` (see
[Build and test](../README.md#build-and-test)); it is produced at
`_build/default/bin/main.exe`. Create or refresh the testing copy at
`./boilerplate` with `cp _build/default/bin/main.exe ./boilerplate`:

```sh
./boilerplate --session-dir ./sessions new demo
./boilerplate --session-dir ./sessions append demo user 'hello'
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
./boilerplate get-search-results SEARCH_ID
./boilerplate get-search-content RESPONSE_ID [OFFSET] [LIMIT] [FIND_TEXT] [FIND_MODE]
```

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
uses the host, while the existing sandboxed write and optional post-edit lint
paths remain unchanged. Subagent file tools use the same dispatcher and rules.

For `subagent` `run` and `start` calls, the optional `agent` argument selects a
named role from `BOILERPLATE_SUBAGENTS`. Explicit `tools`, `profile`, and
`thinking` fields override role defaults, including an explicit empty tool
allowlist. Role prompts are appended to the normal child system prompt as raw
Markdown. See [Tools](tools.md#subagent-control) and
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
frontmatter-aware catalogue interfaces. `Skills.catalogue_section` supplies the
stable name/description section that `Prompt_runtime` appends to CLI, RPC, and
subagent system prompts.

## Model requests and failures

Failed tool executions are returned to the model as failed tool results so the
agent can retry or recover. Fatal store, model, usage-record, and tool-loop
errors still abort. Model requests use SSE streaming with
`stream_options.include_usage=true`; each tool run with a model call appends an
aggregate durable usage record.
