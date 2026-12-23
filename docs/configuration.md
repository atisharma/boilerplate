# Configuration

Configuration is TOML. There is no built-in `/pi` path or LLM provider, model,
registry, or `baseUrl` default. Fixed public web-search provider endpoints for
mwmbl, Mojeek, and Kagi are exceptions. The optional command
provider uses only the executable configured by the operator. SearXNG uses the
endpoint selected by `[search] url`, `BOILERPLATE_SEARCH_URL`, or `SEARXNG_URL`.
Select a configuration file with `--config FILE`,
`BOILERPLATE_CONFIG=FILE`, or the standard user path
`$XDG_CONFIG_HOME/boilerplate/config.toml` (falling back to
`$HOME/.config/boilerplate/config.toml`). An explicitly selected missing file
is an error; an absent default file leaves environment variables in effect.
`--config` and `--session-dir` may each be specified at most once; duplicates
are usage errors. `--network MODE` and repeatable `--secrets-mount DIR` are
also global options and override their corresponding configuration values.
Global options are accepted before the command. Fixed-argument
commands also accept them in trailing option positions. For prompt-bearing
commands, use the global-option-before-command form; words after the payload
begins are not consumed as global options.

`--help` and `-h` are top-level pre-command flags, as in `boilerplate --help`.
They do not provide per-command help; use [CLI and sessions](cli.md) for command documentation.

`boilerplate.example.toml` documents every supported key. Config values are applied
to the process environment only when the corresponding environment variable is
absent or empty, so explicit environment variables keep precedence. Unknown keys,
duplicate keys, invalid TOML, and invalid value types fail closed. See the file for
`[agent]` (`session_dir`, `project_dir`, `project_read_only`, `max_turns`,
`auto_compact`, `auto_compact_percent`, `auto_compact_keep_user_turns`,
`system_prompt_file`, `append_system_prompt_file`, `context_dir`, `docs_dir`), `[models]` (`registry`, `default`,
`profile`, timeout settings), named `[profiles.<name>]` (`provider`, `model`,
`thinking`), `[sandbox]` (`wrapper`, `tool_timeout_seconds`, `network`,
`read_only_mounts`, `read_write_mounts`, `secrets_mounts`, `path_prepend`), `[search]` (`url`,
`cache_dir`, `stats_path`, `command`, `command_timeout_seconds`, `kagi_api_key`,
`mojeek_api_key`), `[rerank]` (`endpoint`, `endpoint_model`, `endpoint_api_key`,
`format`, `timeout_seconds`), `[runtime]` (`curl`, `pager`),
`[inputs]` (`skills`, `memory`), `[subagent]`, `[rpc]`, and
`[terminal]` (`color`, `input_prompt`, `agent_prefix`, `show_thinking`) keys.

`[subagent] max_depth` / `BOILERPLATE_SUBAGENT_MAX_DEPTH` is a positive
integer and defaults to `1`. The root has depth `0`, and the internal
`BOILERPLATE_SUBAGENT_DEPTH` defaults to `0`. An invocation requires current
depth below the maximum. An allowlist may include `subagent` only when
`current_depth + 1 < max_depth`; the default therefore preserves non-nested
children. Each forked child receives the next depth and a comma-separated full
lineage in `BOILERPLATE_SUBAGENT_LINEAGE`. The root has an empty lineage; at
positive depth it contains exactly `depth + 1` ids and ends at the current
parent. Malformed or cyclic lineages are rejected before forking.

The configured subagent timeout is a fresh per-invocation bound at each nesting
level, not a global budget shared with ancestors. The `subagent` tool accepts an
optional positive integer `timeout_seconds` argument. It overrides
`[subagent] timeout_seconds` and `BOILERPLATE_SUBAGENT_TIMEOUT` for that call;
when omitted, the configured or environment value is validated and defaults to
60 seconds. The effective value applies to every batch in the invocation. Nested
calls resolve their own argument or environment/config default, and expiry of a
parent still terminates its descendants. An override is invocation state only;
it is not written to the parent or child environment with `putenv`.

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
secrets mounts and `path_prepend`, search paths, and the search command
executable. Environment overrides of path entries receive the same expansion. Relative paths remain
relative to the process working directory unless a setting states otherwise.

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
if it contains `index.md`. When available, the directory is mounted read-only
at `/opt/boilerplate-docs` inside every sandbox, and the system prompt points
the agent at `.boilerplate-docs/index.md` for on-demand reading. The `read_file`
and `search_files` tools resolve the `.boilerplate-docs/` prefix to the mounted
directory; shell commands use `/opt/boilerplate-docs/`. The pointer is added
even when a replacement system prompt is configured. An explicitly configured
missing, unreadable, or invalid directory (including an unreadable or missing
`index.md`) is an error; if no valid default directory exists, the pointer is
omitted. The docs directory must not be `/`, overlap `/etc`, `/proc`, `/dev`,
the session directory, or `/opt/boilerplate-docs`; configured sandbox mounts
must not overlap the docs directory or `/opt/boilerplate-docs`. When documentation is resolved,
a project or workspace entry named `.boilerplate-docs` collides with the virtual
path and tool execution returns an explicit error; without resolved
documentation the path is not translated and remains an ordinary workspace
path.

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
loopback available; `loopback` additionally permits host loopback through a
`pasta` network namespace plus `nft` output filtering; `lan` permits loopback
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
`/pi/skills` is only a testing example; the code has no `/pi` default.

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
piped to a file or test harness remains plain.

`[terminal] input_prompt` / `BOILERPLATE_INPUT_PROMPT` defaults to `> ` including
the trailing space. `[terminal] agent_prefix` / `BOILERPLATE_AGENT_PREFIX` defaults
to empty, so replies have no `agent> ` prefix. An interactive TTY entry prompt is
green/bold when styling is enabled; a custom assistant prefix is cyan. Tool-result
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
