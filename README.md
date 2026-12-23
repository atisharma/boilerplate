# ocaml-agent

A small OCaml agent CLI with file-backed JSONL sessions, Unix tools, and local models.

For the system specification, see [SPEC.md](SPEC.md).

The authoritative session is one JSONL file per session. Markdown is generated only as a
view. Skill discovery and existing pi JSONL sessions are read-only inputs. A skill
project attached with `--project` uses the normal project write tools. Memory is
writable only through the confined memory and scratchpad tools.

## Build and test

```sh
opam exec --switch=default -- dune build @all
cp _build/default/bin/main.exe ./ocaml-agent
opam exec --switch=default -- dune runtest --force
./test/sandbox_test.sh
python3 -m unittest discover -s scripts -p 'test_*.py'
python3 -m py_compile scripts/*.py
shellcheck sandbox.sh test/sandbox_test.sh
export EARS_LINT=/pi/nereus/skills/spec-authoring/scripts/ears-lint.py
python3 -I "$EARS_LINT" --strict SPEC.md
git diff --check
```

`EARS_LINT` is not set by the project. The export uses this workspace's
spec-authoring script path; adjust it if the skill is installed elsewhere.

Skill tests use checked-in frontmatter fixtures by default. To also validate a
local skill corpus, set `OCAML_AGENT_SKILLS_CORPUS` to its root when running
`test_skills`; no external corpus is required by the default test suite.

The JSON dependency is `yojson` 3.0.0 (BSD-3-Clause), and URL parsing uses
`uri` 4.4.0 (ISC), installed in the default opam switch. The full-screen TUI
uses notty 0.2.3 and zed 3.2.3 from the same switch.

## Session layout

```text
SESSION_DIR/
  ID.jsonl             authoritative session entries
  ID.workspace/        isolated workspace for direct no-project callers (CLI session commands default to invocation directory)
  ID.jsonl.lock        mutation lock
```

Sessions use versioned headers and `id`/`parentId` entry links. Rollback appends a custom
navigation marker instead of deleting history. Compaction appends a checkpoint and changes
the model-visible context projection without rewriting earlier entries. An attached project
is recorded additively as `projectDir` and `projectReadOnly` in the session header; the
header's `cwd` remains the process working directory.

Session-using commands create a missing session directory. `rpc`, `terminal`, and `tui` create an
absent bound session file and workspace on the server; existing corrupt files are not
overwritten and still report parse errors. The line terminal client performs no direct
session-file operations; the RPC server creates the absent session file and workspace.
The TUI additionally uses local session metadata for `/new` and `/resume`.

## Configuration

Configuration is TOML. There is no built-in `/pi` path or LLM provider, model,
registry, or `baseUrl` default. Fixed public web-search provider endpoints for
mwmbl, Mojeek, and Kagi are exceptions. The optional command
provider uses only the executable configured by the operator. SearXNG uses the
endpoint selected by `[search] url`, `OCAML_AGENT_SEARCH_URL`, or `SEARXNG_URL`.
Select a configuration file with `--config FILE`,
`OCAML_AGENT_CONFIG=FILE`, or the standard user path
`$XDG_CONFIG_HOME/ocaml-agent/config.toml` (falling back to
`$HOME/.config/ocaml-agent/config.toml`). An explicitly selected missing file
is an error; an absent default file leaves environment variables in effect.
`--config` and `--session-dir` may each be specified at most once; duplicates
are usage errors. Global options are accepted before the command. Fixed-argument
commands also accept them in trailing option positions. For prompt-bearing
commands, use the global-option-before-command form; words after the payload
begins are not consumed as global options.

`--help` and `-h` are top-level pre-command flags, as in `ocaml-agent --help`.
They do not provide per-command help; use this README for command documentation.

`ocaml-agent.example.toml` documents every supported key. Config values are applied
to the process environment only when the corresponding environment variable is
absent or empty, so explicit environment variables keep precedence. Unknown keys,
duplicate keys, invalid TOML, and invalid value types fail closed. See the file for
`[agent]` (`session_dir`, `project_dir`, `project_read_only`, `max_turns`,
`auto_compact`, `auto_compact_percent`, `auto_compact_keep_user_turns`,
`system_prompt_file`, `append_system_prompt_file`, `context_dir`), `[models]` (`registry`, `default`,
`profile`, timeout settings), named `[profiles.<name>]` (`provider`, `model`,
`thinking`), `[sandbox]` (`wrapper`, `tool_timeout_seconds`,
`read_only_mounts`, `read_write_mounts`, `path_prepend`), `[search]` (`url`,
`cache_dir`, `stats_path`, `command`, `command_timeout_seconds`, `kagi_api_key`,
`mojeek_api_key`), `[rerank]` (`endpoint`, `endpoint_model`, `endpoint_api_key`,
`format`, `timeout_seconds`), `[runtime]` (`curl`, `pager`),
`[inputs]` (`skills`, `memory`), `[subagent]`, `[rpc]`, and
`[terminal]` (`color`, `input_prompt`, `agent_prefix`, `show_thinking`) keys.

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
level, not a global budget shared with ancestors. The `subagent` tool accepts an
optional positive integer `timeout_seconds` argument. It overrides
`[subagent] timeout_seconds` and `OCAML_AGENT_SUBAGENT_TIMEOUT` for that call;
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

`[inputs] skills` / `OCAML_AGENT_SKILLS` selects the skills directory used for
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

`[terminal] color` / `OCAML_AGENT_COLOR` accepts `auto` (default), `always`,
and `never`, with `true`/`on`/`yes` and `false`/`off`/`no` aliases. `always`
enables ANSI styling and `never` disables it. In `auto`, styling requires a
TTY on stdout, a `TERM` other than `dumb`, and no non-empty `NO_COLOR`; output
piped to a file or test harness remains plain.

`[terminal] input_prompt` / `OCAML_AGENT_INPUT_PROMPT` defaults to `> ` including
the trailing space. `[terminal] agent_prefix` / `OCAML_AGENT_AGENT_PREFIX` defaults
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

### Generation cancellation

Ctrl-C cancels the current generation in the persistent terminal and RPC server
and returns to the prompt. The server terminates the active model, sandbox tool,
or subagent child process tree, emits exactly one `agent_settled` event with
`aborted:true` and error `generation cancelled`, releases the session run lock,
and continues serving later requests. SIGINT while the server is idle does not
stop it. At an idle terminal prompt, Ctrl-C is intentionally swallowed so it
cannot terminate the client; use `/quit` or EOF to exit. The terminal ignores
SIGINT so the server in the same foreground process group can perform the
cancellation; `/help` lists this behaviour.

Cancellation preserves the append-only JSONL history. Already appended partial
entries and any usage entry required by the existing error path remain readable,
but a killed tool execution does not gain a tool result and no final reply is
presented as complete. The next prompt starts with a fresh cancellation flag.
One-shot `rpc-client` and direct CLI model commands retain their existing
default signal behaviour.

`[terminal] show_thinking` / `OCAML_AGENT_SHOW_THINKING` is a Boolean and defaults
to `false`. The terminal command also accepts `--show-thinking` and
`--hide-thinking`; `/thinking on` and `/thinking off` toggle the current client,
and `/help` lists the toggle. When enabled, streamed reasoning is printed with a
distinct `thinking> ` prefix, dim/magenta when colour is enabled. Terminal display
does not control RPC delivery. The `tui` command accepts the same
`--show-thinking`/`--hide-thinking` overrides and uses this setting for its
initial reasoning display.

## Full-screen TUI

Run `ocaml-agent tui` with the same global configuration, `--session-dir`,
`--project`/`--project-read-only`, `--id`, `--provider-model`, `--models-path`,
`--profile`, and `--thinking` options as the other RPC clients. It requires a
TTY on stdin and stdout and an ANSI `TERM`; a non-TTY invocation exits with a
clear error. The separate `terminal` command remains the simple line REPL and
does not gain Markdown rendering or full-screen behavior.

The TUI uses notty for full-screen display and zed for the undoable multiline
editor. Its transcript includes user and assistant messages, tool-result
summaries, optional thinking, errors, and notices. Historical tool results
replayed from the session appear as one-line `<tool name>: <first line>`
summaries truncated to 120 bytes, not full JSON payloads. User, assistant, tool-result,
and notice entries rely on tone colours and blank separators rather than header
rows; thinking and error entries keep explicit labels. Headings retain their
level markers, quotes and lists retain their markers, and fenced code is
indented and styled. Tool-result output is rendered as an indented code block
without Markdown interpretation. The editor has no prompt prefix and is
separated from the transcript by a U+2500 box-drawing divider, while the footer
has the same divider on taller terminals and a compact status on narrow ones;
footer token counts use compact `K` notation from 1000 upward.
An empty transcript explains how to send a prompt. Active generation uses an
ASCII spinner and steering hint, and a scrolled transcript reserves a row for a
`^ more above` indicator. Explicit labels, markers, dividers, and status cues
remain available without colour, and resize redraws the layout within the
available rows.

Markdown headings, emphasis, strong text, inline code, fenced code, lists,
blockquotes, and readable links are rendered with restrained styling.
Intraword underscores remain literal, so identifiers such as `memory_delete` are
not parsed as emphasis; underscore emphasis and strong delimiters apply only at
word boundaries. Control characters and malformed UTF-8 are escaped or clipped
rather than emitted to the terminal.

The full-screen transcript also renders inline math `$...$` and `\(...\)` and
display math `$$...$$` and `\[...\]`. The offline fallback covers common Greek
letters, operators, relations, arrows, sets, logic, fractions, roots, Unicode
superscripts and subscripts where safe, accents, delimiters, spacing commands,
and simple matrix/array rows. Display math is indented and its delimiters are
removed. Unknown commands remain visible, and malformed or mismatched input is
returned as source text. Fenced code, inline code, and escaped `\$` are not
interpreted as math. Single-dollar math requires a non-empty single-line body
with non-whitespace boundaries and at least one letter, command, or operator;
purely numeric dollar pairs such as `$5$` remain source text to avoid treating
currency prose as equations. Unicode output depends on the terminal font;
unsupported scripts use readable `^{...}` or `_{...}` notation. Nested group
parsing is capped at 64 levels and deeper input remains source text. Direct
callers of the pure LaTeX API must sanitise terminal controls and malformed
UTF-8 before use; the TUI sanitises before rendering. The line `terminal`
command remains source text and does not render Markdown or math.

The TUI follows the existing `[terminal] color` / `OCAML_AGENT_COLOR` policy.
In `auto`, a non-empty `NO_COLOR` suppresses colour and text-style attributes;
`never` suppresses them as well, while `always` retains the existing explicit
override. Invalid values are rejected by the `tui` command with the same error
as `terminal`. Direct embedders of `Tui.create_runtime` must validate the
variable themselves; that low-level constructor defaults invalid values to
`auto`. Layout, labels, markers, and other non-colour cues remain in plain mode.

Keybindings:

- Enter submits a prompt while idle and sends `steer` while generation is active.
- Ctrl-F sends `follow_up` while generation is active and is ignored while idle.
- Alt-Enter inserts a newline.
- Up/Down moves within the editor. Ctrl-Up/Ctrl-Down and PageUp/PageDown scroll
  the transcript.
- Ctrl-C or Esc cancels an active generation; while idle it clears the editor.
  Cancellation sends `clear_queue` before signalling the RPC server with SIGINT.
- Ctrl-D quits. Ctrl-T toggles thinking, F1 shows help, Ctrl-L redraws, and
  Ctrl-Z undoes an editor action. Typing and slash commands request a redraw.
- Home/End and Ctrl-A/Ctrl-E move within a line; Ctrl-B moves left.
  Ctrl-Home/Ctrl-End move to the buffer boundaries. Ctrl-K/Ctrl-U kill to the
  line end/beginning, and Ctrl-W deletes the previous word.
- Bracketed paste is enabled; Enter inserts a newline while a paste is active.

Rejected prompt, steer, and follow-up requests restore their submitted text and
staged images unless they were accepted or cancelled. Requests are correlated by
id, including multiple pending requests. RPC output and stderr are drained through
available bursts, and stderr EOF stops further stderr polling while stdout remains
monitored.

Slash commands are `/state`, `/messages`, `/compact [N]`, `/thinking on|off`,
`/image`, `/image clear`, `/image PATH...`, `/new`, `/resume`, `/help`, and
`/quit`. `/state` displays the full readable `get_state` fields using the same
labels and value formatting as the terminal client. `/new` creates a fresh session and reconnects a new RPC server child.
`/resume` opens a keyboard selector of existing session ids and readable
metadata: Up/Down chooses, PageUp/PageDown scrolls, Enter reconnects, and Esc
cancels. Switching during an active generation cancels and settles the old
generation before closing its connection; the target connection is opened first
so an open failure leaves the current session connected.

The TUI staging buffer accepts regular PNG, JPEG, GIF, or WebP files of at most
5 MiB, with eight pending files and 16 MiB total. `/image` lists staged files and
`/image clear` clears them. The next prompt, steer, or follow-up request carries
an additive `images` array whose entries have `type:"image"`, base64 `data`, and
`mimeType`. The RPC server applies the stricter vision contract: 4 MiB raw bytes
per image, four images per message, eight per outgoing request, and selected-model
image capability. Invalid or incompatible requests are rejected and the TUI
restores the submitted text and images. With an attached project, relative TUI
paths resolve beneath that project and root escapes are rejected. The line
terminal remains simple.

## Thinking observation and replay

Detailed OpenAI-compatible responses expose reasoning separately as
`Model.response.thinking`. Streaming `delta.reasoning_content` and
`delta.reasoning` chunks, non-streaming `message.reasoning_content` and
`message.reasoning` fields, and textual `thinking`/`reasoning` content blocks are
collected without changing ordinary answer `content`. The first non-empty
`reasoning_content` field wins, then `reasoning`, then content blocks in order.
Empty and malformed reasoning values are ignored, and an empty result is `None`.
Thinking callbacks are available through the detailed capability and the
thinking-aware agent-loop/runner variants; the legacy string `run_chat`/
`Model.complete` path does not observe or persist thinking.

Assistant entries produced by detailed chat and tool loops durably store textual
reasoning as `message.reasoning_content`, including tool-call turns. This storage
is unconditional and does not depend on terminal display or replay. RPC emits
`{"type":"thinking_update","text":"..."}` for each non-empty thinking delta;
`message_update` and `message_end` remain answer-only. `get_messages` additively
includes assistant `reasoning_content` when present. Context edits remove stale
`reasoning_content` and `reasoning` fields from the projected message, so edited
answers are not paired with old reasoning; raw history remains append-only and
compaction uses answer-only content.

Stored reasoning is replayed as OpenAI `reasoning_content` only when the selected
model registry has
`compat.requiresReasoningContentOnAssistantMessages = true`. The flag applies to
plain assistant messages and tool-call continuation turns. When it is false or
absent, reasoning is not sent back, although it remains durable.
`chatTemplateKwargs.preserve_thinking` does not independently enable replay.
Redacted/opaque `redacted_thinking` blocks are excluded from answer text, string
reasoning, callbacks, and replay rather than flattened into plain
`reasoning_content`; imported raw JSON remains unchanged, but newly generated
durable entries do not preserve an opaque payload. This is a deliberate
limitation for providers that require structured signed reasoning.

Reasoning can contain sensitive data. It is stored locally and exposed through
RPC/terminal observation, but is sent to a model only under the registry rule
above. Terminal display defaults to off, while RPC clients receive thinking
events regardless of that display setting.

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
`models.example.json` shows the registry shape, including `reasoning`, `input`, a complete
`thinkingLevelMap`, and `compat.supportsReasoningEffort`; those fields are
supported registry metadata, not additional TOML profile keys. The `off` mapping
may name a provider-minimum level, as in the example, or be null to omit
reasoning; non-`off` levels still require a string mapping. The optional
`input` array accepts `text` and `image`; missing input means text-only, and a
model without `image` rejects image requests before network execution.

Thinking accepts `off`, `minimal`, `low`, `medium`, `high`, `xhigh`, and `max`.
Non-reasoning models accept only `off`. A registry `thinkingLevelMap` must map
requested non-`off` levels to strings; missing or null mappings are errors. With
`compat.supportsReasoningEffort`, requests send `reasoning_effort`; chat-template
compat sends `chat_template_kwargs` with the declared thinking variables. Other
unsupported formats are rejected rather than silently downgraded. Usage records
and `/state` include effective provider, model, profile, and thinking metadata,
including `lastModel` for the latest durable usage entry. `/state` also reports
`systemPromptSource` and `systemPromptDetails`: `embedded` identifies the built-in
prompt, while replacement, append, context-file, and skill-root labels identify
their paths. Prompt contents are never included in these fields. The legacy
`Model.load_capability` API remains a direct provider/model loader and does not
consult profiles; profile-aware callers use `Model.load_selected_capability`.
Base URLs must resolve only to loopback or private networks. Leading `!command` credentials run at request time
with shell metacharacters rejected. The registry and its credential commands are
trusted configuration. Web search uses `[search] url` (or
`OCAML_AGENT_SEARCH_URL` / `SEARXNG_URL`) and sends only the query to that endpoint.

## Multimodal images

A registry model entry MAY declare `input = ["text", "image"]`. Missing `input`
means text-only. Wrong container types, non-string entries, and unknown
capabilities are registry errors. `Model.config.supports_images` exposes the
parsed capability.

User content remains a string for old entries or becomes an array of text and
image blocks. RPC `prompt` accepts optional `images` entries with exactly
`type: "image"`, `data` (canonical base64), and `mimeType`. Supported MIME types
are `image/png`, `image/jpeg`, `image/webp`, and `image/gif`, identified by magic
bytes. Each image is limited to 4,194,304 raw bytes and 5,592,408 base64 bytes;
a message may contain four images and an outgoing request eight. Invalid base64,
MIME mismatches, excessive counts, and unsupported models are rejected before
acceptance or network execution. There is no resizing, full decoder validation,
or OCR.

Durable JSONL entries store the base64 payload, so image-bearing session files
are larger. Session views, RPC `get_messages`, recall, terminal message display,
and compaction summaries use placeholders such as `[image: image/png, N bytes]`
instead of raw data. Compaction estimates also exclude base64. Model requests
convert user image blocks to OpenAI `image_url` data URIs alongside text.
Image blocks are valid only in user content; non-user, nested, and malformed
image objects are rejected by projections and request validation. Regular
message content and `context_edit` message replacements require string or array
content; other top-level JSON types are rejected consistently. Custom messages
retain arbitrary non-image JSON, but image-bearing arrays and image objects are
rejected, including through custom context edits. Hidden `custom_message`
entries with `display:false` are omitted from Markdown projections without
extra blank separators. Intercepted `compact_context` and `view_image` calls
obey the capability's tool allowlist.
Image capability and count checks run before automatic compaction and again
after it, preventing a rejected request from creating a compaction checkpoint.

In the line terminal, `/image PATH...` stages files, `/image` lists pending
attachments, and `/image clear` clears them. Relative paths use the attached
project directory, or the terminal working directory without a project;
absolute paths must remain inside that root. Files must be regular, confined,
and within the bounds above. Pending images are included in the next prompt and
cleared only after successful settlement; rejection keeps them pending.

The model-facing `view_image` tool accepts required relative `path` and reads
only the attached project or session workspace. The agent loop persists the tool
result followed by a durable user image message, so the next request contains
text and an `image_url` part. Failures return a failed tool result. Its success
summary is `view_image path="pixel.png" (ok)` for that path.

## Agent steering and follow-up

The persistent RPC server runs a prompt on a worker thread and continues to read
requests while that prompt is active. It accepts `steer`, `follow_up`,
`clear_queue`, `prompt` with `streamingBehavior`, `get_state`, `get_messages`,
and SIGINT cancellation. It rejects `rollback`, `context_edit`, and `compact`
while the run is active. RPC output lines are serialized, and server EOF waits
for the prompt worker to finish before exiting. The worker emits `started` and
later prompt events asynchronously, so they may appear after responses to other
in-flight requests. `started` is not an ordering barrier; clients correlate
responses by request id and use `agent_settled` for prompt completion.

Steering and follow-up requests use the existing response envelope:

```json
{"id":"s1","type":"steer","message":"check the image","images":[{"type":"image","mimeType":"image/png","data":"iVBORw0KGgo="}]}
{"id":"s1","type":"response","command":"steer","success":true,"data":{"disposition":"queued"}}
{"id":"f1","type":"follow_up","message":"continue with that constraint"}
{"id":"f1","type":"response","command":"follow_up","success":true,"data":{"disposition":"queued"}}
```

Both commands require an active prompt and a string `message`. Optional
`images` use the same validation as `prompt`: canonical base64, supported MIME
types and magic bytes, per-message and per-request bounds, and selected-model
image capability are checked before the queued response is accepted. Invalid
messages, images, and text-only model requests return explicit errors. Each
queue is FIFO and holds at most 32 messages; a full queue rejects additional
input with an overflow error. A transport failure while writing a command
response is terminal for that command; the dispatcher does not emit a second
response for the same request id.

`clear_queue` returns the pending text in request order and clears both queues.
Queued images are discarded and are not included in the response:

```json
{"id":"c1","type":"clear_queue"}
{"id":"c1","type":"response","command":"clear_queue","success":true,"data":{"steering":["check the image"],"followUp":["continue with that constraint"]}}
```

`get_state` adds the nested pending counts:

```json
{"pendingQueue":{"steer":1,"followUp":1}}
```

A `prompt` request may also carry `streamingBehavior:"steer"` or
`streamingBehavior:"followUp"`. While a prompt is active, omitting this field is
an error; a valid field enqueues the message and returns the prompt response
command with `data:{"disposition":"queued"}`. While idle, a valid field starts
a normal prompt with the existing `data:{"disposition":"started"}` response.
Other values are rejected explicitly.

After tool results are durable, and after an assistant response without tool
calls is durable, pending steering messages are appended as durable user
messages in order before the next model call. Follow-ups are drained only after
a no-tool response and only when steering is empty. Delivered images remain in
the session JSONL and model context; queued images are memory-only until then.
The final empty drain closes queue acceptance before settlement. On the last
allowed model turn, the agent loop checks for queued work without delivering
it. If work remains, it returns the explicit `tool loop exceeded N model turns`
error before persisting that reply or delivering queued messages, matching the
tool-call branch. If no work remains, it closes acceptance and preserves the
successful final reply. RPC unwind clears pending queues; earlier durable turns
and usage records remain intact. Max-turn limits, usage records, compaction,
thinking, cancellation, and single settlement retain their existing behaviour.

The line terminal intentionally has no active-run steering UI. Persistent RPC
clients and a TUI can use the additive commands above without changing the line
terminal's simple prompt flow.

## Automatic context compaction

A model registry entry may declare `contextWindow` as a positive integer. It is
the model's context limit used by automatic compaction; a missing or null value
disables automatic compaction. A wrong JSON type, zero, or a negative value is
a fail-closed registry error. `maxTokens` does not participate in compaction
decisions.

`[agent] auto_compact` / `OCAML_AGENT_AUTO_COMPACT` defaults to `true`.
`[agent] auto_compact_percent` / `OCAML_AGENT_AUTO_COMPACT_PERCENT` defaults to
`85` and accepts integers from 1 through 99.
`[agent] auto_compact_keep_user_turns` /
`OCAML_AGENT_AUTO_COMPACT_KEEP_USER_TURNS` defaults to `1` and accepts a
non-negative integer; zero permits compacting all retained user turns. Invalid
values are errors.

When automatic compaction is enabled and `contextWindow` is known, the agent
estimates usage before every chat or tool model call, including tool
continuation turns. The estimate includes the ephemeral system prompt, answer
content JSON, tool-call blocks, optional details, and tool-call/result ids and
names. Assistant reasoning is excluded from both the estimate and compaction
summaries; context edits also remove stale reasoning from the projected
message. Within a run, the newest provider `prompt_tokens` value is used when
present. Across runs, only the newest usage record representing one model call
(or no `modelCalls` field) can supply that fallback. The largest of the estimate
and available provider count is compared with the configured percentage.

A threshold crossing appends the existing durable compaction checkpoint through
the unlocked store operation while the run lock is held, re-reads the session,
and uses the compacted projection for the next model turn. Raw history remains
unchanged. No compactable context is a no-op. Each agent run permits at most one
successful automatic compaction; failed or no-op attempts do not consume that
limit. A successful manual `compact_context` compaction also consumes this
per-run allowance, so no later automatic compaction occurs in that run.

The model-facing `compact_context` tool accepts optional non-negative integer
`keep_user_turns`, defaulting to `1`. The agent loop intercepts it in tool-call
order after the current prompt and assistant tool-call entries are durable. A
successful compaction emits `context_compacted` after the compact tool result is
durable and returns the entry id and before/after message counts. Invalid
arguments or `nothing to compact` produce a failed tool result and the loop
continues; other store or projection failures are fatal.

RPC emits `context_compacted` with `entryId`, `keepUserTurns`, `beforeMessages`,
and `afterMessages`. RPC also accepts `compact` with optional `keepUserTurns`;
omission defaults to `1`, and negative or non-integer values are rejected.
Terminal `/compact [N]` uses the same operation and prints the returned entry
id. These are additive to the existing CLI `compact` and `compact-auto`
commands.

## Project attachment

Use `--project DIR` for an explicit read-write project or
`--project-read-only DIR` for a read-only project. The options are mutually
exclusive, may appear before the command, and may each be specified at most
once; duplicate same-mode options are rejected. Fixed-argument commands also
accept trailing global options. For prompt-bearing commands, use the
global-option-before-command form; words after the payload begins are not
consumed as global options. They override `[agent] project_dir` and
`project_read_only`, including a configured read-only value. Without a CLI
project option, `OCAML_AGENT_PROJECT_DIR` / `[agent] project_dir` applies; if
neither is set, CLI session commands attach the invocation directory (`PWD`) as
the default project; it is read-write unless `project_read_only` / `OCAML_AGENT_PROJECT_READ_ONLY` selects read-only.
`OCAML_AGENT_PROJECT_DIR` selects the directory. `OCAML_AGENT_PROJECT_READ_ONLY`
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

Project metadata is per invocation. `Store.create`, fork, and import record the
current `Project.of_env` attachment as `projectDir` and `projectReadOnly`; they
do not restore an attachment from a source header. A later CLI invocation
without an explicit project uses its own invocation directory even when an
older header contains project fields. Direct library or `sandbox.sh` callers
with no attachment still use the isolated `<session_dir>/<id>.workspace`.

When attached, `sandbox.sh` binds the canonical project at `/workspace` instead
of the session workspace. Read-write mode uses a writable bind and
`HOME=/workspace`; read-only mode uses `--ro-bind` and `HOME=/tmp`. Commands
start in `/workspace`, network and host environment isolation remain in force,
and no additional host data tree is mounted. A nested session directory in the
default project is masked with an empty tmpfs so session files are not visible
or writable inside the sandbox. New session workspaces are still created, but
project file, shell, search, lint, and `edit_file` operations do not require the
canonical session workspace to exist. The host-side `edit_file` confinement uses
the same canonical root and rejects `project is read-only` before writing.
Subagent children and spawned RPC or terminal servers inherit the project
environment and policy.

Attaching system directories, home directories, or other sensitive trees is an
explicit operator choice; only the filesystem root is rejected automatically.
Canonicalization and subsequent bind or edit operations are separate steps, so
path replacement between them remains a TOCTOU residual. Bubblewrap is
filesystem containment, not a hard security boundary.

The `shell`, `read_file`, `write_file`, `edit_file` (post-edit lint), and
`search_files` tools accept an optional positive `timeout_seconds` argument to
override `[sandbox] tool_timeout_seconds` / `OCAML_AGENT_TOOL_TIMEOUT` for that
call; the tool schemas state the built-in 30-second default. The `subagent`
tool similarly exposes optional `timeout_seconds` (default 60 seconds).

`sandbox.read_only_mounts` and `sandbox.read_write_mounts` add explicit host
directory/file mounts at the same absolute path inside the sandbox. Leading `~/`
is expanded from `HOME`; paths must be absolute and canonicalise to a regular
file or directory. Mounts must not overlap the attached project, session
directory, system mount points, or one another. `sandbox.path_prepend` lists
mounted directories to prepend to the sandbox `PATH` in order. These mounts are
trusted operator policy and are not exposed as model tool arguments.

The `read_file`, `write_file`, `edit_file`, and `search_files` tools accept `.`
path components such as `./note.txt` and `a/./b`. They remain relative and are
canonicalised within the attached project or workspace. Absolute paths, `..`,
empty components, backslashes, NUL, and symlink escapes are rejected.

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
./ocaml-agent get-search-content RESPONSE_ID [OFFSET] [LIMIT] [FIND_TEXT] [FIND_MODE]
```

`PAGER` supports quoted and escaped words and is executed directly without a
shell; malformed quoting and an empty value are errors. The `list` command
prints only filenames that are valid session ids.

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
Its detailed read result appends missing companion warnings without changing the
requested resource content. Skills' `allowed-tools` field accepts either a space-separated scalar string or
a scalar sequence of strings. Skills and their scripts are never executed
automatically. The legacy
`skills-list` and `skill` CLI commands remain human-facing and are not
frontmatter-aware catalogue interfaces. `Skills.catalogue_section` supplies the
stable name/description section that `Prompt_runtime` appends to CLI, RPC, and
subagent system prompts.

### Memory and session recall

The model-facing `memory_read`, `memory_write`, `memory_edit`, `memory_forget`,
`memory_delete`, `memory_search`, and `scratchpad` tools use `[inputs] memory` /
`OCAML_AGENT_MEMORY`, defaulting to `./memory`. `MEMORY.md` holds curated
long-term memory, `SCRATCHPAD.md` holds stable-ID checkbox items,
`daily/YYYY-MM-DD.md` holds daily logs, and `notes/` holds notes. Daily logs use
UTC dates unless an explicit valid date is supplied. Writes are bounded and
atomic, and paths are confined to the memory root. Memory search recursively
reads non-hidden Markdown files with bounded input and results, including
symlink candidates that resolve to regular files inside the configured root,
using case-insensitive ASCII whole-word matching with simple `s`/`es` stemming.
Escaping, dangling, and unreadable candidates are diagnosed in `stderr` and
skipped.

`memory_edit` replaces exact text and requires a unique match unless
`replaceAll` is true. `memory_forget` removes exact text by replacing it with an
empty string. `memory_delete` removes an entire memory file only when `confirm`
is true. These operations require an existing target and preserve confinement,
permissions, and atomic replacement. Explicit `path` is accepted only for note
targets and is rejected for fixed long-term and daily targets; reads likewise
reject it for fixed long-term, scratchpad, daily, and list targets. Memory edit,
forget, and delete summaries contain bounded target/path/date and option
metadata, never old or new text.

The `scratchpad` tool accepts exactly `list`, `add`, `update`, and `remove`.
Items use stable IDs in `- [ ] <!-- scratchpad:ITEM_ID --> text` or the
corresponding checked form. `add` accepts optional `id` and required non-empty,
single-line `text`; `update` accepts `id` plus optional `text`, `done`, and
`position`; `remove` accepts exactly one of `id` or a non-empty `ids` array.
Legacy checkbox lines receive stable IDs on the first list or mutation while
unrelated content is preserved. Every read-modify-write cycle holds
`.SCRATCHPAD.md.lock` with exclusive creation and a five-second timeout, then
uses atomic temporary-file rename so concurrent scratchpad processes do not
overwrite each other. Locks coordinate cooperating processes only. They are
released by Fun.protect on normal and error exits, but a crash or kill can leave a
stale lock file. There is no stale-lock recovery; remove stale lock files
manually before retrying. Memory mutations use per-target lock files with the
same timeout and atomic rename, with the same manual stale-lock limitation.

Memory read, list, search, and scratchpad operations create a missing configured
root and treat it as an empty store. Long-term and scratchpad reads return empty
output when `MEMORY.md` or `SCRATCHPAD.md` is absent; other missing files remain
`not found`. Scratchpad `list` also creates an empty `SCRATCHPAD.md` when the
root is new. Writes and mutating scratchpad actions create missing roots and
directories. Relative and symlinked roots are canonicalised before confinement
checks. A final symlink is followed only when its target remains a regular file
inside the root; escaping and dangling final symlinks are rejected rather than
replaced. Directory enumeration and collection-time metadata failures during
memory traversal are fatal, while candidate resolution and individual file read
failures during search are diagnosed and skipped. Search re-resolves each
candidate immediately before reading; an untrusted writer can still replace a
path after that check, so this narrows but does not eliminate the TOCTOU window.
Atomic replacement uses temporary-file rename without fsync, so crash
durability is not guaranteed. Write confirmations and summaries report input
content bytes, excluding append separators, rather than resulting file size.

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

The model-facing web surface contains exactly two tools: `web_search` and
`fetch_content`. Searches return results inline and retain non-empty result sets.
Search output includes a `Search ID` when caching succeeds, while detailed results
expose retained handles through `responseId` and `fetchId` metadata.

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
`query` and `queries` are mutually exclusive. `queries` and `provider` also
accept JSON array strings; `provider` accepts
comma-separated names. A JSON array string in `query` is expanded into
multiple queries. `provider` accepts `auto`, `all`, one of `mwmbl`, `mojeek`,
`kagi`, `command`, and `searxng`, or an array of those names. `all` fans out to
mwmbl, Mojeek and Kagi when their keys are configured, `command` when configured,
and SearXNG. Per-provider errors are retained. An explicit provider does not fall
back to an unlisted engine. Provider arrays fan out sequentially to every listed
provider; `auto` cannot be combined with provider names.
Web search tries keyless mwmbl first, then Mojeek when `MOJEEK_API_KEY` is
configured, then Kagi when `KAGI_API_KEY` is configured, then `command` when
configured, and finally SearXNG. An unconfigured command stage adds a
`command: not configured` note. Kagi is paid and is used only when explicitly
configured; its bearer token is kept in a temporary curl config file. Mojeek
credentials are kept in a temporary curl config file rather than process arguments.
Kagi and Mojeek keys are escaped or percent-encoded in curl configuration;
NUL-containing keys are rejected. Kagi status errors redact the key and are capped at 1 MiB;
Mojeek errors redact both raw and encoded keys. Kagi responses are capped at
1 MiB. Search-attempt records, including SearXNG endpoint failures, are
best-effort JSONL.

The optional command provider is configured with `[search] command` or the
`OCAML_AGENT_SEARCH_COMMAND` JSON array string. The array must contain at least
one string and a non-empty executable. Arguments may contain literal `{query}`
and `{limit}` placeholders; if no argument contains `{query}`, the query is
appended as the final argument. Unknown placeholders remain literal. The
executable is never interpolated. Execution uses argv directly without a shell,
with stdin connected to `/dev/null` and `/usr/bin/timeout --kill-after=5`.
`OCAML_AGENT_SEARCH_COMMAND_TIMEOUT` / `[search] command_timeout_seconds` is a
positive integer defaulting to 30 seconds. Stdout is captured with a 1 MiB
bound. Stderr is captured in a mode-0600 temporary file that is removed after
execution. The operator selects and trusts the executable; only JSON output is
accepted.

Command stdout must be either an array of result objects or an object containing
a `results` array. Each result requires `title` and an HTTP(S) `url`; content may
use `content`, `snippet`, or `abstract`. Malformed entries are skipped with notes.
Invalid JSON, a missing results array, nonzero status, timeout, and oversized
output are explicit errors. Result limits and domain filtering use the existing
parse, deduplication, reranking, and selection pipeline; recency filtering remains
exclusive to SearXNG. The command provider itself requires no Python interpreter
or script.

When `[rerank] endpoint` / `OCAML_AGENT_RERANK_URL` is non-empty, reranking uses
that HTTP endpoint. `[rerank] format` / `OCAML_AGENT_RERANK_FORMAT` accepts
`auto` (the default), `cohere`, or `deepinfra`. Cohere/vLLM endpoints (for
example `http://127.0.0.1:8000/v1/rerank`) receive `query`, `documents` (each
title and content joined by a newline), `top_n`, and optionally `model` from
`[rerank] endpoint_model` / `OCAML_AGENT_RERANK_MODEL`, and must return a
`results` or `data` array of `index` plus `relevance_score` or `score` entries.
DeepInfra endpoints (for example
`https://api.deepinfra.com/v1/inference/Qwen/Qwen3-Reranker-4B`) receive
`queries` (a one-element array) and `documents`, and return a `scores` array in
document order. `auto` selects DeepInfra for `deepinfra.com` hosts or
`/v1/inference/` paths and Cohere otherwise. Every deduplicated document must
receive one finite score; indices must be in range with no duplicates for
Cohere results.

`[rerank] endpoint_api_key` / `OCAML_AGENT_RERANK_API_KEY` is sent as an
Authorization bearer token through a temporary mode-0600 curl config file; it
is not placed in command arguments. Endpoint URLs must use HTTP or HTTPS and
must not contain a query or fragment. HTTPS may target public or
loopback/private IPv4 addresses; HTTP is limited to loopback/private IPv4
addresses. Curl is pinned to the validated addresses with `--ipv4 --resolve`,
using connection and total timeouts from `OCAML_AGENT_RERANK_TIMEOUT` /
`[rerank] timeout_seconds` (default 30 seconds). Responses are limited to
1 MiB. CURL is validated as an absolute existing executable before the request.
When the endpoint is unset or empty, search results keep their provider order
after URL deduplication; there is no local Python reranker or weights
provisioning step.
`web_search` accepts `includeContent: true` for single or multiple queries and
single or multiple providers. It fetches the selected result URLs through the
existing fetcher and appends their retained content, with per-query and
per-provider errors. Detailed web results expose pi-shaped response metadata
through `Web.search_details` and `Tools.execute_with_models_detailed`. Single
`includeContent` searches now populate `fetchId` with the combined retained
content ID; multi-query/provider-array searches include per-query `fetches`
metadata with per-URL content/error and response IDs while retaining top-level
response/fetch IDs. `fetch_content` accepts either `url`/`urls` or an optional
`responseId`; the retained-ID form cannot be combined with `url` or `urls`.
`url` and `urls` are mutually exclusive. URLs can be supplied as an array or
JSON array string, and a JSON array string in `url` is also expanded. Multiple
URLs are fetched sequentially with per-URL errors, and normal URL fetching is
unchanged. A `responseId` retrieves either a
retained search result set or retained fetched content, selected by the stored
cache kind. With `responseId` and no `findText`, optional zero-based `offset` and `limit`
values page through the stored text; `limit: 0` returns all remaining bytes. With
`findText`, the entire retained text
is searched (including overlapping matches) and results are ordered by 0-based
Unicode character position. Each result reports the matched source text (clipped
to 200 bytes with an ellipsis when longer), its position, and bounded context
(up to 200 preceding and 500 following bytes, UTF-8 aligned, with control
characters escaped and ellipses when clipped); `offset` and `limit` page over
matches rather than source text. `findMode` requires `findText` and accepts
`exact` or `case-insensitive` (the default, with ASCII folding).
These options are rejected when `responseId` is absent. A limit of `0` requests
all matches subject to page bounds; a find page contains at most 50 matches and
65,536
bytes, and cap truncation appends `Output truncated after match B of T; use
offset B to continue.`. An empty `findText` matches nothing; no matches returns
`Content not found.`; an offset past the match count returns
`No matches in requested range (offset N, total M).`; result pages contain
`Showing matches A-B of T.`, `[i] position P: <matched>`, and
`    context: <context>` lines. Unknown or invalid IDs and conflicting input
forms return clear errors. `Fetch.details` and
`Fetch.details_for_results` expose pi-shaped response and per-URL metadata.
`Fetch.combined_details_for_results` also stores combined content and supplies
a combined response ID. `Tools.combined_search_details` combines per-query
results and errors with combined search and fetch IDs. `Tools.execute_with_models_detailed`
also aggregates metadata for multi-query and provider-array searches. Tool-result
details are stored in session JSONL, included in RPC `get_messages`, and emitted
as RPC `tool_result` events during prompts. Prompt execution converts exceptions
into `agent_settled` errors, always resets prompt state, and emits at most one
settlement event.
The hyphenated CLI commands `get-search-results SEARCH_ID` and
`get-search-content RESPONSE_ID [OFFSET] [LIMIT] [FIND_TEXT] [FIND_MODE]` remain
human-facing compatibility commands rather than model tools. The first retrieves
a retained search; the second pages through stored text or, with `FIND_TEXT`,
searches the whole retained text and pages over matches.

Search and fetch results are cached as JSON files under `OCAML_AGENT_SEARCH_CACHE`
(or `[search] cache_dir`, default `./search-cache`) so retrieval works across CLI
invocations. Cache writes are best-effort and parent directories are created
recursively. The CLI find-only form is
`get-search-content RESPONSE_ID 0 0 FIND_TEXT`; in find mode the offset and
limit arguments page over matches. Standalone search-attempt usage
records include a UTC timestamp; aggregate
search records retain their attempt details.
Web search and fetching have an explicit network exception for search and
rerank payloads with no workspace data; shell and file tools remain no-network.
A configured rerank endpoint receives the query and result documents over its
validated IPv4 path (public HTTPS or loopback/private HTTP/HTTPS). Fetching
resolves IPv4 addresses only, requires every resolved IPv4 address to be public
and rejects private, loopback, special-purpose, and other non-public ranges. It
pins curl to those addresses, rejects IPv6-only hosts, and does not follow
redirects in this checkpoint. Malformed search entries are skipped with
engine notes while raw JSONL is preserved.

## Current scope

Implemented:

- JSONL parsing, session creation, append, active-branch display, and forking.
- Pi v1/v2/v3 migration/import with deterministic ids, parent/reference conversion, parse-time graph validation, source-change detection, and read-only source preservation.
- Context edits, branch summaries, custom messages, and v1 read-only/mutation-guard semantics.
- Non-destructive rollback and deterministic extractive context compaction,
  including registry-threshold automatic compaction, the `compact_context` tool,
  RPC `compact`, `context_compacted` events, and terminal `/compact`.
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
  bounded deterministic early-context loading, and the stable skill catalogue
  injected as an ephemeral system section on every model request.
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
- Invocation-directory default project attachment with read-write/read-only
  sandbox binds, explicit/config overrides, canonical host-side `edit_file`
  confinement, session-header metadata, and inherited CLI/RPC/subagent policy;
  direct library/sandbox use without an attachment retains the isolated workspace.
- A session-scoped bubblewrap wrapper with no shared network or host environment, plus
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
- Confined model-facing memory read/write/edit/forget/delete/search and
  stable-ID scratchpad CRUD tools, plus read-only session list/search/read recall
  across earlier and subagent sessions.
- A JSONL RPC server and persistent client with correlated errors, frozen mutation commands, and streaming tool-result events. Model output streams incrementally as `message_update` text deltas; thinking has a separate additive `thinking_update` event, compaction has `context_compacted`, `message_end` carries only the final reply text, and `agent_settled` ends the prompt. The RPC client emits complete server lines through `Rpc.client_with_callback`, and `run-tools --stream` prints model deltas without duplicating the final reply.
- Graceful Ctrl-C generation cancellation for the persistent RPC server and
  terminal, including model/tool/subagent tree termination, exact aborted
  settlement, partial-session preservation, lock release, and continued serving.
- A separate full-screen TUI using notty and zed, with safe Markdown, asynchronous
  RPC events, steering/follow-up/clear-queue requests, bounded image staging,
  cancellation, and `/new`/`/resume` session switching. The line terminal remains
  simple and unchanged.
- A terminal client using the persistent JSONL RPC surface, with configurable
  entry and assistant prompts, multiline input, optional reasoning display off
  by default, and `/thinking` plus CLI toggles. Tool-result notices
  show compact one-line summaries when available and retain the tool-name
  fallback for legacy events. `/compact [N]` and `context_compacted` notices are
  supported. `/state` renders readable state fields and
  `/messages` renders numbered messages; pretty JSON is a defensive fallback
  for malformed or unexpected data responses. `/state` labels the prompt flag
  as `prompt active`, reports `token streaming` as `enabled` or `disabled`, and
  shows prompt/completion/total/cached/cache-creation tokens, cache hit rate,
  model calls, context messages, session entries, usage records, system prompt
  source, and system prompt details. A float cache hit rate multiplies the
  numeric ratio by 100 and uses one decimal with a
  percent sign (`0.176` becomes `17.6%`); null renders as `n/a`.

The early-context prompt directory and memory tools are implemented. Automatic
pi-mem daily-log/`contextMode` injection is intentionally not part of the target;
no folder auto-scan parity with Pi core is claimed.

Deferred, decided, or skipped:

- Line-terminal Markdown rendering remains deferred; the separate full-screen
  TUI renders Markdown.
- Native Readline is not built in; external `rlwrap` is optional. Image resizing
  and OCR remain outside the current scope.
- Web client beyond the CLI, terminal, and JSONL RPC client remains deferred
  until an individual specification requirement exists.
- Wiring of the pure component, service-context, and profile-patch modules into the runtime, configuration reconciliation, and hot reload are deliberately not pursued: process restart is the reload mechanism, and the pure modules remain tested prototypes. Hot reload and untrusted plugins remain gated unless a concrete long-lived or plugin requirement appears. Named model/thinking profiles are implemented separately.
- Memory maintenance remains judgement-based: the pi memory-maintenance prompt and trigger will be ported later. Forgetting deletes entries directly, with recovery from filesystem snapshots and Git history; automated TTL/expiry pruning and dedicated audit records are not part of the design. Optional frontmatter dates remain advisory if adopted, and the scratchpad remains a flat queue.
- Skill resource restoration remains deferred; current skill reads are read-only
  and report missing companion resources.
- Session tools remain separate; optional consolidation is not implemented.
- `@file` expansion and prompt templates are skipped.

The sandbox provides filesystem containment, not a hard security boundary. A fatal store,
model, usage-record, or tool-loop failure can leave a partial turn for inspection and resume.
Tool output capture is bounded to
1 MiB per stream; overflow is truncated with a marker, sets `truncated`, and preserves the
command exit status.
