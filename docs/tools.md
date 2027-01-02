# Tools, images, and context

## Shell execution

The model-facing `shell` tool, the CLI `shell` command, and the `edit_file`
post-edit `lint` command run through non-interactive bash with profiles, rc
files, and `BASH_ENV` disabled:
`/usr/bin/env -u BASH_ENV /bin/bash --noprofile --norc -c COMMAND`.
Fixed internal helpers for `write_file` and paged reads remain POSIX `/bin/sh`,
and pre-write/pre-edit validation commands execute directly without a shell.

## Persistent shell processes

The model-facing `shell` tool accepts optional `persistent` and `id` fields in
addition to `command` and `timeout_seconds`. The default remains a synchronous
one-shot call with the configured or default timeout. A persistent call requires
a non-empty string `id`; `persistent` must be a Boolean, and `id` is rejected for
one-shot calls. Model-supplied `pid` fields are rejected.

A persistent call starts a separate `sandbox.sh` worker and returns immediately:

```json
{"command":"sleep 30","persistent":true,"id":"job-1"}
```

The response is a JSON handle with `id`, `status`, `exit_code`, and
`timeout_seconds`. The worker retains the call's workspace, mounts, environment,
network policy, and Bubblewrap isolation. It has EOF on stdin and no TTY. Workers
are per-command sandbox processes in the owning agent process and session; there
is no daemon, shared supervisor, or cross-restart registry. The in-process
registry retains at most eight entries per canonical session directory and
owning session ID. Starting a ninth entry evicts the oldest terminal entry. The
registry returns a capacity error only when all eight entries are running; a
failed start does not evict an existing entry.

Use the separate `process` tool to inspect or control a handle:

```jsonl
{"action":"status","id":"job-1"}
{"action":"output","id":"job-1"}
{"action":"stop","id":"job-1"}
```

The statuses are `running`, `exited`, `timed_out`, and `stopped`. Unknown IDs,
duplicate IDs, invalid actions, and fields other than `action` and `id` are
errors. IDs cannot be used across sessions, and callers cannot supply worker
PIDs.

For persistent calls, omitting `timeout_seconds` means no total-runtime
deadline. A supplied positive timeout bounds total runtime and produces terminal
`timed_out` state. This deliberately differs from one-shot calls, which retain
their configured or default timeout.

`process output` returns a JSON snapshot containing `stdout`, `stderr`,
`truncated`, `stdout_bytes`, and `stderr_bytes`, alongside the handle status and
exit metadata. Capture retains the first 1,048,576 bytes per stream, continues
draining later output, and reports the retained byte counts before the
truncation marker. There is no output paging; existing large-result offloading
rules apply to the JSON tool envelope. `process stop` terminates the command's
sandbox process tree and returns the final snapshot with `alreadyFinished`.
Stopping an already terminal command returns `alreadyFinished=true`.

Prompt cancellation does not stop persistent commands. The `process` tool and
persistent shell calls are excluded from subagent tools; subagents can use only
one-shot shell calls.

## Paged reads and large results

`read_file` accepts optional `offset` (a zero-based, non-negative line index,
default `0`) and `limit` (an integer from 1 through 2000). When either option is
supplied, `limit` defaults to 400 and the tool returns that line window without
line-number prefixes. If later lines remain, the final line is
`[read_file truncated: total_lines=N; next_offset=M]` and `truncated` is true.
An offset at or beyond EOF returns `offset N is beyond end of file (total M
lines)`; an empty file succeeds at offset 0 and rejects positive offsets.
Wrong types and out-of-range values are explicit errors. Omitting both options
retains the ordinary whole-file read.

For long single lines, `read_file` also accepts `byteOffset` (a zero-based,
non-negative byte index, default `0`) and `byteLimit` (1 through 1000000,
default 8000). Supplying either pages raw bytes and cannot be combined with
`offset`/`limit`. When later bytes remain, the final line is
`[read_file truncated: total_bytes=N; next_offset=M]` and `truncated` is true;
an offset at or beyond EOF returns `offset N is beyond end of file (total M
bytes)`. Byte offsets may split a UTF-8 code point. Line paging returns whole
lines, so a line longer than the per-stream capture bound needs byte paging to
retrieve its middle.

When a tool's combined `output_text` exceeds 16000 characters, the full text is
saved beneath `<session_dir>/<id>.results/` in a unique mode-0600 file; the
lazily created directory has mode 0700. The inline stdout is a notice naming
`.boilerplate-results/<filename>`, the original size, and a UTF-8-safe excerpt
of 4000 characters (2000 from the head and 2000 from the tail, with the omitted
middle marked). The exit code is preserved, `truncated` is true, and stderr is
empty after the text is folded into the saved file and notice. If saving fails,
the original output is returned unchanged. Small outputs are unchanged.

`fetch_content` calls with a non-empty `responseId` and `read_file` calls on
`.boilerplate-results/` paths are exempt from offloading. A direct `read_file`
of a notice path therefore returns the saved text without creating another
result file. Tool output capture still bounds stdout and stderr independently
to 1048576 bytes per stream; byte paging retrieves middle sections of longer
results in bounded slices.

The virtual `.boilerplate-results/` prefix translates to the read-only
`/opt/boilerplate-results/` mount for `read_file` and `search_files`, just as
`.boilerplate-docs/` translates to its documentation mount. The mount is added
only for an existing, validated direct `<id>.results` child of the session
directory.

## File-tool path boundaries

`read_file`, `write_file`, `edit_file`, and `search_files` accept relative paths
inside the attached project or session workspace, with `.` components allowed
and `..`, empty components, backslashes, NUL, and symlink escapes rejected.
They also accept absolute paths canonicalized inside a configured sandbox
mount: `read-write` mounts for writes and edits, and any configured
`read-only`, `secrets`, or `read-write` mount for reads and searches. Absolute
paths reject traversal, symlink escapes, and locations outside the granted
mounts. A read-only project attachment still rejects relative project edits;
absolute paths inside granted read-write mounts are unaffected. See
[Configuration](configuration.md#sandbox-mounts) for mount settings.

## Pre-write and pre-edit validation

The `write_file` and `edit_file` tools validate proposed content against named
`[validation.<name>]` rules before writing. See
[Configuration](configuration.md#pre-write-and-pre-edit-validation) for rule
fields, `{file}` substitution, stdin behaviour, timeouts, and the
`BOILERPLATE_VALIDATION` environment override.

A blocking validation error leaves the target absent or unchanged. Ordinary
non-blocking validation warnings are appended to write output or placed after
the edit confirmation; timeout, launch/exec, and configuration errors fail closed
even for non-blocking rules. The existing sandboxed write and explicit `lint`
option continue to run. The same dispatcher supplies these rules to subagent
file tools. Validation commands run on the host directly without a shell.

## Token cost accounting

A model registry entry MAY declare static USD-per-million rates with a
complete `cost` object:

```json
"cost": {"input": 0.02, "output": 0.20, "cacheRead": 0.002, "cacheWrite": 0.02}
```

All four fields are required when `cost` is present. Rates must be finite and
non-negative; partial, unknown, duplicate, or malformed fields are registry
errors. Missing or null `cost` leaves the model unpriced. Prices are read from
the registry and are never fetched at request time.

For priced models, Boilerplate separates uncached input, output, cache reads,
and cache writes before applying the rates. On the supported pi-compatible
OpenAI-completions path, absent cache-write fields are treated as zero, and an
absent cache-read field is also zero unless the derivation below applies,
matching pi's pinned `parseChunkUsage` normalization:
https://github.com/earendil-works/pi/blob/d5c6ac060b2949b62a0ff274da7e27fb10ed0cbb/packages/ai/src/api/openai-completions.ts
Other provider contracts must define their own omission policy. When prompt and
cache-miss counts are present but cache-read is absent, cache-read is derived by
subtracting cache-miss and cache-write from `prompt_tokens`, using zero for an
omitted cache-write under this policy; this derivation overrides the zero
default for cache-read. The same zero-default applies when reconstructing prompt
totals. Missing prompt or output counts produce an unknown
cost. Malformed or negative provider counts, negative derived uncached input,
and a reported `total_tokens` inconsistent with prompt plus completion tokens
are rejected for every model.
Reasoning tokens remain part of output and are not priced separately.

New usage records include `usage.cost`, with per-call entries and a known
subtotal when available; unpriced or incomplete calls use JSON `null` entries.
Each model call's usage is recorded only in the session that made it; no child
usage record is copied into the parent. `get_state` follows subagent tool-result
child references recursively and reports inclusive `cost` and `costSubtotal`:
`cost` is the cumulative USD total or `null` when any contributing call is
unknown, and `costSubtotal` is the known subtotal or `null`. Legacy records
without cost remain readable. A stored summary whose call count disagrees with
`modelCalls` contributes an unknown call and no trusted subtotal.
The existing token and call fields are inclusive as well. `Own` and `Subagents`
suffixes expose own and descendant components, including `costOwn`,
`costSubagents`, `costSubtotalOwn`, and `costSubtotalSubagents`. When
`subagentUsageUnknown` is true, a referenced child could not be read. Its usage
is unknown: cost is `null`, and numeric token and call sums are partial rather
than complete. Known cost subtotals remain available. Terminal `/state` renders
cost fields as USD amounts or `unknown` and labels the breakdown. The wide TUI
footer shows the inclusive `cost:<amount>` or `cost:unknown` (medium and narrow
footers omit it). See `project/SPEC.md` for the complete JSON schema.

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

## Model response recovery in tool runs

`Model.response.finish_reason` retains a non-empty non-streaming choice
`finish_reason`; null, absent, and empty values produce `None`. Streaming
responses retain the last non-empty choice value, while usage-only events do
not clear it. Tool runs use this metadata for bounded recovery.

When the reason is `length` or `max_tokens` (case-insensitive), a response is
discarded instead of persisted or executed when the per-run output-limit retry
budget remains and more than one loop turn remains. Its usage and model call
still count. The next request receives an ephemeral user feedback message,
not a durable session entry, tailored to a cut-off inside a tool call, visible
text, or no visible output. `[agent] output_limit_retries` /
`BOILERPLATE_OUTPUT_LIMIT_RETRIES` defaults to `6`; zero disables these retries.
An exhausted budget or the last turn accepts the response through the existing
loop behavior, and accepted responses clear the ephemeral feedback.

If a response has no structured tool calls, tool-call syntax in visible prose
outside fenced or inline code, or an offered tool name followed by a JSON
object/array, is discarded and retried with instructions to use one valid JSON
object matching the tool schema (or put syntax in a code block). There are at
most three consecutive such retries; accepted responses reset the count. Code
examples and ordinary answer text do not trigger recovery.

`[agent] max_identical_tool_failures` /
`BOILERPLATE_MAX_IDENTICAL_TOOL_FAILURES` defaults to `0` (disabled). When
positive, consecutive failures with the same tool name, canonical JSON
arguments, and result text stop the run at the configured limit with: `Stopped
this turn because the same tool call failed repeatedly. Send a new message to
try a different approach.` Success or any different failure resets the count.

## Automatic context compaction

Design inspiration: [pi-vcc](https://github.com/sting8k/pi-vcc) for extractive compaction and raw-entry recall.

A model registry entry may declare `contextWindow` as a positive integer. It is
the model's context limit used by automatic compaction; a missing or null value
disables automatic compaction. A wrong JSON type, zero, or a negative value is
a fail-closed registry error. `maxTokens` does not participate in compaction
decisions.

`[agent] auto_compact` / `BOILERPLATE_AUTO_COMPACT` defaults to `true`.
`[agent] auto_compact_percent` / `BOILERPLATE_AUTO_COMPACT_PERCENT` defaults to
`85` and accepts integers from 1 through 99.
`[agent] auto_compact_keep_user_turns` /
`BOILERPLATE_AUTO_COMPACT_KEEP_USER_TURNS` defaults to `1` and accepts a
non-negative integer; zero permits compacting all retained user turns.
`[agent] auto_compact_max_tokens` / `BOILERPLATE_AUTO_COMPACT_MAX_TOKENS`
defaults to `0` and accepts a non-negative integer; when positive, the
threshold is capped at that many tokens (`min(percent/100 * contextWindow,
auto_compact_max_tokens)`), and `0` (the default) disables the cap. Invalid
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

Automatic compaction and the model-facing `compact_context` tool ask the active
model to rewrite the draft summary into a concise structured handoff brief
covering Goals, Done and Working (Do Not Redo), Tried and Rejected (Do Not
Retry), Findings with exact values, Files and State, and Next Step. If the
summary model call fails, returns empty text, or is cancelled, compaction falls
back to the deterministic extractive summary. The draft summary keeps the
`[User Messages]` and `[Transcript]` sections with ` (entry <id>)` references.
A non-empty final summary ends with one recovery note telling the agent to use
`session_search` and `session_read` for omitted raw entries and that entry ids
identify raw session entries. Repeated compactions strip the trailing note from
the previous summary before merging and append it once.

## Memory and session recall

Design inspiration: [pi-mem](https://github.com/skyfallsin/pi-mem) for the memory file layout and tool vocabulary.

The model-facing `memory_read`, `memory_write`, `memory_edit`, `memory_forget`,
`memory_delete`, `memory_search`, and `scratchpad` tools use `[inputs] memory` /
`BOILERPLATE_MEMORY`, defaulting to `./memory`. `MEMORY.md` holds curated
long-term memory, `SCRATCHPAD.md` holds stable-ID checkbox items,
`daily/YYYY-MM-DD.md` holds daily logs, `notes/` holds notes, and `subjects/`
holds subject Markdown files. Daily logs use UTC dates unless an explicit valid
date is supplied. Writes are bounded and atomic, and paths are confined to the
memory root. Memory search recursively
reads non-hidden Markdown files with bounded input and results, including
symlink candidates that resolve to regular files inside the configured root,
using case-insensitive ASCII whole-word matching with simple `s`/`es` stemming.
Escaping, dangling, and unreadable candidates are diagnosed in `stderr` and
skipped. `memory_read` also accepts `target="subject"` with a path relative to
`subjects/`.

`memory_edit` replaces exact text and requires a unique match unless
`replaceAll` is true. `memory_forget` removes exact text by replacing it with an
empty string. `memory_delete` removes an entire memory file only when `confirm`
is true. These operations require an existing target and preserve confinement,
permissions, and atomic replacement. Explicit `path` is accepted for note and
subject targets and is rejected for fixed long-term and daily targets; reads
likewise reject it for fixed long-term, scratchpad, daily, and list targets.
Subject paths must be relative Markdown files confined to `subjects/`;
absolute paths, traversal, non-Markdown paths, and symlink escapes are rejected.
House-style filename and `# Title` checks emit warnings only. Memory edit,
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

The read-only `state` tool takes no arguments and returns bounded JSON for the
active session and run: `sessionId`, `sessionName` (explicit name or first user
message), effective `model` (`provider`, `modelId`, `profile`, `thinking`) and
top-level `profile`/`thinking`, `systemPromptSource` (source kinds only), `contextMessages`,
`sessionEntries`, `contextCompacted`, `modelCalls`, and `usage`. It also returns
`network` (mode, description, and `credentialsGranted:false`), `sessionNetwork`
when the header contains it, `mounts`, `rerank`, `valid`, `error`, and
`credentialsGranted:false`. Mount entries contain `path`, `access`, `kind`,
`source`, and `readOnly`; `/workspace` and `/opt/boilerplate-docs` use
sandbox-visible paths, while configured and secrets mounts use their configured
absolute paths. Secrets entries have kind and source `secrets` and access
`read-only`. Invalid mount configuration is represented by `valid:false` and an
explicit `error`, not a tool crash. It never returns prompt contents, prompt
source file paths, arbitrary RPC data, or reranker API key values. Agent-loop runs report the
effective metadata of the model driving that turn and the current run's usage
counters.

`session_list`, `session_search`, and `session_read` provide read-only recall
across session JSONL files and per-session workspace artifacts, including
subagent sessions.

`session_list` lists at most 50 sessions, newest modification time first. For
each valid session it counts raw entries via `Store.read`, regardless of file
size. Corrupt or unreadable sessions still show `?` and add a diagnostic to
`stderr`.

`session_search` uses a persistent SQLite FTS5 index at
`<session_dir>/.session-index/index.sqlite3`; the session directory must be
writable. The index contains rendered entries from
all valid session JSONL files, regardless of file size, plus bounded workspace
artifacts. Message entries with missing or empty content have no indexable text
and are skipped without a source diagnostic. It refreshes incrementally when
sources change. Artifact sources remain bounded at 100 sources, 1 MiB per file,
and 16 MiB in total.

The required non-empty `query` is whitespace-tokenised into quoted terms. The
optional `mode` selects `or` (the default, matching any term), `and` (requiring
all terms), or `phrase` (matching the exact term sequence). Optional `since`
and `until` filters use UTC timestamps, with `since` inclusive and `until`
exclusive. Invalid modes, timestamps, or `since >= until` are errors.
FTS5 BM25 selects at most K candidates, where K defaults to 50, and
`Total matches: <n>` counts all matches before that cap. `limit` remains the
page size (1..20, default 5), and `page` is 1-based (default 1).

When a reranker is configured, all retained candidates are passed in one
`rank_documents` call. The single final order combines the reranker score with
a bounded recency boost, defaulting to `w = 0.10` and a 30-day half-life. Ties
are broken by document id. If reranking fails, the whole candidate list uses
normalised BM25 plus the same recency boost and records the diagnostic
`reranker unavailable; results ordered by BM25 + recency`. If reranking is
disabled, the same BM25 ordering is used without that failure diagnostic.

Session labels use `session:<id> entry=<id> offset=<n>` and workspace labels
use `workspace:<id>/<relative>:<line>`, followed by `ts=<UTC timestamp>`.
Normal result pages print `Total matches: <n>` and
`Page <page>` before the results. A zero-match page 1 prints `No matches found.`
when complete, or `No matches in searched sources; search was incomplete; see
diagnostics.` when incomplete. Beyond-range and cap-unavailable pages retain
their explicit messages. Incomplete sources, artifact bounds, candidate caps,
and refresh problems report diagnostics in `stderr` and set `truncated`.

The index uses SQLite WAL so readers can use the current database during a
refresh. If the refresh cannot acquire the write lock within the configured
busy timeout, search serves the current index with the warning
`index refresh busy; showing current index`. SQLite or libsqlite3 with FTS5 is
required; unavailability is an error, with no fallback to the previous search
implementation.

`session_read` reads raw session JSONL entries via `Store.read`, not the
compacted active context, and has no whole-file 16 MiB rejection. It takes a
required valid `id`, an optional `entry_id` selecting exactly one entry, and
optional `offset` (zero-based raw entry index, default 0), `limit`
(1..50, default 20), and `tail` (select the last message entry only).
`entry_id` cannot be combined with `offset` or `limit`, and `tail` cannot be
combined with `entry_id`, `offset`, or `limit`.
Output includes the raw offset, entry id, kind, and rendered
message/tool-call/tool-result content (thinking excluded), with per-entry
(16 KiB) and total (1 MiB) output bounds.

## Subagent control

Design inspiration: [pi-subagents](https://github.com/nicobailon/pi-subagents) for the subagent lifecycle and named role model.

The model-facing `subagent` tool accepts optional `action` values `run`, `start`,
`resume`, `status`, `steer`, `cancel`, `read`, `wait`, and `roles`; the default is `run`.
`tasks` is required only for `run`, `start`, and `resume`. The existing `tools`,
`profile`, `thinking`, and `timeout_seconds` arguments apply to those
execution actions (`timeout_seconds` also sets the `wait` deadline). The optional
`agent` string selects a named role from `BOILERPLATE_SUBAGENTS` for `run` and
`start`; supplying it for another action is an error. For `resume`, omitted
`agent`, `tools`, `profile`, and `thinking` fields inherit the source child's
persisted configuration, while explicit call fields override it field by field.
A child allowlist may include `subagent` only when `current_depth + 1 < max_depth`.

A role supplies defaults for `tools`, `profile`, `thinking`, and an optional
raw Markdown prompt file. Explicit call fields override those defaults field
by field. An explicit `tools=[]` grants no tools. An omitted `tools` field
inherits the role allowlist when the role sets one; otherwise the child gets
all standard model-facing tools except `subagent` and `process`; persistent
shell calls are rejected. Without `agent`, omitted
`tools` also defaults to that standard tool set, while explicit empty `tools`
remains tool-less. The Tools dispatcher resolves the role and loads its prompt
once, then passes the effective fields and optional loaded text to Subagent;
Subagent does not resolve roles or load prompt files again. Role and prompt
validation happens before children are spawned.

For `run` and `start`, optional `resume_from` names a previous child session
owned by the calling parent. The source is validated under a non-blocking lock
before children are spawned and again while creating the new child; invalid,
unrelated, or active sources return an error. The new child receives every
non-usage entry from the source transcript, so old usage records are not copied
and counted again. If copied tool calls are unmatched, the new child records an
error result for each before continuing. A blocking `run` timeout error includes
`sessionId=<child id>`; use that ID as `resume_from` in a later invocation. The
source session remains unchanged. The `resume` action provides a background
resumption shortcut: it requires `id` and a continuation `tasks` array, uses `id`
as the transcript source, and starts a new child with a fresh `timeout_seconds`.
Each child header stores its effective `agent`, `allowed_tools`, `profile`, and
`thinking` in the `subagent` object; legacy headers without those fields keep the
existing default behaviour. Resume reads the validated source configuration
before applying role defaults and explicit overrides. It rejects `resume_from`;
use `id` instead.

The child system prompt is the normal `Prompt_runtime.load` result followed by
`\n\n## Subagent role: <name>\n\n<role prompt>`. Prompt files are raw Markdown,
not YAML frontmatter, and are limited to 1 MiB regular non-blocking files with
non-whitespace content. Subagent result details include top-level and
per-child `agent` fields containing the role name or null. A valid role name
also adds `agent=<name>` to the tool-result summary; calls without `agent`
retain their existing summaries. See
[Configuration](configuration.md#named-subagent-roles) for role fields,
environment precedence, path expansion, and apply atomicity.

`run` retains the blocking batch behavior and returns final replies in task
order. `start` accepts one through four tasks and returns child handles without
waiting for completion. Each handle contains `id`, `sessionId`, `status`,
`phase`, elapsed and update ages, a bounded progress excerpt, and the effective
timeout. `status` returns tracked children for the calling parent session in
this process, optionally filtered by `id`; it does not discover children from a
previous process. `steer` requires `id` and a non-empty `message` of at most
4096 bytes and queues the message only for a currently running child. Its queue
holds at most 32 messages. `steer` returns `steerQueued` and the 0-based
`steerSequence` of the enqueued message. `cancel` requires `id` and terminates
only that child's process tree. `cancel` accepts an optional `reason` of at
most 256 bytes, recorded as `cancelReason` only when the child was still
running. Unknown IDs and non-running steering are errors; cancelling an
already terminal child returns its snapshot with `alreadyFinished=true`.
`read` requires `id` and returns a bounded page of a child's transcript
through the same core as `session_read`, with optional `entry_id`, `offset`,
`limit`, and `tail`; untracked ids fall back to the parent's session
directory only when the session header records the calling parent as the
subagent parent. `wait` requires `id` and blocks until a tracked child
reaches a terminal status or the wait deadline passes (now plus
`timeout_seconds` when supplied, otherwise the child's own deadline, which
`wait` never mutates); expiry returns the current snapshot with
`waitedTimedOut=true`, and `wait` returns a status snapshot only. `roles`
takes no parameters and lists the configured named roles read-only.

Children write an atomic, bounded JSON progress sidecar in a per-child control
directory. Model text is coalesced and throttled, with at most 2 KiB of last
text retained. Tool name/summary, result/error previews, and output fields are
bounded and marked when truncated. Status stdout is capped at 16 KiB, details
JSON uses bounded fields, and the registry retains at most 16 children. Control
directories and temporary files are removed after terminal settlement or
eviction. Background children use the same timeout policy as `run` (600 seconds
by default, with a positive per-call override), are reaped by their watcher or
by polling, and are terminated and reaped during parent process exit.

Child steering is delivered as durable user content through the child's agent
loop queue drain. It is independent of parent RPC `steer` and `follow_up`
commands; those commands and parent cancellation are not changed. The sidecar
does not contain registry credentials or environment secrets.

## Web search and fetching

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
`BOILERPLATE_SEARCH_COMMAND` JSON array string. The array must contain at least
one string and a non-empty executable. Arguments may contain literal `{query}`
and `{limit}` placeholders; if no argument contains `{query}`, the query is
appended as the final argument. Unknown placeholders remain literal. The
executable is never interpolated. Execution uses argv directly without a shell,
with stdin connected to `/dev/null` and `/usr/bin/timeout --kill-after=5`.
`BOILERPLATE_SEARCH_COMMAND_TIMEOUT` / `[search] command_timeout_seconds` is a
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

When `[rerank] endpoint` / `BOILERPLATE_RERANK_URL` is non-empty, reranking uses
that HTTP endpoint. `[rerank] format` / `BOILERPLATE_RERANK_FORMAT` accepts
`auto` (the default), `cohere`, or `deepinfra`. Cohere/vLLM endpoints (for
example `http://127.0.0.1:8000/v1/rerank`) receive `query`, `documents` (each
title and content joined by a newline), `top_n`, and optionally `model` from
`[rerank] endpoint_model` / `BOILERPLATE_RERANK_MODEL`, and must return a
`results` or `data` array of `index` plus `relevance_score` or `score` entries.
DeepInfra endpoints (for example
`https://api.deepinfra.com/v1/inference/Qwen/Qwen3-Reranker-4B`) receive
`queries` (a one-element array) and `documents`, and return a `scores` array in
document order. `auto` selects DeepInfra for `deepinfra.com` hosts or
`/v1/inference/` paths and Cohere otherwise. Every deduplicated document must
receive one finite score; indices must be in range with no duplicates for
Cohere results.

`[rerank] endpoint_api_key` / `BOILERPLATE_RERANK_API_KEY` is sent as an
Authorization bearer token through a temporary mode-0600 curl config file; it
is not placed in command arguments. Endpoint URLs must use HTTP or HTTPS and
must not contain a query or fragment. HTTPS may target public or
loopback/private IPv4 addresses; HTTP is limited to loopback/private IPv4
addresses. Curl is pinned to the validated addresses with `--ipv4 --resolve`,
using connection and total timeouts from `BOILERPLATE_RERANK_TIMEOUT` /
`[rerank] timeout_seconds` (default 30 seconds). Responses are limited to
1 MiB. CURL is validated as an absolute existing executable before the request.
When the endpoint is unset or empty, search results keep their provider order
after URL deduplication; there is no local Python reranker or weights
provisioning step.
If a configured reranker fails, web search immediately falls back to that
deduplicated provider order without retrying and adds
`reranker unavailable; results not reranked: <error>` to `search.notes`, rendered
in `Engine notes`.
A successful reranker still orders results by score.

`Rerank.status_json` exposes reranker status to the `state` tool, RPC
`get_state`, and the prompt environment without making an HTTP request. It
reports `enabled`, `endpoint` only when configured, `endpointModel`,
`configuredFormat`, `effectiveFormat`, `timeoutSeconds`, `apiKeyConfigured`,
`validity` (`disabled`, `valid`, or `invalid`), and `error`. Validation reuses
the ranking endpoint syntax, format selection, and IPv4 address-resolution
policy. The API key is never included; diagnostics are redacted. An unset or
empty endpoint is disabled even when model or format values are present.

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
unchanged. Fetched content is limited to 5 MiB; larger responses are rejected
with an explicit error. Content is truncated to 30,000 characters with a
`...[truncated]` marker appended when the limit is exceeded. A `responseId` retrieves either a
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

Search and fetch results are cached as JSON files under `BOILERPLATE_SEARCH_CACHE`
(or `[search] cache_dir`, default `$XDG_CACHE_HOME/boilerplate/search`, falling
back to `$HOME/.cache/boilerplate/search`; a relative or empty value is ignored
and the lookup fails when neither variable is usable) so retrieval works across
CLI invocations. The previous shared index at
`<search.cache_dir>/session-index/` and the old `./search-cache` default are no
longer read and can be deleted. Cache writes are best-effort and parent
directories are created recursively. Each kind keeps the newest 64 entries by
modification time; older entries are removed on save, while symlinks,
unreadable, non-JSON and other-kind files are left alone. The CLI find-only
form is
`get-search-content RESPONSE_ID 0 0 FIND_TEXT`; in find mode the offset and
limit arguments page over matches. Standalone search-attempt usage
records include a UTC timestamp; aggregate
search records retain their attempt details.
Web search and fetching have an explicit network exception for search and
rerank payloads with no workspace data; shell and file tools use the configured sandbox network policy (default `off`, with `loopback`, `lan`, `public`, or `all` available explicitly).
A configured rerank endpoint receives the query and result documents over its
validated IPv4 path (public HTTPS or loopback/private HTTP/HTTPS). Fetching
resolves IPv4 addresses only, requires every resolved IPv4 address to be public
and rejects private, loopback, special-purpose, and other non-public ranges. It
pins curl to those addresses, rejects IPv6-only hosts, and does not follow
redirects in this checkpoint. Malformed search entries are skipped with
engine notes while raw JSONL is preserved.
