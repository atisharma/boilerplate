# TUI and interactive use

## Full-screen TUI

Run `boilerplate tui` with the same global configuration, `--session-dir`,
`--project`/`--project-read-only`, `--id`, `--provider-model`, `--models-path`,
`--profile`, and `--thinking` options as the other RPC clients. It requires a
TTY on stdin and stdout and an ANSI `TERM`; a non-TTY invocation exits with a
clear error. The separate `terminal` command remains the simple line REPL and
does not gain Markdown rendering or full-screen behavior.
`--resume` (or `-r`) starts the TUI directly in the session resume selector,
equivalent to invoking `/resume` after startup.

Both interactive clients set the terminal window title to the session's display
name (or its id when unnamed) using OSC 2 when stdout is a TTY and `TERM` is
not `dumb`. The TUI updates the title when `/name` changes it or `/new` and
`/resume` switch sessions; the line terminal sets the session id at startup
and updates it to the session name from its initial `get_state` response.
Both clients emit an empty OSC 2 title during cleanup so the title does not
linger after exit.

The TUI uses notty-community for full-screen display and zed for the undoable
multiline editor. Its transcript includes user and assistant messages, tool-result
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
footer token counts use compact `K` notation from 1000 upward and switch to
`M` from 1,000,000 (`1M` for one million, `1.5M` for one and a half million).
The first status line shows the session id, then the attached project directory
(agent's working path, with `HOME` shortened to `~` and long paths clipped to a
trailing `...` fragment), suffixed with `@<branch>` when the project is a git
repository on a named branch, then the profile, model, and thinking values joined
with ` • `; the line carries no `session:`, `project:`, `profile:`, `model:`, or
`thinking:` labels. The thinking value carries a ` (show)` or ` (hide)` suffix
showing the current reasoning display state; the indicator is shown when the
status line is wide enough to include the thinking value. The second status line shows cumulative input/output tokens
as `↑`/`↓`, current estimated context usage as `<percent>%/<window>` when both
values are known, cache hit rate as a rounded whole percent `CH:<percent>`
(`n/a` when unavailable), inclusive cost as `cost:<USD>` rounded to the nearest
cent (two decimal places) or `cost:unknown`,
pending work, and image count as `images:<count>` in the wide footer; medium and
narrow footers omit cost to preserve compact status fields.
The context percentage is rounded to the nearest whole percent with ties
rounded up. Zero renders as `0%`; over-window usage is not capped at 100%.
The `context:` label is omitted. Known tokens with an unknown
window keep the bare compact token count; unknown tokens with a known window
show `?%/<window>`; when both are unknown, the existing message-count fallback
is retained. The readout appears in narrow, medium, and wide footer second
lines; narrow footers retain their existing queue, image, and positive
subagent fields.
The separate known subtotal and the own/subagent breakdown are available
through `/state`, not the footer. Context and cache-hit rate remain parent-only;
the footer's token and cost totals include referenced subagent descendants. The
footer, including the `@<branch>` suffix, refreshes from a fresh `get_state` on
startup and session switch, after `/state`, after each `agent_settled` event,
after `context_compacted` or `subagent_count`, after a successful `/compact` or
`/rollback` response, and on Ctrl-L; intermediate message events do not trigger
a state request. The editor
shows one content row when idle. With
wrapping enabled (the default), logical lines wrap at the terminal width without
changing the submitted text; the input grows to at most eight content rows and
scrolls to keep the cursor visible. `/wrap` toggles wrapping at runtime, while
`/wrap on` and `/wrap off` set it explicitly. With wrapping disabled, lines
clip and the input retains its two-content-row cap. The setting is in-memory.
An empty transcript explains how to send a prompt. Active generation uses one
ASCII spinner and steering hint in the transcript, with no duplicate footer
indicator. The spinner does not show the active-subagent count; `footer_lines`
is the only TUI surface that renders it. Medium and wide footers show
`subagents:N`, while narrow footers show `a:N` when the count is positive.
The open-todo count is shown as `todo:N` in every width tier: pending and
in-progress items only. Wide and medium footers place it immediately after
`subagents:N`; narrow footers place it after the optional `a:N`. A
scrolled transcript reserves a row for a `^ more above` indicator. Explicit
labels, markers, dividers, and status cues remain available without colour, and
resize redraws the layout within the available rows.

Timeout-capable tool calls (`shell`, `read_file`, `write_file`, `search_files`,
and `subagent`) carry a numeric `startedAt` in RPC `tool_call_start`. While the
call is running, its `> `-prefixed transcript line shows a ` (<elapsed>)`
suffix, recomputed on every redraw. Completion replaces it with a status such as
`(ok 2s)` or `(exit 1 2s)` and stores the same final summary in
`details.replaySummary`. `edit_file` and other tools do not show elapsed time.
Below 60 seconds, values use the nearest whole second. At 60 seconds or above
and below one hour, they use minutes plus the remaining seconds (for example,
`2m23s`); at one hour or above, they use hours, minutes, and seconds (for
example, `1h2m3s`). Values at or above 60 seconds are rounded to the nearest
whole second before decomposition, with ties rounded up. Streaming tool-result
lines retain the Tool tone without italics.

Markdown is parsed with cmarkit and rendered with restrained styling. The
renderer supports CommonMark headings, emphasis, strong text, inline code,
fenced and indented code blocks, nested and ordered lists, task items,
blockquotes, links, autolinks, strikethrough, footnotes, and pipe tables with
column alignment. Raw HTML is displayed literally rather than interpreted.
Intraword underscores remain literal, so identifiers such as `memory_delete`
are not parsed as emphasis. Pipe tables require leading and trailing `|` on
each row; when the TUI renders them with a terminal width, cell contents wrap
within columns and preserve column alignment. Widths too narrow for table
padding and separators fall back to ordinary line wrapping and lose column
alignment. Control characters and malformed UTF-8 are escaped or clipped
rather than emitted to the terminal.

The full-screen transcript renders inline math `$...$` and display math
`$$...$$` or fenced `math` code blocks. The offline fallback covers plain
groups and scripts, common Greek letters, operators, relations, arrows, sets,
logic, fractions, square roots, Unicode superscripts and subscripts where safe,
text-style groups, spacing commands, and display row separators. Environments,
delimiter pairs, accents, optional root arguments, and unknown commands remain
source text. Display math is indented and its delimiters are removed. Malformed
or mismatched math is returned as source text. Single-dollar bodies without a
letter, command, or operator, such as `$5$`, remain source text. Fenced code,
inline code, and escaped `\$` are not interpreted as math. The pure LaTeX API
also accepts
`\(...\)` and `\[...\]`, but the TUI Markdown parser treats those forms as
ordinary text because cmarkit recognises dollar math only. Unicode output
depends on the terminal font; unsupported scripts use readable `^{...}` or
`_{...}` notation. Nested group parsing is capped at 64 levels and deeper
input remains source text. Direct callers of the pure LaTeX API must sanitise
terminal controls and malformed UTF-8 before use; the TUI sanitises before
rendering. The line `terminal` command remains source text and does not render
Markdown or math.

The TUI follows the existing `[terminal] color` / `BOILERPLATE_COLOR` policy.
In `auto`, a non-empty `NO_COLOR` suppresses colour and text-style attributes;
`never` suppresses them as well, while `always` retains the existing explicit
override. Invalid values are rejected by the `tui` command with the same error
as `terminal`. Direct embedders of `Tui.create_runtime` must validate the
variable themselves; that low-level constructor defaults invalid values to
`auto`. Layout, labels, markers, and other non-colour cues remain in plain mode.

Both interactive clients start in the **dark** theme. The slash command
`/theme` reports the current theme, `/theme light` selects light, and
`/theme dark` selects dark; reports and updates
use `theme: light` or `theme: dark`. Invalid arguments are ordinary slash-command
errors. The line `terminal` command supports the same `/theme`,
`/theme light`, and `/theme dark` forms and prints reports and updates in plain
form. Theme selection is in-memory only: there is no automatic terminal/theme
detection, persistence, configuration option, or environment variable for it.
`[terminal] color` / `BOILERPLATE_COLOR` controls only whether ANSI styling is
emitted.

The dark TUI palette is unchanged. The light TUI palette uses blue headings and
links, red errors, cyan tools, magenta thinking, math, and code, blue user text,
and the default foreground for assistant text; quotes use base black. It avoids
yellow and the other bright colour slots, while bold
and italic handling is unchanged. The line terminal's dark ANSI output is also
unchanged. Its light output avoids bright/light ANSI slots and dim: base blue is
used for tool labels, notices, headers, agent prefixes, and prompt accents, red
for errors, green for ok, magenta for thinking, and bold instead of dim for state
labels.

Keybindings:

- Enter submits a prompt while idle and sends `steer` while generation is active.
- Ctrl-F sends `follow_up` while generation is active and is ignored while idle.
- Alt-Enter inserts a newline.
- Up/Down moves within the editor. Ctrl-Up/Ctrl-Down and PageUp/PageDown scroll
  the transcript.
- Ctrl-P and Ctrl-N recall the previous and next user message from the current
  session. The current draft is restored after moving past the newest message;
  editing a recalled message ends recall and drops the stashed draft. Switching
  sessions clears recall state.
- Ctrl-C or Esc cancels an active generation; while idle it clears the editor.
  Cancellation sends `clear_queue` before signalling the RPC server with SIGINT.
- Ctrl-D quits. Ctrl-T toggles thinking, F1 shows help, Ctrl-L redraws and
  refreshes the footer from a fresh `get_state`, and Ctrl-Z undoes an editor
  action. Typing and slash commands request a redraw.
  Toggling thinking updates the footer indicator without adding a transcript
  entry.
- Home/End and Ctrl-A/Ctrl-E move within a line; Ctrl-B moves left.
  Ctrl-Home/Ctrl-End move to the buffer boundaries. Ctrl-K/Ctrl-U kill to the
  line end/beginning, Ctrl-Y pastes the killed text, and Ctrl-W deletes the
  previous word.
- Bracketed paste is enabled; Enter inserts a newline while a paste is active.

Rejected prompt, steer, and follow-up requests restore their submitted text and
staged images unless they were accepted or cancelled. Requests are correlated by
id, including multiple pending requests. RPC output and stderr are drained through
available bursts, and stderr EOF stops further stderr polling while stdout remains
monitored.

Slash commands are `/state`, `/cost`, `/subagents`, `/todo`, `/messages`,
`/compact [N]`, `/thinking on|off`,
`/wrap [on|off]`, `/theme [light|dark]`, `/image`, `/image clear`, `/image PATH...`,
`/scratchpad`, `/new`, `/resume`, `/fork [ENTRY_ID [NEW_ID]]`,
`/rollback [ENTRY_ID]`, `/name [NAME]`, `/help`, and `/quit`.
`/theme` without an argument reports the current theme; `/theme light` and
`/theme dark` select a theme. `/scratchpad` reads `SCRATCHPAD.md` from the
configured memory root without locking or rewriting the file, strips stable-ID
metadata comments from valid checkbox item lines, and prints
`Scratchpad is empty.` for an empty or missing scratchpad. A missing memory
root is created. The line terminal supports the same command.
`/state` displays the full readable `get_state` fields
using the same labels and value formatting as the terminal client. `/cost`
displays the focused `get_cost` own, inclusive, and per-model usage and cost
sections. `/subagents` requests `get_subagents` and displays one line per
running child with its phase and last tool or partial text. It is an on-demand
snapshot; the footer count remains driven by `subagent_count`. `/todo` requests
`get_state` and lists the current session's non-cancelled items with id, status,
and text, or `Todo list is empty.` when there are none. `/new`
creates a fresh session and reconnects a new RPC server child.
`/name` shows the current session name; `/name NAME` stores a normalized
display name while idle. A session without an explicit name uses its first
user message as its display name. A session name is metadata only: the session
ID, header ID, workspace, locks, and references do not change.
`/resume` opens a keyboard selector with two-column rows: session id, then
display name. Top-level rows are ordinary sessions ordered newest first; a
session with subagent children shows a `[N sub]` count. Rows are clipped to the
terminal width and never wrap: Up/Down or j/k chooses, n starts a new
session, PageUp/PageDown scrolls, Right expands the selected row's children in
place, Left collapses an expanded row (or moves from a child row to its parent
row), Enter reconnects to the selected session, and Esc cancels. Subagent child rows are indented, prefixed with
`sub:` before the display name, and nest to the depth of their parent chain.
Children whose parent session is missing, including older children without a
header marker, are grouped under a trailing `unparented subagents` row that
Right or Enter toggles like any parent row without reconnecting. The current
session is marked with `*`, and opening the selector expands the ancestors of
the current session when it is a subagent child. Switching during an active
generation cancels and settles the old generation before closing its
connection; the target connection is opened first so an open failure leaves
the current session connected. Session metadata for unchanged files is cached
in `SESSION_DIR/.resume-cache.json`, keyed by file modification time and size,
with readability checked on each call; entries that fail to decode are ignored
and the cache is rewritten when cached metadata changes, unless a session stat
fails during that call.

`/fork [ENTRY_ID [NEW_ID]]` forks the current session at an entry and switches
to the new session. With no entry id, it opens an entry selector titled
`fork from entry (Up/Down or j/k, PageUp/PageDown, Right expand, Left collapse, Enter, Esc):`.
The entry picker folds by turn: user prompts are collapsible roots with their
assistant replies as children, and turns start collapsed. Tool calls and other
non-message entries are not fork points. Right expands the selected turn and
Left collapses it. Up/Down or j/k and PageUp/PageDown navigate, Enter chooses an
entry, and Esc closes the selector. Selecting an entry forks at that entry. An explicit
`/fork ENTRY_ID` skips the picker. `NEW_ID` is optional, and a fresh unused id is
chosen when it is omitted. A fork requested during an active generation is
deferred until cancellation settles; an omitted entry then uses the last active
entry with an id.

`/rollback [ENTRY_ID]` rolls back the current session in place without switching
sessions. With no target id, it opens an entry selector titled
`roll back to entry (Up/Down or j/k, PageUp/PageDown, Right expand, Left collapse, Enter, Esc):`
with the same folding, navigation, and selection behaviour. Selecting an entry
rolls back at that entry. An explicit target sends the rollback request directly.
A successful response displays `rolled back to TARGET` using the requested target,
not the response's marker entry id, then reloads state and messages so the
transcript shows the new active path. Rollback is rejected while a prompt is active.

After a successful switch through `/resume` or `/new`, the TUI adds a notice
showing the launch project, including its read-only mode, and the launch
network. If the target session header records a different project or network,
the TUI also adds a warning naming the recorded values and stating that the
launch settings are in use. Missing header fields do not cause a warning. If
the target header metadata cannot be read or parsed, the TUI adds an explicit
warning alongside the effective sandbox notice. These notices remain visible
when the session messages are loaded. They describe the current launch
environment; they do not change the sandbox.

Without `--id`, the TUI opens the session id derived from the canonical working
directory. If another process holds that session's run lock, the prompt is
rejected with an error advising `/new` or a different `--id`, and the editor
text is restored.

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

Stored reasoning is replayed as OpenAI `reasoning_content` for assistant
messages whenever the selected model has `reasoning: true`, including plain
assistant messages and tool-call continuation turns, matching Pi's default
replay behaviour. Non-reasoning models do not receive stored reasoning. The
Pi-compatible `compat.requiresReasoningContentOnAssistantMessages` flag
controls only the empty-field case: when true, or when omitted for provider
`deepseek` or a base URL containing `deepseek.com`, assistant messages without
reasoning also receive `"reasoning_content":""`; explicit false omits that
empty field. The flag does not gate replay of non-empty reasoning. Boilerplate
assistant entries do not record per-message model identity, so replay follows
the current model; switching between reasoning models can replay earlier
reasoning. `chatTemplateKwargs.preserve_thinking` does not independently enable
replay.
Redacted/opaque `redacted_thinking` blocks are excluded from answer text, string
reasoning, callbacks, and replay rather than flattened into plain
`reasoning_content`; imported raw JSON remains unchanged, but newly generated
durable entries do not preserve an opaque payload. This is a deliberate
limitation for providers that require structured signed reasoning.

## Thinking observation and replay

Reasoning can contain sensitive data. It is stored locally and exposed through
RPC/terminal observation, but is sent to a model only under the registry rule
above. Terminal display defaults to off, while RPC clients receive thinking
events regardless of that display setting.

A named profile is declared as `[profiles.routine]` with required string `provider`,
`model`, and `thinking` keys; select it with `--profile routine` or the
`[models] profile = "routine"` setting. A `[profiles.default]` table is selected
automatically when no explicit `--profile`, non-empty `BOILERPLATE_PROFILE`, or
`[models] profile` is set, so model and thinking can be configured together;
`[models] default` remains a provider/model fallback when no default profile is
defined, and
`[models] registry = "./models.json"` (or `--models-path`) locates the registry.
Profile names are 1-64 lowercase
alphanumeric/hyphen characters with no leading, trailing, or consecutive hyphens.
Unknown keys, invalid types, unknown selected
profiles/models, and unsupported thinking levels fail closed. A valid selected
profile is ignored only when explicit provider/model selection wins; invalid or
unknown profiles still error. Explicit `--thinking` overrides the profile's
thinking value. The remaining selection order is explicit `--profile`, non-empty
`BOILERPLATE_PROFILE` (including `[models] profile` when the environment variable
is unset), implicit `[profiles.default]`, then `[models] default`. The normalized
profile map is exposed as `BOILERPLATE_PROFILES`; `BOILERPLATE_PROFILE` holds the
selected profile name, including `"default"` when implicit selection fires.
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
unsupported formats are rejected rather than silently downgraded.

The registry accepts pi-compatible OpenAI-completions fields. Supported
compatibility fields are `supportsReasoningEffort`, `thinkingFormat`
(`chat-template`), `chatTemplateKwargs`,
`requiresReasoningContentOnAssistantMessages`, `supportsDeveloperRole` (system
messages use the `developer` role for reasoning models when true; default is
true only for provider `openai` or a base URL containing `api.openai.com`),
`supportsUsageInStreaming` (default true;
false omits `stream_options`), and `maxTokensField` (`max_tokens` or
`max_completion_tokens`; default `max_tokens` only for known legacy endpoints
such as DeepSeek, Moonshot, Together, NVIDIA, Z.ai, Cloudflare AI Gateway,
Ant-ling, and chutes.ai, otherwise `max_completion_tokens`). Model `maxTokens`
is sent using that field; `samplingParamsByThinkingLevel` overrides
`samplingParams`, and both are applied after named thinking fields so sampling
parameters win on conflicts, matching Pi. The effective `api` is model
`api` overriding provider `api`, defaulting to `openai-completions`; unsupported
effective API types fail explicitly. `$NAME` API-key
interpolation is not implemented (`!command` and literal keys are). Metadata
fields such as `name`, `inputLimits`, `promptCache`, `supportsStore`,
`supportsLongCacheRetention`, `sendSessionAffinityHeaders`,
`sessionAffinityFormat`, `headers`, and `modelOverrides` are not used by this
harness. A registry model may declare complete static cost rates; see
[Token cost accounting](tools.md#token-cost-accounting). Usage records
and `/state` include effective provider, model, profile, and thinking metadata,
including `lastModel` for the latest durable usage entry. `/state` also reports
`systemPromptSource` and `systemPromptDetails`: `embedded` identifies the built-in
prompt, while replacement, append, context-file, skill-root, and docs labels
identify their paths. Prompt contents are never included in these fields.
`/state` also includes `network` (mode, description, and `credentialsGranted:false`),
`sessionNetwork` from the session header when present, `mounts` with sandbox-visible
paths/access/kind, `rerank` status, `valid`, and `error`. Network and mount labels
are formatted by `State_report`; reranker output reports validity rather than the
API key. The legacy `Model.load_capability` API remains a direct provider/model
loader and does not consult profiles; profile-aware callers use `Model.load_selected_capability`.
`provider/model` splits at the first slash, so model ids may themselves contain
slashes (for example `deepinfra/deepseek-ai/DeepSeek-V4.1-Flash-1214`). HTTP
base URLs must resolve only to loopback or private networks; HTTPS base URLs
from the trusted registry may resolve to public IPv4 addresses as well.
Link-local and other special-purpose addresses are rejected, and resolved
addresses are pinned for each request. Leading `!command` credentials run at request time
with shell metacharacters rejected. The registry and its credential commands are
trusted configuration. Web search uses `[search] url` (or
`BOILERPLATE_SEARCH_URL` / `SEARXNG_URL`) and sends only the query to that endpoint.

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

## Generation cancellation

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

`[terminal] show_thinking` / `BOILERPLATE_SHOW_THINKING` is a Boolean and defaults
to `false`. The terminal command also accepts `--show-thinking` and
`--hide-thinking`; `/thinking on` and `/thinking off` toggle the current client,
and `/help` lists the toggle. When enabled, streamed reasoning is printed with a
distinct `thinking> ` prefix. Dark mode uses dim/magenta when colour is enabled;
light mode uses magenta and avoids dim and bright/light ANSI slots. Terminal
display does not control RPC delivery. The `tui` command accepts the same
`--show-thinking`/`--hide-thinking` overrides and uses this setting for its
initial reasoning display. In the TUI, Ctrl-T and `/thinking on|off` toggle
this display through the footer indicator without adding a notice to the
transcript.
