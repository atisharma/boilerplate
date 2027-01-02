---
artifact_id: issue-2027-01-01-10
type: issue
version: 1
status: resolved
---

# ISSUE-2027-01-01-10: Add `tool_summary` cases for `process` and `state` tools
**Kind**: work
**Raised by**: 2027-01-01, request from Ati
**Decision needed**: no - the fix is mechanical; add summary cases matching the
style of existing tools
**Closing condition**: `tool_summary` in `lib/agent_loop.ml` has cases for
`process` (showing action, id, and a result field such as status or output
bytes) and `state`; the TUI displays an informative one-line summary instead of
the bare tool name; tests cover the new summaries

## The item

When the `process` tool is called, the TUI shows only the word `process` with
no detail about what action was taken (`status`, `output`, `stop`) or which
process id was involved. The same applies to the `state` tool. Every other
tool has a `tool_summary` case that produces a one-line summary such as
`shell command="..."` or `read_file path=... bytes=N`; `process` and `state`
fall through to the default `| _ -> None`, so no summary is sent to the TUI.

This is a usability gap, not a defect: the tools work correctly, but their
TUI display is uninformative.

## Evidence

- `lib/agent_loop.ml:496` (`tool_summary`): explicit cases exist for
  `memory_read` (538), `memory_write` (554), `memory_edit`/`memory_forget`
  (575), `memory_delete` (585), `scratchpad` (596), `memory_search` (650),
  `session_list` (660), `session_search` (664), `session_read` (674),
  `compact_context` (692), `shell` (703), `read_file` (707), `view_image`
  (722), `write_file` (726), `edit_file` (744), `search_files` (789),
  `web_search` (798), `fetch_content` (803), `skill_list` (812),
  `skill_read` (816), `subagent` (825), `todo` (881). The match ends with
  `| _ -> None` (around line 975), so any tool without a case returns `None`.
- `lib/agent_loop.ml:1937-1950`: when `tool_call_summary` returns `None`,
  `on_tool_call` is not called with a summary (`| None -> ()`), so the TUI
  receives no summary text for that call.
- `lib/tools.ml:67-68` (`process_schema`) and the `state` schema: both tools
  are registered and callable, but neither appears in the `tool_summary`
  match in `lib/agent_loop.ml`.
- Observed in the TUI: a `process` call renders as just `process`, with no
  action or id shown.

## Proposed design

1. Add a `"process"` case to `tool_summary` in `lib/agent_loop.ml`, following
   the style of the `scratchpad` case (lines 596-649): read the `action`
   field (`status`/`output`/`stop`) and the `id` field, and produce a summary
   like `process action="output" id="tick-tester"`. When an output is
   available, include a result field such as `stdout_bytes=N` or
   `status=running`, consistent with how `read_file` includes `bytes=N`.
2. Add a `"state"` case producing a minimal summary such as
   `state` (the tool takes no arguments, so the tool name alone may be
   sufficient, or include a field if the output carries a useful count).
3. Add or update tests in `test/` covering the new summaries, following the
   existing test patterns for `tool_summary`.

## Non-goals

- No change to the model-facing tool contracts in `project/SPEC.md`; the
  tools themselves work as specified.
- No change to how other tools are summarised.

## Related

ISSUE-2027-01-01-7 (live subagent status) also touches TUI tool-call display.

**Resolution**
The `process` and `state` tools have informative TUI summaries with regression
coverage.

**Verification**
- `dune runtest --force`
