---
artifact_id: issue-2027-01-01-8
type: issue
version: 1
status: open
---

# ISSUE-2027-01-01-8: Add a `/todo` command and a `todo:N` footer count
**Kind**: work
**Raised by**: 2027-01-01, request from Ati
**Decision needed**: yes - what the footer count includes (open items only vs all
active items) and where the TUI gets the count (an RPC `get_state` field vs a
local read of the bound session file)
**Closing condition**: `/todo` lists the current session's todo items; the footer
shows `todo:N` immediately after `subagents:` in every width tier, with N the
agreed count; `project/SPEC.md` documents the command, the footer field, and the
RPC surface; tests cover slash parsing and footer rendering

## The item

The session-scoped `todo` tool exists for the model, but the user has no way to
see the todo list. There is no `/todo` slash command, and the TUI footer shows
`pending:`, `images:`, and `subagents:` counts but no todo count. Neither the
TUI state nor the RPC `get_state` response carries any todo data.

This is a new capability, not a defect: no stated contract promises a user-facing
todo view.

## Evidence

- `project/SPEC.md:975-1019` ("Session-scoped todo tool"): the model-facing
  `todo` tool contract - actions `list`/`add`/`update`/`remove`, statuses
  `pending`/`in_progress`/`completed`/`cancelled`, cancelled items hidden from
  `list`, "open" items are `pending` or `in_progress`, maximum 200 active items.
- `lib/todo.ml`, `lib/todo_core.ml`: the tool implementation; items reconstruct
  from the highest-sequence entry per `todoId` on `Session.active_path`.
- `lib/tui_state.ml:738-783` (`parse_slash`): no `/todo` command; `/scratchpad`
  at line 761 is the nearest analogue.
- `lib/tui.ml:85-87`: the F1 help text lists every slash command; `/todo` is
  absent.
- `lib/tui_view.ml:234` (`footer_lines`): the footer's second line ends with
  `pending:`, `images:`, `subagents:` (lines 267-268 full width, 305-306 medium
  width); the narrow tier (lines 279-281) abbreviates to `q:`/`i:`/`a:`.
- `lib/tui_state.ml`, `lib/tui_view.ml`, `lib/rpc.ml`, `lib/tui.ml`: zero
  occurrences of `todo` - neither the TUI state nor RPC `get_state` carries
  todo data.

## Proposed design

1. **`/todo` slash command**: lists the current items (id, status, text),
   cancelled items hidden, using the same active-path reconstruction as the
   `todo` tool. Invalid-argument handling joins the command list at
   `lib/tui_state.ml:775-777`, and the F1 help text at `lib/tui.ml:85-87` gains
   `/todo`.
2. **Footer**: `todo:N` immediately after `subagents:` in the full and medium
   tiers; the narrow tier uses `t:` after `a:` to match its abbreviation style.
3. **Data source - decide one**:
   - Extend RPC `get_state` with todo counts (and a `todo_list` request for
     `/todo`), consistent with `/state` already going over RPC
     (`bin/main.ml:911,919`).
   - Read the bound session file locally in the TUI; the TUI already reads local
     session metadata for `/new` and `/resume` (docs/cli.md, "Session layout").

## Non-goals

- No change to the model-facing `todo` tool contract in `project/SPEC.md`.
- The memory-root scratchpad (`/scratchpad`) is independent and unchanged.

## Related

ISSUE-2027-01-01-7 (live subagent status) touches the same footer line.
