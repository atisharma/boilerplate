---
artifact_id: issue-2027-01-01-7
type: issue
version: 1
status: open
---

# ISSUE-2027-01-01-7: Show live subagent activity in the TUI
**Kind**: work
**Raised by**: 2027-01-01, request from Ati
**Decision needed**: yes - how subagent activity is surfaced (a single status line, a flag, or a dedicated event stream)
**Closing condition**: the TUI or RPC surfaces at least the current action of each running subagent (or a per-subagent status flag), `project/SPEC.md` documents the mechanism, and tests cover the new event or display behaviour

## The item

The TUI tracks only an `active_subagents` count and receives `subagent_count`
events. When a subagent runs for a long time, the user has no visibility into
what it is doing — no per-subagent status, no tool call visibility. The
subagent's output is captured in its own session log, but that is only visible
after the child settles.

This is a new capability, not a defect: no stated contract promises live
subagent status display.

## Evidence

- `lib/rpc.ml:102-103`: `subagent_count_event` emits only an active count.
- `lib/tui_state.ml:310-313`: `handle_subagent_count` updates a single integer
  `active_subagents` field.
- `lib/tui_state.ml:27`: the TUI state has `active_subagents : int` but no
  per-subagent detail.
- `lib/rpc.ml:390`: `/state` returns `activeSubagents` as a count only.
- `lib/subagent.ml`: subagent children run in separate processes; their tool
  calls and progress are not forwarded as events to the parent.

## Proposed design

Decide one of the following, keeping the display minimal:

1. **Single status line**: the TUI shows a one-line summary of each running
   subagent's current action (e.g. "subagent abc123: running tool shell").
   New events: `subagent_started`, `subagent_tool_call`, `subagent_settled`.
2. **Flag-based**: add a `/subagents` or `/activity` slash command that lists
   running subagents and their current action, without a continuous event
   stream.
3. **Event stream**: emit per-subagent events (`subagent_progress`,
   `subagent_tool_call`) and let the TUI subscribe to them.

Option 1 is the smallest change that addresses the visibility gap. Option 2
avoids continuous event noise. Option 3 is the most complete but adds the
most complexity.

Whichever is chosen, the mechanism must be documented in `project/SPEC.md`
with tests covering the new event or display behaviour.

## Non-goals

- No change to how subagent results are returned to the parent on settle;
  this item is only about live visibility during execution.
- No change to subagent timeout or cancellation behaviour.

## Related

None.
