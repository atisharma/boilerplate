---
artifact_id: issue-2027-01-01-6
type: issue
version: 1
status: open
---

# ISSUE-2027-01-01-6: Consider a separate `/cost` command instead of bundling cost in `/state`
**Kind**: work
**Raised by**: 2027-01-01, request from Ati
**Decision needed**: yes - whether cost usage gets its own slash command or stays bundled in `/state`
**Closing condition**: a decision is recorded (separate `/cost` command, or keep in `/state` with justification), and if a separate command is chosen, `project/SPEC.md` documents it and tests cover the new command

## The item

The `/state` slash command returns a large JSON response containing session
metadata, model information, token usage, cache hit rate, model call count,
and cost — all bundled together. Cost and token usage are a distinct concern
from session state: they change on every model call, while session metadata
changes far less often. Users who want to query cost should not need to parse
a large state response.

This is a design question, not a defect: the current behaviour is consistent
and documented, but a separate `/cost` command would give cost a focused
surface of its own.

## Evidence

- `bin/main.ml:1312-1314`: `/state` sends a `get_state` RPC request.
- `lib/rpc.ml:284-410`: `handle_get_state` returns session info, model info,
  token usage, cost totals, cache hit rate, model calls, active subagent count,
  and pending queue state in a single JSON object.
- `lib/rpc.ml:230-244`: `breakdown_fields` produces cost fields per breakdown
  (own, subagents, inclusive) alongside token counts.
- `lib/tui_state.ml:740`: `/state` is parsed as a `State` command.

## Proposed change

Decide one of:

1. Add a `/cost` slash command that returns a focused usage and cost response:
   own and inclusive totals, cost subtotal, per-model breakdown, cache hit
   rate, and model call count. Update `project/SPEC.md` and add tests.
2. Keep cost bundled in `/state` and record the justification (cost is part of
   session state; RPC clients can filter fields).

If option 1 is chosen, the `/cost` command should reuse the existing
`Usage_report` aggregation rather than introducing new computation.

## Non-goals

- No change to what `/state` returns; cost remains in `/state` regardless of
  the decision. The question is only whether a separate command is also
  warranted.

## Related

None.
