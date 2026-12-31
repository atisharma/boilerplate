---
artifact_id: issue-2026-12-31-3
type: issue
version: 1
status: open
---

# ISSUE-2026-12-31-3: Add read, wait, and roles actions to the subagent tool
**Kind**: work
**Raised by**: 2026-12-31 conversation, following inspection of the `subagent` tool actions (`run`, `start`, `status`, `steer`, `cancel`)
**Decision needed**: no
**Closing condition**: the `subagent` tool accepts `read`, `wait`, and `roles` actions with the behaviour below, `project/SPEC.md` documents them, and tests cover each action; the secondary enhancements in the proposed change are also present

## The item

The `subagent` tool can launch, inspect, steer, and cancel children, but a parent that starts a child in the background has no direct way to read the child's transcript or block until it finishes without polling `status`.
Role names are likewise opaque until a spawn attempt fails.
This is not a defect: no stated contract promises `read`, `wait`, or `roles` actions, and the current `status` progress excerpt and the `session_*` recall tools cover part of the need indirectly.
The work is to make inspection and collection of child results a first-class part of the `subagent` tool rather than a two-step workaround through `sessionId` discovery.

## Evidence

- `project/SPEC.md:951-953` limits the `subagent` tool to `run`, `start`, `status`, `steer`, and `cancel`.
- `project/SPEC.md:958-961` states that `status` is process-scoped, the registry retains at most 16 children, and control directories are removed after terminal settlement or eviction, so a completed child's only remaining record is its persisted session.
- `project/SPEC.md:445-447` states that `session_list`, `session_search`, and `session_read` already cover subagent sessions.
- `project/SPEC.md:494-496` states that `session_read` reads raw entries via `Store.read`, not the compacted active context, excluding thinking, bounded per entry (16 KiB) and in total (1 MiB), with `entry_id` or `offset`/`limit` paging.
- `project/SPEC.md:80-82` defines named `[subagents.<name>]` roles, but no action exposes the configured set before a spawn.

## Proposed change

Implement in this order, each as a separate reviewed commit where practical.

1. **`read`** — select a child by `id` and read its transcript by reusing the `session_read` code path over the child's `sessionId`.
   Support a last-message view and paged entry reads (`entry_id` or `offset`/`limit`), plus a mode controlling whether tool calls and tool results are included.
   Preserve the `session_read` bounds, thinking exclusion, and truncation markers.
   The existing `status` excerpt stays a coalesced progress preview; `read` is the authoritative transcript view.
2. **`wait`** — block on a started child by `id` until it reaches a terminal state or a caller-supplied timeout expires, then return its terminal status and final reply.
   This replaces manual `status` polling loops for `start`-launched children.
3. **`roles`** — list configured named roles read-only, showing name, profile, thinking level, whether a tool allowlist is set, and whether a prompt file is set.
   Do not dump prompt contents or secret values by default.
4. **Secondary enhancements** — enrich `status` with last tool, turn count, queued steer count, last update time, and usage or cost when available; have `steer` confirm the queue position; allow `cancel` to record an optional reason on the terminal state.

Resume or restart of a finished child is out of scope until `read`, `wait`, and `roles` are reliable.

## Related

None.
