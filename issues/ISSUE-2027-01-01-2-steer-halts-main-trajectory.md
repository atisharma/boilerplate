---
artifact_id: issue-2027-01-01-2
type: issue
version: 1
status: open
---

# ISSUE-2027-01-01-2: A steer during a run can halt the main task trajectory
**Kind**: work
**Raised by**: 2027-01-01, observed by Ati in boilerplate use: a side-comment or
modification sent during a run halts the main trajectory; the model answers the
steer and stops the original task.
**Decision needed**: no. Ati settled this on 2027-01-01: the todo tool from
ISSUE-2027-01-01-1 will be implemented, and prompt guidance will cover steer
behaviour. No additional agent-loop logic (no post-steer nudge) will be added.
**Closing condition**: after the todo tool and the prompt guidance land, a
test or a live observation shows that after a steer is handled the main task
resumes; if that cannot be shown, the item is explicitly accepted as-is with the
reason recorded in the closing commit.

## The item

While a run is active, RPC steer and follow_up commands (the TUI binds Enter to
steer and Ctrl-F to follow up) enqueue messages, at most 32 per queue. Between
turns the agent loop drains them as additional user turns inside the same run,
steering messages first and follow-ups only when steering is empty
(lib/steering.ml, drain in lib/agent_loop.ml). Subagent steer does the same for
one running child. Nothing in the loop instructs the model to resume the
previous task after the queued message is handled, so the model can answer the
steer and abandon the original task. Ati observed exactly this failure.

## Evidence

- lib/steering.ml (queues and drain), lib/agent_loop.ml (drain between turns),
  docs/tools.md (RPC steer and follow_up, subagent steer).
- project/SPEC.md states no resume contract for steered messages, so the
  behaviour violates no stated contract and belongs in issues/ rather than
  bugs/ under the boundary rule.
- The r/LocalLLaMA thread 1yyeep2
  (https://www.reddit.com/r/LocalLLaMA/comments/1yyeep2/) describes the same
  failure mode for NemoChonk Nano and reports that a todo tool fixed it for some
  users; other commenters disagree. Ati settled the remedy on 2027-01-01 as the
  todo tool plus prompt guidance.

## Proposed change

The todo tool (ISSUE-2027-01-01-1) plus prompt guidance telling the model to
resume the main task after handling a steer. No agent-loop changes.

## Related

ISSUE-2027-01-01-1 (session-scoped todo tool).
