---
artifact_id: issue-2027-01-01-1
type: issue
version: 1
status: open
---

# ISSUE-2027-01-01-1: Add a session-scoped todo tool
**Kind**: work
**Raised by**: 2027-01-01, research session with Ati comparing the NemoChonk
Nano chat template and Mistral Vibe builtins with boilerplate conventions
**Source**: r/LocalLLaMA thread 1yyeep2, "Harnessing Mistral 5 Nano - A Perfect
Local Model", https://www.reddit.com/r/LocalLLaMA/comments/1yyeep2/ (315
upvotes, 81 comments at read time; the post states its claims are anecdotal and
not benchmarked). The post's central claim is that the model outsources task
tracking to a todo tool and stays on task across compactions only with it; one
commenter reports quit-early behaviour dropping from 12 of 66 runs to 0 of 66
with the tool.
**Decision needed**: no. Ati decided on 2027-01-01 that the todo tool will be
implemented, with no additional agent-loop logic. Scheduling is pending. When
the item is scheduled, the exact tool shape, statuses and scratchpad boundary
will be written into project/SPEC.md as the contract before any code changes.
**Closing condition**: a model-facing, session-scoped todo tool exists that
stores its list as durable session JSONL entries, so the list survives
compaction and remains retrievable through session_read raw-entry reads and
session_search; it supports reading and writing items with statuses; the
boundary with the memory-root scratchpad is documented and the two are not
mirrored; open items are carried into the compaction handoff brief under Goals
and Next Step; project/SPEC.md specifies the contract; tests cover persistence
across compaction and the scratchpad boundary.

## The item

Small local models can outsource task tracking to an external list instead of
holding the plan in revisable context. A commenter in the source thread put it
as: a harness is the record of the run, and a plan that lives only in the
model's context can be silently revised, while a written list can be checked
against. Boilerplate currently externalises task state in three places: the
scratchpad (memory-root-confined, cross-session, restricted to owned unresolved
items), the compaction handoff brief (Goals, Done and Working, Tried and
Rejected, Findings, Files and State, Next Step), and the session JSONL as the
durable record. There is no model-facing todo tool today. project/FEEDBACK.md
(removed from the repository on 2027-01-01) recorded that compacted conversation
history is not a reliable store for outstanding work, so any todo list must
live in raw session entries, not only in the compacted projection.

## Evidence

- docs/tools.md specifies the scratchpad contract and the compaction handoff
  brief headings; project/SPEC.md specifies session_read raw-entry reads
  (entry_id, offset, limit, tail) and that compaction preserves raw history and
  changes only the model-visible projection.
- The source thread reports both supporting and disagreeing experiences; the
  feature is harness-agnostic and does not assume any particular model.

## Proposed change

1. Tool: a todo read/write interface over a session-scoped list stored as
   session JSONL entries, with statuses (for example pending, in_progress,
   completed, cancelled) and a bounded list size.
2. Compaction: carry open items into the handoff brief under Goals and Next
   Step.
3. Boundary: the scratchpad stays the memory-root, cross-session checklist; the
   todo list is per-session; neither mirrors the other.
4. Tests: list persistence across compaction with raw-entry retrieval and the
   scratchpad boundary.

## Related

ISSUE-2027-01-01-2 (a steer during a run can halt the main task trajectory; the
todo list plus prompt guidance is the agreed remedy, with no additional
agent-loop logic). A structured question tool (ask_user_question) was a research
question in the same research and was not adopted; it has no tracker entry and
is not deferred.
