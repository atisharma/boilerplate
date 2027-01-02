# BUG-2027-01-01-4: Timed-out subagent cannot be resumed
**Severity**: High -- a 20-minute subagent run lost on timeout requires starting from scratch
**Component**: `subagent` tool (`start`, `wait`, `steer`, `read` actions)
**Discovered**: 2027-01-01 -- testing subagent timeout/resume behaviour
**Status**: RESOLVED 2027-01-02

**Symptom**
When a subagent started with `start` and a `timeout_seconds` deadline exceeds
that deadline, the child is killed with `status=timed_out`. The parent cannot
resume it:

- `steer` on a timed-out child fails with
  `subagent child is not running: <id>` (exit 125).
- `read` on a timed-out child returns zero raw entries -- the transcript is
  not accessible.
- `wait` on a timed-out child returns immediately with the same `timed_out`
  status and the same truncated `lastText`; it does not extend the deadline
  or continue the child.

The partial output is visible only in the `lastText` field of `status`/`wait`
responses, truncated at the point of timeout.

**Expected behaviour**
A timed-out subagent should be resumable. The parent should be able to extend
the deadline (for example, via a `resume` action or by re-issuing `wait` with
a new `timeout_seconds`) and have the child continue from its last message
with the additional time. This matters because subagent tasks can legitimately
take 20 minutes or more; losing all progress on timeout and requiring a fresh
start is a significant waste.

**Root cause**
The `timeout_seconds` on `start` sets the child's own deadline. When that
deadline passes, the child process is terminated. There is no mechanism to
revive a terminated child: the child's session state is not preserved for
resumption, `steer` only works on running children, and `read` returns no
entries for a timed-out child. The tool description for `wait` says it
"blocks until a tracked child finishes or the wait deadline passes" but does
not describe resuming a timed-out child.

**Reproduction**
1. `subagent start` with a task that takes longer than `timeout_seconds: 5`
   (for example, "Write out the numbers 1 to 200, each on a new line").
2. Wait 10 seconds, then `subagent status` -- shows `status=timed_out`.
3. `subagent steer` with any message -- fails with "not running".
4. `subagent read` -- returns zero entries.
5. `subagent wait` -- returns immediately with the same `timed_out` status.

**Fix directions**
Add a resume capability for timed-out children. Possible approaches:

1. Add a `resume` action to the `subagent` tool that takes a child id and a
   new `timeout_seconds`, revives the child from its last checkpoint, and
   continues execution.
2. Allow `wait` with a new `timeout_seconds` on a timed-out child to extend
   its deadline rather than returning immediately.
3. Preserve the child's session transcript on timeout so that `read` works
   and a resume can reconstruct state.

The bug report does not prescribe an implementation; any approach that lets
the parent resume a timed-out subagent with extra time is acceptable.

**Where**
`subagent` tool: `start` (timeout handling), `wait` (deadline), `steer`
(running-only check), `read` (transcript access for timed-out children).

**Related**
ISSUE-2027-01-01-7 (live subagent status display) touches subagent TUI
behaviour but is a separate concern.

**Resolution**
Timed-out child transcripts can be resumed with a fresh deadline and the source
child's effective configuration.

**Verification**
- `dune exec test/test_subagent.exe`
- `dune runtest --force`
