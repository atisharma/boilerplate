# BUG-2027-01-02-2: Subagent timeout error omits resume hint
**Severity**: Medium -- agent may retry with a longer timeout instead of using the resume action
**Component**: `lib/subagent.ml`, `lib/tools.ml`
**Discovered**: 2027-01-02 -- Observed in session `tui-1798799783-11207-0` when a subagent call timed out and the model retried with a longer `timeout_seconds` instead of using `action: "resume"`
**Status**: FIXED-CODE

## Summary

When a blocking subagent call times out, the error message is
`subagent timed out: sessionId=<id>` (from `wait_child` in `lib/subagent.ml:661`)
or `subagent timed out` (from the background path at `lib/subagent.ml:868`).
Neither message mentions that the subagent can be resumed via the `resume`
action. The model only knows about resume from the tool schema description,
not from the error itself.

## Evidence

In session `tui-1798799783-11207-0`, entry 1283 made a `subagent` call with
`timeout_seconds: 600`. At entry 1284 the call returned
`subagent timed out [exit 125]`. At entry 1285 the model retried the same
call with `timeout_seconds: 900` instead of using `action: "resume"` with the
session ID from the error message. The retry succeeded.

The resume feature exists (`lib/subagent.ml` supports `action: "resume"` with
`resume_from` or `id`), but the timeout error gives no hint that it is
available.

## Suggested wording

Change the timeout error to include a resume hint, for example:

```
subagent timed out: sessionId=<id>. Resume with action "resume" and id "<id>" to continue from this session's transcript, or retry with a longer timeout_seconds.
```

For the background path:

```
subagent timed out. Use subagent status id=<id> to check progress, or action "resume" id=<id> to continue.
```

## Root cause

The timeout error strings at `lib/subagent.ml:661` and `lib/subagent.ml:868`
were written without considering that the subagent tool supports resuming a
timed-out session. The error includes the session ID (which is necessary for
resume) but omits the instruction to use it.
