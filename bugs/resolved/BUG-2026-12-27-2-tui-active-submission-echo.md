# BUG-2026-12-27-2: queued TUI steer and follow-up text is not echoed

**Severity**: Medium - queued input disappears from the visible transcript
**Component**: `lib/tui.ml`, `lib/tui_state.ml`
**Discovered**: 2026-12-27 - reported by Ati
**Status**: RESOLVED 2026-12-27

**Symptom**
Submitting a message while generation is active sends a `steer` (Enter) or `follow_up` (Ctrl-F) request that the RPC server accepts and queues, but the TUI clears the editor without showing the submitted text in the transcript. The user sees no echo of the queued prompt until the session messages are reloaded.

**Root cause**
`Tui.submit` (`lib/tui.ml:335-371`) records the submission in `runtime.submissions` for rejection recovery, clears the editor, and does not add a transcript entry when `runtime.state.active` is true. `Tui.handle_submission_response` (`lib/tui.ml:138-155`) removes the submission on `success:true` without adding an entry, and the RPC server emits only assistant `message_update` events when draining the queue (`lib/rpc.ml:460-547`). Verified by code read and failing regression test before the fix.

**Fix directions**
Echo accepted active submissions as user transcript entries correlated by request id, while keeping rejected submissions restored to the editor without a phantom entry. Keep idle prompt behaviour unchanged.

**Where**
`lib/tui.ml` `submit`, `handle_submission_response`; `lib/tui_state.ml` `add_entry`; `test/test_tui.ml`.

**Resolution**
Commit `fix: echo accepted active TUI submissions` echoes accepted steer and follow-up text as a user transcript entry by request id.

**Verification**
`test_active_accepted_steer_and_follow_up_are_echoed` failed before the fix and passed after; `dune exec test/test_tui.exe`, `dune runtest`, and a local fresh-eyes review passed.
