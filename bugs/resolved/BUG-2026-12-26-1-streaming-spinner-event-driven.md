# BUG-2026-12-26-1: the streaming spinner advances per event, not per time

**Severity**: Low (cosmetic)
**Component**: `lib/tui.ml`
**Discovered**: 2026-12-26 — reported by Ati during a streaming session
**Status**: RESOLVED 2026-12-26

**Symptom**
During generation the TUI spinner (`| / - \`) advances far faster than a
readable animation rate and looks hyperactive. The speed tracks the model's
token arrival rate rather than a fixed cadence.

**Root cause**
`spinner_step` advances the frame by one on every call and takes no time
argument (`lib/tui.ml:638-639`). The event loop calls it once per iteration
(`lib/tui.ml:755-758`), and iterations are driven by event readiness:
`Unix.select descriptors [] [] 0.2` plus `Notty_unix.Term.pending term` and
ready input, output and error descriptors (`lib/tui.ml:731-753`). While tokens
stream, the RPC output descriptor is ready on every batch, so the frame advances
once per batch instead of on a timer.

The mechanism is verified by reading the code at filing time; the animation rate
was not measured live. `lib/tui.ml` carries uncommitted changes from another
writer in this checkout, so the line numbers are working-tree numbers.

**Fix directions**
Advance the spinner frame on a monotonic clock deadline so the rate is bounded
and independent of event traffic, while keeping the existing frame sequence and
the inactive reset.

**Where**
`lib/tui.ml` `event_loop` and `spinner_step`; tests in `test/test_tui.ml`.

**Resolution**
`spinner_step` now takes `now` and `deadline` and advances only when the
0.12-second deadline is reached, returning the next deadline. `event_loop`
stores the deadline and caps `Unix.select` wait time against it while a
generation is active. Inactive generations reset to frame zero and deadline
zero.

**Verification**
`test_spinner_step_active_frames` and `test_spinner_step_inactive_reset` cover
the deadline gate, frame sequence, and reset; full `dune runtest --force`
passes.
