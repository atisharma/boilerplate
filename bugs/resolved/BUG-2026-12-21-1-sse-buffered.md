# BUG-2026-12-21-1: SSE output is buffered instead of streamed
**Severity**: High — RPC text deltas arrive only after generation completes
**Component**: `lib/model.ml`, `lib/process.ml`, `lib/rpc.ml`
**Discovered**: 2026-12-21 — fresh-eyes integration review
**Status**: RESOLVED 2026-12-21

**Symptom**
`Model.complete_detailed` waits for curl to finish writing the response file and only then parses it and calls `on_text_delta`. RPC `message_update` events therefore do not arrive incrementally despite the streaming interface.

**Root cause**
Curl output is redirected to a file through `Process.run`; the response is read and parsed only after the process exits. The callback is invoked during that final parse.

**Fix directions**
Parse curl output incrementally and emit text deltas as chunks arrive. Add a delayed-chunk timing test that distinguishes incremental delivery from end-of-response delivery.

**Where**
`Model.complete_detailed`, `Process.run`, and RPC `message_update` emission.

**Resolution**
Implemented in commit `ea79595`: `Process.run` supports a stdout pipe callback, the model layer parses SSE incrementally and preserves plain JSON handling, and curl runs with `--no-buffer` so real output is flushed to the pipe. Merged into the integration branch in `91e6ea9`.

**Verification**
A delayed-chunk regression test proves the first delta arrives before the curl process exits; the curl argument test pins `--no-buffer`. Focused tests and full build, unit suite, sandbox test, and diff checks pass on merged integration `91e6ea9`.
