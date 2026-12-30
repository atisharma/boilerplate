# BUG-2026-12-27-1: model requests do not retry transient transport failures

**Severity**: High - a transient connection reset aborts the turn
**Component**: `lib/model.ml`, `lib/agent_loop.ml`
**Discovered**: 2026-12-27 - reported by Ati from the TUI
**Status**: RESOLVED 2026-12-27

**Symptom**
On 2026-12-27 the TUI reported `error: model request failed with status 56: curl: (56) Recv failure: Connection reset by peer` against a remote model API. The turn aborted immediately and produced no model response.

**Root cause**
`Model.complete_detailed_with_config` treats any non-zero curl exit status as a terminal `Error` (`lib/model.ml:1349-1352`); curl exit 56 is a transport receive failure (the peer reset the connection), not an HTTP response. `Agent_loop` binds that result with `let* response = ...` (`lib/agent_loop.ml:1431-1438`) and propagates the error. The only retry branches after a response (`lib/agent_loop.ml:1445-1464`) handle output-limit and text-tool-call responses, not model-request failures. Verified by code read and five hermetic fake-curl regression tests; the original error was observed in the TUI.

**Fix directions**
Retry transient model-request failures with bounded backoff instead of aborting the turn. Define behaviour for a failure after partial streaming output so a retry does not duplicate or corrupt displayed or durable text, and keep non-transient failures fatal and cancellation responsive. Update the SPEC error contract if retry changes the stated abort behaviour.

**Where**
`lib/model.ml` `complete_detailed_with_config`; `lib/agent_loop.ml` model call and recovery branches; tests in `test/test_model.ml` and `test/test_agent_loop.ml`.

**Resolution**
Commit `fix: retry transient model request failures (BUG-2026-12-27-1)` retries transient curl failures up to three times with cancellable backoff before any streaming delta, and fails without retry after partial output.

**Verification**
Five fake-curl tests cover retry success and single durable turn, non-transient failure, HTTP 429 retry, exhausted retries, partial-output no-retry, and cancellation during backoff; `dune build`, `dune runtest`, `git diff --check`, and a local fresh-eyes review passed.

**Superseded 2026-12-28**: transient failures are now retried even after partial output. `Model.complete_detailed_with_config` retries every transient failure with cancellable backoff and reports each retry through the process-wide attempt-error listener; the RPC server emits a `request_error` event and clients end the current assistant message so the retried stream starts a new one. See branch `feature/model-retry-2026-12-28` and `project/SPEC.md`.
