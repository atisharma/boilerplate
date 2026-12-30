# BUG-2026-12-29-1: Malformed tool-call arguments abort the run instead of a recoverable tool error
**Severity**: Medium — one malformed tool call discards the whole response and aborts the turn; recoverable by re-prompting, no data loss.
**Component**: `lib/model.ml`
**Discovered**: 2026-12-29 — while comparing boilerplate tool-call parsing with pi after missed tool calls with the `ninfer-jupiter/nemochonk-nano` subagent model
**Status**: RESOLVED 2026-12-29

**Symptom**
A model response whose structured tool call has an `arguments` string that is
not valid JSON (for example `"not json"`, or raw control characters and
invalid escapes inside a string literal) fails the entire response parse with
"Invalid token". The run aborts as a model error: no tool calls execute,
including valid sibling calls in the same response, and any response text is
discarded. With small local models that occasionally emit malformed tool-call
JSON, a recoverable model mistake becomes a lost turn.

**Root cause**
`parse_tool_call` (lib/model.ml:1354) requires a string `arguments` field to
parse via `parse_document`, with no repair or fallback. `parse_response` parses
the whole `tool_calls` array with `map_result parse_tool_call`
(lib/model.ml:1416), so one malformed call fails the entire field and the
response. The tool loop binds the model call with `let*`
(lib/agent_loop.ml:1627-1634), so the parse error propagates and aborts the
run as a fatal model error. Verified by the existing test
`test_complete_detailed_parses_responses` in test/test_model.ml, which pins
`arguments: "not json"` to fail with "Invalid token". The link between nemochonk-nano's observed missed tool calls
and this parse path is UNVERIFIED — no live malformed response was captured.

For comparison, pi (clone at /scratch/nereus/pi, main as of 2026-12-29) handles
the same input differently: `parseToolCallArguments`
(packages/ai/src/utils/json-parse.ts:106) repairs malformed JSON string
literals and, when arguments still cannot be parsed, returns `arguments: {}`
with an `argumentsError`; `validateToolArguments`
(packages/ai/src/utils/validation.ts:55) surfaces that as a per-tool error and
the agent loop continues so the model can re-issue the call.

**Fix directions**
A tool call with malformed arguments JSON should be handled as an expected
input failure, not a fatal one: the call, or a repaired version of it, should
produce a failed tool result that the model can retry, and one bad call must
not abort the run or discard valid sibling calls. This matches the stated
contract in project/SPEC.md line 394 that failed tool executions return failed
tool results and the loop continues. Structurally invalid responses — missing
id, function, name, or arguments fields, a non-array `tool_calls`, empty ids or
names, duplicate ids — are rejected by `parse_tool_call` and
`validate_tool_calls` and must remain fail-closed; the existing pinned
structural-error tests in test/test_model.ml must be preserved. SPEC.md and any
tests affected by the arguments change need updating in the same commit.

**Where**
`lib/model.ml` (`parse_tool_call`, `parse_response`), `lib/agent_loop.ml`
(tool loop error propagation), `test/test_model.ml`
(`test_complete_detailed_parses_responses`).

**Resolution**
Malformed string-encoded `arguments` now produce an empty argument object plus a
per-call `argument_error`. The agent loop returns a failed tool result with exit
code 125 without executing that call, preserves response text and valid sibling
calls, and continues to another model turn so the model can retry. Structural
errors remain fatal. Buffered and streaming paths are covered, including split
fragments and a parser-to-loop regression.

**Verification**
Focused model and agent-loop tests, full `dune runtest --force`, and
`git diff --check` pass. A fresh-eyes review found no blocking defects; its
split-fragment and parser-to-loop coverage gaps were addressed. The live
`ninfer-jupiter/nemochonk-nano` correlation remains unverified because no live
malformed response was captured.

**Related**
BUG-2026-12-25-1 (subagent tool calls written as text) — same model, different
mechanism: missing tool schemas rather than parse strictness.
