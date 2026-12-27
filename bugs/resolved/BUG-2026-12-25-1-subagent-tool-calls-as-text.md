# Subagent model writes tool calls as text instead of invoking them

**Severity**: High
**Component**: `lib/tools.ml`
**Discovered**: 2026-12-25
**Status**: RESOLVED 2026-12-25

## Summary

The subagent model (`ninfer-jupiter/nemochonk-nano`) writes tool calls as plain
text in its response instead of actually invoking the tools. Subagent sessions
contain only 3 entries: the task, an assistant response with tool calls as
text, and usage data. No tools are ever executed.

## Environment

- Harness: boilerplate (commit d7bd843 or later)
- Model: `ninfer-jupiter/nemochonk-nano`
- Subagent action: `run` with `timeout_seconds: 600`

## Steps to reproduce

1. Call `subagent` with `action: "run"` and a task that requires tool use,
   e.g. "Read /workspace/lib/tui_markdown.ml and report its contents"
2. Observe that the subagent session has only 3 entries
3. Read the session log: the assistant response contains tool calls as text
   (e.g. `read_file{"path": "..."}`) rather than actual tool invocations

## Expected behavior

The subagent should invoke tools properly, execute them, and return results.
The session should contain multiple entries showing tool calls and responses.

## Actual behavior

The subagent writes tool calls as text in a single response and stops. No
tools are executed. The session has exactly 3 entries (user message, assistant
message with text tool calls, usage).

## Impact

Subagents are non-functional for any task requiring tool use. Only simple
tasks that don't need tools (e.g. "Reply with exactly: 'test'") work.

## Root cause

The Tools dispatcher collapsed an omitted `tools` argument to the empty
allowlist. `Subagent.execute_detailed_with_options` treats the empty list as
the legacy tool-less chat path, so the child model received no tool schemas
and could only write `read_file{...}`-style calls as text.

## Resolution

The Tools dispatcher now resolves omitted `tools` to all standard model-facing
tools except `subagent`: omitted inherits a role's explicit allowlist when the
role sets one, otherwise it uses that default. Explicit `tools=[]` remains
tool-less, and the public `Subagent.execute` compatibility path remains
unchanged. The schema description, `SPEC.md`, and docs were updated with the
new precedence.

## Verification

`test_subagent_default_tools_execute` issues a `write_file` call through a
default-tool child and asserts the file is written and the child request
exposes the default schemas. `test_subagent_no_role_empty_tools` pins explicit
`tools=[]`, and `test_subagent_start_default_tools` covers omitted `tools` with
background `start`. `test_subagent_role_profile_only` covers a role without a
`tools` field. `opam exec -- dune build @all`, `opam exec -- dune runtest
--force`, and `git diff --check` pass.
