# BUG-2027-01-01-1: Nemochonk raw tool-call markup is persisted alongside structured calls
**Severity**: High -- tool calls can be missed and malformed markup can be persisted as assistant content
**Component**: `lib/agent_loop.ml`, `lib/model.ml`
**Discovered**: 2027-01-01 -- grep of `/srv/boilerplate/sessions/nereus/*.jsonl`
**Status**: RESOLVED 2027-01-01

**Symptom**
Session records contain native `[TOOL_CALLS]...[ARGS]` markup in assistant text alongside structured
`toolCall` parts. Some records have only text-form calls. Several raw JSON payloads are malformed;
others are valid JSON but were not executed as tool calls.

Examples from the session grep:

- `/srv/boilerplate/sessions/nereus/01a29d56-0271-7582-a357-2caeac90fad1.jsonl:163`
  (`e881e044`, `nemochonk-nano` via `ninfer-jupiter`): raw `edit` call, no structured parts;
  JSON parsing fails at character 1948.
- `/srv/boilerplate/sessions/nereus/01a2951d-67ba-753c-9513-4338a45fa267.jsonl:5816`
  (`ade51c37`, same model): raw `subagent` call, no structured parts; JSON parsing fails at
  character 1768.
- `/srv/boilerplate/sessions/nereus/01a29eb0-bf96-735b-9086-b8d5dd9ab0c0.jsonl:190`
  (`62131b4e`, same model): raw `read` call plus four structured read calls; the raw payload
  has an extra quote after `65` and fails parsing at character 332.
- `/srv/boilerplate/sessions/nereus/tui-1798754546-23963-0.jsonl:99,101,103`: raw `subagent`
  calls alongside one structured call per record. Line 101 contains three raw calls.
- `/srv/boilerplate/sessions/nereus/tui-1798622428-19012-0.jsonl:83`: raw `shell` call with
  a missing colon after `"command"`, alongside two structured parts.

Two older records also contain valid-JSON text-only calls with no structured parts:
`/srv/boilerplate/sessions/nereus/default-sub-0-ea6102.jsonl:3` and
`/srv/boilerplate/sessions/nereus/default-sub-0-5c98b1.jsonl:3`. Their usage records at line 4
identify `ninfer-jupiter/nemochonk-nano`.

**Root cause**
Verified client-side mechanism: `parse_response` reads message `content` and `tool_calls`
independently (`lib/model.ml:1392-1427`). `response_has_text_tool_call` returns false whenever
`tool_calls` is nonempty (`lib/agent_loop.ml:1162-1167`), so the text-retry branch is skipped for
mixed responses (`lib/agent_loop.ml:1691-1706`) and the response is persisted.

**UNVERIFIED:** whether NInfer or another upstream layer originally emitted both forms. The session
logs establish the persisted result, not the upstream origin. Text-only records may have exhausted
the three-recovery budget and are not used to claim a contract violation.

**Where**
`lib/model.ml:1392-1427`, `lib/agent_loop.ml:1162-1167` and `1691-1706`; recovery contract in
`project/SPEC.md:393`.

**Related**
`BUG-2026-12-25-1` (missing subagent schemas) and `BUG-2026-12-29-1` (malformed structured
arguments) are related but distinct mechanisms.
