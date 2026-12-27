# ISSUE-2026-12-27-2: compaction summary is large and old tool results remain verbatim

**Kind**: work
**Raised by**: 2026-12-27 session context analysis (Ati)
**Decision needed**: no
**Closing condition**: a long tool-heavy session compacts to a bounded structured handoff summary (explicit character or token ceiling), older tool results are reduced to short summaries with pointers, and assistant reasoning replay is preserved; tests cover the summary bound, repeated compaction, and tool-result compaction.

**The item**
Compaction produces a 79,822-character summary in the current session (about 20,000 tokens) that stays in context on every subsequent model call. `Compaction.summarize` (`lib/compaction.ml:131-167`) builds the draft from the last 15 user messages and the last 120 transcript messages, each clipped to 300 characters, and concatenates any previous summary. `handoff_prompt` asks the model for a concise brief but imposes no length bound or validation, and `finalize_summary` appends the recovery note without a cap. The deterministic fallback is also unbounded across repeated compactions because the previous summary is appended to the fresh extractive summary.

Separately, old tool results remain verbatim between compactions. Auto-compaction triggers only when estimated usage crosses the configured threshold (`auto_compact_percent`, default 85, optionally capped by `auto_compact_max_tokens`; SPEC lines 324-327), so a long session keeps every large tool result until the next compaction.

Assistant reasoning is excluded from compaction estimates and summaries (`SPEC.md:326`) and is replayed for reasoning models. Most models are trained on preserving reasoning, so this issue does not propose dropping it.

**Evidence**
- `/srv/boilerplate/sessions/nereus/srv-boilerplate-92dc4a76.jsonl`, entry 588: compaction summary is 79,822 characters; post-compaction context still carries 329,135 characters of tool results.
- `lib/compaction.ml:131-167`: `summarize` concatenates the previous summary with `[User Messages]` (last 15, 300-character clip) and `[Transcript]` (last 120, 300-character clip).
- `lib/compaction.ml:44-65`: `handoff_prompt` asks for a concise handoff but `handoff_request` and `finalize_summary` have no size ceiling.
- `SPEC.md:324-327`: compaction threshold and one-attempt rules; no summary length limit.

**Proposed change**
- Enforce a summary ceiling (for example 10 to 20 KiB) after the handoff rewrite and on the deterministic fallback; replace rather than concatenate previous summaries when the previous summary already exceeds the ceiling.
- Make the handoff summary structured and bounded (goals, done, rejected, findings, files/state, next step) with explicit truncation of long lists and paths.
- Compact older tool results between turns into one-line summaries (tool, exit status, key facts, full-output path), keeping recent turns verbatim. Keep assistant reasoning replay unchanged.
- Add tests for summary ceiling enforcement, repeated compaction growth, and old tool-result compaction.

**Related**
`ISSUE-2026-12-27-1` (tool output budget); `BUG-2026-12-27-1` (model request retry, unrelated).
