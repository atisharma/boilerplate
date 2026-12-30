# BUG-2026-12-27-4: skill_list summary count uses the offloaded excerpt

**Severity**: Low - incorrect tool-result summary
**Component**: `lib/tools.ml`, `lib/agent_loop.ml`
**Discovered**: 2026-12-27 - reported by Ati
**Status**: RESOLVED 2026-12-27

**Symptom**
A `skill_list` call that returns 79 skills produces the TUI replay summary
`skill_list count=9 (ok)`. The full catalogue is saved to a result file, but the
summary count describes only the inline excerpt.

**Root cause**
`Tools.offload_large_output` replaces `output.Tool.stdout` with a notice and
`large_output_excerpt` when the output exceeds `inline_output_threshold`
(`lib/tools.ml`). `Agent_loop.tool_result_summary` then calls
`catalogue_entry_count` on that replaced stdout (`lib/agent_loop.ml`), so it
counts only the excerpt's `- ` lines. Verified in the current session JSONL: the
stored tool result contains nine visible entries and `replaySummary` says
`count=9`, while the offloaded result file contains 79 entries.

**Where**
`lib/tools.ml` `offload_large_output`; `lib/agent_loop.ml`
`catalogue_entry_count`, `tool_result_summary`.

**Reproduction**
Call `skill_list` with more skills than the inline output threshold and inspect
the TUI summary together with the saved result file. The summary count matches
the excerpt rather than the full catalogue.

**Resolution**
Detailed `skill_list` results now include `skillCount` when the formatted
catalogue exceeds the inline output threshold. `Agent_loop` uses that original
count for replay summaries; ordinary summaries retain the existing output-based
count.

**Verification**
`test_offloaded_skill_list_summary_uses_full_catalogue` failed before the fix
with `count=13` for 80 skills and passed with `count=80` after the fix.
`dune build @all`, `dune runtest --force`, and `git diff --check` passed.
