# BUG-2026-12-27-3: replayed tool calls render three blank newlines

**Severity**: Medium - TUI replay spacing regression
**Component**: `lib/tui_view.ml`
**Discovered**: 2026-12-27 - reported by Ati
**Status**: RESOLVED 2026-12-27

**Symptom**
Reloading older sessions in the TUI spaced consecutive tool calls by three blank newlines, although new tool calls were unaffected.

**Root cause**
Replayed assistant tool-call messages contain an empty text block, which `Tui_state.handle_record` adds as an empty Assistant entry. `Tui_view.transcript_lines` rendered that entry as a blank line through cmarkit and also inserted the normal blank entry separator, producing multiple consecutive blank lines. Verified by a failing replay regression test.

**Fix directions**
Drop empty headerless transcript entries at render time without changing Tui_state, and omit the separator between consecutive tool results.

**Where**
`lib/tui_view.ml` `transcript_lines`, `test/test_tui.ml`.

**Resolution**
Commit `fix: remove extra blank lines between replayed tool calls` filters empty headerless entries while retaining Thinking/Error labels, and suppresses the blank separator between consecutive Tool_result entries.

**Verification**
`test_replayed_tool_call_entries_have_no_blank_separator` failed before the fix and passed after; `dune exec test/test_tui.exe`, `dune build`, `dune runtest --force`, `git diff --check`, and a local fresh-eyes review passed.
