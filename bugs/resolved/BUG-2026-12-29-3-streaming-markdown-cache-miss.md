# BUG-2026-12-29-3: Streaming deltas invalidate the transcript cache and re-parse all markdown

**Severity**: Medium — repeated full-transcript markdown parsing during generation; partial markdown can also flicker or misrender.
**Component**: `lib/tui_state.ml`, `lib/tui_view.ml`, `lib/tui_markdown.ml`
**Discovered**: 2026-12-29 — while reviewing when the TUI renders markdown.
**Status**: RESOLVED 2026-12-29

**Symptom**
Every non-empty assistant or thinking delta causes the next draw to re-render
the entire transcript and re-parse every visible assistant and thinking entry
as markdown. The work is not limited to the entry that changed, so a long
session pays the full Cmarkit parsing cost for its whole history on each
delta. The same partial text can also change appearance between deltas while
a code fence, table, or emphasis span is still incomplete.

**Root cause**
`Tui_state.add_or_append` calls `touch`, and `handle_message_update` calls
`touch` again, so each delta increments `state.revision`. The transcript
cache in `Tui_view.transcript_lines_cached` is all-or-nothing and keyed by a
single `revision`; any delta therefore misses the cache and calls
`transcript_entries_lines` for every entry. Unlike streaming `Tool_result`
entries, which use a plain `> ...` span, streaming `Assistant` and `Thinking`
entries fall through to `Tui_markdown.render_with_style`, which parses the
text with `Cmarkit.Doc.of_string` and wraps the result.

**Fix directions**
Render markdown only for finished entries. While an assistant or thinking
entry is streaming, display its sanitized, wrapped text as a plain span;
render it with `render_with_style` once the entry is finished. The finished
output should match the current finished-message output. A per-entry cache
keyed by entry identity, kind, text, streaming state, and width is a possible
longer-term alternative, but finish-only markdown addresses the partial-parse
churn directly. Throttling redraws may reduce the symptom, but it still
parses incomplete markdown and should not replace finish-only rendering.

**Where**
`lib/tui_state.ml` (`add_or_append`, `handle_message_update`,
`handle_message_end`, `handle_thinking`), `lib/tui_view.ml`
(`transcript_lines_cached`, `transcript_entries_lines`), `lib/tui_markdown.ml`
(`render_with_style`), `test/test_tui.ml`.

**Verification**
Add focused TUI checks showing that a streaming assistant or thinking entry
does not go through markdown rendering, that the same entry renders markdown
after it finishes, and that the existing cache reuse and invalidation checks
still pass. Run the full `dune runtest --force` suite before merging.

**Resolution**
Streaming Assistant and Thinking entries now use sanitized plain text instead
of Cmarkit. Finished entries retain the existing markdown rendering path.
Thinking entries are finished at assistant text, user message start, message
end, request errors, tool-call/result boundaries, and agent settlement. The
transcript cache and revision behaviour are unchanged.

**Verification**
Focused TUI regressions cover streaming plain text, finished markdown,
Thinking completion at each boundary, and multiline wrapping. Fresh-eyes
review approved the fix after two dispatch and test-coverage findings were
corrected. `test/test_tui.exe` and full `dune runtest --force` pass, and
`git diff --check` passes. The live TUI was not visually inspected.

**Related**
`bugs/resolved/BUG-2026-12-29-1-tui-transcript-redraw-cpu.md` fixed
reparsing on spinner frames by adding `transcript_lines_cached`; this bug is
the remaining delta-driven cache miss. `issues/ISSUE-2026-12-29-4-tool-call-elapsed-and-subagent-count.md`
covers streaming tool-result italics, not assistant or thinking markdown.
