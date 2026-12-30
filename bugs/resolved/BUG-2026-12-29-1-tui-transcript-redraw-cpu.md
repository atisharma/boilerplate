# BUG-2026-12-29-1: TUI reparsed the transcript on every spinner frame

**Severity**: Medium (CPU saturation during generation with large transcripts)
**Component**: `lib/tui.ml`, `lib/tui_view.ml`
**Discovered**: 2026-12-29 — reproduced while investigating generation CPU use
**Status**: RESOLVED 2026-12-29

**Symptom**
With a 349,155-byte session containing 100 assistant messages, the TUI main
thread sustained 86-89% CPU during generation. The RPC server threads remained
at 0.0% in the same run. The same transcript idle returned to low CPU after its
initial render.

**Root cause**
`spinner_step` requested a redraw every 0.12 seconds while generation was
active. `draw` called `Tui_view.transcript_lines`, which rendered every visible
entry; `Tui_markdown.render_with_style` reparsed each message with Cmarkit.

**Where**
`lib/tui.ml` `draw`; `lib/tui_view.ml` transcript and spinner rendering; focused
checks in `test/test_tui.ml`.

**Resolution**
`transcript_lines_cached` caches wrapped transcript entries by session, state
revision, thinking visibility, and width. `draw` retains that cache and supplies
the spinner; `transcript_lines_cached` appends the spinner fragment on timer
frames. The existing `transcript_lines` interface and output remain available.

**Verification**
The focused TUI suite and full `dune runtest --force` pass. New checks cover
cache reuse, session/revision/width/thinking/streaming invalidation, and spinner
updates. Repeating the
349,155-byte generation reproduction reduced the TUI average from 86-89% to 16%
initially and 6.2% after warm-up; RPC threads remained at 0.0%.

**Related**
`BUG-2026-12-26-1-streaming-spinner-event-driven.md` covers spinner cadence.
