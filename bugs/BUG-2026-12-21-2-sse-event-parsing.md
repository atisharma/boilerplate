# BUG-2026-12-21-2: SSE event framing and metadata are misparsed
**Severity**: High — valid model streams can be rejected
**Component**: `lib/model.ml`
**Discovered**: 2026-12-21 — fresh-eyes integration review
**Status**: OPEN

**Symptom**
A stream beginning with `event:` or `id:` metadata is treated as a non-stream response. Multi-line SSE event data is also parsed one line at a time instead of as one event payload.

**Root cause**
`is_stream_body` requires the first meaningful line to start with `data:`. `parse_stream_response` handles each line independently and has no event-boundary or multi-line data accumulation.

**Fix directions**
Implement SSE event framing, including metadata and blank-line boundaries and multi-line data accumulation. Add coverage for metadata-first streams and multi-line payloads.

**Where**
`is_stream_body` and `parse_stream_response` in `lib/model.ml`.
