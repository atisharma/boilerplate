---
artifact_id: issue-2026-12-31-8
type: issue
version: 1
status: open
priority: low
---

# ISSUE-2026-12-31-8: Simplify the custom JSONL line reader in lib/jsonl.ml
**Kind**: work
**Raised by**: 2026-12-31 review of simplification opportunities
**Decision needed**: no
**Closing condition**: the line-splitting and offset-tracking logic is simplified while preserving the byte-offset and line-number semantics required by the session index source mapping, and `dune runtest --force` passes

## The item

`lib/jsonl.ml` is 105 lines of hand-rolled line-splitting with byte-offset and
line-number tracking, using Yojson to parse each line. The byte-offset and line-number
semantics are project-specific (they feed the session index source mapping), so the
parsing itself is not trivially replaceable with a library, but the line-splitting
logic could be simplified.

## Evidence

- `lib/jsonl.ml` (105 lines): custom `read_file_impl` with buffer-based line scanning,
  offset tracking, and a 16 MiB `max_line_bytes` limit.
- Yojson is already used to parse each line's JSON value.

## Proposed change

Simplify the line-splitting logic while keeping the offset/line-number semantics that
the session index depends on.
