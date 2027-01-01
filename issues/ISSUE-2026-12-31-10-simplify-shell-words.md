---
artifact_id: issue-2026-12-31-10
type: issue
version: 1
status: open
priority: low
---

# ISSUE-2026-12-31-10: Simplify or fix the custom shell_words parser in bin/main.ml
**Kind**: work
**Raised by**: 2026-12-31 review of simplification opportunities
**Decision needed**: no
**Closing condition**: the `shell_words` parser correctly handles backslash and quoting per shell semantics (or is replaced with a simpler, correct implementation), and `dune runtest --force` passes

## The item

`bin/main.ml` around line 1146 implements a custom `shell_words` parser (used for
`PAGER` parsing). A review pass flagged a suspected bug (unverified by the reviewer):
a backslash inside double quotes is dropped for every following character, whereas
shell semantics preserve it except before `$`, backtick, `"`, `\`, or newline.

## Evidence

- `bin/main.ml:1146`: custom `shell_words` implementation.
- The suspected backslash discrepancy is a scout claim, not independently verified;
  it is noted here as motivation, not as a confirmed defect.

## Proposed change

Either fix the backslash/quoting handling to match shell semantics, or simplify the
parser to a smaller, correct subset.
