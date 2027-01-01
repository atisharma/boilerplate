---
artifact_id: issue-2026-12-30-8
type: issue
version: 1
status: open
---

# ISSUE-2026-12-30-8: Return bounded recovery evidence on failed edit_file matches

**Kind**: work
**Raised by**: 2026-12-30 nanocoder assessment (conversation with Ati)
**Decision needed**: no; implementation unscheduled
**Closing condition**: When `edit_file` finds zero occurrences of `oldText`, the
error names up to two candidate line ranges with exact `actualText` (or an
explicit `no_candidate` or `budget_exceeded` status), writes nothing, and tests
cover a near-match and an ambiguous match.

## The item

`edit_file` currently answers a failed exact match with the path alone, so the
agent must re-read the file before it can retry. Returning bounded evidence
about likely targets in the failed tool result removes that round-trip without
weakening exact-match semantics. This is a contract addition rather than a
defect: `project/SPEC.md:400` specifies exact matching and does not promise
recovery evidence.

## Evidence

- `lib/tools.ml:1226-1227` returns `oldText was not found in %s` when
  `count = 0`.
- `lib/tools.ml:1228-1232` returns only the occurrence count and an instruction
  when `count > 1` and `replaceAll` is false.
- The built-in prompt tells the agent to re-read the file and retry with the
  exact current text when `edit_file` fails with "Could not find the exact
  text".
- Prior art: Nano-Collective/nanocoder
  [docs/features/edit-recovery.md](https://github.com/Nano-Collective/nanocoder/blob/main/docs/features/edit-recovery.md).
  On a failed `string_replace` or `diff_edit`, it returns up to two candidate
  line ranges, a match category, difference notes, `actualText` with original
  indentation and line endings, `nextAction`, and a status of
  `candidate_found`, `ambiguous`, `no_candidate`, or `budget_exceeded`. Searches
  with fewer than 8 alphanumeric, `_` or `$` characters return `no_candidate`;
  the payload is capped at 3600 characters; ambiguous targets are reported
  rather than chosen. A failed call writes nothing, and a fuzzy edit is never
  applied.

## Proposed design

- Compute candidate evidence from the `original` text already read in
  `execute_edit_file`, with bounded comparison work, a 40-line candidate cap,
  and a total payload cap.
- Tolerate leading and trailing whitespace, blank lines, and LF/CRLF
  differences when locating candidates; keep matching case-sensitive. Report
  `ambiguous` instead of picking a target when two candidates fit.
- Preserve exact indentation and line endings in `actualText` so the retry can
  copy the text verbatim.
- Keep the failed call read-only and require the next call to match exactly and
  pass existing path and content validators.
- Add the failure payload to `project/SPEC.md` in the same commit, and add
  tests for near-match, ambiguity, generic short search, and budget cap.

## Non-goals

- No fuzzy edit application or automatic retry.
- `memory_edit` and `memory_forget` are outside this increment.

## Related

None.
