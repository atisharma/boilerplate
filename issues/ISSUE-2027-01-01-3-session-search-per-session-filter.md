---
artifact_id: issue-2027-01-01-3
type: issue
version: 1
status: open
---

# ISSUE-2027-01-01-3: Add per-session filtering to session_search
**Kind**: work
**Raised by**: 2027-01-01, carrying forward the last open recall item from
project/FEEDBACK.md, which is removed from the repository in the same change
set (an archive copy is kept outside the repository because the file was
gitignored and never committed)
**Decision needed**: no for adding the filter; the filter shape (single session
id versus a list, and whether workspace artifacts are included) is to be
specified in project/SPEC.md when the item is scheduled.
**Closing condition**: session_search accepts an optional session selector
restricting results to the named session or sessions, including subagent
sessions; project/SPEC.md documents the parameter; tests cover filtering,
interaction with the since and until bounds and with pagination, and the
diagnostic when the selector matches no sessions.

## The item

project/FEEDBACK.md (removed 2027-01-01) listed "search pagination or
per-session bounds" among possible improvements to session recall. Pagination
is now implemented (`limit` as page size 1..20 and 1-based `page`). Per-session
bounds are not: session_search takes query, mode, since, until, limit and page,
but no session selector, even though every result label already carries
`session:<id> entry=<id> offset=<n>`. Recovery across a large multi-session
index therefore requires filtering client-side over labels.

The other FEEDBACK.md items are already covered by the current contract and
needed no issue: session_read reads raw entries by entry_id, offset, limit or
tail with no whole-file size rejection (project/SPEC.md:494); the search index
contains rendered entries from every valid session JSONL regardless of file
size; compaction preserves raw history and changes only the model-visible
projection; and incomplete sources, artifact bounds and candidate caps are
reported on stderr with the `truncated` flag, so a zero-match page is
distinguishable from an incomplete search.

## Evidence

- project/SPEC.md, session_search contract: parameters query, mode, since,
  until, limit and page; result labels `session:<id> entry=<id> offset=<n>` and
  `workspace:<id>/<relative>:<line>`; diagnostics and `truncated` for incomplete
  sources.
- project/SPEC.md, session_read contract: raw entries via Store.read with
  entry_id, offset, limit and tail.
- .gitignore line 22 lists project/FEEDBACK.md; `git log -- project/FEEDBACK.md`
  is empty, so the file was never committed.

## Proposed change

1. Add an optional session selector to session_search, restricting both session
   entries and, if decided, workspace artifacts to the named session or
   sessions.
2. Specify the parameter and its interaction with since, until, limit and page
   in project/SPEC.md.
3. Tests: filtering to one session and to several sessions, interaction with
   time bounds and pagination, and the no-match diagnostic.

## Related

ISSUE-2027-01-01-1 (the session-scoped todo tool would retrieve its list
through session_read raw entries and session_search).
