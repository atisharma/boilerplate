# BUG-2026-12-29-2: `/resume` was quadratic in entries per session

**Severity**: Medium (slow session selector with many or long sessions)
**Component**: `lib/session.ml`, `lib/tui_sessions.ml`
**Discovered**: 2026-12-29 — reported by Ati
**Status**: RESOLVED 2026-12-29

**Symptom**
`/resume` took several seconds to open the selector with many sessions. A
synthetic benchmark with 100 sessions of 1,000 entries took 6.14 seconds; 50
sessions of 2,000 entries took 12.10 seconds; 20 sessions of 4,000 entries took
19.11 seconds.

**Root cause**
`Tui_sessions.list` reads each full session and computes its display name.
`Session.parse_values` used list-based duplicate detection and parent-graph
validation, `validate_references` scanned entries for each reference, and
`Session.display_name` computed `active_path` twice. List scans inside
per-entry loops made these operations quadratic in entries per session.

**Where**
`lib/session.ml`: `parse_values`, `validate_parent_graph`,
`validate_references`, `walk`, `active_path`, `path_to`, and `display_name`.
The caller is `lib/tui_sessions.ml` `list`.

**Resolution**
Replaced list-based id, parent, cycle, and reference lookups with hash tables.
`display_name` now computes the active path once and derives both explicit and
first-user names from it. Error messages and selector behaviour are unchanged.

**Verification**
Focused `test_session`, `test_store`, and `test_tui` suites pass, and full
`dune runtest --force` passes. The same benchmark now takes 0.41 seconds for
100 sessions of 1,000 entries, 0.43 seconds for 50 of 2,000, and 0.36 seconds
for 20 of 4,000.
