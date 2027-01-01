---
artifact_id: issue-2026-12-31-13
type: issue
version: 1
status: open
priority: low
---

# ISSUE-2026-12-31-13: Decide and unify exit-code classification for option errors
**Kind**: work
**Raised by**: 2026-12-31 review of CLI parser behaviour
**Decision needed**: yes - should similar option errors share one exit code?
**Closing condition**: the exit-code classification for option errors is decided and implemented consistently, with `dune runtest --force` passing

## The item

Option errors in `bin/main.ml` are classified inconsistently. An invalid
`--thinking` value raises `Usage` (`bin/main.ml:1360-1363`), while an option that
requires a value but is given none returns `Error` (`bin/main.ml:1368-1370`). These
paths map to different exit codes (Usage to exit 2, Error to exit 1), so similar
option errors produce different exit codes.

`project/SPEC.md` does not specify exit codes, so this is a design decision rather
than a contract violation.

## Evidence

- `bin/main.ml:1360-1363`: invalid `--thinking` value raises `Usage`.
- `bin/main.ml:1368-1370`: option missing its value returns `Error`.
- `project/SPEC.md`: no exit-code specification found.

## Proposed change

Decide a consistent exit-code classification for option/usage errors and implement
it across the parsing paths.
