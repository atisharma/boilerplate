---
artifact_id: issue-2026-12-31-5
type: issue
version: 1
status: open
priority: medium
---

# ISSUE-2026-12-31-5: Replace the custom CLI parser in bin/main.ml with Cmdliner
**Kind**: work
**Raised by**: 2026-12-31 review of simplification and library-replacement opportunities
**Decision needed**: yes - whether to add Cmdliner as a dependency, given the project's deliberately small dependency set (README lists the accepted packages)
**Closing condition**: the CLI is parsed with Cmdliner (or an equivalent mature library), all existing flags and behaviours are preserved, and `dune runtest --force` passes

## The item

`bin/main.ml` implements its own CLI parser (`parse_global`, `parse_command_globals`,
`global_scan`, `options_with_value`, `flags_without_value`, plus per-command parsers),
a few hundred lines of custom state machine. Cmdliner is the standard, mature OCaml
CLI library and would handle argument parsing, help, and usage errors.

## Evidence

The custom parser has confirmed bugs found during review:

- `--help` is only recognised as the sole argument (`bin/main.ml:191`); `--help run`
  exits 2 as an invalid command, and `run --help` exits 1.
- Value-taking options consume the next token even if it is a flag (`bin/main.ml:213-265`).
- Duplicate command options silently last-win, unlike global options which raise
  `Usage` via `set_once`.
- Exit-code classification is inconsistent (exit 1 vs exit 2 for similar errors).

Cmdliner is not currently a dependency (`lib/dune`, `bin/dune`, `dune-project`).

## Proposed change

Evaluate replacing the custom parser with Cmdliner, weighing the new dependency
against the confirmed bugs and the parser's complexity. If Cmdliner is rejected,
the confirmed parser bugs should be filed separately as bug files.
