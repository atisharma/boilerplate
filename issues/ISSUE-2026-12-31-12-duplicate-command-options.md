---
artifact_id: issue-2026-12-31-12
type: issue
version: 1
status: open
priority: low
---

# ISSUE-2026-12-31-12: Decide duplicate handling for command-specific options
**Kind**: work
**Raised by**: 2026-12-31 review of CLI parser behaviour
**Decision needed**: yes - should repeating a command-specific option be a usage error (like global options) or silently last-win?
**Closing condition**: the decision is made and duplicate handling is consistent across global and command options, with `dune runtest --force` passing

## The item

Global options such as `--config` and `--session-dir` raise `Usage` on duplicates
(`set_once`, per `project/SPEC.md:77`). Command-specific options such as `--id`,
`--provider-model`, `--models-path`, `--profile`, and `--thinking` instead silently
keep the last value: their parsers do `loop (Some value) ...`, overwriting any
previous value (`bin/main.ml:1285-1310` and `bin/main.ml:1360-1372`).

`project/SPEC.md:77` specifies duplicate handling for `--config`, `--session-dir`,
and `--network`, but is silent on command-specific options, so this is a design
decision rather than a contract violation.

## Evidence

- `bin/main.ml:1285-1310` and `bin/main.ml:1360-1372`: command options overwrite via
  `loop (Some value) ...`.
- `bin/main.ml` `set_once`: global options raise `Usage` on duplicate.
- `project/SPEC.md:77`: specifies duplicate handling for global options only.

## Proposed change

Decide whether command-specific options should also reject duplicates (for
consistency with global options) or document the last-win behaviour.
