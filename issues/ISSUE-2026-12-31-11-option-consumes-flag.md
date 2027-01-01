---
artifact_id: issue-2026-12-31-11
type: issue
version: 1
status: open
priority: low
---

# ISSUE-2026-12-31-11: Decide how a value-taking option handles a following flag
**Kind**: work
**Raised by**: 2026-12-31 review of CLI parser behaviour
**Decision needed**: yes - should a value-taking option followed by another flag report a usage error, or consume the flag as its value?
**Closing condition**: the decision is made and the parsing loops in `bin/main.ml` implement it consistently, with `dune runtest --force` passing

## The item

Value-taking options in `bin/main.ml` consume the next token unconditionally, even
when that token is another known flag. For example a global option followed by a
flag stores the flag as the option's value rather than reporting a usage error.
The behaviour is confirmed in the parsing loops (`bin/main.ml:213-265` for global
options, `bin/main.ml:1285-1310` and `bin/main.ml:1360-1372` for command options).

The SPEC does not state how a flag is consumed as a value, so this is a design
decision rather than a contract violation.

## Evidence

- `bin/main.ml:213-265`: parsing loops match `option :: value :: rest` and consume
  `value` without checking whether `value` is a known flag.
- `bin/main.ml:1285-1310` and `bin/main.ml:1360-1372`: same pattern for command
  options.

## Proposed change

Decide the intended behaviour (usage error on a flag-as-value, or consume as
value) and implement it consistently across global and command options.
