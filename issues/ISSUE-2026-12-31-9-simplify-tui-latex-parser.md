---
artifact_id: issue-2026-12-31-9
type: issue
version: 1
status: open
priority: low
---

# ISSUE-2026-12-31-9: Reduce the custom LaTeX parser in lib/tui_latex.ml to a smaller supported subset
**Kind**: work
**Raised by**: 2026-12-31 review of simplification opportunities
**Decision needed**: no
**Closing condition**: the LaTeX renderer supports a smaller, well-tested subset with correct rendering for that subset, and `dune runtest --force` passes

## The item

`lib/tui_latex.ml` is a hand-rolled LaTeX parser/renderer. A review pass flagged
potential rendering issues (unverified by the reviewer): `parse_unknown` consuming only
one `{...}` argument (losing a second group's braces), `\left|`/`\right|` rendering as
literal `\|`, and `split_rows` leaving a `[3pt]` row-spacing argument as literal text.
There is no mature OCaml LaTeX-to-terminal library, but reducing the parser to a
smaller, well-tested subset would shrink the bug surface.

## Evidence

- `lib/tui_latex.ml`: custom parser (around 747 lines).
- The potential rendering issues above are scout claims, not independently verified;
  they are noted here as motivation for the simplification, not as confirmed defects.

## Proposed change

Define a smaller supported LaTeX subset (for example the common math commands and
environments the TUI actually needs) and render only that subset correctly, treating
unsupported constructs as plain text.
