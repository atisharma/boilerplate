---
artifact_id: issue-2026-12-30-10
type: issue
version: 1
status: open
---

# ISSUE-2026-12-30-10: Return stats-only responses from write_file

**Kind**: work
**Raised by**: 2026-12-30 nanocoder assessment (conversation with Ati)
**Decision needed**: no; implementation unscheduled
**Closing condition**: Every successful `write_file` returns a bounded stats-only
confirmation naming created or overwritten plus line, character, and byte
counts, preserves the existing `wrote <path>: +<added>/<removed>` line and
validation warnings, never echoes file content, and passes tests with a
`project/SPEC.md` update.

## The item

Creating a new file with `write_file` currently returns an empty model-facing
tool result, and overwriting an existing file returns only a line delta. A
stats-only confirmation on every write states what happened and gives the
model a size check without echoing content it already supplied in the call
arguments. This is a contract addition rather than a defect:
`project/SPEC.md:84` defines the current line-delta confirmation and does not
promise a stats block.

## Evidence

- `lib/tools.ml:1982-1998` writes with `printf %s "$1" > "$2"`, which produces
  no stdout, then calls `append_write_confirmation`.
- `lib/tools.ml:1132-1139` appends `wrote <path>: +<added>/<removed>` only when
  `old_lines` is `Some`, which requires overwriting a readable existing file.
  A new file therefore returns empty stdout apart from any validation warnings.
- `lib/agent_loop.ml:722-737` already derives `bytes` and `+added/-removed`
  for the human-facing tool-result summary, so the counts are available.
- `project/SPEC.md:84` specifies the confirmation line and validator warnings.
- Prior art: Nano-Collective/nanocoder
  [docs/features/tool-output-conventions.md](https://github.com/Nano-Collective/nanocoder/blob/main/docs/features/tool-output-conventions.md),
  section "`write_file`". It returns no file content at all because the model
  supplied the content in the call arguments; the response carries only
  whether the file was created or overwritten, plus line, character, and
  estimated token counts.

## Proposed design

- Return one stats line on every successful `write_file`, stating
  `created` or `overwrote` and the line, character, and byte counts of the new
  content. Keep the existing `wrote <path>: +<added>/<removed>` line when the
  previous line count is known, and keep appending validation warnings as
  today.
- Never echo `content` in `Tool.stdout`, `Tool.stderr`, or persisted tool-result
  details.
- Update `project/SPEC.md:84` in the same commit, and extend tool tests for
  create, overwrite, validator warning, and absence of content echo.

## Non-goals

- No estimated token count in the first increment; byte and character counts
  are deterministic and need no tokenizer dependency.
- No change to `edit_file` confirmations.

## Related

None.
