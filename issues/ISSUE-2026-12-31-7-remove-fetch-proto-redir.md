---
artifact_id: issue-2026-12-31-7
type: issue
version: 1
status: open
priority: low
---

# ISSUE-2026-12-31-7: Remove the inert --proto-redir flag from fetch.ml
**Kind**: work
**Raised by**: 2026-12-31 review of simplification and code-removal opportunities
**Decision needed**: no
**Closing condition**: the `--proto-redir "=http,https"` argument is removed from the curl invocation in `lib/fetch.ml`, redirect rejection is unchanged (still via `--max-redirs 0`), and `dune runtest --force` passes

## The item

`lib/fetch.ml` around line 95 builds the curl invocation with
`--max-redirs 0 --proto-redir "=http,https"`. With `--max-redirs 0` no redirects are
followed (curl exits 47 on a redirect), so `--proto-redir` has no effect. It is dead
configuration.

## Evidence

- `lib/fetch.ml:95`: `"--max-redirs"; "0"; "--proto-redir"; "=http,https"`.
- Verified behaviour: with these arguments, curl exits 47 on a 301 and writes no
  output, so `--proto-redir` never takes effect.

## Proposed change

Remove the `--proto-redir "=http,https"` argument, leaving `--max-redirs 0` to reject
redirects.
