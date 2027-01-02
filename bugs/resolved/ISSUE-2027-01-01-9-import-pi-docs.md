---
artifact_id: issue-2027-01-01-9
type: issue
version: 1
status: open
---

# ISSUE-2027-01-01-9: Document the `import-pi` CLI command
**Kind**: work
**Raised by**: 2027-01-01, request from Ati
**Decision needed**: no - `docs/cli.md` is the home; placement within it is the
implementer's choice
**Closing condition**: `docs/cli.md` documents `import-pi SOURCE_PATH NEW_ID` -
its purpose (migrate a pi session JSONL of version 1, 2, or 3 into a new
version-3 boilerplate session), that the source is opened read-only, and at
least one example in the CLI examples section; it links to `project/SPEC.md`
for the full contract

## The item

`import-pi` is a real CLI command but is undocumented in user-facing
documentation. It appears only in the contract (`project/SPEC.md`) and in code.
Sibling commands that clone or mutate sessions (`fork`, `rollback`, `compact`)
are documented in `docs/cli.md`; `import-pi` is not.

## Evidence

- `bin/main.ml:2033-2036`: `import-pi SOURCE_PATH NEW_ID` calls
  `Store.import_pi` and prints the new session path.
- `lib/cli_commands.ml:5`: `import-pi` is in `session_commands`.
- `lib/store.ml:1115` (`import_pi`), `lib/store.mli:306`, `lib/pi_migration.ml`:
  the migration implementation.
- `project/SPEC.md:1552, 1561, 1569, 2391`: the full contract - an explicit
  read-only source path, source versions 1/2/3, exclusive creation of a new id,
  source signature checks, and CLI-only (no RPC).
- `docs/cli.md`: zero occurrences of `import-pi`. The CLI examples section
  (lines 272-292) and the session layout section document `fork`, `rollback`,
  and `compact` but not `import-pi`. `README.md` and `AGENTS.md` also have no
  mention. `docs/cli.md` states that `--help` provides no per-command help, so
  there is no help text to update.

## Proposed change

Add an `import-pi` entry to `docs/cli.md`: a short paragraph in the session
layout section next to `fork`/`rollback`, plus a line in the CLI examples block,
for example:

```sh
./boilerplate --session-dir ./sessions import-pi /path/to/pi-session.jsonl imported-id
```

State that the source is opened read-only and link to `project/SPEC.md` for the
full migration contract.

## Non-goals

- No change to the command's behaviour and no change to `project/SPEC.md`; this
  item is documentation only.
- No per-command `--help` work; `docs/cli.md` states help is top-level only.

## Related

None.
