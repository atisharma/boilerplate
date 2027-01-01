# BUG-2026-12-31-2: --help is only recognised as the sole argument

**Severity**: Low - CLI help flag does not work as a pre-command flag
**Component**: `bin/main.ml` (CLI parsing and argument normalisation)
**Discovered**: 2026-12-31 - verified by execution during review
**Status**: RESOLVED 2027-01-01

**Symptom**
`boilerplate --help` exits 0 and prints usage, but `boilerplate --help run` exits 2
as an invalid command, and `boilerplate run --help` exits 1. Verified by execution
2026-12-31.

`project/SPEC.md` describes `--help` and `-h` as accepted before or after a
command. In commit `9d9c800`, help after `rpc-client`, `search`, and `web-search`
could still be consumed as payload.

**Original root cause**
`parse_global` in `bin/main.ml:191` matches `("--help" | "-h") :: []`, which only
matches when `--help` is the sole argument. With additional arguments it falls
through to `first :: rest`, calling `parse_command_globals` with `--help` as the
command, which is not a known command.

**Where**
The original `parse_global` was replaced by Cmdliner. The remaining delimiter
cause is in `bin/main.ml` (`normalize_rpc_client_options`, `insert_delimiter`, and
the delimiter helpers); the help contract is in `project/SPEC.md`.

**Resolution**
The Cmdliner-based parser accepts help before or after commands. The
pre-normalisation layer leaves `-h` and `--help` un-delimited unless an explicit
`--` was supplied. This fixes the remaining delimiter cause in
`normalize_rpc_client_options` and `insert_delimiter`.

**Verification**
`test_cli` covers `--help` and `-h` for `rpc-client`, `search`, and `web-search`,
including help after a payload. `dune build` and `dune runtest --force` pass.
