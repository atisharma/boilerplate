# BUG-2026-12-31-2: --help is only recognised as the sole argument

**Severity**: Low - CLI help flag does not work as a pre-command flag
**Component**: `bin/main.ml` (`parse_global`)
**Discovered**: 2026-12-31 - verified by execution during review
**Status**: OPEN

**Symptom**
`boilerplate --help` exits 0 and prints usage, but `boilerplate --help run` exits 2
as an invalid command, and `boilerplate run --help` exits 1. Verified by execution
2026-12-31.

`project/SPEC.md:72` describes `--help` and `-h` as "top-level pre-command flags",
which implies they can precede a command; the implementation only accepts them as
the sole argument.

**Root cause**
`parse_global` in `bin/main.ml:191` matches `("--help" | "-h") :: []`, which only
matches when `--help` is the sole argument. With additional arguments it falls
through to `first :: rest`, calling `parse_command_globals` with `--help` as the
command, which is not a known command.

**Where**
`bin/main.ml:191` (`parse_global`), `project/SPEC.md:72`.
