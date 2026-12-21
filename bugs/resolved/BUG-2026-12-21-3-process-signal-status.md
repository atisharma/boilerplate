# BUG-2026-12-21-3: Process signal status is decoded incorrectly
**Severity**: High — callers can receive an incorrect exit status
**Component**: `lib/process.ml`
**Discovered**: 2026-12-21 — fresh-eyes integration review
**Status**: RESOLVED 2026-12-21

**Symptom**
A command terminated by a signal can be returned as an ordinary positive exit status instead of the `Sys.command`-compatible status required by `Process.run`.

**Root cause**
`Process.run` negates the `Unix.WSIGNALED` payload. On this runtime the payload can already be negative, so negation produces a positive ordinary status.

**Fix directions**
Use the runtime-correct `Sys.command`-compatible conversion and add a direct `Process.run` signal-status regression test.

**Where**
`Process.run` in `lib/process.ml`; callers include `lib/tool.ml`.

**Resolution**
Implemented in commits `81bde95` and `09e2c65`: signal termination returns `255`, matching `Sys.command`, with an oracle-guarded regression test proving the signal branch executes.

**Verification**
`test_process` compares `Process.run` with `Sys.command` after asserting `Sys.command` returned `255`; focused test and full build, unit tests, sandbox tests, and diff checks pass on merged main integration `f84ebbf`.
