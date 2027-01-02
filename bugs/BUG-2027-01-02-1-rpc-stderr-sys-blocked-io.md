# BUG-2027-01-02-1: RPC child dies with `Sys_blocked_io` and closes the TUI session
**Severity**: High -- terminates the active TUI session
**Component**: `lib/rpc.ml`, `lib/sandbox.ml`, `lib/process.ml`, `lib/subagent.ml`
**Discovered**: 2027-01-02 -- Ati reported the session closing after `RPC server closed the connection` and `RPC stderr: Sys_blocked_io`; recurred after a TUI restart
**Status**: OPEN

**Symptom**
The TUI ends a session with the fatal error `RPC server closed the connection`
followed by `RPC stderr: Sys_blocked_io`.
Ati saw it on 2027-01-02 and again after restarting the TUI.
No crash stderr was captured in `/srv/boilerplate/logs/clawdia`, so the report
comes from Ati's observation, the session record, and source inspection.
The deployed `/src/llms/boilerplate/boilerplate` binary was rebuilt at 09:36 UTC
and includes commit `b6b0d5d`, which removed the parent-side nonblocking toggles.

**Root cause**
Verified mechanism of the two messages: the TUI spawns a persistent
`boilerplate rpc` child over JSONL pipes in `lib/rpc.ml`
(`open_connection_with_options`) and reads its stdout and stderr with
`Rpc.read_line_nonblocking` and `Rpc.read_error_nonblocking`.
When stdout reaches EOF, `lib/tui.ml:692-699` sets the fatal error to
`RPC server closed the connection` and appends `\nRPC stderr: ` plus the text
accumulated from the child's stderr pipe by `read_errors`
(`lib/tui.ml:710-722`).
The RPC server's main loop uses buffered `input_line stdin`
(`lib/rpc.ml:1288-1304`), catches exceptions, and returns
`Error (Printexc.to_string exn)`, which the CLI prints to stderr before exiting.

`Sys_blocked_io` is an OCaml standard-library exception raised when no I/O is
possible on a non-blocking buffered I/O channel
(`/usr/lib/ocaml/stdlib.mli:109`).
The current RPC read path no longer toggles `O_NONBLOCK`: commit `b6b0d5d`
changed `Rpc.read_nonblocking` to `Unix.select` plus `Unix.read`, and the
deployed binary contains that implementation.

A remaining path exists through tool subprocesses.
`Sandbox` calls `Process.run` at `lib/sandbox.ml:332` without `~stdin`.
`Process.run` inherits the parent's stdin when no `stdin` argument is given
(`lib/process.ml:118-168`), so a tool child inherits the RPC child's stdin pipe
and shares its open file description.
If any tool process sets `O_NONBLOCK` on its stdin, the flag persists on the
shared file description and the RPC child's next `input_line stdin` raises
`Sys_blocked_io`.
The same inheritance exists in other non-interactive `Process.run` callers:
`lib/fetch.ml`, `lib/web.ml`, `lib/rerank.ml`, `lib/model.ml`, and
`bin/main.ml` (`search_sessions`).
`Subagent.spawn_child` also forks with the RPC child's stdin, stdout, and stderr
still open (`lib/subagent.ml:721-744`), so subagent tools inherit the same stdin
pipe.

UNVERIFIED: which tool process set `O_NONBLOCK` in the 11:15 recurrence.
The persisted session log shows only shell and memory commands before it.
Local checks of `ssh`, `scp`, `git`, `python3`, `timeout`, `bwrap`, and common
shell utilities did not set `O_NONBLOCK` on a shared stdin pipe.
The exact tool or external program that changed the flag is still unknown.

**Fix directions**
Prevent non-interactive tool and helper processes from inheriting the RPC
child's stdin, or give them an explicit `/dev/null` stdin, so they cannot
consume RPC commands or change the shared file description's flags.
Keep interactive pager stdin explicit where the CLI needs it.
Make the RPC server robust at startup to an inherited non-blocking stdin as a
defence in depth.
Consider isolating subagent fork children from the RPC stdio descriptors.
Add a regression test that runs a child through the tool path which sets
`O_NONBLOCK` on stdin, then verifies the RPC loop still reads the next JSON
request and stays alive.

**Where**
`lib/rpc.ml:1288-1304` (`Rpc.serve` input loop); `lib/sandbox.ml:332`
(`Process.run` tool invocation); `lib/process.ml:118-168` (`Process.run` stdin
inheritance); `lib/subagent.ml:721-744` (fork child stdio inheritance);
`lib/fetch.ml`, `lib/web.ml`, `lib/rerank.ml`, `lib/model.ml`,
`bin/main.ml:1637` (other `Process.run` callers).

**Related**
Distinct from `BUG-2027-01-01-3-session-jsonl-invalid-utf8.md`, resolved in
commits `391a0e4` and `bc3fdd9`.
Commit `b6b0d5d` fixed the parent-side `O_NONBLOCK` toggles but did not cover
shared stdin in child processes.
