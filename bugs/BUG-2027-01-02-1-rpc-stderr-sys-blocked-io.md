# BUG-2027-01-02-1: RPC child dies with `Sys_blocked_io` and closes the TUI session
**Severity**: High -- terminates the active TUI session
**Component**: `lib/rpc.ml`, `lib/tui.ml`, `bin/main.ml` (RPC transport)
**Discovered**: 2027-01-02 -- Ati reported the session closing after `RPC server closed the connection` and `RPC stderr: Sys_blocked_io`
**Status**: OPEN

**Symptom**
The TUI ends a session with the fatal error `RPC server closed the connection`
followed by `RPC stderr: Sys_blocked_io`. The message appeared during normal
use on 2027-01-02 and closed the session. No crash stderr was captured in
`/srv/boilerplate/logs/clawdia`, so this report comes from Ati's observation
plus source inspection.

**Root cause**
Verified mechanism of the two messages: the TUI spawns a persistent
`boilerplate rpc` child over JSONL pipes in `lib/rpc.ml`
(`open_connection_with_options`) and reads its stdout and stderr with
`Rpc.read_line_nonblocking` and `Rpc.read_error_nonblocking`. When stdout
reaches EOF, `lib/tui.ml:692-699` sets the fatal error to
`RPC server closed the connection` and appends `\nRPC stderr: ` plus the text
accumulated from the child's stderr pipe by `read_errors`
(`lib/tui.ml:710-722`). The same EOF string is emitted by
`Rpc.read_line` in `bin/main.ml:908` and `1098`.

`Sys_blocked_io` is an OCaml standard-library exception.
`/usr/lib/ocaml/stdlib.mli:109` defines it as "A special case of Sys_error
raised when no I/O is possible on a non-blocking I/O channel"; the runtime tag
is `SYS_BLOCKED_IO` in `/usr/lib/ocaml/caml/fail.h:41`. The RPC server's main
loop uses buffered `input_line stdin` (`lib/rpc.ml:1283-1296`), catches
exceptions, and returns `Error (Printexc.to_string exn)`, which the CLI prints
to stderr before exiting. The only `O_NONBLOCK` toggles in the repository are
`read_nonblocking` in `lib/rpc.ml:1058-1062` and tool-pipe setup in
`lib/process.ml:282-283`.

UNVERIFIED: which I/O channel in the `rpc` child encountered `O_NONBLOCK`,
and what sequence made it non-blocking. The exact failure needs a reproduction
or captured child stderr; no such record exists on this host.

**Fix directions**
Keep buffered stdio in the `rpc` child and pipe reads in the TUI from ever
meeting `O_NONBLOCK`, or use non-blocking-safe reads consistently wherever
`O_NONBLOCK` is set. Preserve full child stderr on exit so a recurrence is
diagnosable. Verify with a reproduction or stress test that runs prompt
streaming, tool output, and stderr together without EOF or `Sys_blocked_io`.

**Where**
`lib/tui.ml:692-699` (`read_rpc` EOF handling); `lib/tui.ml:710-722`
(`read_errors`); `lib/rpc.ml:1058-1062` (`read_nonblocking`);
`lib/rpc.ml:1283-1296` (`Rpc.serve` input loop); `bin/main.ml:908` and `1098`
(`Rpc.read_line`); `/usr/lib/ocaml/stdlib.mli:109`.

**Related**
Distinct from `BUG-2027-01-01-3-session-jsonl-invalid-utf8.md`, resolved in
commits `391a0e4` and `bc3fdd9`. That bug sent invalid UTF-8 in model
requests and produced HTTP 400; it did not cause an RPC EOF.

**Review verification 2027-01-02**
The descriptor-mode regression and the fatal-EOF stderr-drain regression pass.
The original `Sys_blocked_io` was not independently reproduced, so this report
remains open. Child stderr is retained in the bounded fatal-error buffer; no
separate persistent log was added without a destination and retention contract.
