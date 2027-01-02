---
artifact_id: issue-2027-01-01-11
type: issue
version: 1
status: resolved
---

# ISSUE-2027-01-01-11: Reset the terminal title on TUI exit
**Kind**: work
**Raised by**: 2027-01-01, request from Ati
**Decision needed**: no - add a `reset` function and call it during TUI cleanup;
whether to also reset after one-shot CLI title sets is a minor scope call
**Closing condition**: `Terminal_title.reset` exists in `lib/terminal_title.ml`
and is called during TUI cleanup in `lib/tui.ml` so the terminal window title
returns to empty (or the prior value) after `/quit`, Ctrl-D, or signal-driven
exit; tests cover the reset escape sequence

## The item

The TUI sets the terminal window title to the session name (or session id) via
an OSC 2 escape sequence, but never resets it on exit. After quitting the TUI,
the terminal title remains set to the last session name. The
`Terminal_title` module has only `set`; there is no `reset` or `clear`
function, and no reset call exists anywhere in the cleanup path.

## Evidence

- `lib/terminal_title.ml:76-84` (`set`): emits `\027]2;<title>\007` on stdout
  when stdout is a TTY. The module exports only `sanitize`, `title_prefix`,
  `compose`, and `set` (`lib/terminal_title.mli`) - no reset function.
- `lib/tui.ml:1200`: `Terminal_title.set options.id` on TUI startup.
- `lib/tui.ml:620-621`: `Terminal_title.set` on every state record, using the
  session name or id.
- `lib/tui.ml:1205-1221`: TUI cleanup after `event_loop` returns - releases
  the Notty terminal, closes the RPC connection, restores signals - with no
  title reset.
- `bin/main.ml:919-920` and `bin/main.ml:1447-1448`: one-shot CLI paths also
  call `Terminal_title.set` without a corresponding reset.

## Proposed design

1. Add `val reset : unit -> unit` to `lib/terminal_title.mli` and a
   `reset` function to `lib/terminal_title.ml` that emits an OSC 2 sequence
   with an empty title (`\027]2;\007`) under the same TTY/TERM guard as `set`,
   and clears the `last_title` ref so a subsequent `set` works again.
2. Call `Terminal_title.reset ()` in the TUI cleanup path in `lib/tui.ml`,
   alongside `Notty_unix.Term.release term` (around line 1214), so it runs on
   every exit route: `/quit`, Ctrl-D, signal-driven stop, and fatal error.
3. Decide whether one-shot CLI invocations in `bin/main.ml` (lines 919-920,
   1447-1448) should also reset; they exit immediately after setting the
   title, so the title lingers in those cases too. Either reset there as well
   or explicitly scope them out.
4. Add a test for the reset escape sequence following the existing test
   patterns for `terminal_title`.

## Non-goals

- No change to how titles are composed or sanitised; `set` behaviour is
  unchanged.
- No change to the RPC or session contracts.

## Related

None.

**Resolution**
TUI and terminal cleanup reset a previously set title. Reset is silent when no
title was set, and the pseudo-terminal regression test covers both cases.

**Verification**
- `dune exec test/test_tui.exe`
- `dune runtest --force`
