---
artifact_id: issue-2026-12-31-1
type: issue
version: 1
status: deferred
priority: deferred
---

# ISSUE-2026-12-31-1: Make the OCaml core portable so an operator-supplied sandbox wrapper works on BSD
**Kind**: work
**Raised by**: 2026-12-31 discussion of the `README.md` Linux-only platform note
**Decision needed**: no for core genericity; the BSD used for verification (FreeBSD is the natural target, with jail/VNET) is to be settled when this is scheduled
**Closing condition**: the core builds and `dune runtest --force` passes on a BSD host using an operator-supplied `sandbox.wrapper`, with no `/proc` reads, no hard-coded GNU `timeout`, and no hard-coded FHS tool paths in `lib/`; the `off` and `all` network modes work through that wrapper, and filtered modes either work through a BSD network backend or are documented as unavailable on that platform

## The item

`README.md` states Linux-only support because the sandbox wrapper assumes Bubblewrap, procfs, and `nft`.
That is accurate for the shipped `sandbox.sh` and `sandbox-network.sh`, and those wrappers are not the point of this issue: an operator can write a BSD wrapper (for example FreeBSD `jail`) and select it with `sandbox.wrapper` / `BOILERPLATE_SANDBOX`.
The core should not block that.
Today `lib/` still assumes Linux in three places, so a BSD wrapper alone would not be enough.
This is not a defect: no stated contract promises BSD support, and the current Linux behaviour is as specified in `project/SPEC.md`.

## Evidence

- Process-tree termination reads procfs directly: `lib/cancel.ml:24` (`/proc/<pid>/task/<pid>/children`), `lib/cancel.ml:54` and `lib/cancel.ml:76` (`/proc/<pid>/stat` for process group and liveness), `lib/sandbox.ml:470` and `lib/subagent.ml:235` (zombie state).
  These degrade to empty/`None` when procfs is absent, and isolated `setsid` children have a process-group fallback, but ordinary `Process.run` children share the server process group, so their descendants are missed on cancel and timeout.
- `lib/docs.ml:62` reads `/proc/self/exe` but already falls back to `Sys.executable_name` and a `PATH` search, so it is a model for the other sites.
- GNU `timeout` is hard-coded as `/usr/bin/timeout --kill-after=5` in `lib/sandbox.ml:321`, `lib/fetch.ml:79`, `lib/web.ml:801`, and `lib/validation.ml:307`, and `lib/process.mli:7` documents GNU `timeout` as the timeout mechanism.
  FreeBSD does not ship GNU `timeout` in the base system.
- Tool paths are hard-coded to FHS locations: `/usr/bin/curl` (`lib/fetch.ml:72`, `lib/web.ml:107`, `lib/rerank.ml:341`), `/usr/bin/pandoc` (`lib/fetch.ml:76`), `/usr/bin/rg` (`lib/tools.ml:945`), `/bin/cat` and `/bin/sh` (`lib/tools.ml:1980`, `lib/tools.ml:1813`, `lib/tools.ml:1993`), and generated shell snippets calling `/usr/bin/awk`, `/usr/bin/sed`, `/usr/bin/wc`, `/usr/bin/tail`, and `/usr/bin/head` (`lib/tools.ml:1755-1790`).
- The shipped wrappers are Linux-only by construction: `sandbox.sh` builds a `bwrap --unshare-all` invocation binding `/usr`, `/lib`, `/bin`, `/sbin`, and `/proc` and setting `PATH=/usr/bin:/bin`; `sandbox-network.sh` installs `nft inet filter` rules inside a `pasta` namespace.
  Both are out of scope here beyond what an operator wrapper must be able to replace.

## Proposed change

Not fully determined; the approach is a design decision at scheduling time.
The genericity targets are:

1. Replace procfs descendant and liveness discovery with a portable mechanism, or isolate every child in its own process group so the existing group fallback is sufficient, and keep a procfs fast path only when it exists.
2. Replace the hard-coded `/usr/bin/timeout` dependency with an in-process timeout or a configurable timeout command, preserving `--kill-after` semantics (TERM, then KILL after a grace period).
3. Resolve external tools (`curl`, `pandoc`, `rg`, `cat`, `sh`, `awk`, `sed`, `wc`, `tail`, `head`) through `PATH` or configuration instead of absolute FHS paths, and use only POSIX shell features in generated snippets.
4. Confirm `dune build @all` and `dune runtest --force` on BSD with an operator-supplied wrapper, and update `README.md` and `docs/configuration.md` to state which modes the operator wrapper must provide.

## Related

None. `README.md` platform note (Linux only, Bubblewrap/procfs/`nft`) is the motivating statement.
