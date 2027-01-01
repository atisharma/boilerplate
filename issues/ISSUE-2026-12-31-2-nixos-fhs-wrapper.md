---
artifact_id: issue-2026-12-31-2
type: issue
version: 1
status: deferred
priority: deferred
---

# ISSUE-2026-12-31-2: Support NixOS, presumably via a documented FHS wrapper
**Kind**: work
**Raised by**: 2026-12-31, following ISSUE-2026-12-31-1 (BSD core portability)
**Decision needed**: no for the presumption to be tested; if the FHS wrapper proves insufficient, dynamic tool resolution becomes the follow-up work
**Closing condition**: on a NixOS host, `dune build @all`, `dune runtest --force`, and `./test/sandbox_test.sh` pass and sandboxed tools run, using the documented FHS wrapper (no code change beyond documentation and the wrapper itself), or, if the wrapper does not suffice, the residual hard-coded paths are resolved dynamically and the same commands pass without an FHS layout

## The item

NixOS is Linux, so unlike BSD it needs no new isolation backend: Bubblewrap, procfs, `pasta`, and `nft` are all available, and the binary already builds there from an opam switch on the system compiler.
The only obstacle is that the source and tests hard-code FHS paths that NixOS does not provide by default.
An FHS wrapper (for example a `nix run` FHS environment, `nix-ld`, or bind mounts for the handful of paths in play) is presumed sufficient, because every hard-coded path is a well-known system utility rather than a Linux-only mechanism.
That presumption has not been verified, which is what this issue tracks.
This is not a defect: no stated contract promises NixOS support, and the current limitation is documented in `README.md`.

## Evidence

- `README.md:111-115` (NixOS section) states the build works but `dune runtest --force` fails because the source and tests hard-code `/bin/cat`, `/bin/sh`, `/usr/bin/timeout`, `/usr/bin/env`, `/bin/bash`, `/usr/bin/rg`, `/usr/bin/curl`, and `/usr/bin/pandoc`, and that the same paths affect sandbox and tool execution at runtime.
- Hard-coded paths in `lib/`: `/usr/bin/timeout` (`lib/sandbox.ml:321`, `lib/fetch.ml:79`, `lib/web.ml:801`, `lib/validation.ml:307`), `/usr/bin/curl` (`lib/fetch.ml:72`, `lib/web.ml:107`, `lib/rerank.ml:341`), `/usr/bin/pandoc` (`lib/fetch.ml:76`), `/usr/bin/rg` (`lib/tools.ml:945`), `/bin/cat` and `/bin/sh` (`lib/tools.ml:1980`, `lib/tools.ml:1813`, `lib/tools.ml:1993`), and `/usr/bin/env` plus `/bin/bash` (`lib/util.ml:117`).
- `sandbox.sh` binds `/usr`, `/lib`, `/bin`, and `/sbin` read-only into the sandbox and sets `PATH=/usr/bin:/bin`, so a wrapper that supplies those directories (with the utilities above) should cover both the host-side and sandboxed invocations.
- The test suite uses the same paths, including `/bin/sh` throughout `test/sandbox_test.sh`, `/bin/bash` at `test/sandbox_test.sh:385`, and an explicit `/usr/bin/curl` requirement at `test/sandbox_test.sh:436`.

## Proposed change

Not fully determined; verification comes first.

1. On a NixOS host, assemble the smallest FHS wrapper that supplies the paths listed above and run `dune build @all`, `dune runtest --force`, and `./test/sandbox_test.sh` inside it.
2. If all three pass, record the wrapper in `README.md` (replacing the current "requires supplying those paths" note with a concrete, copyable setup) and close this issue with no code change.
3. If any command still fails, fix only the residual hard-coded paths by resolving the tools through `PATH` or configuration, as in ISSUE-2026-12-31-1, and re-run the same three commands without the FHS layout.

## Related

ISSUE-2026-12-31-1 (BSD core portability) shares the dynamic-resolution fallback in step 3, but NixOS needs no procfs or timeout-mechanism work.
