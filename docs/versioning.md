# Versioning

The authoritative version lives in `VERSION` at the repository root; read that
file for the current release number. Dune generates `lib/version.ml` from it,
and the binary exposes it as `boilerplate --version`, the `version` field of
RPC `get_state`, and the `version` line of `/state` in the terminal and TUI.

## Scheme

Boilerplate uses semantic versioning, `MAJOR.MINOR.PATCH`, over a declared set
of compatibility surfaces. It stays in `0.MINOR.PATCH` until those surfaces are
stable. Before `1.0.0`, a MINOR bump may carry a breaking change; PATCH is
reserved for changes that alter no contract. From `1.0.0` onward, any breaking
change requires a MAJOR bump.

The compatibility surfaces are:

- the session JSONL header and entry schema;
- the RPC request, response, and event envelope;
- the TOML configuration keys and environment variables;
- the CLI commands and global flags;
- the model registry schema;
- the sandbox wrapper and network policy contract.

For a PATCH release, fix behaviour or change internals without altering any of
those surfaces. For a MINOR release, add a compatible feature or extend a
surface in a way existing clients can ignore. While `0.x`, bump MINOR for a
breaking change as well, and say so in the commit message and release tag.
For a MAJOR release, break one or more documented surfaces.

OCaml's module system makes strict SemVer harder than in languages with a
nominal API: adding a value to a module can break code that passes the module
as a functor argument. When a change could break a client, bump the version
rather than relying on callers to be unaffected.

Use `~` for prereleases (`0.2.0~beta1`, `0.2.0~rc1`). Opam orders versions
using Debian's rules, where `~` sorts before the release and `-` sorts after
it, so SemVer's `0.2.0-rc1` would rank above `0.2.0`.

## Separate data version

The integer `version` in a session JSONL header (currently `3`) is a data
format version, not the application version. Bump it only when the on-disk
session format changes in a way that requires migration or explicit
compatibility handling, and keep the existing reader path for older headers.

## Releasing

1. Update `VERSION` to the new number. No other file records the current version
   number.
2. Run `dune runtest --force` and rebuild `./boilerplate`.
3. Commit, then create an annotated tag `v<version>` matching `VERSION` with the
   release summary in the tag message.

Change history lives in `git log`; `project/SPEC.md` carries no changelog. When a bug
shows that a contract assumption was wrong, correct the affected requirement and
record the correction inline beside it.

If opam packaging is added later, derive the `(version ...)` field in
`dune-project` from `VERSION` instead of maintaining a second copy.
