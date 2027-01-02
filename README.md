# Boilerplate

*Written with local models, because my boiler was broken and I needed the waste heat.*

Boilerplate is a terminal coding agent with a full-screen TUI, a line REPL,
and a JSONL RPC interface. It provides sandboxed tools, file-backed sessions,
subagents, skills, memory, and support for local or remote OpenAI-compatible
models. It is experimental and pre-1.0 (see [docs/versioning.md](docs/versioning.md)
for the version scheme and `VERSION` for the current release); not a hardened
multi-user service.

The authoritative session is one JSONL file per session. Markdown is generated
only as a view. Skill discovery and existing JSONL sessions are read-only
inputs. A skill project attached with `--project` uses the normal project write
tools. Memory is writable only through the confined memory and scratchpad tools.

## Platforms and requirements

- **OS**: Linux only. BSD and other Unix-like systems are currently untested and
  unsupported; the sandbox wrapper assumes Linux Bubblewrap, procfs, and
  `nft` behaviour.
- **Build:** OCaml with Dune 3.19 or newer, opam, and the packages declared in
  `lib/dune`: `base64`, `yojson`, `uri`, `zed`, `uucp`, `notty-community` (which
  provides `notty-community.unix`), `cmarkit`, `yaml`, `otoml`, and `sqlite3`.
  YAML uses `ctypes`, `bos`, `fmt`, `logs`, `fpath`, and `rresult`. `unix` and `threads`
  are standard OCaml libraries supplied with the compiler (see the install
  commands under Build and test).
- **Sandboxed execution:** Bubblewrap (`bwrap`) and standard Unix utilities.
- **Filtered network modes:** `pasta` and `nft` are required for `loopback`,
  `lan`, and `public`. The default `off` and unrestricted `all` modes do not
  use them.
- **Web fetching:** `/usr/bin/curl`, `/usr/bin/pandoc`, and `/usr/bin/timeout`.
- **Interactive interfaces:** the TUI requires a TTY and an ANSI `TERM`.
- **Tests:** Python 3 for script tests; `shellcheck` is optional for the
  documented shell checks.

## Quickstart

Build first (see Build and test below), then copy the example configuration
to the default config path and the example model registry next to the
checkout, and edit both to name your provider and model:

```sh
mkdir -p "${XDG_CONFIG_HOME:-$HOME/.config}/boilerplate"
cp boilerplate.example.toml "${XDG_CONFIG_HOME:-$HOME/.config}/boilerplate/config.toml"
cp models.example.json ./models.json
```

In `config.toml`, uncomment `[models] registry = "./models.json"` and set
`default = "local/model-name"` (or a named `[profiles.default]`), matching
the `providers` entry and model `id` in `models.json` (the example uses a
`local` provider at `http://127.0.0.1:8000/v1`; change its `baseUrl` and
`apiKey` to your server). Then run one command:

```sh
boilerplate --session-dir ./sessions new demo
boilerplate --session-dir ./sessions run demo local/model-name 'hello'
```

The default config path is `$XDG_CONFIG_HOME/boilerplate/config.toml`
(falling back to `$HOME/.config/boilerplate/config.toml`); use `--config FILE`
or `BOILERPLATE_CONFIG` to select another file, and `--models-path` /
`BOILERPLATE_MODELS` to select another registry. See
[docs/cli.md](docs/cli.md) and [docs/configuration.md](docs/configuration.md).

## Build and test

Create a switch (any name; `boilerplate` below) and install the OCaml packages
used by the library and executable, then build and test inside it:

```sh
opam switch create boilerplate 5.3.0
opam install --switch=boilerplate base64 yojson uri cmdliner zed uucp notty-community cmarkit yaml otoml ctypes bos fmt logs fpath rresult dune sqlite3
opam exec --switch=boilerplate -- dune build @all
# Install with: ./install.sh [PREFIX]
# Or run directly: opam exec --switch=boilerplate -- dune exec bin/main.exe -- <args>
opam exec --switch=boilerplate -- dune runtest --force
./test/sandbox_test.sh
python3 -m unittest discover -s scripts -p 'test_*.py'
python3 -m py_compile scripts/*.py
shellcheck sandbox.sh sandbox-network.sh test/sandbox_test.sh
git diff --check
```

The `sqlite3` opam package requires the system `libsqlite3` and `pkg-config`
at build time; install the SQLite development files (commonly
`libsqlite3-dev`) and `pkg-config`. At runtime, the system `libsqlite3` must
be built with FTS5 enabled for session search.

If you already have a prepared switch, substitute its name for `boilerplate`
in the `opam exec` commands; the project does not assume a prepared default
switch.

### NixOS

With OCaml and opam available in the environment, use the system compiler and
install the OCaml dependencies from opam rather than nixpkgs:

```sh
opam switch create boilerplate ocaml-system
opam install --switch=boilerplate base64 yojson uri cmdliner zed uucp notty-community cmarkit yaml otoml ctypes bos fmt logs fpath rresult dune sqlite3
opam exec --switch=boilerplate -- dune build @all
# Install with: ./install.sh [PREFIX]
# Or run directly: opam exec --switch=boilerplate -- dune exec bin/main.exe -- <args>
```

`notty-community` declares `ocaml >= 4.08.0` with no upper bound, so no older
compiler switch is needed; this build is verified with OCaml 5.4.1. Opam
supplies `cmarkit` 0.4.0 (nixpkgs provides 0.3.0) and `notty-community`
(nixpkgs removed the unmaintained `notty` package). The repository already
declares `notty-community.unix`, so no library rename is needed at build time.

Building the binary works on NixOS, but `dune runtest --force` fails because
the source and tests hardcode FHS paths, including `/bin/cat`, `/bin/sh`,
`/usr/bin/timeout`, `/usr/bin/env`, `/bin/bash`, `/usr/bin/rg`, `/usr/bin/curl`,
and `/usr/bin/pandoc`. The same paths affect the sandbox and tool execution at
runtime. Running the tests or the sandboxed tools on NixOS requires supplying
those paths through an FHS-compatible environment, or changing the code to
resolve them dynamically.

Skill tests use checked-in frontmatter fixtures by default. To also validate a
local skill corpus, set `BOILERPLATE_SKILLS_CORPUS` to its root when running
`test_skills`; no external corpus is required by the default test suite.

CLI parsing uses `cmdliner`. The JSON dependency is `yojson` 3.0.0
(BSD-3-Clause), and URL parsing uses `uri` 4.4.0 (ISC). Base64 encoding and
decoding use `base64` 3.5.2 (ISC). The
full-screen TUI uses `notty-community` 0.2.4, `zed` 3.2.3, and `cmarkit` 0.4.0
(ISC). YAML frontmatter parsing uses `yaml` 3.2.0 (ISC), with `ctypes`, `bos`,
`fmt`, `logs`, `fpath`, and `rresult` supplied by opam. TOML parsing uses
`otoml` 2.0.0 (MIT), which implements TOML 1.0.0 (not 1.1).

## Documentation

- [Contributing](CONTRIBUTING.md): contributor workflow and AI-assisted
  contribution responsibilities.

User documentation starts at [docs/index.md](docs/index.md).

- [Configuration](docs/configuration.md): configuration, models, prompts,
  networking, mounts, skills, memory, and terminal settings.
- [Deployment](docs/deployment.md): install the binary, wrapper, and
  documentation into a stable prefix.
- [Security](docs/security.md): sandbox boundaries, network policy, secrets,
  credentials, and safe operating guidance.
- [TUI and interactive use](docs/tui.md): full-screen TUI, REPL, keybindings,
  steering, and cancellation.
- [Tools, images, and context](docs/tools.md): tools, compaction, memory,
  sessions, and web access.
- [CLI and sessions](docs/cli.md): session layout, project attachment, command
  examples, and failures.
- [Current scope](docs/scope.md): implemented features, deferred work, and
  limits.

`boilerplate.example.toml` documents every supported configuration key.

For the system specification, see [SPEC.md](project/SPEC.md).
