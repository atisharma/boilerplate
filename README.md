# Boilerplate

*Written with local models, because my boiler was broken and I needed the waste heat.*

Boilerplate is a terminal coding agent with a full-screen TUI, a line REPL,
and a JSONL RPC interface. It provides sandboxed tools, file-backed sessions,
subagents, skills, memory, and support for local or remote OpenAI-compatible
models. It is experimental, pre-1.0, and unversioned (no release tag yet);
not a hardened multi-user service.

The authoritative session is one JSONL file per session. Markdown is generated
only as a view. Skill discovery and existing pi JSONL sessions are read-only
inputs. A skill project attached with `--project` uses the normal project write
tools. Memory is writable only through the confined memory and scratchpad tools.

## Platforms and requirements

- **OS**: Linux only. BSD and other Unix-like systems are untested and
  unsupported; the sandbox wrapper assumes Linux Bubblewrap, procfs, and
  `nft` behaviour.
- **Build:** OCaml with Dune 3.19 or newer, opam, and the packages declared in
  `lib/dune`: `yojson`, `unix`, `uri`, `threads`, `zed`, `uucp`, and
  `notty.unix` (see the install commands under Build and test).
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
./boilerplate --session-dir ./sessions new demo
./boilerplate --session-dir ./sessions run demo local/model-name 'hello'
```

The default config path is `$XDG_CONFIG_HOME/boilerplate/config.toml`
(falling back to `$HOME/.config/boilerplate/config.toml`); use `--config FILE`
or `BOILERPLATE_CONFIG` to select another file, and `--models-path` /
`BOILERPLATE_MODELS` to select another registry. See
[docs/cli.md](docs/cli.md) and [docs/configuration.md](docs/configuration.md).

## Build and test

Create a switch (any name; `boilerplate` below) and install the `lib/dune`
packages, then build and test inside it:

```sh
opam switch create boilerplate 5.3.0
opam install --switch=boilerplate yojson unix uri threads zed uucp notty.unix dune
opam exec --switch=boilerplate -- dune build @all
cp _build/default/bin/main.exe ./boilerplate
opam exec --switch=boilerplate -- dune runtest --force
./test/sandbox_test.sh
python3 -m unittest discover -s scripts -p 'test_*.py'
python3 -m py_compile scripts/*.py
shellcheck sandbox.sh sandbox-network.sh test/sandbox_test.sh
git diff --check
```

If you already have a prepared switch, substitute its name for `boilerplate`
in the `opam exec` commands; the project does not assume a prepared default
switch.

Skill tests use checked-in frontmatter fixtures by default. To also validate a
local skill corpus, set `BOILERPLATE_SKILLS_CORPUS` to its root when running
`test_skills`; no external corpus is required by the default test suite.

The JSON dependency is `yojson` 3.0.0 (BSD-3-Clause), and URL parsing uses
`uri` 4.4.0 (ISC). The full-screen TUI uses `notty` 0.2.3 and `zed` 3.2.3.

## Documentation

User documentation starts at [docs/index.md](docs/index.md).

- [Configuration](docs/configuration.md): configuration, models, prompts,
  networking, mounts, skills, memory, and terminal settings.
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

For the system specification, see [SPEC.md](SPEC.md).
