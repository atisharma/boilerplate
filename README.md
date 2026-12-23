# Boilerplate

*Written with local models, because my boiler was broken and I needed the waste heat.*

A small OCaml agent CLI with file-backed JSONL sessions, Unix tools, sandboxed
execution, and local or remote OpenAI-compatible models.

The authoritative session is one JSONL file per session. Markdown is generated
only as a view. Skill discovery and existing pi JSONL sessions are read-only
inputs. A skill project attached with `--project` uses the normal project write
tools. Memory is writable only through the confined memory and scratchpad tools.

## Documentation

User documentation starts at [docs/index.md](docs/index.md).

- [Configuration](docs/configuration.md)
- [TUI and interactive use](docs/tui.md)
- [Tools, images, and context](docs/tools.md)
- [CLI and sessions](docs/cli.md)
- [Current scope](docs/scope.md)

`boilerplate.example.toml` documents every supported configuration key.

## Build and test

```sh
opam exec --switch=default -- dune build @all
cp _build/default/bin/main.exe ./boilerplate
opam exec --switch=default -- dune runtest --force
./test/sandbox_test.sh
python3 -m unittest discover -s scripts -p 'test_*.py'
python3 -m py_compile scripts/*.py
shellcheck sandbox.sh test/sandbox_test.sh
export EARS_LINT=/pi/nereus/skills/spec-authoring/scripts/ears-lint.py
python3 -I "$EARS_LINT" --strict SPEC.md
git diff --check
```

`EARS_LINT` is not set by the project. The export uses this workspace's
spec-authoring script path; adjust it if the skill is installed elsewhere.

Skill tests use checked-in frontmatter fixtures by default. To also validate a
local skill corpus, set `BOILERPLATE_SKILLS_CORPUS` to its root when running
`test_skills`; no external corpus is required by the default test suite.

The JSON dependency is `yojson` 3.0.0 (BSD-3-Clause), and URL parsing uses
`uri` 4.4.0 (ISC), installed in the default opam switch. The full-screen TUI
uses notty 0.2.3 and zed 3.2.3 from the same switch.
