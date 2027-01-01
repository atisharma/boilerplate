# BUG-2026-12-31-1: file tools fail on absolute paths with a misleading realpath error

**Severity**: Medium - file tools reject absolute workspace paths; the error message is misleading
**Component**: `lib/tools.ml` (`read_file`, `write_file`, and the other file tools)
**Discovered**: 2026-12-31 - found during a code review of the boilerplate project
**Status**: RESOLVED 2027-01-01

**Symptom**
The file tools succeed with a relative path but fail with an absolute path under the
workspace mount. Verified 2026-12-31:

- `read_file(path="sandbox.sh")` (relative) returns the file.
- `read_file(path="/workspace/sandbox.sh")` (absolute) fails with
  `read_file: /workspace: realpath /workspace: No such file or directory` (exit 125).
- `read_file(path="/workspace")` fails the same way.
- `write_file(path="/workspace/bugs/BUG-....md", ...)` fails with
  `read_file: /workspace/bugs: realpath /workspace/bugs: No such file or directory`
  (exit 125); the same failure occurs with a relative path under `bugs/` succeeding.

The error names the absolute path but does not explain that absolute paths are
unsupported in this context.

**Root cause**
`read_file` is dispatched in `lib/tools.ml:1961`. Absolute paths go through
`valid_tool_path` (`lib/tools.ml:723`) to `valid_absolute_mount_path`, which
canonicalizes the path with `Unix.realpath` (`canonical_path`, `lib/tools.ml:654-655`)
and, on failure, canonicalizes the parent directory. In the tool's mount namespace the
absolute workspace path is not resolvable, so `Unix.realpath` fails with ENOENT and the
error surfaces verbatim via `canonical_path`. Relative paths resolve against the tool's
workspace root and work. The mount-namespace aspect is inferred from the errors and has
not been independently verified.

**Where**
`lib/tools.ml` `read_file` dispatch (line 1961), `valid_tool_path` (line 723),
`valid_absolute_mount_path`, `canonical_path` (lines 654-655), `canonical_directory`
(lines 624-636).
