---
artifact_id: issue-2026-12-31-6
type: issue
version: 1
status: open
priority: low
---

# ISSUE-2026-12-31-6: Remove the vestigial BOILERPLATE_SANDBOX_SECRETS_MOUNTS wrapper environment variable
**Kind**: work
**Raised by**: 2026-12-31 review of simplification and code-removal opportunities
**Decision needed**: no
**Closing condition**: the wrapper-facing `BOILERPLATE_SANDBOX_SECRETS_MOUNTS` environment variable is removed from `lib/sandbox.ml`, no consumer reads it, secrets remain mounted via `READ_ONLY_MOUNTS`, and `dune runtest --force` passes

## The item

`lib/sandbox.ml` sets `BOILERPLATE_SANDBOX_SECRETS_MOUNTS` in the sandbox wrapper
environment (around line 294-296) as a JSON array. `sandbox.sh` never reads this
variable; secrets are folded into `READ_ONLY_MOUNTS` (line 291) instead, which the
wrapper does read. The variable is therefore write-only for the wrapper, and it also
introduces a format inconsistency (JSON for `SECRETS_MOUNTS`, newline-separated for
`READ_ONLY_MOUNTS` and `READ_WRITE_MOUNTS`) that I flagged separately in the review.

## Evidence

- `lib/sandbox.ml:294-296` writes `BOILERPLATE_SANDBOX_SECRETS_MOUNTS` to the wrapper
  environment.
- `sandbox.sh` contains no reference to `SECRETS_MOUNTS`.
- `lib/sandbox.ml:291` folds secrets into `READ_ONLY_MOUNTS`, which `sandbox.sh:215`
  reads.

## Proposed change

Remove the wrapper-facing `BOILERPLATE_SANDBOX_SECRETS_MOUNTS` assignment from
`lib/sandbox.ml`. Keep the config-level `sandbox.secrets_mounts` key, which is read by
`lib/sandbox.ml` and is still needed.
