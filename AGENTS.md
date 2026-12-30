# Agent context

## Git workflow

This repository uses `main` and `develop`, with tags for releases.

- `main` is the stable, release-ready branch.
- `develop` is the integration branch for finished feature work.
- `feature/{topic}-YYYY-MM-DD` branches are short-lived and are created from `develop`.

Flow: create a feature branch from `develop`; merge finished work into
`develop`; merge `develop` into `main` for a release; tag the release on `main`;
delete the feature branch after merging with `git branch -d`.

Rules: do not rewrite shared history; run the full test suite before merging
code or contract changes. For documentation-only changes that do not alter
`project/SPEC.md` or executable behaviour, self-review the diff and run
`git diff --check` instead of rerunning tests. Never delete a branch with
unmerged commits; get a fresh-eyes review before merging.

## Project files

- Contract: `project/SPEC.md`.
- Progress: `project/PLAN.md`.
- Defects: `bugs/`, one file per bug.
- Non-defect work items: `issues/`.

## Scope

Small, well-scoped changes are invited. Features that add significant complexity
are unlikely to be pursued. Discuss major features in `issues/` before
implementation; see [CONTRIBUTING.md](CONTRIBUTING.md) for the full policy.

## Issue and bug tracking

Use `bugs/` for defects and `issues/` for non-defect work items, not GitHub
Issues. Every bug report is a pull request adding a `bugs/BUG-YYYY-MM-DD-N-slug.md`
file; non-defect items use `issues/ISSUE-YYYY-MM-DD-N-slug.md` in the same way.
See [CONTRIBUTING.md](CONTRIBUTING.md) for the reporting process and lifecycle.

## Contributor guidance

See [CONTRIBUTING.md](CONTRIBUTING.md) for the full policy. LLM-assisted work
is allowed, but a human must write the PR description, fully understand what
is being proposed, and remain responsible for the agent's contribution.

All AI-assisted pull requests require human review and approval. Agents must
not merge, approve, or create releases; any such action requires explicit
human direction.
