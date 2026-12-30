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
