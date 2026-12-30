# Contributing

See [AGENTS.md](AGENTS.md) for repository commands and workflow, and
[project/SPEC.md](project/SPEC.md) for the system contract.

## Scope

Small, well-scoped changes are invited. Features that add significant complexity
are unlikely to be pursued. Discuss major features or design changes in
`issues/` before implementing them.

## Issues and bugs

Use this repository's tracking system, not GitHub Issues.

- `bugs/` is for defects. Every bug report is a pull request that adds a
  `bugs/BUG-YYYY-MM-DD-N-slug.md` file. The report PR can contain only that
  file; a later fix can be a separate PR.
- `issues/` is for non-defect work items and decisions. Use a pull request
  adding an `issues/ISSUE-YYYY-MM-DD-N-slug.md` file.
- Follow the status and lifecycle conventions of the existing files. Resolved
  bugs move to `bugs/resolved/`; closing an issue removes its file.

## AI-assisted contributions

Work using large language models (LLMs) or other artificial intelligence (AI)
tools is allowed.
A human contributor must write the pull request description and remains fully
responsible for the agent's contribution.

Before opening a pull request, you must:

- Fully understand what is being proposed, including the complete diff, tests,
  and documentation, and be able to explain and justify it during review.
- Review every changed line and run the relevant tests yourself.
- Disclose significant AI assistance and explain what you did to verify it.
- Respond to review feedback yourself rather than delegating it to an agent.

An agent may help prepare a change, but it cannot replace human review or accept
responsibility for the contribution.
