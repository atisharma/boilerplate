# Cordis-style composition: findings and design decisions

Date: 2026-12-21  
Status: direction for the from-scratch implementation

## Decision

Adopt a Cordis-style component architecture as the foundation of this project.

The project is being written from scratch. This is a direction change, not an incremental migration plan.
The earlier recommendation to introduce Cordis features incrementally is superseded.

Agents may use judgement to choose among the design features below.
They must preserve the invariants and record any change to the contract in `SPEC.md`.

## Findings

- DeepSeek Harness is built on Cordis.
  Its official architecture makes model adapters, tools, session persistence, sandboxes, and the agent loop replaceable plugins.
- Cordis provides named services in a shared context, declared dependencies, typed events, and disposers for registrations and resources.
- The paper describes stronger properties, including revertible effects, reactive coeffects, and observational equivalence.
  Using Cordis does not by itself establish those properties.
- The existing project already aligns with important parts of this direction:
  append-only JSONL sessions, derived model context, and separate model, tool, storage, and sandbox modules.

## Adopt

- Explicit component lifecycle states: mount, activation, and unmount.
- A shared context of named services with declared dependencies.
- Reversible registrations with clear ownership and disposers.
- Typed events, separated into durable session events and live agent or capability events.
- Declarative composition through profiles, bundles, and ordered configuration patches.
- Replaceable capability interfaces for models, tools, session persistence, sandboxes, and the agent loop.
- Model-visible context derived from the append-only session log.
- Configuration reconciliation and hot reload when their lifecycle and security requirements are defined.

## Do not adopt by implication

- Do not adopt DeepSeek Harness or the TypeScript Cordis runtime as a dependency of this OCaml project without a separate runtime decision.
- Do not adopt DeepSeek Harness product features, such as its Web UI, MCP integrations, plugin marketplace, or approval flows, without individual requirements.
- Do not treat a disposer as undoing filesystem, shell, network, or model side effects.
  External side effects need explicit compensation or undo semantics if temporal composability is required.
- Do not claim the paper's observational equivalence or system-wide composability guarantees without implementation and verification.
- Do not load untrusted plugins or enable hot reload without provenance, isolation, approval, and active-run coordination.

## Invariants

- The authoritative session history remains append-only JSONL.
  Markdown and model context remain derived projections.
- Existing pi skills, pi-mem, and JSONL inputs remain read-only.
- Shell and file tools remain confined to the session workspace unless a separate exception is explicitly specified.
- Network access remains an explicit exception with the existing search, fetch, and reranker restrictions and no workspace data.
- Credentials are never logged, and dynamic credential commands retain the existing validation.
- Model endpoint validation and private or loopback network restrictions remain unless the contract is deliberately changed.

## Consequences

- Reconcile `SPEC.md` with this direction before implementing the new architecture.
- Define component ownership, dependency failure, teardown, active-run locking, and session-event recovery in the contract and tests.
- Use the existing worktree, review, and commit process for implementation.
  This note permits design judgement; it does not bypass those processes.

## Sources

- https://arxiv.org/abs/2608.25512
- https://github.com/deepseek-ai/deepseek-harness/
- https://github.com/deepseek-ai/deepseek-harness/blob/master/docs/architecture.md
- https://github.com/deepseek-ai/deepseek-harness/blob/master/docs/cordis-primer.md
- https://github.com/deepseek-ai/deepseek-harness/blob/master/SAFETY.md
- Local `SPEC.md`, `README.md`, and `lib/` inspection.
