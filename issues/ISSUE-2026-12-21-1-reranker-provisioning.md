# ISSUE-2026-12-21-1: Decide whether reranker provisioning may download weights
**Kind**: decision
**Raised by**: Parent A workspace inspection, 2026-12-21
**Decision needed**: yes
**Closing condition**: `SPEC.md`, `README.md`, and the implementation consistently choose and test one provisioning policy.

**The item**
B adds `scripts/fetch_rerank_model.py`, which calls `huggingface_hub.snapshot_download` during explicit setup. The specification currently describes reranking as a query-only network exception with no workspace data, so it is unclear whether this separate provisioning operation is permitted.

**Evidence**
`scripts/fetch_rerank_model.py` imports and calls `snapshot_download`; `SPEC.md` retains the query-only reranking constraint; `README.md` instructs users to run the download helper.

**Options**
1. Keep explicit provisioning as a separate setup operation, amend the specification to name its network exception, and validate its destination and egress.
2. Remove the download helper and require weights to be provisioned before use, preserving local-only runtime behaviour.
3. Use an approved local mirror with validated addresses and an explicit contract exception.

**Related**
Parent B commits `fc73c3e` and `fb027e0`.
