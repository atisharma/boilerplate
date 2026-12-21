# BUG-2026-12-21-4: Streaming is forced without a compatibility path
**Severity**: High — previously compatible non-streaming endpoints fail
**Component**: `lib/model.ml`
**Discovered**: 2026-12-21 — fresh-eyes integration review
**Status**: CLOSED 2026-12-21

**Symptom**
Every model request includes `stream: true`. An endpoint that rejects streaming returns an immediate curl error, and there is no explicit non-streaming mode or fallback using the previous request shape.

**Root cause**
`request_json` hard-codes `"stream", `Bool true`; the baseline used `stream: false`, and the completion path does not provide another request mode.

**Fix directions**
Restore a tested non-streaming compatibility path. Cover an endpoint that rejects `stream: true` and document the selected mode or fallback contract.

**Where**
`request_json` and `Model.complete_detailed` in `lib/model.ml`.

**Resolution**
Closed as misdiagnosed at Ati's direction. No provider example was verified, and the compatibility premise was withdrawn as a canard.

**Verification**
Ati confirmed on 2026-12-21 that there was no such provider example and that the concern was hypothetical.
