# BUG-2027-01-01-3: Invalid UTF-8 in tool output poisons a session JSONL and breaks all model requests
**Severity**: High -- every model request in an affected session fails with HTTP 400
**Component**: `lib/hidden_unicode.ml`, `lib/jsonl.ml`, `lib/session.ml`, `lib/model.ml`, `lib/sandbox.ml`
**Discovered**: 2027-01-01 -- Clawdia session home-ati-7c262228 (Orion crawler investigation), reported by Ati
**Status**: RESOLVED 2027-01-01
**Fixing commits**: `391a0e4` (session and model data) and `bc3fdd9` (cleaned ranges)

**Symptom**
Every model request in session `home-ati-7c262228` failed with
`error: model request failed with status 22: curl: (22) The requested URL returned error: 400`,
regardless of the selected model or profile. Other sessions were unaffected.
The session file `/srv/boilerplate/sessions/clawdia/home-ati-7c262228.jsonl`
contained raw non-UTF-8 bytes (for example 0xC1 and 0x80) in its last toolResult
entry (`03ecf4b2`), produced by shell output from the Orion investigation that
included binary data. The file failed UTF-8 validation at byte 455594; all other
154 lines were valid UTF-8 and valid JSON. Ati rolled back the session, which
cleared the symptom.

**Root cause**
Verified write path: shell output is captured as raw bytes with only a byte-count
bound (`lib/sandbox.ml:22-52`, `lib/sandbox.ml:336-340`) and embedded into the
toolResult entry as a JSON string (`lib/session.ml:753-770`). Session entries are
written by `Jsonl.encode` (`lib/jsonl.ml:158-161`), which applies
`Hidden_unicode.clean_json` and then `Yojson.Basic.to_string`. The cleaner
(`lib/hidden_unicode.ml:120-150`) skips invalid UTF-8 sequences with
`scan (index + 1)` at line 132 without recording or removing them, so non-UTF-8
bytes pass through unchanged; Yojson does not escape bytes above 0x20, and the
resulting raw bytes were observed in the session file. On reload,
`parse_record` (`lib/jsonl.ml:96-104`) tolerates the bytes, and the model request
body is re-serialised with `Yojson.Basic.to_string` and written to `request_path`
for curl (`lib/model.ml:1853`), so the invalid bytes are sent in the HTTP request.
The final hop, the server rejecting that body with 400, is inferred from the
request construction; no live reproduction of the 400 was captured.

**Fix directions**
Text crossing into session storage and model request bodies must be valid UTF-8.
Invalid byte sequences in tool output need to be replaced or escaped (for example
with U+FFFD) at capture or at the cleaning/encoding boundary, instead of passing
through. Check all callers of `Hidden_unicode.clean_json` and the model request
path before choosing the boundary. The bug report does not prescribe an
implementation.

**Where**
`lib/hidden_unicode.ml:120-150` (`clean` skips invalid bytes);
`lib/jsonl.ml:158-161` (`encode`); `lib/session.ml:753-770` (`tool_result_json`);
`lib/model.ml:1853` (request body write); `lib/sandbox.ml:22-52` (byte-bounded
output capture).

**Related**
None. The hidden-unicode cleaning path is also covered by resolved
ISSUE-2026-12-31-4 (offline dumps); this bug is about invalid UTF-8, a different
class the cleaner does not handle.
