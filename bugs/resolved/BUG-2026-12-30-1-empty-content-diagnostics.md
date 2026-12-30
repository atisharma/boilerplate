# BUG-2026-12-30-1: Empty-content messages reported as source errors on every session search
**Severity**: Low — cosmetic diagnostic noise on every `session_search`
**Component**: `lib/session_index.ml`
**Discovered**: 2026-12-30 — while testing the implemented SQLite FTS5 session search
**Status**: RESOLVED 2026-12-30

**Symptom**
Every `session_search` call reports seven `session <id> raw offset <n>: message has no content` diagnostics plus one `invalid UTF-8` diagnostic. The "message has no content" entries are historical assistant messages with `"content": []` and zero usage (empty API responses) — they are not errors, just messages with no text to index.

**Root cause**
Content extraction returns `Error "message has no content"` for messages with an empty or missing content array (`lib/content.ml`). The indexer records these as per-source errors in `sources.error`, and the search reports stored source errors on every call (`lib/session_index.ml`). The seven diagnostics come from distinct session sources, each with its own `sources.error` row; the eighth is the known invalid-UTF-8 session file.

**Fix directions**
Treat empty or missing content as a skippable entry (no text to index) rather than an error; skip without recording a source error. Keep real errors (invalid UTF-8, unreadable file) as diagnostics.

**Where**
`lib/content.ml` (content extraction), `lib/session_index.ml` (`process_entry_line` error recording and source error reporting).

**Resolution**
Message entries with missing content or empty answer text are skipped during indexing without inserting a document or recording a source error. Real errors, including invalid UTF-8, malformed JSON, missing timestamps, and unreadable sources, remain diagnostics. The index schema version was bumped from 2 to 3 so existing cached indexes rebuild and drop stale empty-content diagnostics and documents.

**Verification**
Focused session-index tests cover missing and empty content skipping, absence of the "message has no content" diagnostic, preservation of the invalid UTF-8 diagnostic, and schema-version rebuild clearing a stale error and document. `dune build @all`, `test_session_index`, `test_tools`, and `test_content` passed; the full suite runs before merge.

**Related**
The implemented SQLite FTS5 session search (2026-12-30).
