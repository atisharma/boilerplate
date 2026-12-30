---
artifact_id: issue-2026-12-30-1
type: issue
version: 4
status: discussion
---

# ISSUE-2026-12-30-1: Search session logs with a SQLite FTS5 index and a reranker

**Kind**: change
**Raised by**: 2026-12-30 memory/session search discussion (Nereus)
**Decision needed**: no; design finalised 2026-12-30 (revised from DuckDB to
SQLite + FTS5). Schedule implementation.
**Closing condition**: `session_search` uses the SQLite FTS5 index, reranker and
recency boost described below, with tests and docs updated.

## Context

The current `session_search` (`lib/recall.ml`) tokenises the query into OR
terms and ranks results by literal case-insensitive substring occurrence count.
It re-parses every valid session JSONL per query (`recall.mli`: "Every valid
session is parsed and searched"). `memory_search` (`lib/memory_runtime.ml`) is a
separate stemming search over curated Markdown; it is out of scope here.

The reranker (`lib/rerank.ml`, Qwen3-Reranker-4B) is configured and working but
only used for web search (`lib/web.ml`).

Arjun Kumar's "The bitter lesson for agent memory" (Hatchery, 2026-12-02)
argues that agents should query raw event logs with SQL and full-text search
rather than compressed memory stores; the article itself uses SQLite + FTS5.
The theoretical argument is consistent with Letta's published sleep-time compute
work; the article's benchmark numbers are single-source vendor claims and
unverified. Our session logs are already an append-only JSONL event log; the
gap is a fixed grep-like tool instead of proper full-text ranking.

## Review status

The earlier DuckDB-based design was reviewed 2026-12-30 (report-only,
fresh-eyes subagent; verdict **Revise**) and then replaced by SQLite + FTS5
because SQLite's FTS5 updates incrementally on insert and WAL allows concurrent
readers with a writer, removing the snapshot/rename/flock and rebuild machinery.
The review findings carried into this design: entry identity by raw position
(`entry_index`, since `Session.entry.id` is optional and may repeat);
per-line artifact documents; one deterministic ranking order; explicit
reranker disabled/failed semantics; validation details; final-corpus and
end-to-end measurements flagged as open. The review was run with the `kimi`
profile (same model as `oracle`, `thinking: high`) because the `oracle` profile
in `nereus.toml` has an invalid model string
(`deepinfra/moonshotai/Kimi-K3.1-Pro`; the provider registers
`moonshotai/Kimi-K3.1-Pro`).

## Evidence summary (2026-12-30)

Measured on the mounted sessions directory (`/srv/boilerplate/sessions/nereus/`,
~2651 files, ~383,600 entries, 528 MB; largest session files 59 MB, 52 MB,
31 MB).

**Quality (small samples; no published relevance judgements).**

- BM25 vs current literal search on 11 queries: DuckDB FTS BM25 returned more
  relevant top-5 results on **11/11**. Re-run with SQLite FTS5 (2026-12-30,
  253,565 message docs, porter tokenizer, quoted OR terms): FTS5 returned more
  relevant top-5 results on **10/11**, with 1 mixed (memory compression, where
  the current search returns memory code and FTS5 returns the discussion and a
  test table). The pattern matches DuckDB: the current search surfaces file
  paths, high-frequency code and tool output; FTS5 BM25 surfaces the actual
  documents, skill files and conversations (e.g. "hy coding skill" returns
  `hy-coding/SKILL.md`; "production write clearance" returns the
  Production-write safety document; "git workflow develop" returns
  GIT_WORKFLOW.md; "persistent shell" returns the persistent-shell issue).
- Reranker on BM25 candidates: improved ranking on all 4 queries tested.
- Reranker input strategy: header (~200 chars) + match window (~800 chars) beat
  from-start truncation (misses mid-document content) and pure around-match
  (loses document headers).
- The recency weight (0.10), 30-day half-life and candidate set (K = 50) have
  no supporting quality measurements; design defaults to validate during
  implementation.

**Performance.**

| Operation | Current search | SQLite FTS5 | (DuckDB FTS, for reference) |
|---|---|---|---|
| Query | ~19.1 s scan (jupiter; 3 runs 19.06–19.21) | ~103 ms (252,733 docs) | ~110–140 ms |
| Full build | — | parse ~12 s (Python) + insert/index ~28 s | read ~11 s + FTS ~41 s |
| Incremental update | — | 1000 docs in 8 ms, immediately searchable | not supported in v1.5.6 |
| Concurrency | read-only scan | WAL: reader during open writer transaction (1 ms read) | one writer excludes readers |
| DB size | — | 831 MB (standalone FTS5 table storing text; external-content FTS5 stores text once and is smaller) | ~219 MB actual disk |

- SQLite 3.55.0 has `ENABLE_FTS5`, `THREADSAFE=1`, WAL; `bm25()` returns
  negative scores (lower/more negative = better).
- FTS5 external-content tables (`content='documents'`, `content_rowid='rowid'`)
  with insert/delete/update triggers work (verified), keeping text in
  `documents` only.
- The current search-equivalent OCaml scan took ~19.1 s on jupiter (eos over
  NFS was ~11.7 s; eos has the faster CPU). Relative conclusion: indexed query
  is ~100–200x faster.
- Measurements cover **message documents only** (~253K), not the final corpus
  (all entry kinds + artifacts), and are not end-to-end (snippet extraction,
  reranker latency and final sorting excluded). Implementation must re-measure
  the final corpus and end-to-end latency (with and without the reranker) and
  set numerical interactive-latency targets.
- Every raw entry carries a top-level ISO 8601 `timestamp` (383,424/383,424
  entries across all 11 entry kinds); message entries also have epoch-ms
  `message.timestamp`. `Session.entry.id` is optional and the current renderer
  substitutes `"?"` when absent.
- One session file contains invalid UTF-8; the indexer records a per-source
  error and continues.

## Final design

### Scope

- Upgrade `session_search` to a SQLite FTS5 index with reranker and recency,
  keeping its interface (`query`, `limit`, `page`) and its coverage: all
  rendered entry kinds via `render_entry` (`message`, `compaction`,
  `branch_summary`, `custom_message`, `custom`, `context_edit`, raw-JSON
  fallback) plus bounded text workspace artifacts.
- Add optional `since`/`until` filters (UTC, inclusive lower/exclusive upper
  bounds; error on invalid timestamp or `since >= until`).
- Out of scope (deferred): `session_query` SQL tool, DuckDB over memory files,
  reranker for `memory_search`, session format changes, sandbox changes, the
  article's L0/L1/L2 hierarchy.

### Storage and layout

`<search.cache_dir>/session-index/` (per-config, so per agent; directory 0700,
files 0600):

- `index.sqlite3` — the SQLite database, WAL mode (with `-wal` and `-shm` side
  files).
- Rebuildable cache; deleting it is safe. Deleting requires no coordination.

### Schema

```sql
CREATE TABLE documents (
  doc_id        TEXT PRIMARY KEY,   -- 's:<session_id>:<entry_index>' | 'w:<workspace_id>:<relative_path>:<line_number>'
  source_type   TEXT NOT NULL,      -- 'entry' | 'artifact'
  session_id    TEXT,               -- entries
  entry_index   INTEGER,            -- entries (zero-based raw position)
  entry_id      TEXT,               -- entries (nullable; display/lookup only)
  kind          TEXT,               -- entries (message, compaction, branch_summary, ...)
  role          TEXT,               -- entries (user/assistant)
  workspace_id  TEXT,               -- artifacts
  relative_path TEXT,               -- artifacts
  line_number   INTEGER,            -- artifacts (1-based)
  ts            TEXT NOT NULL,      -- ISO 8601 UTC timestamp / artifact mtime
  text          TEXT NOT NULL       -- render_entry output / artifact line text
);

CREATE TABLE sources (
  path         TEXT PRIMARY KEY,    -- absolute session JSONL path or artifact path
  kind         TEXT NOT NULL,       -- 'session' | 'artifact'
  size_bytes   INTEGER NOT NULL,    -- stat size observed
  mtime        TEXT NOT NULL,       -- stat mtime observed
  inode        INTEGER,             -- st_dev/st_ino where supported
  offset_bytes INTEGER NOT NULL DEFAULT 0,  -- last complete JSONL line boundary consumed (sessions)
  error        TEXT                 -- per-source diagnostic (e.g. invalid UTF-8)
);

CREATE TABLE meta (key TEXT PRIMARY KEY, value TEXT NOT NULL);

-- External-content FTS5 index: text lives only in documents.
CREATE VIRTUAL TABLE documents_fts USING fts5(
  text, content='documents', content_rowid='rowid', tokenize='porter'
);
-- Triggers documents_ai / documents_ad / documents_au keep documents_fts in
-- sync on INSERT / DELETE / UPDATE of documents.
```

- **Identity:** `doc_id` uses the raw entry position (`entry_index`), not the
  optional `entry_id`. Artifacts are indexed per line (`line_number`) to
  preserve the current per-line result semantics, match totals and paging.
- `documents_fts` is external-content so text is stored once (in `documents`);
  triggers maintain the index on insert/delete/update (verified).
- `ts` drives recency filters and the recency boost. Labels are reconstructed
  from `session_id`/`entry_index` (plus nullable `entry_id`) and
  `workspace_id`/`relative_path`/`line_number`, matching the current output
  schema plus the timestamp.
- `meta` stores `schema_version`, `built_at` and similar.

### Ingestion and refresh (incremental)

Discover eligible sources: session JSONL files in the session dir, and workspace
artifact files within the current bounds (binary/size/aggregate-size/file-count
limits preserved, with truncation diagnostics).

Per-source change detection by stat (`size_bytes`, `mtime`, `inode`):

- **Session JSONL (append-only):** if the inode is unchanged and
  `size >= offset_bytes`, read new bytes from `offset_bytes`; parse complete
  lines only (stop at the last newline; do not advance past a trailing partial
  line); render with `render_entry`; insert documents (triggers update the FTS
  index); update `offset_bytes` to the last complete line boundary and record
  the observed stat. If the inode changed or `size < offset_bytes`, delete the
  session's documents and re-read the whole file (reset the offset). Record a
  per-source `error` for invalid UTF-8 and continue with the rest.
- **Artifacts:** on stat change, delete that source's documents and re-read the
  whole file (bounded; per line).
- **Reconciliation:** delete documents and `sources` rows for paths no longer
  eligible.
- A refresh runs in one `BEGIN IMMEDIATE` transaction; `PRAGMA busy_timeout`
  serialises concurrent writers; `PRAGMA synchronous=NORMAL` (rebuildable
  cache). FTS5 updates automatically on insert/delete — no index rebuild.
- `meta.built_at` alone is not a sufficient staleness test (a source can be
  modified with an mtime earlier than `built_at`); use the source manifest.

### Concurrency (SQLite WAL)

- `PRAGMA journal_mode=WAL` (persistent): concurrent readers and one writer.
  Readers see the pre-commit snapshot; writers serialise via `busy_timeout`.
- No snapshot copy, atomic rename or `flock` lock file is needed.
- **Initial creation:** create the schema under `BEGIN IMMEDIATE`; concurrent
  callers wait via `busy_timeout` and then proceed.
- If a refresh cannot acquire the write lock within `busy_timeout`, serve the
  current database with a warning diagnostic ("index refresh busy; showing
  current index").
- WAL requires a local filesystem; the cache dir is local.

### Staleness and rebuild

- **Stale:** the current source manifest (path set, size, mtime, inode) differs
  from `sources`.
- **Refresh on use:** on search, check the manifest (stat the sources); if
  stale, run the incremental refresh in a write transaction. Refresh is cheap
  (incremental: only changed sources/new bytes; ~ms), so no debounce interval
  is needed. If the write lock times out, serve the current index with the
  warning diagnostic.
- **Explicit rebuild:** a CLI subcommand (e.g. `boilerplate session-index
  rebuild`) re-indexes everything (delete all documents/sources, rebuild from
  scratch) and is cron-schedulable; it always runs.

### Ranking pipeline (one deterministic order)

`session_search(query, limit, page, since?, until?)`:

1. **Candidate set:** build the FTS5 MATCH expression from the query terms
   (tokenise, quote each term, join with `OR` to match the current OR
   semantics), bind as a parameter; filter by `since`/`until` on `ts`; take the
   top K (default 50) ordered by `bm25(documents_fts)` ascending (negative
   scores; more negative = better), tie-break `doc_id` asc. This base order is
   deterministic.
2. **Total matches:** SQL `count(*)` of matching documents before the candidate
   cap; report totals and cap pages as today (update `recall.mli`).
3. **Rerank all candidates:** extract the snippet (header ~200 chars including
   the date + match window ~800 chars around the best query-term match, ~1000
   chars total) for all K candidates and call the reranker once with all of
   them.
4. **Ordering (single order):** sort the K candidates by final score =
   reranker score (validated/normalised to [0,1]) + the bounded recency boost,
   tie-break `doc_id` asc. Slice pages from this single ordering.
5. **Fallback:** if the reranker fails, order the whole list by normalised BM25
   + the same recency boost (deterministic, `doc_id` tie-break) and record the
   diagnostic "reranker unavailable; results ordered by BM25 + recency". If the
   reranker is not configured (disabled), use the same ordering without a
   failure diagnostic. Normalise BM25 from `-bm25(...)` by the top candidate's
   value with a zero-denominator guard (0 when the top value <= 0).
6. **Recency boost:** `final = r_norm + w * 0.5^(age_days / half_life)`,
   defaults `w = 0.10`, `half_life = 30d` (configurable). `age_days` is clamped
   to >= 0 and computed against one fixed query time. Break all final-score
   ties by `doc_id`.

### Code sharing with web search

- Refactor `lib/rerank.ml` to expose a generic document-ranking function over
  plain strings, returning per-document scores in input order, with an explicit
  disabled/failed distinction, e.g.
  `rank_documents : query:string -> string list -> (rank_result, string) result`
  where `rank_result = Disabled | Ranked of float list`. Validate scores are
  finite (and in [0,1], or define normalisation). `Rerank.rank` (web) becomes a
  thin wrapper preserving its ordering/dedup behaviour; session search calls
  `rank_documents` with its header+match snippets.
- Define an incomplete score response as a failed rerank and use the
  deterministic fallback (do not merge partial scores).
- Fallback handling stays local to each caller (web search's note path and
  session search's diagnostic differ); share only the ranking client.
- Not shared: snippet extraction, BM25 (web search does not use BM25), recency
  boost (web search delegates recency to the provider via `recency_filter`).

### Dependency

- Use the `sqlite3` opam package (ocaml-sqlite3 5.4.2) with the system
  libsqlite3: `conf-sqlite3` at build time (`pkg-config` + `libsqlite3-dev`)
  and libsqlite3 at runtime. The operator installs libsqlite3 (like
  `curl`/`rg`); it must be built with FTS5 enabled (verified on 3.55.0).
- Add `sqlite3` to `lib/dune` libraries and to the README build dependency
  list; document the libsqlite3 runtime dependency in the README.
- No fallback to the old search when the database/library is unavailable; fail
  with a clear error.

### Deferred: `session_query`

Deferred from the initial implementation (independent security/resource review
if added later). If added: expose a public view without host paths (exclude
`path`), allow exactly one SELECT statement, disable external access and
automatic extension acquisition, enforce process timeout, memory, thread, row
and output-byte limits, and test multi-statement input, file/network functions,
expensive recursive queries, oversized output and timeout cleanup.

## Decisions (finalised 2026-12-30; revised after review)

1. Scope: session logs only; DuckDB over memory files deferred.
2. Storage: SQLite + FTS5 via the `sqlite3` opam package (OCaml bindings) with
   the system libsqlite3; no DuckDB.
3. Index strategy: incremental per-source ingestion (byte offsets for sessions,
   per-source replace on rewrite/artifact change); FTS5 maintained by triggers.
4. Reranker: apply to the whole candidate set (default K = 50); single
   ordering, no two-block split.
5. Recency: bounded additive boost (`w = 0.10`, `half_life = 30d`), timestamp in
   result labels and the reranker snippet header, optional `since`/`until`.
6. Tool shape: keep `session_search` as the primary structured tool;
   `session_query` deferred.
7. BM25: in SQLite FTS5; the OCaml side owns orchestration.
8. Code sharing: refactor `lib/rerank.ml` to expose `rank_documents`; fallback
   handling stays local to web search and session search.
9. Index location: in the cache dir (`<search.cache_dir>/session-index/`).
10. Dependency: the `sqlite3` opam package and system libsqlite3 with FTS5;
    installed by the operator; no fallback to the current search.
11. Staleness: snapshot stale iff the source manifest differs from `sources`;
    refresh-on-use (cheap incremental refresh, no debounce); explicit rebuild
    CLI subcommand (cron-schedulable) always rebuilds.

## Non-goals

- Replacing the memory store or removing curated memory files.
- Changing the session JSONL format or compaction behaviour.
- Weakening sandbox isolation or exposing host paths to the agent.
- Implementing the article's L0/L1/L2 hierarchy in full.
- Reranker for `memory_search` (optional follow-up).
- `session_query` SQL tool (deferred).

## Implementation plan

1. Add `sqlite3` to `lib/dune` libraries and README build deps; document the
   libsqlite3 runtime dependency (FTS5 required).
2. Refactor `lib/rerank.ml` to expose `rank_documents` with explicit
   disabled/ranked semantics; keep `Rerank.rank` (web) behaviour unchanged.
3. Expose or refactor `render_entry` in `lib/recall.ml` (currently internal;
   `recall.mli` exports only `execute_session_list/search/read`) so the indexer
   reuses it for all entry kinds and workspace artifacts.
4. Add the SQLite index module: schema (`documents`, `sources`, `meta`,
   external-content `documents_fts` with triggers), connection setup
   (`journal_mode=WAL`, `busy_timeout`, `synchronous=NORMAL`), per-source
   incremental ingestion (byte offsets for sessions; per-source replace on
   rewrite/artifact change; reconciliation), per-source error diagnostics.
5. Add refresh/staleness: manifest check (stat sources), refresh-on-use in a
   `BEGIN IMMEDIATE` transaction, warning diagnostic on lock timeout, explicit
   rebuild CLI subcommand.
6. Rewrite `session_search` on the index: FTS5 MATCH (quoted OR terms), date
   filters, deterministic base order, snippet extraction (header + match
   window, date in header), reranker over all candidates via `rank_documents`,
   single ordering, recency boost, labels with timestamp, paging, diagnostics.
7. Update `project/SPEC.md`, `docs/tools.md`, `recall.mli` (remove stale literal
   scoring/reparse/per-line/500-candidate statements), tool-schema tests, and
   `README.md`.
8. Measure the final corpus (all entry kinds + artifacts) and end-to-end
   latency with the reranker on/off; set interactive-latency targets; validate
   the recency defaults.

## Verification

- Build the index from the mounted sessions directory and confirm row counts
  match the JSONL entry counts (accounting for the one invalid file) and all
  entry kinds plus workspace artifacts (per line) are indexed.
- Verify FTS5 query semantics: quoted OR terms, porter stemming, bm25 ordering,
  date filters (UTC bounds, invalid range).
- Time index build, incremental refresh and query latency on the final corpus;
  confirm interactive thresholds.
- Verify reranker re-ranking over all candidates, score mapping/validation,
  single ordering, paging, disabled-vs-failed behaviour and fallback
  diagnostics.
- Verify the recency boost (clamping, fixed query time, zero-denominator guard,
  `doc_id` tie-break).
- Verify concurrency: concurrent read-only queries during a refresh write
  transaction (WAL), busy_timeout behaviour, initial creation race, warning
  diagnostic when the lock times out.
- Verify incremental ingestion: append detection by byte offset, trailing
  partial line, rewrite/truncation (inode/size change), deletion reconciliation,
  artifact change, invalid UTF-8 error recorded.
- Verify artifact truncation diagnostics match current binary/size/aggregate/
  file-count bounds.
- Run the full build and test commands in `README.md`.

## Related

- `ISSUE-2026-12-30-2`: fall back to unranked web results when the reranker
  fails.
