(** Read-only recall of sessions and their workspace artifacts.

    Discovery canonicalizes the session directory, skips hidden entries, and
    diagnoses invalid IDs, non-regular files, and paths escaping that directory.
    These operations do not modify sessions or artifacts. *)

(** List at most 50 sessions, newest modification time first with filename
    order breaking ties. Arguments are ignored. Each entry includes its ID,
    filename, and raw entry count. Unreadable or corrupt sessions show [?] and
    add a diagnostic to [stderr]; valid sessions are counted regardless of size. *)
val execute_session_list :
  session_dir:string -> Yojson.Basic.t -> (Tool.output, string) result

(** Search rendered raw session entries and bounded workspace artifacts through
    the persistent SQLite FTS5 session index.

    [query] is required and non-empty; whitespace-separated terms are quoted
    with porter stemming. [mode] is [or] (the default, matching any term),
    [and] (requiring all terms), or [phrase] (matching the exact term sequence).
    [limit] is a page size from 1 through 20 (default 5), and [page] is a
    1-based page number (default 1). Optional
    [since] and [until] are ISO 8601 UTC bounds: inclusive lower and exclusive
    upper; invalid modes, timestamps, or [since >= until] return an error.
    Optional [session_id] is one id or a non-empty array of ids and restricts
    session entries and their workspace artifacts before counting, candidate
    selection, reranking, and paging. Unknown ids produce a diagnostic.

    The index covers every rendered entry kind and at most 100 workspace
    artifact sources, with a 1,048,576-byte limit per artifact and a
    16,777,216-byte aggregate artifact read bound. Matching documents are
    counted before the candidate cap; at most K candidates (default 50) are
    retained by FTS5 BM25 ascending with [doc_id] tie-break. All candidates are
    reranked in one request when configured; otherwise, or on failure, the same
    single order uses normalised BM25. A bounded recency boost
    ([w = 0.10], half-life 30 days by default) is added, with [doc_id] breaking
    all ties. Result labels include the UTC timestamp and snippets are centred
    around the best query-term match.

    Every successful output reports the total match count and requested page.
    Skipped sources, artifact bounds, candidate caps, stale/refresh-busy
    warnings, and partial pages set [truncated]. SQLite/libsqlite3 with FTS5 is
    required; there is no fallback to the old literal scan. *)
val execute_session_search :
  session_dir:string -> Yojson.Basic.t -> (Tool.output, string) result

(** Read raw entries from one valid session ID, rather than its active context.

    [offset] is a zero-based raw entry index and defaults to zero; [limit]
    accepts 1 through 50 and defaults to 20. Optional [entry_id] selects exactly
    one raw entry by [Session.entry.id] and cannot be combined with explicit
    [offset] or [limit]. The session must be a regular file, but has no
    whole-file size rejection. Each rendered entry is limited to 16,384 bytes
    and the complete result to 1,048,576 bytes; truncation sets [truncated].
    Message content uses [Content.answer_text], so tool calls and results are
    visible without thinking. Invalid IDs, invalid arguments, missing or
    unreadable sessions, unknown entry IDs, and malformed selected entries
    return errors.

    [tail] selects the last entry of kind [message], skipping trailing
    entries such as [usage], and cannot be combined with [entry_id],
    [offset], or [limit]. *)
val read_session :
  tail:bool -> session_dir:string -> id:string -> entry_id:string option ->
  offset:int option -> limit:int option -> (Tool.output, string) result

(** JSON-argument form of [read_session]; fields absent from the arguments
    are passed as absent, preserving explicit-presence conflict checks. *)
val execute_session_read :
  session_dir:string -> Yojson.Basic.t -> (Tool.output, string) result
