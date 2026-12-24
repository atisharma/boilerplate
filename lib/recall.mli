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

(** Search rendered raw session entries and workspace artifacts read-only.
    The non-empty query is case-insensitive and whitespace-tokenised; terms are
    OR-matched and scores are summed occurrences. [limit] is a page size from 1
    through 20 (default 5), and [page] is a 1-based page number (default 1).

    Every valid session is parsed and searched without the artifact file-size
    bounds. At most 100 workspace artifact sources are searched, with a
    1,048,576-byte limit per artifact and a 16,777,216-byte aggregate artifact
    read bound. At most 500 highest-scoring candidates are retained (ties by
    label), with snippets clipped around 240 bytes. Results are sorted by
    descending score then label, and every successful output reports the total
    match count and requested page. Skipped sources, bounds, candidate caps,
    and partial pages set [truncated]. *)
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
    return errors. *)
val execute_session_read :
  session_dir:string -> Yojson.Basic.t -> (Tool.output, string) result
