(** Read-only recall of sessions and their workspace artifacts.

    Discovery canonicalizes the session directory, skips hidden entries, and
    diagnoses invalid IDs, non-regular files, and paths escaping that directory.
    These operations do not modify sessions or artifacts. *)

(** List at most 50 sessions, newest modification time first with filename
    order breaking ties. Arguments are ignored. Each entry includes its ID,
    filename, and entry count. Unreadable or corrupt sessions show [?] and add
    a diagnostic to [stderr]; files over 1,048,576 bytes also show [?]. *)
val execute_session_list :
  session_dir:string -> Yojson.Basic.t -> (Tool.output, string) result

(** Search session JSONL and workspace artifacts with a non-empty query and an
    optional [limit] from 1 through 20 (default 5).

    At most 100 sources are searched, with a 1,048,576-byte limit per file and
    a 16,777,216-byte aggregate read bound. At most 500 matches are retained,
    with 240-byte snippets. Binary artifacts are skipped with diagnostics.
    Results use descending score, then path and line; bounds set [truncated]. *)
val execute_session_search :
  session_dir:string -> Yojson.Basic.t -> (Tool.output, string) result

(** Read messages from one valid session ID.

    [offset] is a zero-based active-context offset and defaults to zero;
    [limit] accepts 1 through 50 and defaults to 20. The session must be a
    regular file no larger than 16,777,216 bytes. Each rendered message is
    limited to 16,384 bytes and the complete result to 1,048,576 bytes;
    truncation sets [truncated]. Invalid IDs, invalid arguments, missing or
    unreadable sessions, and malformed selected entries return errors. *)
val execute_session_read :
  session_dir:string -> Yojson.Basic.t -> (Tool.output, string) result
