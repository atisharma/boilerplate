(** Model-facing access confined to a canonical memory root.

    Paths are relative to [root]. Reads, listings, and searches create a missing
    root; edit, forget, and delete require an existing root. *)

(** Return [BOILERPLATE_MEMORY], or [./memory] when it is absent or empty.
    This function does not access the filesystem. *)
val root : unit -> string

(** Read a memory target without modifying file contents.

    Targets are [long_term], [scratchpad], [daily], [note], [subject], [file],
    and [list]. Explicit [path] is accepted only for [note], [subject], and
    [file]. [subject] paths are relative to [subjects/] and confined there.
    Individual reads
    are limited to 1,048,576 bytes. Missing long-term and scratchpad files
    return empty output; other missing files return an error. Listing examines
    at most 500 files per directory enumeration and truncates output at 65,536
    bytes. The configured root is created for every read, including [list]. *)
val execute_read :
  root:string -> Yojson.Basic.t -> (Tool.output, string) result

(** Write a long-term, daily, note, or subject target with append or overwrite.

    [subject] requires a relative Markdown path confined to [subjects/].
    Input content and the resulting file are each limited to 1,048,576 bytes.
    The operation creates missing root directories. Lock acquisition waits up
    to five seconds, and the target's advisory lock is held for the duration
    of the operation. Replacement uses a temporary file and atomic rename,
    preserves permissions, and does not fsync the file or its directory.
    Escaping paths, traversal, and non-regular targets are errors. *)
val execute_write :
  root:string -> Yojson.Basic.t -> (Tool.output, string) result

(** Replace exact text in an existing memory file. The [subject] target is
    confined to [subjects/].

    [oldText] must be non-empty and occur once unless [replaceAll] is true.
    The input and updated files are limited to 1,048,576 bytes. Lock
    acquisition waits up to five seconds, and the target lock is held for the
    duration of the operation. Replacement is atomic and does not fsync. *)
val execute_edit :
  root:string -> Yojson.Basic.t -> (Tool.output, string) result

(** Remove exact text from an existing memory file using the same validation,
    locking, bounds, and atomic-replacement rules as [execute_edit]. The
    [subject] target is confined to [subjects/]. *)
val execute_forget :
  root:string -> Yojson.Basic.t -> (Tool.output, string) result

(** Delete an existing memory file after [confirm] is true. The [subject]
    target is confined to [subjects/].

    Lock acquisition waits up to five seconds, and the target lock is held for
    the duration of the operation, which unlinks the file. Edit-style atomic
    replacement and fsync are not used for deletion. *)
val execute_delete :
  root:string -> Yojson.Basic.t -> (Tool.output, string) result

(** List, add, update, or remove stable-ID scratchpad items.

    For every action, lock acquisition waits up to five seconds, and
    [.SCRATCHPAD.md.lock] is held for the duration of the action. The lock
    coordinates cooperating processes only; a crash can leave a stale lock
    that requires manual removal. List creates a missing root and an empty
    scratchpad file. Mutations create missing directories and use atomic
    replacement without fsync. Legacy checkbox items receive stable IDs during
    the first successful list or mutation. *)
val execute_scratchpad :
  root:string -> Yojson.Basic.t -> (Tool.output, string) result

(** Read SCRATCHPAD.md for display without locking or rewriting the file.

    A missing memory root is created. Stable-ID metadata comments are removed
    from valid checkbox item lines, and an empty or missing scratchpad is
    reported as [Scratchpad is empty.]. *)
val scratchpad_display : root:string -> (string, string) result

(** Search non-hidden lowercase [.md] files recursively, including confined
    symlinks to regular files. A missing root is created.

    At most 200 files are collected and read, with a 1,048,576-byte limit per
    file and an 8,388,608-byte aggregate read bound. At most 500 matches are
    retained; [limit] accepts 1 through 20 and defaults to 5. Results are
    ordered by descending score, then path and line. Candidates are resolved
    again and checked against [root] immediately before reading. Escapes and
    unreadable files are diagnosed in [stderr] and skipped. Reaching a bound
    sets [truncated]. *)
val execute_search :
  root:string -> Yojson.Basic.t -> (Tool.output, string) result
