(** Ephemeral system-prompt assembly from post-configuration environment values.

    [load] reads the three optional prompt settings and the skill catalogue at
    call time, producing prompt sources. An explicitly
    configured replacement or append file that is missing, unreadable,
    non-regular, empty, or oversized is an error; a missing or unreadable context
    directory is also an error. Files are opened with [O_NONBLOCK] and checked
    with [fstat], so explicit FIFO or other non-regular inputs fail rather than
    blocking. Context directories contain all non-hidden regular files;
    directories, symlinks, and other file types are skipped using [lstat].
    Filenames containing a newline or carriage return are rejected. Filenames
    are sorted with [String.compare], and empty or whitespace-only files are
    skipped after trimming. Each prompt input has an independent 1 MiB read
    bound; there is no aggregate assembled-prompt size limit. Valid skills
    are appended as a stable name/description catalogue; an absent implicit
    [./skills] root is ignored, while an explicitly configured unreadable root
    is an error. Invalid-skill diagnostics are not included. A skills source is
    recorded only when a non-empty catalogue is appended. A resolved
    documentation directory from [Docs.resolve] appends a stable
    [## Documentation] pointer and a [docs] source; an absent default directory
    omits both, while an invalid explicit directory returns an error. The
    returned string is deterministic while the configured inputs are unchanged
    and is never written to session storage. The detailed prompt also appends a
    compact [## Environment] section with network, mount, and reranker status;
    runtime configuration errors are represented in that section. *)

type source = {
  kind : string;
  path : string option;
}

type loaded = {
  prompt : string;
  sources : source list;
}

val base_prompt : string
val max_file_bytes : int

(** Load the prompt and the non-content source labels used by RPC state.
    [source_summary] renders those labels without exposing prompt contents. *)
val load_detailed : ?session_dir:string -> unit -> (loaded, string) result
val source : string -> string option -> source
val source_summary : source list -> string

(** Compatibility wrapper returning only the assembled prompt. *)
val load : ?session_dir:string -> unit -> (string, string) result
