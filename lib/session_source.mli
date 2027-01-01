(** Shared session discovery and rendering helpers.

    These helpers are read-only. They are shared by the recall tools and the
    session search indexer so both use the same entry rendering and artifact
    bounds. *)

val max_file_bytes : int
val max_total_bytes : int
val max_files : int

val unix_error : string -> string -> Unix.error -> string
val canonical_directory : string -> (string, string) result
val path_within : string -> string -> bool
val hidden : string -> bool
val take : int -> 'a list -> 'a list
val diagnostics_text : string list -> string
val safe_cut : string -> int -> int
val truncate : string -> int -> string * bool
val is_binary : string -> bool
val valid_utf8 : string -> bool

type session_file = {
  id : string;
  name : string;
  path : string;
  mtime : float;
  size_bytes : int64;
  inode : int64 option;
}

(** List regular non-hidden session JSONL files newest first, with filename
    order breaking ties. Diagnostics describe invalid names, non-regular files,
    and paths escaping the session directory. *)
val session_files :
  string -> (session_file list * string list, string) result

(** List non-hidden workspace directories in the session directory. *)
val workspace_directories :
  string -> ((string * string) list * string list, string) result

(** Collect regular non-hidden artifact files under a workspace in sorted
    relative-path order, stopping at [max_files] and reporting whether the
    bound was reached. *)
val collect_artifacts :
  workspace:string -> max_files:int -> (string list * bool, string) result

val entry_id_label : Session.entry -> string

(** Render one raw session entry. The output includes the raw offset, entry id,
    and kind header, followed by message text or a raw JSON fallback. *)
val render_entry : int -> Session.entry -> (string, string) result

(** Render and clean one entry, returning diagnostics for the decoded JSON
    fields. Cleaning the rendered text does not count those fields again. *)
val render_entry_with_report :
  int -> Session.entry -> (string * Hidden_unicode.report, string) result
