(** Local session discovery, resume selectors, and RPC reconnection. *)

(** Subagent classification of a session: [parent_id] is [Some] when the parent
    session is known and [None] for orphaned legacy children. *)
type subagent = { parent_id : string option; depth : int }

type info = {
  id : string;
  name : string option;
  cwd : string option;
  readable : bool;
  detail : string;
  mtime : float;
  subagent : subagent option;
}

type row_kind = Entry of info | Unparented_group of { count : int }

type row = {
  kind : row_kind;
  depth : int;
  child_count : int;
  expanded : bool;
}

type selector = {
  infos : info array;
  expanded : string list;
  group_expanded : bool;
  rows : row array;
  selected : int;
  top : int;
  height : int;
}

type switch_plan = Immediate_switch | Switch_after_settlement

(** [list] returns session metadata sorted newest first (mtime descending,
    ties by id ascending), with per-session read errors. Subagent children are
    classified from the session header marker or, for older files, from the
    legacy child id formats. Metadata for unchanged readable session files is
    read from [.resume-cache.json] in the session directory, validated by file
    modification time and size, with readability checked on each call; entries
    that fail to decode are ignored and the cache is rewritten when cached
    metadata changes, unless a session stat fails during that call. A missing
    or unwritable cache only costs a full parse. *)
val list : string -> (info list, string) result

(** [resume_sandbox_notices] returns the effective launch project and network,
    plus a warning when the target session header records different values.
    Missing header fields are ignored. If the target metadata cannot be read or
    parsed, the returned notices include an explicit warning alongside the
    effective sandbox line. Only the target header is read; later session entries
    are not parsed. Errors resolving the launch environment are returned as
    [Error]. *)
val resume_sandbox_notices :
  session_dir:string -> id:string -> (string list, string) result

(** [fresh_id] chooses an unused session id. *)
val fresh_id : string -> (string, string) result
val create : session_dir:string -> id:string -> (unit, string) result

(** [selector] builds a resume selector over [items], ordered newest first.
    Rows start collapsed except the ancestors of [current], which expand so
    the current session is visible and selected. *)
val selector : ?current:string -> height:int -> info list -> selector
val move : height:int -> int -> selector -> selector

(** [selected] returns the info of the selected Entry row, or [None] when the
    selected row is the unparented group. *)
val selected : selector -> info option
val selected_row : selector -> row option

(** [visible] returns the selector rows in the current viewport. *)
val visible : selector -> row list

(** [expand] expands the selected row when it has children and keeps the
    selection. *)
val expand : selector -> selector

(** [collapse] collapses the selected expanded row, or moves the selection to
    the parent row when the selected row is a child entry. *)
val collapse : selector -> selector

(** [toggle] flips the expansion of the selected row when it has children. *)
val toggle : selector -> selector

val switch_plan : active:bool -> switch_plan

(** [reconnect] opens the target before closing the current connection. *)
val reconnect :
  open_connection:(id:string -> ('a, string) result) ->
  close_connection:('a -> (unit, string) result) ->
  current:'a -> target_id:string -> (('a * string), string) result
