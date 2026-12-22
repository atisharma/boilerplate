(** Bounded image staging and restoration for TUI requests. *)

type image = {
  path : string;
  mime_type : string;
  data : string;
  size : int;
}

type t = image list

val max_file_bytes : int
val max_images : int
val max_total_bytes : int
val empty : t
val is_empty : t -> bool
val count : t -> int
val total_bytes : t -> int

(** [stage] loads paths without changing the existing staging buffer. *)
val stage : t -> string list -> (t, string) result

(** [stage_at] resolves relative paths beneath [root]. *)
val stage_at : root:string -> t -> string list -> (t, string) result

(** [merge] combines restored and currently staged images within the bounds. *)
val merge : t -> t -> (t, string) result
val clear : t
val list_text : t -> string
val to_json : t -> Yojson.Basic.t
