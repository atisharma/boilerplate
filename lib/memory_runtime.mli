(** Model-facing, confined access to the configured memory tree. *)

val root : unit -> string

val execute_read :
  root:string -> Yojson.Basic.t -> (Tool.output, string) result

val execute_write :
  root:string -> Yojson.Basic.t -> (Tool.output, string) result

val execute_edit :
  root:string -> Yojson.Basic.t -> (Tool.output, string) result

val execute_forget :
  root:string -> Yojson.Basic.t -> (Tool.output, string) result

val execute_delete :
  root:string -> Yojson.Basic.t -> (Tool.output, string) result

(* Stable-ID scratchpad CRUD: list, add, update, and remove. *)
val execute_scratchpad :
  root:string -> Yojson.Basic.t -> (Tool.output, string) result

val execute_search :
  root:string -> Yojson.Basic.t -> (Tool.output, string) result
