(** Read-only model tools for recalling earlier sessions and their artifacts. *)

val execute_session_list :
  session_dir:string -> Yojson.Basic.t -> (Tool.output, string) result

val execute_session_search :
  session_dir:string -> Yojson.Basic.t -> (Tool.output, string) result

val execute_session_read :
  session_dir:string -> Yojson.Basic.t -> (Tool.output, string) result
