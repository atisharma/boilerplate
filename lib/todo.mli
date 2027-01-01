(** Session-scoped todo tool: stores items as durable session JSONL entries. *)

val execute :
  session_dir:string -> id:string -> Yojson.Basic.t ->
  (Tool.output, string) result
