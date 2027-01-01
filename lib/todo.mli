(** Session-scoped todo tool: stores items as durable session JSONL entries. *)

(** [append_todo] defaults to the locking store operation. Agent-loop dispatch
    supplies the unlocked operation while holding the session run lock. *)
val execute :
  ?append_todo:(id:string -> todo_id:string -> text:string -> status:string ->
                sequence:int -> (string, string) result) ->
  session_dir:string -> id:string -> Yojson.Basic.t ->
  (Tool.output, string) result
