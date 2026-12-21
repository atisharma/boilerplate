(* Run a command without a shell. Stdout, stderr, and stdin are
   redirected to files when requested and inherited otherwise. The
   return value is the raw wait status, the same encoding Sys.command
   returns. Callers that need a timeout pass GNU timeout as the first
   argv entries. *)

val run :
  ?stdin:string -> ?stdout:string -> ?stderr:string -> string list ->
  (int, string) result
