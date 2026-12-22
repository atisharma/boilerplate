(* Run a command without a shell. Stdout, stderr, and stdin are
   redirected to files when requested and inherited otherwise. With
   on_stdout, stdout is connected to a pipe and each chunk is passed to
   the callback while the command runs; a stdout file and on_stdout
   cannot be combined. The return value is the raw wait status, the same
   encoding Sys.command returns. Callers that need a timeout pass GNU
   timeout as the first argv entries. A requested cancellation reaps the
   active child tree and returns [Error Cancel.cancellation_message]. *)

val run :
  ?stdin:string -> ?stdout:string -> ?stderr:string ->
  ?on_stdout:(string -> unit) -> string list -> (int, string) result
