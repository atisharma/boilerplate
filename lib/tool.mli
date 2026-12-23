(** Process output shared by model-facing tools. *)

type output = Sandbox.output = {
  stdout : string;
  stderr : string;
  exit_code : int;
  truncated : bool;
}

(** Maximum captured bytes per output stream: 1,048,576. Overflow is marked and
    sets [truncated] without changing the command's exit status. *)
val max_output_bytes : int

(** Execute through [Sandbox.default_capability]. A non-empty [argv] is required;
    validation and execution failures return [Error], while a nonzero command
    exit is represented by [output.exit_code]. *)
val execute : session_dir:string -> id:string -> argv:string list -> (output, string) result

(** Like [execute], with a positive [timeout_seconds] overriding the configured
    sandbox timeout for this call. *)
val execute_with_timeout :
  session_dir:string -> id:string -> timeout_seconds:int -> argv:string list ->
  (output, string) result
