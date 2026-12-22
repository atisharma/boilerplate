type output = {
  stdout : string;
  stderr : string;
  exit_code : int;
  truncated : bool;
}

val max_output_bytes : int

type capability = {
  execute :
    session_dir:string -> id:string -> argv:string list -> (output, string) result;
}

val default_capability : capability
val execute : session_dir:string -> id:string -> argv:string list -> (output, string) result
