type output = {
  stdout : string;
  stderr : string;
  exit_code : int;
}

val execute : session_dir:string -> id:string -> argv:string list -> (output, string) result
