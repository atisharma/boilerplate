type output = {
  stdout : string;
  stderr : string;
  exit_code : int;
}

val validate_executable : string -> (string, string) result
val temp_file : string -> string -> (string, string) result
val execute : session_dir:string -> id:string -> argv:string list -> (output, string) result
