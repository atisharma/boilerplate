val field : string -> Yojson.Basic.t -> Yojson.Basic.t option
val string_field : string -> Yojson.Basic.t -> string option

val read_text :
  ?max_bytes:int -> ?max_message:string -> string -> (string, string) result
val write_text : ?chmod:int -> string -> string -> (unit, string) result
val temp_file : string -> string -> (string, string) result

val timeout_seconds : env:string -> default:int -> (int, string) result
val validate_executable : label:string -> string -> (string, string) result
