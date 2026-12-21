type record = {
  text : string;
  line : int;
  offset : int;
}

type value = {
  json : Yojson.Basic.t;
  raw : string;
  line : int;
  offset : int;
}

val max_line_bytes : int

val read_file : string -> (record list, string) result
val parse_file : string -> (value list, string) result
val encode : Yojson.Basic.t -> string
