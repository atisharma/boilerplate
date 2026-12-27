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

let max_line_bytes = 16 * 1024 * 1024

exception Line_too_long of int

let read_file_impl ?(first_nonblank = false) path =
  try
    let fd = Unix.openfile path [Unix.O_RDONLY] 0 in
    Fun.protect ~finally:(fun () -> Unix.close fd) (fun () ->
      let buffer = Bytes.create 65536 in
      let current = Buffer.create 4096 in
      let records = ref [] in
      let line = ref 1 in
      let offset = ref 0 in
      let record_offset = ref 0 in
      let rec read_chunk () =
        let count = Unix.read fd buffer 0 (Bytes.length buffer) in
        if count = 0 then
          if Buffer.length current = 0 then Ok (List.rev !records)
          else
            Error
              (Printf.sprintf "%s:%d: unterminated final line at byte %d"
                 path !line !record_offset)
        else
          let rec scan index =
            if index = count then read_chunk ()
            else if Bytes.get buffer index = '\n' then (
              let text = Buffer.contents current in
              Buffer.clear current;
              let record = { text; line = !line; offset = !record_offset } in
              incr line;
              offset := !offset + 1;
              record_offset := !offset;
              if first_nonblank && String.trim text = "" then scan (index + 1)
              else (
                records := record :: !records;
                if first_nonblank then Ok (List.rev !records)
                else scan (index + 1)))
            else (
              if Buffer.length current >= max_line_bytes then
                raise (Line_too_long !record_offset);
              Buffer.add_char current (Bytes.get buffer index);
              offset := !offset + 1;
              scan (index + 1))
          in
          scan 0
      in
      read_chunk ())
  with
  | Line_too_long offset ->
    Error (Printf.sprintf "%s: line exceeds %d bytes at byte %d" path max_line_bytes offset)
  | Unix.Unix_error (error, operation, argument) ->
    Error (Printf.sprintf "%s: %s %s: %s" path operation argument (Unix.error_message error))

let read_file path = read_file_impl path

let without_cr text =
  let length = String.length text in
  if length > 0 && text.[length - 1] = '\r' then String.sub text 0 (length - 1)
  else text

let parse_record record =
  try
    let json = Yojson.Basic.from_string (without_cr record.text) in
    Ok { json; raw = record.text; line = record.line; offset = record.offset }
  with Yojson.Json_error message ->
    Error
      (Printf.sprintf "JSONL line %d at byte %d: %s" record.line record.offset message)

let parse_file path =
  match read_file path with
  | Error error -> Error error
  | Ok records ->
    let rec loop acc = function
      | [] -> Ok (List.rev acc)
      | record :: rest when String.trim record.text = "" -> loop acc rest
      | record :: rest ->
        (match parse_record record with
         | Error error -> Error error
         | Ok value -> loop (value :: acc) rest)
    in
    loop [] records

let parse_first path =
  match read_file_impl ~first_nonblank:true path with
  | Error error -> Error error
  | Ok [] -> Ok None
  | Ok (record :: _) -> (
      match parse_record record with
      | Error error -> Error error
      | Ok value -> Ok (Some value))

let encode json = Yojson.Basic.to_string json ^ "\n"
