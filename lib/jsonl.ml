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
      let record_offset () = !offset - Buffer.length current in
      let rec read_chunk () =
        let count = Unix.read fd buffer 0 (Bytes.length buffer) in
        if count = 0 then
          if Buffer.length current = 0 then Ok (List.rev !records)
          else
            Error
              (Printf.sprintf "%s:%d: unterminated final line at byte %d"
                 path !line (record_offset ()))
        else
          let rec scan index =
            if index = count then read_chunk ()
            else if Bytes.get buffer index = '\n' then (
              let text = Buffer.contents current in
              let record = { text; line = !line; offset = record_offset () } in
              Buffer.clear current;
              incr line;
              incr offset;
              if first_nonblank && String.trim text = "" then scan (index + 1)
              else (
                records := record :: !records;
                if first_nonblank then Ok [record]
                else scan (index + 1)))
            else (
              if Buffer.length current >= max_line_bytes then
                raise (Line_too_long (record_offset ()));
              Buffer.add_char current (Bytes.get buffer index);
              incr offset;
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

let clean_record record =
  let text, report = Hidden_unicode.clean ~coordinate:"jsonl" record.text in
  let report =
    Hidden_unicode.offset_report ~coordinate:"jsonl" record.offset report
  in
  { record with text }, report

let read_file_with_report path =
  match read_file_impl path with
  | Error error -> Error error
  | Ok records ->
    let report = ref Hidden_unicode.empty in
    let records =
      List.map
        (fun record ->
          let record, current = clean_record record in
          report := Hidden_unicode.combine !report current;
          record)
        records
    in
    Ok (records, !report)

let read_file path = Result.map fst (read_file_with_report path)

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

let clean_decoded value =
  let json, report = Hidden_unicode.clean_json value.json in
  { value with json }, report

let parse_file_with_report path =
  match read_file_impl path with
  | Error error -> Error error
  | Ok records ->
    let records =
      List.map
        (fun record ->
          let record, report = clean_record record in
          record, report)
        records
    in
    let report = ref Hidden_unicode.empty in
    let rec loop acc = function
      | [] -> Ok (List.rev acc, !report)
      | (record, raw_report) :: rest when String.trim record.text = "" ->
        report := Hidden_unicode.combine !report raw_report;
        loop acc rest
      | (record, raw_report) :: rest -> (
        match parse_record record with
        | Error error ->
          let remaining_report =
            List.fold_left
              (fun report (_, current) -> Hidden_unicode.combine report current)
              !report ((record, raw_report) :: rest)
          in
          Error
            (Hidden_unicode.append_summary
               (Hidden_unicode.strip error) remaining_report)
        | Ok value ->
          let value, decoded_report = clean_decoded value in
          let current = Hidden_unicode.combine_json raw_report decoded_report in
          report := Hidden_unicode.combine !report current;
          loop (value :: acc) rest)
    in
    loop [] records

let parse_file path = Result.map fst (parse_file_with_report path)

let parse_first path =
  match read_file_impl ~first_nonblank:true path with
  | Error error -> Error error
  | Ok [] -> Ok None
  | Ok (record :: _) -> (
    let record, report = clean_record record in
    match parse_record record with
    | Error error ->
      Error (Hidden_unicode.append_summary (Hidden_unicode.strip error) report)
    | Ok value ->
      let value, _ = clean_decoded value in
      Ok (Some value))

let encode json =
  let json, _ = Hidden_unicode.clean_json json in
  Yojson.Basic.to_string json ^ "\n"
