type attempt = {
  engine : string;
  outcome : string;
  results : int;
  ms : int;
}

let stats_path () =
  match Sys.getenv_opt "SEARCH_STATS_PATH" with
  | Some path when path <> "" -> path
  | _ -> "./search-stats.jsonl"

let timestamp () =
  let now = Unix.gettimeofday () in
  let seconds = int_of_float now in
  let time = Unix.gmtime (float_of_int seconds) in
  Printf.sprintf "%04d-%02d-%02dT%02d:%02d:%02dZ"
    (time.Unix.tm_year + 1900) (time.tm_mon + 1) time.tm_mday time.tm_hour time.tm_min
    time.tm_sec

let append_json record =
  try
    let path = stats_path () in
    match Search_store.ensure_directory (Filename.dirname path) with
    | Error _ -> ()
    | Ok () ->
      let channel = open_out_gen [Open_append; Open_creat; Open_text] 0o600 path in
      Fun.protect
        ~finally:(fun () -> close_out channel)
        (fun () ->
          output_string channel (Yojson.Basic.to_string record);
          output_char channel '\n')
  with _ -> ()

let attempt_json ?(include_timestamp=false) attempt =
  let fields =
    ["engine", `String attempt.engine; "outcome", `String attempt.outcome;
     "results", `Int attempt.results; "ms", `Int attempt.ms]
  in
  let fields =
    if include_timestamp then ("ts", `String (timestamp ())) :: fields else fields
  in
  `Assoc fields

let record_attempt ~engine ~outcome ~results ~ms =
  let attempt = { engine; outcome; results; ms } in
  append_json (attempt_json ~include_timestamp:true attempt)

let record_search ~mode ~ok ~winner ~results ~attempts =
  let winner_json =
    match winner with
    | Some winner -> `String winner
    | None -> `Null
  in
  let record =
    `Assoc
      ["ts", `String (timestamp ()); "mode", `String mode; "ok", `Bool ok;
       "winner", winner_json; "results", `Int results;
       "attempts", `List (List.map attempt_json attempts)]
  in
  append_json record
