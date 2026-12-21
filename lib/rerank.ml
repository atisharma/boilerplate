type result = {
  title : string;
  url : string;
  content : string;
  score : float;
  position : int;
}

let dedup results =
  let rec loop seen acc = function
    | [] -> List.rev acc
    | result :: rest when List.mem result.url seen -> loop seen acc rest
    | result :: rest -> loop (result.url :: seen) (result :: acc) rest
  in
  loop [] [] results

let ( let* ) = Result.bind

let read_text path =
  try
    let channel = open_in_bin path in
    Fun.protect
      ~finally:(fun () -> close_in channel)
      (fun () ->
        let length = in_channel_length channel in
        if length > 1_048_576 then Error "reranker output exceeds 1 MiB"
        else Ok (really_input_string channel length))
  with Sys_error message -> Error message | End_of_file -> Error "unexpected end of file"

let write_text path text =
  try
    let channel = open_out_bin path in
    Fun.protect
      ~finally:(fun () -> close_out channel)
      (fun () -> output_string channel text);
    Ok ()
  with Sys_error message -> Error message

let remove path = try Sys.remove path with Sys_error _ -> ()

let temp_file prefix suffix =
  try Ok (Filename.temp_file prefix suffix) with Sys_error message -> Error message

let required_env name =
  match Sys.getenv_opt name with
  | Some value when value <> "" -> Ok value
  | _ -> Error (name ^ " must be set")

let validate_executable path =
  if Filename.is_relative path || not (Sys.file_exists path) then
    Error (path ^ " must be an absolute existing executable")
  else
    let* resolved =
      try Ok (Unix.realpath path) with Unix.Unix_error (error, _, _) ->
        Error ("cannot resolve executable: " ^ Unix.error_message error)
    in
    if (Unix.lstat resolved).Unix.st_kind <> Unix.S_REG then
      Error (path ^ " must resolve to a regular executable file")
    else
      try
        Unix.access resolved [Unix.X_OK];
        Ok path
      with Unix.Unix_error (error, _, _) ->
        Error ("executable is not runnable: " ^ Unix.error_message error)

let timeout_seconds () =
  match Sys.getenv_opt "OCAML_AGENT_RERANK_TIMEOUT" with
  | None -> Ok 30
  | Some value -> (
    match int_of_string_opt value with
    | Some seconds when seconds > 0 -> Ok seconds
    | _ -> Error "OCAML_AGENT_RERANK_TIMEOUT must be a positive integer")

let status_error status path =
  let detail =
    match read_text path with
    | Ok text -> String.trim text
    | Error _ -> ""
  in
  if detail = "" then Printf.sprintf "command failed with status %d" status
  else Printf.sprintf "command failed with status %d: %s" status detail

let validate_model_path () =
  let path =
    match Sys.getenv_opt "OCAML_AGENT_RERANKER_MODEL" with
    | Some value when value <> "" -> value
    | _ -> "/srv/models/cross-encoder/ms-marco-MiniLM-L6-v2"
  in
  if Filename.is_relative path then Error "reranker model path must be absolute"
  else if not (try Sys.is_directory path with Sys_error _ -> false) then
    Error "reranker model directory does not exist"
  else if not
      (Sys.file_exists (Filename.concat path "pytorch_model.bin")
       || Sys.file_exists (Filename.concat path "model.safetensors")) then
    Error "reranker model weights are missing"
  else Ok path

let validate_python_runtime python =
  let* timeout = validate_executable "/usr/bin/timeout" in
  let* error_path = temp_file "ocaml-agent-runtime-error" ".txt" in
  Fun.protect
    ~finally:(fun () -> remove error_path)
    (fun () ->
      let arguments =
        [timeout; "--kill-after=5"; "10"; python; "-c"; "import torch, transformers"]
      in
      let command = String.concat " " (List.map Filename.quote arguments) in
      let status = Sys.command (command ^ " >/dev/null 2>" ^ Filename.quote error_path) in
      if status = 0 then Ok ()
      else Error (status_error status error_path))

let field name json =
  match json with
  | `Assoc fields -> List.assoc_opt name fields
  | _ -> None

let request_json query results =
  `Assoc
    ["query", `String query;
     "results", `List
       (List.map
          (fun result ->
            `Assoc ["position", `Int result.position; "title", `String result.title;
                    "content", `String result.content])
          results)]

let rec map_result f = function
  | [] -> Ok []
  | value :: rest -> (
    match f value with
    | Error error -> Error error
    | Ok mapped -> (
      match map_result f rest with
      | Error error -> Error error
      | Ok mapped_rest -> Ok (mapped :: mapped_rest)))

let finite_float value =
  match classify_float value with
  | FP_nan | FP_infinite -> false
  | _ -> true

let parse_score_entry entry =
  match entry with
  | `Assoc fields -> (
    match List.assoc_opt "position" fields, List.assoc_opt "score" fields with
    | Some (`Int position), Some (`Float score) when position >= 0 && finite_float score ->
      Ok (position, score)
    | Some (`Int position), Some (`Int score) when position >= 0 ->
      Ok (position, float_of_int score)
    | _ -> Error "reranker returned an invalid position or score")
  | _ -> Error "reranker score entry must be an object"

let parse_scores response =
  let* document =
    try Ok (Yojson.Basic.from_string response) with Yojson.Json_error message -> Error message
  in
  match field "scores" document with
  | Some (`List entries) -> map_result parse_score_entry entries
  | _ -> Error "reranker response has no scores array"

let rec validate_scores expected seen = function
  | [] ->
    if List.length seen = List.length expected then Ok ()
    else Error "reranker returned missing scores"
  | (position, _) :: rest ->
    if not (List.mem position expected) then
      Error "reranker returned an unexpected position"
    else if List.mem position seen then
      Error "reranker returned a duplicate position"
    else validate_scores expected (position :: seen) rest

let rank_with_python ~query results =
  if results = [] then Ok []
  else
    let results = dedup results in
    let* python = required_env "OCAML_AGENT_PYTHON" in
    let* python = validate_executable python in
    let* () = validate_python_runtime python in
    let* _ = validate_model_path () in
    let* script = required_env "OCAML_AGENT_RERANK" in
    let* script = validate_executable script in
    let* timeout = timeout_seconds () in
    let* timeout_command = validate_executable "/usr/bin/timeout" in
    let* input_path = temp_file "ocaml-agent-rerank-input" ".json" in
    let* output_path = temp_file "ocaml-agent-rerank-output" ".json" in
    let* error_path = temp_file "ocaml-agent-rerank-error" ".txt" in
    Fun.protect
      ~finally:(fun () -> remove input_path; remove output_path; remove error_path)
      (fun () ->
        let* () = write_text input_path (Yojson.Basic.to_string (request_json query results)) in
        let arguments =
          [timeout_command; "--kill-after=5"; string_of_int timeout; python; script; input_path]
        in
        let command = String.concat " " (List.map Filename.quote arguments) in
        let status =
          Sys.command
            (command ^ " <" ^ Filename.quote input_path ^ " >" ^ Filename.quote output_path
             ^ " 2>" ^ Filename.quote error_path)
        in
        if status <> 0 then Error (status_error status error_path)
        else
          let* response = read_text output_path in
          let* scores = parse_scores response in
          let expected = List.map (fun result -> result.position) results in
          let* () = validate_scores expected [] scores in
          let score_for position = List.assoc position scores in
          Ok
            (List.sort
               (fun left right ->
                 let score_order = Stdlib.compare (score_for right.position) (score_for left.position) in
                 if score_order <> 0 then score_order
                 else Stdlib.compare left.position right.position)
               results))
