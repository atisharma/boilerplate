let ( let* ) = Result.bind

let max_file_bytes = 1_048_576

type source = {
  kind : string;
  path : string option;
}

type loaded = {
  prompt : string;
  sources : source list;
}

let source kind path = { kind; path }

let source_summary sources =
  match sources with
  | [] -> "embedded"
  | sources ->
    String.concat "; "
      (List.map
         (fun source ->
           match source.path with
           | Some path -> source.kind ^ "=" ^ path
           | None -> source.kind)
         sources)

let base_prompt =
  "You are an AI coding assistant operating inside the ocaml-agent harness. \
   Work only within the session workspace and explicitly configured read-only \
   input paths; do not access or modify files outside them. Use the available \
   tools to inspect and edit files according to their schemas. Be truthful: \
   report what you actually did, distinguish assumptions from verified results, \
   and surface errors. When a tool returns an error, read it and retry or adjust \
   the approach when appropriate."

let configured name =
  match Sys.getenv_opt name with
  | Some value when value <> "" -> Some value
  | _ -> None

let read_bounded path =
  try
    let fd = Unix.openfile path [Unix.O_RDONLY; Unix.O_NONBLOCK] 0 in
    Fun.protect
      ~finally:(fun () -> try Unix.close fd with _ -> ())
      (fun () ->
        match (Unix.fstat fd).Unix.st_kind with
        | Unix.S_REG ->
          let buffer = Buffer.create 4096 in
          let chunk = Bytes.create 8192 in
          let rec loop total =
            let remaining = max_file_bytes + 1 - total in
            if remaining <= 0 then
              Error
                (Printf.sprintf "%s: exceeds the %d-byte prompt file limit"
                   path max_file_bytes)
            else
              let count =
                Unix.read fd chunk 0 (min (Bytes.length chunk) remaining)
              in
              if count = 0 then Ok (Buffer.contents buffer)
              else (
                Buffer.add_string buffer (Bytes.sub_string chunk 0 count);
                let total = total + count in
                if total > max_file_bytes then
                  Error
                    (Printf.sprintf
                       "%s: exceeds the %d-byte prompt file limit" path
                       max_file_bytes)
                else loop total)
          in
          loop 0
        | _ -> Error (path ^ ": not a regular file"))
  with
  | Unix.Unix_error (code, operation, _) ->
    Error
      (Printf.sprintf "%s: %s (%s)" path (Unix.error_message code) operation)
  | Sys_error message -> Error (Printf.sprintf "%s: %s" path message)

let read_required ~label path =
  let* content = read_bounded path in
  if String.trim content = "" then
    Error (label ^ " " ^ path ^ " is empty or whitespace-only")
  else Ok content

let hidden name = String.length name > 0 && name.[0] = '.'

let newline_in_filename name =
  String.contains name '\n' || String.contains name '\r'

let read_context directory =
  try
    let names =
      Sys.readdir directory |> Array.to_list
      |> List.filter (fun name -> not (hidden name))
      |> List.sort String.compare
    in
    let rec loop entries = function
      | [] -> Ok (List.rev entries)
      | name :: rest -> (
        let path = Filename.concat directory name in
        if newline_in_filename name then
          Error (path ^ ": context filename contains a newline")
        else
          match (Unix.lstat path).Unix.st_kind with
          | Unix.S_REG -> (
            match read_bounded path with
            | Error error -> Error error
            | Ok content -> (
              let content = String.trim content in
              if content = "" then loop entries rest
              else
                loop
                  ((content, path) :: entries)
                  rest))
          | _ -> loop entries rest)
    in
    loop [] names
  with
  | Unix.Unix_error (code, operation, _) ->
    Error
      (Printf.sprintf "%s: %s (%s)" directory (Unix.error_message code)
         operation)
  | Sys_error message -> Error (Printf.sprintf "%s: %s" directory message)

let append_skill_catalogue prompt sources =
  match Skills.catalogue_section_with_root () with
  | Ok (section, root) ->
    if section = "## Skills\n" then Ok (prompt, sources)
    else
      Ok
        (prompt ^ "\n\n" ^ section,
         sources @ [source "skills" (Some root)])
  | Error error -> (
    match configured "OCAML_AGENT_SKILLS" with
    | Some _ -> Error error
    | None -> Ok (prompt, sources))

let load_detailed () =
  let* prompt, sources =
    match configured "OCAML_AGENT_SYSTEM_PROMPT_FILE" with
    | Some path ->
      let* content = read_required ~label:"system prompt file" path in
      Ok (content, [source "replacement" (Some path)])
    | None -> Ok (base_prompt, [source "embedded" None])
  in
  let* prompt, sources =
    match configured "OCAML_AGENT_APPEND_SYSTEM_PROMPT_FILE" with
    | None -> Ok (prompt, sources)
    | Some path ->
      let* addition = read_required ~label:"append system prompt file" path in
      Ok
        (prompt ^ "\n\n" ^ addition,
         sources @ [source "append" (Some path)])
  in
  let* prompt, sources =
    match configured "OCAML_AGENT_CONTEXT_DIR" with
    | None -> Ok (prompt, sources)
    | Some directory -> (
      let* entries = read_context directory in
      if entries = [] then Ok (prompt, sources)
      else
        let sections =
          List.map
            (fun (content, path) ->
              "## " ^ Filename.basename path ^ "\n\n" ^ content)
            entries
        in
        Ok
          (prompt ^ "\n\n## Early context\n\n" ^ String.concat "\n\n" sections,
           sources
           @ List.map (fun (_, path) -> source "context" (Some path)) entries))
  in
  let* prompt, sources = append_skill_catalogue prompt sources in
  Ok { prompt; sources }

let load () =
  let* loaded = load_detailed () in
  Ok loaded.prompt
