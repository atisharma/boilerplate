let ( let* ) = Result.bind

let mount_name = ".boilerplate-docs"
let sandbox_mount = "/opt/boilerplate-docs"
let prompt_index = mount_name ^ "/index.md"

let configured () =
  match Sys.getenv_opt "BOILERPLATE_DOCS_DIR" with
  | Some value when value <> "" -> Some value
  | _ -> None

let validate label path =
  try
    let root = Unix.realpath path in
    if root = "/" then Error (label ^ " must not be /")
    else if (Unix.stat root).Unix.st_kind <> Unix.S_DIR then
      Error (Printf.sprintf "%s %s is not a directory" label path)
    else (
      Unix.access root [Unix.R_OK; Unix.X_OK];
      let index = Filename.concat root "index.md" in
      try
        let fd = Unix.openfile index [Unix.O_RDONLY; Unix.O_NONBLOCK] 0 in
        Fun.protect
          ~finally:(fun () -> try Unix.close fd with _ -> ())
          (fun () ->
            if (Unix.fstat fd).Unix.st_kind <> Unix.S_REG then
              Error (Printf.sprintf "%s %s is missing index.md" label path)
            else Ok root)
      with
      | Unix.Unix_error (Unix.ENOENT, _, _) ->
        Error (Printf.sprintf "%s %s is missing index.md" label path)
      | Unix.Unix_error (error, operation, _) ->
        Error
          (Printf.sprintf "%s %s: %s (%s)" label path
             (Unix.error_message error) operation)
      | Sys_error message -> Error (Printf.sprintf "%s %s: %s" label path message))
  with
  | Unix.Unix_error (error, operation, _) ->
    Error
      (Printf.sprintf "%s %s: %s (%s)" label path
         (Unix.error_message error) operation)
  | Sys_error message -> Error (Printf.sprintf "%s %s: %s" label path message)

let search_path name =
  let path = match Sys.getenv_opt "PATH" with Some value -> value | None -> "" in
  let rec loop = function
    | [] -> None
    | directory :: rest ->
      let candidate =
        Filename.concat (if directory = "" then "." else directory) name
      in
      (try
         let resolved = Unix.realpath candidate in
         if (Unix.stat resolved).Unix.st_kind = Unix.S_REG then Some resolved
         else loop rest
       with Unix.Unix_error _ | Sys_error _ -> loop rest)
  in
  loop (String.split_on_char ':' path)

let executable_path () =
  let proc =
    try
      let resolved = Unix.realpath "/proc/self/exe" in
      if Filename.is_relative resolved then None else Some resolved
    with Unix.Unix_error _ | Sys_error _ -> None
  in
  match proc with
  | Some _ as value -> value
  | None ->
    let name = Sys.executable_name in
    let candidate =
      if Filename.is_relative name then search_path name
      else
        (try Some (Unix.realpath name)
         with Unix.Unix_error _ | Sys_error _ -> Some name)
    in
    (match candidate with
    | Some path when not (Filename.is_relative path) -> Some path
    | _ -> None)

let default_candidate () =
  match executable_path () with
  | None -> None
  | Some executable -> Some (Filename.concat (Filename.dirname executable) "docs")

let resolve () =
  match configured () with
  | Some path ->
    let* root = validate "documentation directory" path in
    Ok (Some root)
  | None -> (
    match default_candidate () with
    | None -> Ok None
    | Some candidate ->
      if Sys.file_exists candidate && Sys.is_directory candidate then
        match validate "documentation directory" candidate with
        | Ok root -> Ok (Some root)
        | Error _ -> Ok None
      else Ok None)
