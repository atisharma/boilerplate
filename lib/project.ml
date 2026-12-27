type attachment = {
  directory : string;
  read_only : bool;
}

let ( let* ) = Result.bind

let canonical_directory path =
  if String.trim path = "" then Error "project directory must not be empty"
  else
    try
      let resolved = Unix.realpath path in
      if (Unix.lstat resolved).Unix.st_kind = Unix.S_DIR then Ok resolved
      else Error (path ^ " is not a directory")
    with
    | Unix.Unix_error (error, operation, argument) ->
      Error
        (Printf.sprintf "%s: %s %s: %s" path operation argument
           (Unix.error_message error))
    | Sys_error message -> Error message

let parse_read_only value =
  match String.lowercase_ascii (String.trim value) with
  | "" | "false" | "0" -> Ok false
  | "true" | "1" -> Ok true
  | _ ->
    Error "BOILERPLATE_PROJECT_READ_ONLY must be true, false, 1, or 0"

let of_env () =
  let* read_only =
    match Sys.getenv_opt "BOILERPLATE_PROJECT_READ_ONLY" with
    | None | Some "" -> Ok false
    | Some value -> parse_read_only value
  in
  match Sys.getenv_opt "BOILERPLATE_PROJECT_DIR" with
  | None | Some "" -> Ok None
  | Some path ->
    let* directory = canonical_directory path in
    Ok (Some { directory; read_only })

let set_env attachment =
  Unix.putenv "BOILERPLATE_PROJECT_DIR" attachment.directory;
  Unix.putenv "BOILERPLATE_PROJECT_READ_ONLY"
    (if attachment.read_only then "true" else "false")
