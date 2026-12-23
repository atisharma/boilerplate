type attachment = {
  directory : string;
  read_only : bool;
  default : bool;
}

let ( let* ) = Result.bind

let canonical_directory_impl ~allow_root path =
  if String.trim path = "" then Error "project directory must not be empty"
  else
    try
      let resolved = Unix.realpath path in
      if resolved = "/" && not allow_root then
        Error "project directory must not be the filesystem root"
      else if (Unix.lstat resolved).Unix.st_kind = Unix.S_DIR then Ok resolved
      else Error (path ^ " is not a directory")
    with
    | Unix.Unix_error (error, operation, argument) ->
      Error
        (Printf.sprintf "%s: %s %s: %s" path operation argument
           (Unix.error_message error))
    | Sys_error message -> Error message

let canonical_directory path = canonical_directory_impl ~allow_root:false path

let canonical_session_directory path = canonical_directory_impl ~allow_root:true path

(* The root case avoids a "//" prefix. Project canonicalization rejects "/",
   while session canonicalization may return it; keep that distinction when
   changing the overlap rule. *)
let path_within root path =
  let prefix = if root = "/" then "/" else root ^ "/" in
  path = root
  || (String.length path >= String.length prefix
      && String.sub path 0 (String.length prefix) = prefix)

let validate_session_dir attachment ~session_dir =
  let* project_dir = canonical_directory attachment.directory in
  let* session_dir = canonical_session_directory session_dir in
  if project_dir = session_dir then
    Error "session directory must be outside the attached project"
  else if path_within project_dir session_dir then
    if attachment.default then Ok ()
    else Error "session directory must be outside the attached project"
  else Ok ()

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
    let default =
      match Sys.getenv_opt "BOILERPLATE_PROJECT_DEFAULT" with
      | Some value ->
        value = "true" || value = "1"
      | None -> false
    in
    Ok (Some { directory; read_only; default })

let set_env attachment =
  Unix.putenv "BOILERPLATE_PROJECT_DIR" attachment.directory;
  Unix.putenv "BOILERPLATE_PROJECT_READ_ONLY"
    (if attachment.read_only then "true" else "false");
  Unix.putenv "BOILERPLATE_PROJECT_DEFAULT"
    (if attachment.default then "true" else "false")
