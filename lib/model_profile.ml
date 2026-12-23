type t = {
  name : string;
  provider : string;
  model : string;
  thinking : string;
}

type metadata = {
  provider : string;
  model_id : string;
  profile : string option;
  thinking : string;
}

let levels = ["off"; "minimal"; "low"; "medium"; "high"; "xhigh"; "max"]

let ( let* ) = Result.bind

let valid_name name =
  let length = String.length name in
  let valid_character = function
    | 'a' .. 'z' | '0' .. '9' | '-' -> true
    | _ -> false
  in
  let rec characters index previous_hyphen =
    if index = length then not previous_hyphen
    else
      let character = name.[index] in
      valid_character character
      && not (character = '-' && (index = 0 || previous_hyphen))
      && characters (index + 1) (character = '-')
  in
  length >= 1 && length <= 64 && characters 0 false

let valid_thinking level = List.mem level levels

let parse_profile name json =
  if not (valid_name name) then
    Error (Printf.sprintf "invalid profile name %s" name)
  else
    match json with
    | `Assoc fields ->
      let allowed = ["provider"; "model"; "thinking"] in
      let rec check_keys seen = function
        | [] -> Ok ()
        | (key, _) :: rest ->
          if List.mem key seen then
            Error (Printf.sprintf "profile %s has duplicate key %s" name key)
          else if not (List.mem key allowed) then
            Error (Printf.sprintf "profile %s has unknown key %s" name key)
          else check_keys (key :: seen) rest
      in
      let* () = check_keys [] fields in
      let string_field field =
        match List.assoc_opt field fields with
        | Some (`String value) -> Ok value
        | Some _ -> Error (Printf.sprintf "profile %s field %s must be a string" name field)
        | None -> Error (Printf.sprintf "profile %s is missing field %s" name field)
      in
      let* provider = string_field "provider" in
      let* model = string_field "model" in
      let* thinking = string_field "thinking" in
      let* () =
        if String.contains provider '\000' || String.contains model '\000'
           || String.contains thinking '\000'
        then Error (Printf.sprintf "profile %s contains a NUL byte" name)
        else if provider = "" then
          Error (Printf.sprintf "profile %s provider must not be empty" name)
        else if String.contains provider '/' then
          Error (Printf.sprintf "profile %s provider must not contain a slash" name)
        else if model = "" then
          Error (Printf.sprintf "profile %s model must not be empty" name)
        else if thinking = "" then
          Error (Printf.sprintf "profile %s thinking must not be empty" name)
        else Ok ()
      in
      if not (valid_thinking thinking) then
        Error
          (Printf.sprintf "profile %s has unsupported thinking level %s; expected %s"
             name thinking (String.concat "|" levels))
      else Ok { name; provider; model; thinking }
    | _ -> Error (Printf.sprintf "profile %s must be an object" name)

let parse_json json =
  match json with
  | `Assoc entries ->
    let rec loop seen acc = function
      | [] -> Ok (List.rev acc)
      | (name, value) :: rest ->
        if List.mem name seen then
          Error (Printf.sprintf "duplicate profile %s" name)
        else
          let* profile = parse_profile name value in
          loop (name :: seen) (profile :: acc) rest
    in
    loop [] [] entries
  | _ -> Error "BOILERPLATE_PROFILES must contain a JSON object of profiles"

let encode profiles =
  let rec validate seen = function
    | [] -> Ok ()
    | profile :: rest ->
      if List.mem profile.name seen then
        Error (Printf.sprintf "duplicate profile %s" profile.name)
      else if not (valid_name profile.name) then
        Error (Printf.sprintf "invalid profile name %s" profile.name)
      else if profile.provider = "" || profile.model = "" || profile.thinking = "" then
        Error (Printf.sprintf "profile %s fields must not be empty" profile.name)
      else if String.contains profile.provider '/' then
        Error (Printf.sprintf "profile %s provider must not contain a slash" profile.name)
      else if not (valid_thinking profile.thinking) then
        Error (Printf.sprintf "profile %s has unsupported thinking level" profile.name)
      else validate (profile.name :: seen) rest
  in
  let* () = validate [] profiles in
  `Assoc
    (List.map
       (fun profile ->
         profile.name,
         `Assoc
           ["provider", `String profile.provider; "model", `String profile.model;
            "thinking", `String profile.thinking])
       profiles)
  |> fun json -> Ok json

let env () =
  match Sys.getenv_opt "BOILERPLATE_PROFILES" with
  | None | Some "" -> Ok []
  | Some text -> (
    try parse_json (Yojson.Basic.from_string text)
    with Yojson.Json_error message -> Error ("invalid BOILERPLATE_PROFILES: " ^ message))

let provider_model (profile : t) = profile.provider ^ "/" ^ profile.model

let metadata_to_json metadata =
  `Assoc
    ["provider", `String metadata.provider; "modelId", `String metadata.model_id;
     "profile",
     (match metadata.profile with Some name -> `String name | None -> `Null);
     "thinking", `String metadata.thinking]

let metadata_of_json json =
  match json with
  | `Assoc fields -> (
    match List.assoc_opt "provider" fields, List.assoc_opt "modelId" fields with
    | Some (`String provider), Some (`String model_id)
      when provider <> "" && model_id <> "" -> (
      match List.assoc_opt "profile" fields, List.assoc_opt "thinking" fields with
      | Some (`String profile), Some (`String thinking)
        when valid_name profile && valid_thinking thinking ->
        Some { provider; model_id; profile = Some profile; thinking }
      | Some `Null, Some (`String thinking) when valid_thinking thinking ->
        Some { provider; model_id; profile = None; thinking }
      | _ -> None)
    | _ -> None)
  | _ -> None
