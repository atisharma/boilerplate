type t = {
  valid : bool;
  error : string option;
  network : Yojson.Basic.t;
  network_policy : Network_policy.t option;
  network_error : string option;
  session_network : string option;
  mounts : Sandbox.visible_mount list;
  rerank : Yojson.Basic.t;
}

let mount_json mount =
  `Assoc
    ["path", `String mount.Sandbox.path;
     "access", `String mount.Sandbox.access;
     "kind", `String mount.Sandbox.kind;
     "source", `String mount.Sandbox.kind;
     "readOnly", `Bool (mount.Sandbox.access = "read-only")]

let safe_rerank_status () =
  try Rerank.status_json () with _ ->
    `Assoc
      ["enabled", `Bool false; "endpointModel", `Null;
       "configuredFormat", `String "auto"; "effectiveFormat", `Null;
       "timeoutSeconds", `Null; "apiKeyConfigured", `Bool false;
       "validity", `String "invalid";
       "error", `String "reranker status validation failed"]

let unique_errors errors =
  let rec loop seen acc = function
    | [] -> List.rev acc
    | error :: rest when List.mem error seen -> loop seen acc rest
    | error :: rest -> loop (error :: seen) (error :: acc) rest
  in
  loop [] [] errors

let canonical_session_dir path =
  try Some (Unix.realpath path) with
  | Unix.Unix_error _ ->
    if Filename.is_relative path then Some (Filename.concat (Sys.getcwd ()) path)
    else Some path

let status_impl ?session_dir ?session_network () =
  let session_dir = Option.bind session_dir canonical_session_dir in
  let network_policy, network_error, network =
    match Network_policy.of_env () with
    | Ok policy -> Some policy, None, Network_policy.json policy
    | Error error ->
      None,
      Some error,
      `Assoc
        ["mode", `String "invalid"; "description", `String error;
         "credentialsGranted", `Bool false; "valid", `Bool false;
         "error", `String error]
  in
  let project = Project.of_env () in
  let docs = Docs.resolve () in
  let configured = Sandbox.visible_mounts ?session_dir () in
  let workspace_access =
    match project with
    | Ok (Some attachment) when attachment.Project.read_only -> "read-only"
    | Ok _ -> "read-write"
    | Error _ -> "read-only"
  in
  let workspace =
    { Sandbox.path = "/workspace"; access = workspace_access; kind = "workspace" }
  in
  let documentation_mounts =
    match docs with
    | Ok (Some _) ->
      [ { Sandbox.path = Docs.sandbox_mount; access = "read-only"; kind = "docs" } ]
    | Ok None | Error _ -> []
  in
  let configured_mounts =
    match configured with
    | Ok mounts -> mounts
    | Error _ -> []
  in
  let errors =
    unique_errors
      (List.filter_map (fun error -> error)
         [ (match project with Ok _ -> None | Error error -> Some error);
           (match docs with Ok _ -> None | Error error -> Some error);
           (match configured with Ok _ -> None | Error error -> Some error);
           network_error ])
  in
  let error =
    match errors with
    | [] -> None
    | errors -> Some (String.concat "; " errors)
  in
  { valid = errors = [];
    error;
    network;
    network_policy;
    network_error;
    session_network;
    mounts = workspace :: documentation_mounts @ configured_mounts;
    rerank = safe_rerank_status () }

let status ?session_dir ?session_network () =
  try status_impl ?session_dir ?session_network () with _ ->
    let error = "runtime visibility status failed" in
    { valid = false;
      error = Some error;
      network =
        `Assoc
          ["mode", `String "invalid"; "description", `String error;
           "credentialsGranted", `Bool false; "valid", `Bool false;
           "error", `String error];
      network_policy = None;
      network_error = Some error;
      session_network;
      mounts =
        [ { Sandbox.path = "/workspace"; access = "read-only";
            kind = "workspace" } ];
      rerank = safe_rerank_status () }

let json snapshot =
  `Assoc
    ["valid", `Bool snapshot.valid;
     "error",
     (match snapshot.error with
      | Some error -> `String error
      | None -> `Null);
     "network", snapshot.network;
     "sessionNetwork",
     (match snapshot.session_network with
      | Some mode -> `String mode
      | None -> `Null);
     "mounts", `List (List.map mount_json snapshot.mounts);
     "rerank", snapshot.rerank;
     "credentialsGranted", `Bool false]

let fields snapshot =
  match json snapshot with
  | `Assoc fields -> fields
  | _ -> assert false

let field name json =
  match json with
  | `Assoc fields -> List.assoc_opt name fields
  | _ -> None

let string_field name json =
  match field name json with
  | Some (`String value) -> Some value
  | _ -> None

let bool_field name json =
  match field name json with
  | Some (`Bool value) -> Some value
  | _ -> None

let network_text snapshot =
  match snapshot.network_policy with
  | Some policy ->
    Network_policy.to_string policy ^ "; " ^ Network_policy.description policy
  | None ->
    "invalid"
    ^ (match snapshot.network_error with
       | Some error -> "; " ^ error
       | None -> "")

let rerank_text rerank =
  let validity =
    match string_field "validity" rerank with
    | Some value -> value
    | None -> "unknown"
  in
  let format =
    match string_field "effectiveFormat" rerank with
    | Some value -> value
    | None -> (
      match string_field "configuredFormat" rerank with
      | Some value -> value
      | None -> "unknown")
  in
  let timeout =
    match field "timeoutSeconds" rerank with
    | Some (`Int seconds) -> string_of_int seconds
    | _ -> "unknown"
  in
  let api_key =
    match bool_field "apiKeyConfigured" rerank with
    | Some true -> "true"
    | _ -> "false"
  in
  let endpoint =
    match string_field "endpoint" rerank with
    | Some value -> "; endpoint=" ^ value
    | None -> ""
  in
  let model =
    match string_field "endpointModel" rerank with
    | Some value -> "; model=" ^ value
    | None -> ""
  in
  let error =
    match string_field "error" rerank with
    | Some value -> "; error=" ^ value
    | None -> ""
  in
  validity ^ "; format=" ^ format ^ "; timeout=" ^ timeout
  ^ "s; api key configured=" ^ api_key ^ endpoint ^ model ^ error

let environment_section snapshot =
  let mounts =
    String.concat "; "
      (List.map
         (fun mount ->
           mount.Sandbox.path ^ " ("
           ^ (if mount.Sandbox.access = "read-only" then "RO/read-only"
              else "RW/read-write")
           ^ ", kind=" ^ mount.Sandbox.kind ^ ", source=" ^ mount.Sandbox.kind
           ^ ")")
         snapshot.mounts)
  in
  let lines =
    [ "## Environment"; "";
      "- Network: " ^ network_text snapshot
      ^ "; credentials granted: false";
      "- Mounts: " ^ mounts;
      "- Reranker: " ^ rerank_text snapshot.rerank ]
  in
  let lines =
    match snapshot.error with
    | Some error -> lines @ ["- Runtime error: " ^ error]
    | None -> lines
  in
  let secrets_active =
    List.exists (fun mount -> mount.Sandbox.kind = "secrets") snapshot.mounts
  in
  let network_off =
    match snapshot.network_policy with
    | Some Network_policy.Off -> true
    | _ -> false
  in
  let lines =
    if secrets_active && not network_off then
      lines
      @ [ "- Warning: secrets mounts are active while network policy is not off; "
          ^ "mounted credentials may be readable by sandboxed shell tools." ]
    else lines
  in
  String.concat "\n" lines ^ "\n"
