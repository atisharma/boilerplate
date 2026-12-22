let ( let* ) = Result.bind

let max_depth () =
  Util.timeout_seconds ~env:"OCAML_AGENT_SUBAGENT_MAX_DEPTH" ~default:1

let current_depth () =
  match Sys.getenv_opt "OCAML_AGENT_SUBAGENT_DEPTH" with
  | None -> Ok 0
  | Some value -> (
    match int_of_string_opt value with
    | Some depth when depth >= 0 -> Ok depth
    | _ -> Error "OCAML_AGENT_SUBAGENT_DEPTH must be a non-negative integer")

let valid_id id =
  id <> ""
  && String.for_all
       (function
         | 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '-' | '_' | '.' -> true
         | _ -> false)
       id

let current_lineage () =
  match Sys.getenv_opt "OCAML_AGENT_SUBAGENT_LINEAGE" with
  | None | Some "" -> Ok []
  | Some value ->
    let ids = String.split_on_char ',' value in
    if not (List.for_all valid_id ids) then
      Error "OCAML_AGENT_SUBAGENT_LINEAGE must be a comma-separated list of session ids"
    else if List.length (List.sort_uniq String.compare ids) <> List.length ids then
      Error "subagent lineage cycle/re-entry detected: duplicate session id"
    else Ok ids

let validate_current ~parent_id ~depth ~lineage =
  if not (valid_id parent_id) then
    Error "subagent parent session id is invalid"
  else if depth < 0 then
    Error "subagent lineage invariant violated: depth must be non-negative"
  else if depth = 0 && lineage <> [] then
    Error "subagent lineage cycle/re-entry detected: root lineage must be empty"
  else if depth > 0 && List.length lineage <> depth + 1 then
    Error
      (Printf.sprintf
         "subagent lineage invariant violated: depth %d requires %d lineage ids"
         depth (depth + 1))
  else if depth > 0 && List.nth lineage (List.length lineage - 1) <> parent_id then
    Error "subagent lineage cycle/re-entry detected: parent is not the lineage leaf"
  else Ok ()

let current_context ~parent_id =
  let* depth = current_depth () in
  let* max_depth = max_depth () in
  let* lineage = current_lineage () in
  let* () = validate_current ~parent_id ~depth ~lineage in
  Ok (depth, max_depth, lineage)

let validate_invocation ~depth ~max_depth =
  if depth >= max_depth then
    Error
      (Printf.sprintf
         "subagent depth limit reached: current depth %d, max_depth %d" depth
         max_depth)
  else Ok ()

let validate_allowlist ~depth ~max_depth ~tools =
  (* Positive max_depth makes this equivalent without integer overflow. *)
  if List.mem "subagent" tools && not (depth < max_depth - 1) then
    Error
      (Printf.sprintf
         "nested subagent delegation is not allowed at depth %d with max_depth %d"
         depth max_depth)
  else Ok ()

let child_context ~parent_id ~child_id ~depth ~lineage =
  let* () = validate_current ~parent_id ~depth ~lineage in
  if not (valid_id child_id) then
    Error "subagent child session id is invalid"
  else if child_id = parent_id || List.mem child_id lineage then
    Error "subagent child id cycle/re-entry detected"
  else
    (* The root establishes its first lineage explicitly; positive depths must
       already have the required inherited lineage. *)
    let child_lineage =
      if depth = 0 then [parent_id; child_id] else lineage @ [child_id]
    in
    Ok (depth + 1, child_lineage)

let summary_fields () =
  let depth =
    match current_depth () with
    | Ok value -> Printf.sprintf "depth=%d" value
    | Error _ -> "depth=invalid"
  in
  let max_depth =
    match max_depth () with
    | Ok value -> Printf.sprintf "max_depth=%d" value
    | Error _ -> "max_depth=invalid"
  in
  [depth; max_depth]
