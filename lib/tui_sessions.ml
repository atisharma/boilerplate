type subagent = { parent_id : string option; depth : int }

type info = {
  id : string;
  name : string option;
  cwd : string option;
  readable : bool;
  detail : string;
  mtime : float;
  subagent : subagent option;
}

type row_kind = Entry of info | Unparented_group of { count : int }

type row = {
  kind : row_kind;
  depth : int;
  child_count : int;
  expanded : bool;
}

type selector = {
  infos : info array;
  expanded : string list;
  group_expanded : bool;
  rows : row array;
  selected : int;
  top : int;
  height : int;
}

type switch_plan = Immediate_switch | Switch_after_settlement

let ( let* ) = Result.bind

type sandbox_metadata = {
  project_dir : string option;
  project_read_only : bool option;
  network : string option;
}

let optional_string_field name json =
  match Util.field name json with
  | None | Some `Null -> Ok None
  | Some (`String value) when value <> "" -> Ok (Some value)
  | Some (`String _) -> Error (name ^ " must be a non-empty string")
  | Some _ -> Error (name ^ " must be a string")

let optional_bool_field name json =
  match Util.field name json with
  | None | Some `Null -> Ok None
  | Some (`Bool value) -> Ok (Some value)
  | Some _ -> Error (name ^ " must be a boolean")

let session_sandbox_metadata (header : Session.header) =
  let json = header.raw.json in
  let* project_dir = optional_string_field "projectDir" json in
  let* project_read_only = optional_bool_field "projectReadOnly" json in
  let* network =
    match header.network with
    | None -> Ok None
    | Some mode -> (
        match Network_policy.parse mode with
        | Ok policy -> Ok (Some (Network_policy.to_string policy))
        | Error error ->
            Error ("invalid session header network: " ^ error))
  in
  Ok { project_dir; project_read_only; network }

let effective_sandbox_metadata () =
  match Project.of_env (), Network_policy.of_env () with
  | Ok project, Ok network ->
      Ok
        { project_dir =
            Option.map (fun attachment -> attachment.Project.directory) project;
          project_read_only =
            Option.map (fun attachment -> attachment.Project.read_only) project;
          network = Some (Network_policy.to_string network) }
  | Error error, _ -> Error error
  | _, Error error -> Error error

let project_text metadata =
  match metadata.project_dir with
  | None -> "none"
  | Some directory ->
      let mode =
        match metadata.project_read_only with
        | Some true -> "read-only"
        | Some false -> "read-write"
        | None -> "mode unrecorded"
      in
      directory ^ " (" ^ mode ^ ")"

let network_text metadata = Option.value metadata.network ~default:"unrecorded"

let project_difference effective recorded =
  match recorded.project_dir with
  | None -> None
  | Some _ ->
      let same_directory =
        match effective.project_dir, recorded.project_dir with
        | Some left, Some right -> left = right
        | _ -> false
      in
      let same_read_only =
        match recorded.project_read_only with
        | None -> true
        | Some recorded_read_only ->
            Option.value effective.project_read_only ~default:false
            = recorded_read_only
      in
      if (not same_directory) || not same_read_only then
        Some ("project=" ^ project_text recorded)
      else None

let network_difference effective recorded =
  match recorded.network with
  | None -> None
  | Some recorded_network ->
      if Some recorded_network <> effective.network then
        Some ("network=" ^ recorded_network)
      else None

let resume_sandbox_notices ~session_dir ~id =
  match effective_sandbox_metadata () with
  | Error error -> Error error
  | Ok effective ->
      let effective_line =
        "sandbox: project=" ^ project_text effective ^ "; network="
        ^ network_text effective
      in
      let metadata_warning action error =
        "warning: could not " ^ action
        ^ " session sandbox metadata; launch settings are in use: " ^ error
      in
      (match Store.read_header ~session_dir ~id with
      | Error error -> Ok [ effective_line; metadata_warning "read" error ]
      | Ok header -> (
          match session_sandbox_metadata header with
          | Error error ->
              Ok [ effective_line; metadata_warning "parse" error ]
          | Ok recorded ->
              let differences =
                [ project_difference effective recorded;
                  network_difference effective recorded ]
                |> List.filter_map (fun value -> value)
              in
              match differences with
              | [] -> Ok [ effective_line ]
              | _ ->
                  Ok
                    [ effective_line;
                      "warning: session header records "
                      ^ String.concat "; " differences
                      ^ "; launch settings are in use" ]))

let compare_infos a b =
  let by_mtime = Float.compare b.mtime a.mtime in
  if by_mtime <> 0 then by_mtime else String.compare a.id b.id

let is_digit c = c >= '0' && c <= '9'

let is_hex c = (c >= '0' && c <= '9') || (c >= 'a' && c <= 'f')

(** Parse exactly "<digits>-<hex6>". *)
let parse_digits_hex6 text =
  let length = String.length text in
  let rec skip_digits index =
    if index < length && is_digit text.[index] then skip_digits (index + 1)
    else index
  in
  let index = skip_digits 0 in
  if index = 0 || index + 7 <> length || text.[index] <> '-' then false
  else String.for_all is_hex (String.sub text (index + 1) 6)

(** Legacy foreground child id "<parent>-sub-<digits>-<hex6>"; returns the
    non-empty parent prefix when the shape matches. *)
let parse_foreground_child id =
  let length = String.length id in
  let rec find_last index =
    if index < 0 then None
    else if index + 5 <= length && String.sub id index 5 = "-sub-" then Some index
    else find_last (index - 1)
  in
  match find_last (length - 5) with
  | Some index when index > 0 ->
    let parent = String.sub id 0 index in
    let rest = String.sub id (index + 5) (length - index - 5) in
    if parse_digits_hex6 rest then Some parent else None
  | _ -> None

let skip_digits text index =
  let length = String.length text in
  let rec loop j =
    if j < length && is_digit text.[j] then loop (j + 1) else j
  in
  let j = loop index in
  if j = index then None else Some j

let skip_hex6 text index =
  let length = String.length text in
  if index + 6 <= length && String.for_all is_hex (String.sub text index 6)
  then Some (index + 6)
  else None

(** Legacy background child id "sub-<digits>-<hex6>-<digits>-<hex6>". *)
let parse_background_child id =
  let length = String.length id in
  if length <= 4 || String.sub id 0 4 <> "sub-" then None
  else
    match skip_digits id 4 with
    | Some dash when dash < length && id.[dash] = '-' -> (
      match skip_hex6 id (dash + 1) with
      | Some dash2 when dash2 < length && id.[dash2] = '-' -> (
        match skip_digits id (dash2 + 1) with
        | Some dash3 when dash3 < length && id.[dash3] = '-' -> (
          match skip_hex6 id (dash3 + 1) with
          | Some finish when finish = length -> Some ()
          | _ -> None)
        | _ -> None)
      | _ -> None)
    | _ -> None

(** Classify a session as a subagent child. The durable header marker wins;
    older files without it fall back to the legacy id formats. [ids] lists the
    session files present in the session directory. *)
let classify id ids = function
  | Some (marker : Session.subagent) ->
    Some ({ parent_id = Some marker.Session.parent_id; depth = marker.Session.depth } : subagent)
  | None -> (
    match parse_foreground_child id with
    | Some parent ->
      let parent_id = if List.mem parent ids then Some parent else None in
      Some ({ parent_id; depth = 1 } : subagent)
    | None -> (
      match parse_background_child id with
      | Some () -> Some ({ parent_id = None; depth = 1 } : subagent)
      | None -> None))

module String_map = Map.Make (String)

(* Per-session metadata cache, kept beside the session files. Validation uses
   the file modification time and size, so a session that was appended to is
   parsed again; readability is checked on each list. The cache is best
   effort: a missing, corrupt or unwritable cache only costs a full parse of
   the session files. *)
let cache_version = 1
let cache_filename = ".resume-cache.json"
let cache_max_bytes = 32 * 1024 * 1024

type cache_entry = {
  cache_mtime_key : string;
  cache_size : int;
  cache_name : string option;
  cache_cwd : string option;
  cache_marker : Session.subagent option;
}

let cache_path session_dir = Filename.concat session_dir cache_filename

let mtime_text mtime = Printf.sprintf "%.17g" mtime

let opt_string_field name json =
  match Util.field name json with
  | Some `Null -> Some None
  | Some (`String value) -> Some (Some value)
  | Some _ | None -> None

let opt_int_field name json =
  match Util.field name json with
  | Some (`Int value) -> Some value
  | _ -> None

let decode_marker json =
  match Util.field "marker" json with
  | Some `Null -> Some None
  | Some (`Assoc _ as marker) -> (
    match opt_string_field "parent_id" marker, opt_int_field "depth" marker with
    | Some (Some parent_id), Some depth ->
      Some (Some ({ Session.parent_id; depth } : Session.subagent))
    | _ -> None)
  | Some _ | None -> None

let decode_cache_entry json =
  match json with
  | `Assoc _ -> (
    match
      ( opt_string_field "mtime" json,
        opt_int_field "size" json,
        opt_string_field "name" json,
        opt_string_field "cwd" json,
        decode_marker json )
    with
    | Some (Some mtime), Some size, Some name, Some cwd, Some marker ->
      Some
        { cache_mtime_key = mtime;
          cache_size = size;
          cache_name = name;
          cache_cwd = cwd;
          cache_marker = marker }
    | _ -> None)
  | _ -> None

let load_cache session_dir =
  match Util.read_text ~max_bytes:cache_max_bytes (cache_path session_dir) with
  | Error _ -> String_map.empty
  | Ok text -> (
    try
      let json = Yojson.Basic.from_string text in
      match Util.field "version" json, Util.field "entries" json with
      | Some (`Int version), Some (`Assoc entries) when version = cache_version ->
        List.fold_left
          (fun cache (id, entry_json) ->
            match decode_cache_entry entry_json with
            | Some entry -> String_map.add id entry cache
            | None -> cache)
          String_map.empty entries
      | _ -> String_map.empty
    with Yojson.Json_error _ -> String_map.empty)

let encode_marker = function
  | None -> `Null
  | Some (marker : Session.subagent) ->
    `Assoc
      [ ("parent_id", `String marker.parent_id); ("depth", `Int marker.depth) ]

let encode_cache_entry entry =
  `Assoc
    [ ("mtime", `String entry.cache_mtime_key);
      ("size", `Int entry.cache_size);
      ( "name",
        match entry.cache_name with Some name -> `String name | None -> `Null );
      ( "cwd",
        match entry.cache_cwd with Some cwd -> `String cwd | None -> `Null );
      ("marker", encode_marker entry.cache_marker) ]

(* technical-debt: a crash between temp file creation and rename leaves a
   hidden .resume-cache*.tmp file in the session directory; no sweep runs and
   the litter is harmless. *)
let save_cache session_dir entries =
  let json =
    `Assoc
      [ ("version", `Int cache_version);
        ( "entries",
          `Assoc
            (String_map.bindings entries
            |> List.map (fun (id, entry) -> (id, encode_cache_entry entry))) )
      ]
  in
  match Filename.temp_file ~temp_dir:session_dir ".resume-cache" ".tmp" with
  | exception Sys_error _ -> ()
  | temporary -> (
    match
      Util.write_text ~chmod:0o600 temporary (Yojson.Basic.to_string json)
    with
    | Error _ -> (try Sys.remove temporary with Sys_error _ -> ())
    | Ok () -> (
      try Sys.rename temporary (cache_path session_dir)
      with Sys_error _ -> (try Sys.remove temporary with Sys_error _ -> ())))

let entry_of_session ~mtime_key ~size session =
  { cache_mtime_key = mtime_key;
    cache_size = size;
    cache_name =
      (match Session.display_name session with
      | Ok name -> name
      | Error _ -> None);
    cache_cwd = Session.cwd session;
    cache_marker = Session.subagent session }

let cwd_detail cwd =
  match cwd with Some path -> path | None -> "no cwd metadata"

let readable_path path =
  try
    Unix.access path [Unix.R_OK];
    true
  with Unix.Unix_error _ -> false

let list session_dir =
  try
    if not (Sys.file_exists session_dir) then Ok []
    else
      let ids =
        Sys.readdir session_dir |> Array.to_list
        |> List.filter_map (fun name ->
             if Filename.check_suffix name ".jsonl" then
               let id = Filename.remove_extension name in
               if Store.valid_id id then Some id else None
             else None)
      in
      let cached = load_cache session_dir in
      let entries = ref String_map.empty in
      let stat_failed = ref false in
      let infos =
        List.map
          (fun id ->
            let path = Store.session_path session_dir id in
            let mtime, size =
              try
                let stats = Unix.stat path in
                (stats.Unix.st_mtime, stats.Unix.st_size)
              with _ ->
                stat_failed := true;
                (0.0, -1)
            in
            let mtime_key = mtime_text mtime in
            let cached_entry =
              match String_map.find_opt id cached with
              | Some entry
                when size >= 0
                     && entry.cache_mtime_key = mtime_key
                     && entry.cache_size = size
                     && readable_path path ->
                Some entry
              | _ -> None
            in
            let entry_result =
              match cached_entry with
              | Some entry ->
                entries := String_map.add id entry !entries;
                Ok entry
              | None -> (
                match Store.read ~session_dir ~id with
                | Ok session ->
                  let entry = entry_of_session ~mtime_key ~size session in
                  if size >= 0 then
                    entries := String_map.add id entry !entries;
                  Ok entry
                | Error error -> Error error)
            in
            match entry_result with
            | Ok entry ->
              { id;
                name = entry.cache_name;
                cwd = entry.cache_cwd;
                readable = true;
                detail = cwd_detail entry.cache_cwd;
                mtime;
                subagent = classify id ids entry.cache_marker }
            | Error error ->
              { id;
                name = None;
                cwd = None;
                readable = false;
                detail = error;
                mtime;
                subagent = classify id ids None })
          ids
      in
      if (not !stat_failed) && not (String_map.equal ( = ) cached !entries)
      then save_cache session_dir !entries;
      Ok (List.sort compare_infos infos)
  with Sys_error message -> Error message

let fresh_id session_dir =
  let rec attempt counter =
    let id =
      Printf.sprintf "tui-%d-%d-%d"
        (int_of_float (Unix.gettimeofday ())) (Unix.getpid ()) counter
    in
    if not (Sys.file_exists (Store.session_path session_dir id))
       && not (Sys.file_exists (Store.workspace_path session_dir id))
    then Ok id
    else attempt (counter + 1)
  in
  attempt 0

let create ~session_dir ~id =
  Result.map ignore (Store.create ~session_dir ~id ~cwd:(Sys.getcwd ()))

type tree = {
  by_id : (string, info) Hashtbl.t;
  effective_parent : info -> string option;
  children_of : string -> info list;
  ordinary : info list;
  unparented : info list;
}

let build_tree infos =
  let by_id = Hashtbl.create 16 in
  List.iter (fun info -> Hashtbl.replace by_id info.id info) infos;
  let raw_parent info =
    match info.subagent with
    | Some { parent_id = Some parent; _ } when Hashtbl.mem by_id parent ->
      Some parent
    | _ -> None
  in
  let rec reaches_cycle seen info =
    match raw_parent info with
    | None -> false
    | Some parent when List.mem parent seen -> true
    | Some parent -> reaches_cycle (info.id :: seen) (Hashtbl.find by_id parent)
  in
  let effective_parent info =
    match info.subagent with
    | Some { parent_id = Some parent; _ } ->
      if not (Hashtbl.mem by_id parent) then None
      else if reaches_cycle [] info then None
      else Some parent
    | _ -> None
  in
  let children = Hashtbl.create 16 in
  let ordinary = ref [] in
  let unparented = ref [] in
  List.iter
    (fun info ->
      match effective_parent info with
      | Some parent ->
        let existing =
          Option.value (Hashtbl.find_opt children parent) ~default:[]
        in
        Hashtbl.replace children parent (info :: existing)
      | None -> (
        match info.subagent with
        | Some _ -> unparented := info :: !unparented
        | None -> ordinary := info :: !ordinary))
    infos;
  let children_of id =
    Option.value (Hashtbl.find_opt children id) ~default:[] |> List.rev
  in
  { by_id; effective_parent; children_of;
    ordinary = List.rev !ordinary; unparented = List.rev !unparented }

let flatten tree expanded group_expanded =
  let is_expanded id = List.mem id expanded in
  let rec rows_of children depth =
    List.concat_map
      (fun info ->
        let child_count = List.length (tree.children_of info.id) in
        let expanded = is_expanded info.id in
        let row = { kind = Entry info; depth; child_count; expanded } in
        row
        :: (if expanded then rows_of (tree.children_of info.id) (depth + 1)
            else []))
      children
  in
  let top_rows =
    List.concat_map
      (fun info ->
        let child_count = List.length (tree.children_of info.id) in
        let expanded = is_expanded info.id in
        let row = { kind = Entry info; depth = 0; child_count; expanded } in
        row
        :: (if expanded then rows_of (tree.children_of info.id) 1 else []))
      tree.ordinary
  in
  let group_rows =
    match tree.unparented with
    | [] -> []
    | children ->
      let count = List.length children in
      let row =
        { kind = Unparented_group { count }; depth = 0; child_count = count;
          expanded = group_expanded }
      in
      row :: (if group_expanded then rows_of children 1 else [])
  in
  top_rows @ group_rows

let clamp_select ~height selector selected =
  let count = Array.length selector.rows in
  let height = max 1 height in
  if count = 0 then { selector with selected = 0; top = 0; height }
  else
    let selected = max 0 (min (count - 1) selected) in
    let top =
      if selected < selector.top then selected
      else if selected >= selector.top + height then selected - height + 1
      else selector.top
    in
    let top = max 0 (min top (max 0 (count - height))) in
    { selector with selected; top; height }

let rebuild selector =
  let tree = build_tree (Array.to_list selector.infos) in
  let rows =
    Array.of_list (flatten tree selector.expanded selector.group_expanded)
  in
  clamp_select ~height:selector.height { selector with rows } selector.selected

let selector ?current ~height items =
  let infos = Array.of_list (List.sort compare_infos items) in
  let tree = build_tree (Array.to_list infos) in
  let expanded, group_expanded =
    match current with
    | None -> ([], false)
    | Some id -> (
      match Hashtbl.find_opt tree.by_id id with
      | None -> ([], false)
      | Some info ->
        let rec ancestors acc info =
          match tree.effective_parent info with
          | Some parent -> ancestors (parent :: acc) (Hashtbl.find tree.by_id parent)
          | None ->
            let group = match info.subagent with Some _ -> true | None -> false in
            (List.rev acc, group)
        in
        ancestors [] info)
  in
  let rows = Array.of_list (flatten tree expanded group_expanded) in
  let selected =
    match current with
    | None -> 0
    | Some id ->
      let rec find index =
        if index >= Array.length rows then 0
        else
          match rows.(index).kind with
          | Entry info when info.id = id -> index
          | _ -> find (index + 1)
      in
      find 0
  in
  let base =
    { infos; expanded; group_expanded; rows; selected = 0; top = 0;
      height = max 1 height }
  in
  clamp_select ~height base selected

let move ~height delta selector =
  clamp_select ~height selector (selector.selected + delta)

let selected selector =
  if Array.length selector.rows = 0 then None
  else
    match selector.rows.(selector.selected).kind with
    | Entry info -> Some info
    | Unparented_group _ -> None

let selected_row selector =
  if Array.length selector.rows = 0 then None
  else Some selector.rows.(selector.selected)

let visible selector =
  let height = max 1 selector.height in
  let rec take index count acc =
    if count = 0 || index >= Array.length selector.rows then List.rev acc
    else take (index + 1) (count - 1) (selector.rows.(index) :: acc)
  in
  take selector.top height []

let expand selector =
  match selected_row selector with
  | Some row when row.child_count > 0 && not row.expanded -> (
    match row.kind with
    | Entry info -> rebuild { selector with expanded = info.id :: selector.expanded }
    | Unparented_group _ -> rebuild { selector with group_expanded = true })
  | _ -> selector

let toggle selector =
  match selected_row selector with
  | Some row when row.child_count > 0 -> (
    match row.kind with
    | Entry info ->
      if row.expanded then
        rebuild
          { selector with
            expanded = List.filter (fun id -> id <> info.id) selector.expanded }
      else rebuild { selector with expanded = info.id :: selector.expanded }
    | Unparented_group _ ->
      rebuild { selector with group_expanded = not selector.group_expanded })
  | _ -> selector

let collapse selector =
  match selected_row selector with
  | Some row when row.expanded -> (
    match row.kind with
    | Entry info ->
      rebuild
        { selector with
          expanded = List.filter (fun id -> id <> info.id) selector.expanded }
    | Unparented_group _ -> rebuild { selector with group_expanded = false })
  | Some { kind = Entry _; depth; _ } when depth > 0 ->
    let rows = selector.rows in
    let rec find_parent index =
      if index < 0 then selector
      else if rows.(index).depth = depth - 1 then
        clamp_select ~height:selector.height selector index
      else find_parent (index - 1)
    in
    find_parent (selector.selected - 1)
  | _ -> selector

let switch_plan ~active = if active then Switch_after_settlement else Immediate_switch

let reconnect ~open_connection ~close_connection ~current ~target_id =
  match open_connection ~id:target_id with
  | Error error -> Error error
  | Ok target -> (
    match close_connection current with
    | Error error ->
      (try ignore (close_connection target) with _ -> ());
      Error error
    | Ok () -> Ok (target, target_id))
