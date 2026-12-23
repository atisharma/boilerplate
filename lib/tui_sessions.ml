type info = {
  id : string;
  name : string option;
  cwd : string option;
  readable : bool;
  detail : string;
}

type selector = {
  items : info array;
  selected : int;
  top : int;
  height : int;
}

type switch_plan = Immediate_switch | Switch_after_settlement

let list session_dir =
  try
    if not (Sys.file_exists session_dir) then Ok []
    else
      Sys.readdir session_dir |> Array.to_list
      |> List.filter_map (fun name ->
           if Filename.check_suffix name ".jsonl" then
             let id = Filename.remove_extension name in
             if Store.valid_id id then Some id else None
           else None)
      |> List.sort String.compare
      |> List.map (fun id ->
           match Store.read ~session_dir ~id with
           | Ok session ->
             let cwd = Session.cwd session in
             let name =
               match Session.display_name session with
               | Ok name -> name
               | Error _ -> None
             in
             { id; name; cwd; readable = true;
               detail = (match cwd with Some path -> path | None -> "no cwd metadata") }
           | Error error ->
             { id; name = None; cwd = None; readable = false; detail = error })
      |> fun infos -> Ok infos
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

let selector ?current ~height items =
  let items = Array.of_list items in
  let selected =
    match current with
    | None -> 0
    | Some id -> (
      let rec find index =
        if index >= Array.length items then 0
        else if items.(index).id = id then index
        else find (index + 1)
      in
      find 0)
  in
  { items; selected; top = 0; height = max 1 height }

let move ~height delta selector =
  if Array.length selector.items = 0 then selector
  else
    let selected =
      max 0 (min (Array.length selector.items - 1) (selector.selected + delta))
    in
    let height = max 1 height in
    let top =
      if selected < selector.top then selected
      else if selected >= selector.top + height then selected - height + 1
      else selector.top
    in
    let top = max 0 (min top (max 0 (Array.length selector.items - height))) in
    { selector with selected; top; height }

let selected selector =
  if Array.length selector.items = 0 then None
  else Some selector.items.(selector.selected)

let visible selector =
  let height = max 1 selector.height in
  let rec take index count acc =
    if count = 0 || index >= Array.length selector.items then List.rev acc
    else take (index + 1) (count - 1) (selector.items.(index) :: acc)
  in
  take selector.top height []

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
