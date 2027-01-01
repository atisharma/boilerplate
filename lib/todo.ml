let ( let* ) = Result.bind

module Core = Todo_core

let max_items = 200

let success stdout =
  Ok { Tool.stdout; stderr = ""; exit_code = 0; truncated = false }

let errorf format = Printf.ksprintf (fun message -> Error message) format

let required_string name arguments =
  match Util.field name arguments with
  | Some (`String value) -> Ok value
  | _ -> Error (name ^ " must be a string")

let optional_bool name arguments =
  match Util.field name arguments with
  | None -> Ok None
  | Some (`Bool value) -> Ok (Some value)
  | Some _ -> Error (name ^ " must be a boolean")

let fresh_todo_id used =
  let rec loop n =
    let candidate = Printf.sprintf "todo-%d" n in
    if List.mem candidate used then loop (n + 1) else candidate
  in
  loop 1

let max_sequence items =
  List.fold_left (fun acc (i : Todo_core.item) -> max acc i.sequence) 0 items

let active_count items =
  List.length (List.filter (fun (i : Todo_core.item) -> i.status <> Core.Cancelled) items)

type action = List | Add | Update | Remove

let parse_action arguments =
  match Util.field "action" arguments with
  | Some (`String "list") -> Ok List
  | Some (`String "add") -> Ok Add
  | Some (`String "update") -> Ok Update
  | Some (`String "remove") -> Ok Remove
  | Some (`String _) -> Error "action must be list, add, update, or remove"
  | None -> Error "action is required"
  | Some _ -> Error "action must be a string"

let collect_ids arguments =
  let has_id = Util.field "id" arguments <> None in
  let has_ids = Util.field "ids" arguments <> None in
  if has_id && has_ids then Error "remove accepts exactly one of id or ids"
  else if has_id then (
    match Util.field "id" arguments with
    | Some (`String value) ->
      let* () = Result.map ignore (Core.validate_id value) in
      Ok [ value ]
    | Some _ -> Error "id must be a string"
    | None -> Error "remove requires id or ids")
  else if has_ids then (
    match Util.field "ids" arguments with
    | Some (`List values) ->
      let rec collect acc = function
        | [] ->
          let ids = List.rev acc in
          if ids = [] then Error "ids must be non-empty"
          else if List.length ids <> List.length (List.sort_uniq compare ids) then
            Error "ids must be unique"
          else
            let* () =
              List.fold_left
                (fun acc id ->
                  let* () = acc in
                  Result.map ignore (Core.validate_id id))
                (Ok ()) ids
            in
            Ok ids
        | `String value :: rest -> collect (value :: acc) rest
        | _ :: _ -> Error "ids must be an array of strings"
      in
      collect [] values
    | Some _ -> Error "ids must be an array of strings"
    | None -> Error "remove requires id or ids")
  else Error "remove requires id or ids"

(* technical-debt: read-modify-write is not atomic; sequence and id generation
   use a snapshot read before append. Single-threaded tool dispatch makes
   concurrent access unlikely. Upgrade: compute sequence inside append_with
   under the lock, or use a per-session todo lock.
   technical-debt: Store.append_todo takes the per-append lock. Tool dispatch
   is assumed to run outside with_run_lock; if called under the run lock, the
   nested lock acquisition may silently drop the outer lock on close.
   Upgrade: add append_todo_unlocked and pass lock context into Todo.execute. *)
let execute ~session_dir ~id arguments =
  let* action = parse_action arguments in
  let* session = Store.read ~session_dir ~id in
  let* active = Session.active_path session in
  let* items = Core.current_items active in
  match action with
  | List -> success (Core.render items)
  | Add -> (
    let* () =
      match (Util.field "status" arguments, Util.field "done" arguments) with
      | None, None -> Ok ()
      | _ -> Error "add does not accept status or done; item starts as pending"
    in
    let* text = required_string "text" arguments in
    let* () = Result.map ignore (Core.validate_text text) in
    let* todo_id =
      match Util.field "id" arguments with
      | Some (`String value) ->
        let* () = Result.map ignore (Core.validate_id value) in
        if List.exists (fun (i : Todo_core.item) -> i.todo_id = value) items then
          errorf "todo id %S already exists" value
        else Ok value
      | None -> Ok (fresh_todo_id (List.map (fun (i : Todo_core.item) -> i.todo_id) items))
      | Some _ -> Error "id must be a string"
    in
    let* () =
      if active_count items >= max_items then
        errorf "adding would exceed maximum of %d active items" max_items
      else Ok ()
    in
    let sequence = max_sequence items + 1 in
    let* _ =
      Store.append_todo ~session_dir ~id ~todo_id ~text ~status:"pending"
        ~sequence
    in
    success (Printf.sprintf "added %s\n" todo_id))
  | Update -> (
    let* todo_id = required_string "id" arguments in
    let* existing =
      match List.find_opt (fun (i : Todo_core.item) -> i.todo_id = todo_id) items with
      | Some item -> Ok item
      | None -> errorf "todo id %S not found" todo_id
    in
    let* text =
      match Util.field "text" arguments with
      | Some (`String value) ->
        let* () = Result.map ignore (Core.validate_text value) in
        Ok (Some value)
      | None -> Ok None
      | Some _ -> Error "text must be a string"
    in
    let* status_opt =
      match Util.field "status" arguments with
      | Some (`String value) ->
        let* s = Core.status_of_string value in
        Ok (Some s)
      | None -> Ok None
      | Some _ -> Error "status must be a string"
    in
    let* done_flag = optional_bool "done" arguments in
    let* () =
      match (status_opt, done_flag) with
      | Some _, Some _ -> Error "cannot specify both status and done"
      | _ -> Ok ()
    in
    let new_status =
      match (status_opt, done_flag) with
      | Some s, None -> s
      | None, Some true -> Core.Completed
      | None, Some false -> Core.Pending
      | None, None -> existing.status
      | Some _, Some _ -> assert false
    in
    let new_text = match text with Some t -> t | None -> existing.text in
    let* () =
      if new_text = existing.text && new_status = existing.status then
        Error "update must change text, status, or done"
      else Ok ()
    in
    let* () =
      if existing.status = Core.Cancelled && new_status <> Core.Cancelled
         && active_count items >= max_items
      then
        errorf "un-cancelling would exceed maximum of %d active items"
          max_items
      else Ok ()
    in
    let sequence = max_sequence items + 1 in
    let* _ =
      Store.append_todo ~session_dir ~id ~todo_id ~text:new_text
        ~status:(Core.status_to_string new_status) ~sequence
    in
    success (Printf.sprintf "updated %s\n" todo_id))
  | Remove -> (
    let* ids = collect_ids arguments in
    let existing_ids = List.map (fun (i : Todo_core.item) -> i.todo_id) items in
    let* () =
      match List.find_opt (fun i -> not (List.mem i existing_ids)) ids with
      | Some missing -> errorf "todo id %S not found" missing
      | None -> Ok ()
    in
    let to_cancel =
      List.filter
        (fun todo_id ->
          match
            List.find_opt (fun (i : Todo_core.item) -> i.todo_id = todo_id) items
          with
          | Some i -> i.status <> Core.Cancelled
          | None -> false)
        ids
    in
    let max_seq = max_sequence items in
    let* () =
      let to_cancel_items =
        List.filter_map
          (fun todo_id ->
            List.find_opt
              (fun (i : Todo_core.item) -> i.todo_id = todo_id) items)
          to_cancel
      in
      let rec loop seq = function
        | [] -> Ok ()
        | (item : Todo_core.item) :: rest ->
          let* () =
            Result.map ignore
              (Store.append_todo ~session_dir ~id ~todo_id:item.todo_id
                 ~text:item.text ~status:"cancelled" ~sequence:seq)
          in
          loop (seq + 1) rest
      in
      loop (max_seq + 1) to_cancel_items
    in
    success
      (Printf.sprintf "removed %d item(s)\n" (List.length to_cancel)))
