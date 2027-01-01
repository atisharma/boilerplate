type paging =
  | Whole
  | Line_range of int * int
  | Byte_range of int * int

type key = string * string * string * paging

type entry = {
  key : key;
  call_id : string;
  mtime : float;
  size : int;
  result_hash : string;
  mutable visible : bool;
  mutable sequence : int;
}

let entries = Hashtbl.create 64
let mutex = ref (Mutex.create ())
let sequence = ref 0
let max_entries_per_conversation = 64

let canonical_directory path =
  try Unix.realpath path with Unix.Unix_error _ | Sys_error _ -> path

let conversation session_dir id = canonical_directory session_dir, id

let with_lock f =
  let current = !mutex in
  Mutex.lock current;
  Fun.protect ~finally:(fun () -> Mutex.unlock current) f

let next_sequence () =
  sequence := !sequence + 1;
  !sequence

let key_for ~session_dir ~id ~path ~paging =
  let session_dir, id = conversation session_dir id in
  session_dir, id, path, paging

let key_conversation (session_dir, id, _, _) = session_dir, id

let same_conversation key session_dir id =
  let session_dir, id = conversation session_dir id in
  key_conversation key = (session_dir, id)

let evict_oldest ~session_dir ~id =
  let matches =
    Hashtbl.fold
      (fun key entry acc ->
        if same_conversation key session_dir id then (key, entry) :: acc else acc)
      entries []
  in
  if List.length matches >= max_entries_per_conversation then
    let oldest =
      List.fold_left
        (fun best (key, entry) ->
          match best with
          | None -> Some (key, entry)
          | Some (_, current) when entry.sequence < current.sequence ->
            Some (key, entry)
          | some -> some)
        None matches
    in
    match oldest with Some (key, _) -> Hashtbl.remove entries key | None -> ()

let record ~session_dir ~id ~call_id ~path ~paging ~mtime ~size ~result_text =
  let key = key_for ~session_dir ~id ~path ~paging in
  with_lock (fun () ->
      if not (Hashtbl.mem entries key) then evict_oldest ~session_dir ~id;
      Hashtbl.replace entries key
        { key; call_id; mtime; size; result_hash = Digest.string result_text;
          visible = false; sequence = next_sequence () })

let unchanged ~session_dir ~id ~path ~paging ~mtime ~size =
  let key = key_for ~session_dir ~id ~path ~paging in
  with_lock (fun () ->
      match Hashtbl.find_opt entries key with
      | Some entry
        when entry.visible && entry.mtime = mtime && entry.size = size ->
        entry.sequence <- next_sequence ();
        true
      | _ -> false)

let mark_visible ~session_dir ~id ~call_id ~result_text =
  let session_dir, id = conversation session_dir id in
  let result_hash = Digest.string result_text in
  with_lock (fun () ->
      Hashtbl.iter
        (fun _ entry ->
          if key_conversation entry.key = (session_dir, id)
             && entry.call_id = call_id && entry.result_hash = result_hash
          then (
            entry.visible <- true;
            entry.sequence <- next_sequence ()))
        entries)

let reconcile ~session_dir ~id ~visible_results =
  let session_dir, id = conversation session_dir id in
  let visible_hashes =
    List.map (fun (call_id, text) -> call_id, Digest.string text) visible_results
  in
  with_lock (fun () ->
      let remove = ref [] in
      Hashtbl.iter
        (fun key entry ->
          if key_conversation key = (session_dir, id) then (
            let present =
              List.exists
                (fun (call_id, hash) ->
                  call_id = entry.call_id && hash = entry.result_hash)
                visible_hashes
            in
            if present then (
              entry.visible <- true;
              entry.sequence <- next_sequence ())
            else if entry.visible then remove := key :: !remove))
        entries;
      List.iter (fun key -> Hashtbl.remove entries key) !remove)

let reset ~session_dir ~id =
  with_lock (fun () ->
      let remove = ref [] in
      Hashtbl.iter
        (fun key _ ->
          if same_conversation key session_dir id then remove := key :: !remove)
        entries;
      List.iter (fun key -> Hashtbl.remove entries key) !remove)

let reset_all () = with_lock (fun () -> Hashtbl.clear entries)

let reset_after_fork () =
  Hashtbl.clear entries;
  sequence := 0;
  mutex := Mutex.create ()
