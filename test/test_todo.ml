let ( let* ) = Result.bind

module Todo = Boilerplate.Todo
module Todo_core = Boilerplate.Todo_core
module Store = Boilerplate.Store
module Session = Boilerplate.Session
module Jsonl = Boilerplate.Jsonl
module Compaction = Boilerplate.Compaction
module Tool = Boilerplate.Tool

let value json = { Jsonl.json = json; raw = ""; line = 1; offset = 0 }

let header id =
  value
    (`Assoc
      ["type", `String "session"; "id", `String id; "version", `Int 3])

let todo_entry id parent todo_id text status sequence =
  value
    (`Assoc
      ["type", `String "todo"; "id", `String id;
       "parentId", (match parent with Some p -> `String p | None -> `Null);
       "timestamp", `String "2026-01-01T00:00:00Z";
       "todoId", `String todo_id; "text", `String text;
       "status", `String status; "sequence", `Int sequence])

let make_session id entries =
  match Session.parse_values (header id :: entries) with
  | Ok s -> s
  | Error e -> failwith e

let contains_substring haystack needle =
  let hlen = String.length haystack in
  let nlen = String.length needle in
  let rec loop i =
    if i + nlen > hlen then false
    else if String.sub haystack i nlen = needle then true
    else loop (i + 1)
  in
  nlen = 0 || loop 0

let with_temp_dir f =
  let dir = Filename.temp_file "todo_test" "" in
  Unix.unlink dir;
  Unix.mkdir dir 0o755;
  Fun.protect ~finally:(fun () ->
    let cmd = Printf.sprintf "rm -rf %s" dir in
    ignore (Sys.command cmd)) (fun () -> f dir)

let test_current_items () =
  let entries =
    [ todo_entry "e1" None "todo-1" "First task" "pending" 1;
      todo_entry "e2" (Some "e1") "todo-2" "Second task" "in_progress" 2;
      todo_entry "e3" (Some "e2") "todo-1" "First task updated" "completed" 3 ]
  in
  let session = make_session "test-session" entries in
  match Todo_core.current_items session.Session.entries with
  | Ok items ->
    assert (List.length items = 2);
    let item1 = List.find (fun (i : Todo_core.item) -> i.todo_id = "todo-1") items in
    assert (item1.text = "First task updated");
    assert (item1.status = Todo_core.Completed);
    assert (item1.sequence = 3);
    let item2 = List.find (fun (i : Todo_core.item) -> i.todo_id = "todo-2") items in
    assert (item2.text = "Second task");
    assert (item2.status = Todo_core.In_progress)
  | Error e -> failwith e

let test_render_open () =
  let items =
    [ { Todo_core.todo_id = "todo-1"; text = "Task Alpha"; status = Todo_core.Pending;
        sequence = 1 };
      { Todo_core.todo_id = "todo-2"; text = "Task Beta"; status = Todo_core.Completed;
        sequence = 2 };
      { Todo_core.todo_id = "todo-3"; text = "Task Gamma"; status = Todo_core.In_progress;
        sequence = 3 } ]
  in
  let rendered = Todo_core.render_open items in
  assert (contains_substring rendered "Task Alpha");
  assert (contains_substring rendered "Task Gamma");
  assert (not (contains_substring rendered "Task Beta"))

let test_render_empty () =
  match Todo_core.render [] with
  | "Todo list is empty.\n" -> ()
  | _ -> failwith "Expected empty render"

let test_render_excludes_cancelled () =
  let items =
    [ { Todo_core.todo_id = "todo-1"; text = "Task Alpha"; status = Todo_core.Pending;
        sequence = 1 };
      { Todo_core.todo_id = "todo-2"; text = "Task Beta"; status = Todo_core.Cancelled;
        sequence = 2 } ]
  in
  let rendered = Todo_core.render items in
  assert (contains_substring rendered "Task Alpha");
  assert (not (contains_substring rendered "Task Beta"))

let test_render_open_capped () =
  (* Create many items with long text to exceed the cap *)
  let items =
    List.init 100 (fun i ->
      { Todo_core.todo_id = Printf.sprintf "todo-%d" i;
        text = String.make 100 'x';
        status = Todo_core.Pending;
        sequence = i })
  in
  let rendered = Todo_core.render_open items in
  (* Should be capped at 4000 bytes *)
  assert (String.length rendered <= 4000);
  assert (contains_substring rendered "truncated")

let test_execute_add_and_list dir =
  let session_id = "test-add" in
  (* Create initial session *)
  let header_line =
    `Assoc ["type", `String "session"; "id", `String session_id;
            "version", `Int 3]
  in
  let session_path = Filename.concat dir (session_id ^ ".jsonl") in
  let oc = open_out session_path in
  output_string oc (Yojson.Basic.to_string header_line ^ "\n");
  close_out oc;
  (* Add a todo *)
  let add_args = `Assoc ["action", `String "add"; "text", `String "Test task"] in
  (match Todo.execute ~session_dir:dir ~id:session_id add_args with
   | Ok _ -> ()
   | Error e -> failwith ("add failed: " ^ e));
  (* List should show the item *)
  let list_args = `Assoc ["action", `String "list"] in
  (match Todo.execute ~session_dir:dir ~id:session_id list_args with
   | Ok output ->
     assert (contains_substring output.Tool.stdout "Test task");
     assert (contains_substring output.Tool.stdout "pending")
   | Error e -> failwith ("list failed: " ^ e))

let test_execute_add_rejects_status dir =
  let session_id = "test-add-status" in
  let header_line =
    `Assoc ["type", `String "session"; "id", `String session_id;
            "version", `Int 3]
  in
  let session_path = Filename.concat dir (session_id ^ ".jsonl") in
  let oc = open_out session_path in
  output_string oc (Yojson.Basic.to_string header_line ^ "\n");
  close_out oc;
  let add_args =
    `Assoc ["action", `String "add"; "text", `String "Test";
            "status", `String "in_progress"]
  in
  match Todo.execute ~session_dir:dir ~id:session_id add_args with
  | Ok _ -> failwith "add should reject status"
  | Error e ->
    assert (contains_substring e "does not accept status")

let test_execute_update dir =
  let session_id = "test-update" in
  let header_line =
    `Assoc ["type", `String "session"; "id", `String session_id;
            "version", `Int 3]
  in
  let session_path = Filename.concat dir (session_id ^ ".jsonl") in
  let oc = open_out session_path in
  output_string oc (Yojson.Basic.to_string header_line ^ "\n");
  close_out oc;
  (* Add a todo *)
  let add_args = `Assoc ["action", `String "add"; "text", `String "Original"] in
  (match Todo.execute ~session_dir:dir ~id:session_id add_args with
   | Ok _ -> ()
   | Error e -> failwith ("add failed: " ^ e));
  (* Read the session to get the todo id *)
  let* session = Store.read ~session_dir:dir ~id:session_id in
  let* active = Session.active_path session in
  let* items = Todo_core.current_items active in
  let todo_id = (List.hd items).todo_id in
  (* Update the status *)
  let update_args =
    `Assoc ["action", `String "update"; "id", `String todo_id;
            "done", `Bool true]
  in
  (match Todo.execute ~session_dir:dir ~id:session_id update_args with
   | Ok _ -> ()
   | Error e -> failwith ("update failed: " ^ e));
  (* Verify status changed *)
  let* session2 = Store.read ~session_dir:dir ~id:session_id in
  let* active2 = Session.active_path session2 in
  let* items2 = Todo_core.current_items active2 in
  let item = List.find (fun (i : Todo_core.item) -> i.todo_id = todo_id) items2 in
  assert (item.status = Todo_core.Completed);
  Ok ()

let test_with_open_todos dir =
  let session_id = "test-compaction" in
  let header_line =
    `Assoc ["type", `String "session"; "id", `String session_id;
            "version", `Int 3]
  in
  let session_path = Filename.concat dir (session_id ^ ".jsonl") in
  let oc = open_out session_path in
  output_string oc (Yojson.Basic.to_string header_line ^ "\n");
  (* Add message entries to make compaction possible *)
  for i = 1 to 5 do
    let msg =
      `Assoc ["type", `String "message";
              "id", `String (Printf.sprintf "m%d" i);
              "parentId", `Null;
              "timestamp", `String "2026-01-01T00:00:00Z";
              "message", `Assoc ["role", `String "user";
                                 "content", `String (Printf.sprintf "Message %d" i);
                                 "timestamp", `Int i]]
    in
    output_string oc (Yojson.Basic.to_string msg ^ "\n")
  done;
  (* Add a todo entry *)
  let todo =
    `Assoc ["type", `String "todo"; "id", `String "t1"; "parentId", `Null;
            "timestamp", `String "2026-01-01T00:00:00Z";
            "todoId", `String "todo-1"; "text", `String "Open task";
            "status", `String "pending"; "sequence", `Int 1]
  in
  output_string oc (Yojson.Basic.to_string todo ^ "\n");
  close_out oc;
  (* Read session and test with_open_todos *)
  let* session = Store.read ~session_dir:dir ~id:session_id in
  let summary = "Some summary text" in
  (match Compaction.with_open_todos session summary with
   | Ok result ->
     assert (contains_substring result "Open task");
     assert (contains_substring result "## Open Todo Items")
   | Error e -> failwith ("with_open_todos failed: " ^ e));
  Ok ()

let test_strip_and_rerender dir =
  let session_id = "test-strip" in
  let header_line =
    `Assoc ["type", `String "session"; "id", `String session_id;
            "version", `Int 3]
  in
  let session_path = Filename.concat dir (session_id ^ ".jsonl") in
  let oc = open_out session_path in
  output_string oc (Yojson.Basic.to_string header_line ^ "\n");
  (* Add a todo entry *)
  let todo =
    `Assoc ["type", `String "todo"; "id", `String "t1"; "parentId", `Null;
            "timestamp", `String "2026-01-01T00:00:00Z";
            "todoId", `String "todo-1"; "text", `String "First task";
            "status", `String "pending"; "sequence", `Int 1]
  in
  output_string oc (Yojson.Basic.to_string todo ^ "\n");
  close_out oc;
  let* session = Store.read ~session_dir:dir ~id:session_id in
  (* Simulate a summary that already has an Open Todo Items section *)
  let old_summary =
    "Some summary\n\n## Open Todo Items\n- [pending] todo-1: Old task\n\n## Next Step\nDo something"
  in
  let* result = Compaction.with_open_todos session old_summary in
  (* Should have exactly one Open Todo Items section with current text *)
  let count_occurrences str substr =
    let rec count idx acc =
      match
        let rec find i =
          if i + String.length substr > String.length str then None
          else if String.sub str i (String.length substr) = substr then Some i
          else find (i + 1)
        in
        find idx
      with
      | None -> acc
      | Some pos -> count (pos + String.length substr) (acc + 1)
    in
    count 0 0
  in
  let section_count = count_occurrences result "## Open Todo Items" in
  assert (section_count = 1);
  assert (contains_substring result "First task");
  assert (not (contains_substring result "Old task"));
  Ok ()

let test_crlf_strip dir =
  let session_id = "test-crlf" in
  let header_line =
    `Assoc ["type", `String "session"; "id", `String session_id;
            "version", `Int 3]
  in
  let session_path = Filename.concat dir (session_id ^ ".jsonl") in
  let oc = open_out session_path in
  output_string oc (Yojson.Basic.to_string header_line ^ "\n");
  let todo =
    `Assoc ["type", `String "todo"; "id", `String "t1"; "parentId", `Null;
            "timestamp", `String "2026-01-01T00:00:00Z";
            "todoId", `String "todo-1"; "text", `String "Current task";
            "status", `String "pending"; "sequence", `Int 1]
  in
  output_string oc (Yojson.Basic.to_string todo ^ "\n");
  close_out oc;
  let* session = Store.read ~session_dir:dir ~id:session_id in
  (* Summary with CRLF and trailing spaces *)
  let old_summary =
    "Summary\r\n\r\n## Open Todo Items  \r\n- [pending] todo-1: Old task\r\n\r\n## Next Step\r\nDo something"
  in
  let* result = Compaction.with_open_todos session old_summary in
  (* Should strip the old section despite CRLF *)
  assert (not (contains_substring result "Old task"));
  assert (contains_substring result "Current task");
  Ok ()

let () =
  test_current_items ();
  test_render_open ();
  test_render_empty ();
  test_render_excludes_cancelled ();
  test_render_open_capped ();
  with_temp_dir (fun dir ->
    test_execute_add_and_list dir;
    test_execute_add_rejects_status dir;
    match test_execute_update dir with
    | Ok () -> ()
    | Error e -> failwith e);
  with_temp_dir (fun dir ->
    match test_with_open_todos dir with
    | Ok () -> ()
    | Error e -> failwith e);
  with_temp_dir (fun dir ->
    match test_strip_and_rerender dir with
    | Ok () -> ()
    | Error e -> failwith e);
  with_temp_dir (fun dir ->
    match test_crlf_strip dir with
    | Ok () -> ()
    | Error e -> failwith e);
  print_endline "All todo tests passed"
