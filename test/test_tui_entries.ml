module Entries = Boilerplate.Tui_entries
module Markdown = Boilerplate.Tui_markdown
module Session = Boilerplate.Session
module Store = Boilerplate.Store
module Jsonl = Boilerplate.Jsonl

let ok = function
  | Ok value -> value
  | Error error -> failwith error

let contains text fragment =
  let length = String.length fragment in
  let rec loop index =
    index + length <= String.length text
    && (String.sub text index length = fragment || loop (index + 1))
  in
  loop 0

let ends_with text suffix =
  let text_length = String.length text in
  let suffix_length = String.length suffix in
  suffix_length <= text_length
  && String.sub text (text_length - suffix_length) suffix_length = suffix

let rec remove_tree path =
  if Sys.is_directory path then (
    Array.iter (fun name -> remove_tree (Filename.concat path name)) (Sys.readdir path);
    Unix.rmdir path)
  else Sys.remove path

let with_temp_dir f =
  let path = Filename.temp_file "boilerplate-tui-entries" "" in
  Sys.remove path;
  Unix.mkdir path 0o755;
  Fun.protect ~finally:(fun () -> remove_tree path) (fun () -> f path)

let write path text =
  let channel = open_out_bin path in
  Fun.protect ~finally:(fun () -> close_out channel) (fun () -> output_string channel text)

let message id parent_id role text =
  Session.message_json ~id ~parent_id ~timestamp:"T" ~role ~text ~message_timestamp:0

let content_message id parent_id role content =
  Session.message_content_json ~id ~parent_id ~timestamp:"T" ~role ~content
    ~message_timestamp:0

let write_session directory id entries =
  let header = Session.header_json ~id ~cwd:"/tmp/work" ~timestamp:"T" () in
  let path = Store.session_path directory id in
  write path (String.concat "" (List.map Jsonl.encode (header :: entries)))

let make_item id role preview : Entries.item = { id; role; preview }

let item_ids items = List.map (fun item -> item.Entries.id) items

let find_item id items = List.find (fun item -> item.Entries.id = id) items

let selected_id selector =
  match Entries.selected selector with
  | Some item -> item.Entries.id
  | None -> failwith "expected a selected entry"

let test_active_path_rollback_excludes_old_branch () =
  with_temp_dir (fun directory ->
      let entries =
        [ message "a" None "user" " kept user ";
          message "old" (Some "a") "assistant" "old assistant";
          message "old-branch" (Some "old") "user" "old branch";
          Session.rollback_json ~id:"rollback" ~parent_id:(Some "old-branch")
            ~timestamp:"T" ~target_id:"a";
          message "new" (Some "a") "assistant" "new assistant" ]
      in
      write_session directory "session" entries;
      let items = ok (Entries.load ~session_dir:directory ~id:"session") in
      assert (item_ids items = [ "a"; "new" ]);
      assert (List.map (fun item -> item.Entries.role) items = [ "user"; "assistant" ]);
      assert (List.map (fun item -> item.Entries.preview) items =
              [ "kept user"; "new assistant" ]))

let test_load_filters_roles_and_kinds () =
  with_temp_dir (fun directory ->
      let tool_result =
        Session.tool_result_json ~id:"tool" ~parent_id:(Some "system") ~timestamp:"T"
          ~tool_call_id:"call" ~tool_name:"shell" ~text:"output" ~is_error:false
          ~message_timestamp:0 ~details:None
      in
      let entries =
        [ message "user" None "user" "visible user";
          message "system" (Some "user") "system" "hidden system";
          tool_result;
          Session.custom_message_json ~id:"custom" ~parent_id:(Some "tool")
            ~timestamp:"T" ~content:(`String "hidden custom");
          message "assistant" (Some "custom") "assistant" "visible assistant" ]
      in
      write_session directory "session" entries;
      let items = ok (Entries.load ~session_dir:directory ~id:"session") in
      assert (item_ids items = [ "user"; "assistant" ]);
      assert (List.map (fun item -> item.Entries.preview) items =
              [ "visible user"; "visible assistant" ]))

let test_preview_sanitisation_and_truncation () =
  with_temp_dir (fun directory ->
      let blocks =
        `List
          [ `Assoc
              [ "type", `String "text";
                "text", `String "  hello\n\tworld\027  " ];
            `Assoc [ "type", `String "text"; "text", `String "next\013block" ];
            `Assoc [ "type", `String "image"; "source", `String "ignored" ] ]
      in
      let wide = String.concat "" (List.init 60 (fun _ -> "\xe7\x95\x8c")) in
      let entries =
        [ content_message "sanitised" None "user" blocks;
          content_message "long" (Some "sanitised") "assistant"
            (`String (String.make 120 'x'));
          content_message "wide" (Some "long") "user" (`String wide) ]
      in
      write_session directory "session" entries;
      let items = ok (Entries.load ~session_dir:directory ~id:"session") in
      let sanitised = find_item "sanitised" items in
      assert (sanitised.Entries.preview = "hello world next block");
      assert (not (String.contains sanitised.Entries.preview '\n'));
      assert (not (String.contains sanitised.Entries.preview '\t'));
      let long = find_item "long" items in
      assert (long.Entries.preview = String.make 97 'x' ^ "...");
      assert (Markdown.display_width long.Entries.preview = 100);
      let wide_item = find_item "wide" items in
      assert (Markdown.display_width wide_item.Entries.preview <= 100);
      assert (ends_with wide_item.Entries.preview "..."))

let test_missing_session_returns_error () =
  with_temp_dir (fun directory ->
      match Entries.load ~session_dir:directory ~id:"missing" with
      | Error error -> assert (contains error "missing")
      | Ok _ -> failwith "load accepted a missing session")

let row_id (row : Entries.row) =
  let entry = row.Entries.entry in
  entry.Entries.id

let visible_ids selector =
  Array.to_list selector.Entries.rows |> List.map row_id

let row_by_id id selector =
  Array.to_list selector.Entries.rows
  |> List.find (fun row -> row_id row = id)

let test_tree_starts_collapsed () =
  let items =
    [ make_item "leading" "assistant" "leading preview";
      make_item "a" "user" "preview a";
      make_item "b" "assistant" "preview b";
      make_item "c" "user" "preview c";
      make_item "d" "assistant" "preview d" ]
  in
  let current = Entries.selector ~height:10 items in
  assert (Array.length current.Entries.items = 5);
  assert (current.Entries.expanded = []);
  assert (visible_ids current = [ "leading"; "a"; "c" ]);
  let leading = row_by_id "leading" current in
  assert (leading.Entries.depth = 0);
  assert (leading.Entries.child_count = 0);
  assert (not leading.Entries.expanded);
  let a = row_by_id "a" current in
  assert (a.Entries.depth = 0);
  assert (a.Entries.child_count = 1);
  assert (not a.Entries.expanded)

let test_expand_reveals_assistant_children () =
  let items =
    [ make_item "a" "user" "preview a";
      make_item "b" "assistant" "preview b";
      make_item "b2" "assistant" "preview b2";
      make_item "c" "user" "preview c";
      make_item "d" "assistant" "preview d" ]
  in
  let initial = Entries.selector ~height:10 items in
  let current = Entries.move ~height:10 (-1) initial in
  assert (selected_id current = "a");
  let expanded = Entries.expand current in
  assert (visible_ids expanded = [ "a"; "b"; "b2"; "c" ]);
  assert (selected_id expanded = "a");
  let a = row_by_id "a" expanded in
  assert (a.Entries.child_count = 2);
  assert (a.Entries.expanded);
  let b = row_by_id "b" expanded in
  assert (b.Entries.depth = 1);
  assert (b.Entries.child_count = 0);
  assert (not b.Entries.expanded)

let test_collapse_hides_assistant_children_again () =
  let items =
    [ make_item "a" "user" "preview a";
      make_item "b" "assistant" "preview b";
      make_item "c" "user" "preview c";
      make_item "d" "assistant" "preview d" ]
  in
  let initial = Entries.selector ~height:10 items in
  let current = Entries.move ~height:10 (-1) initial in
  let expanded = Entries.expand current in
  let collapsed = Entries.collapse expanded in
  assert (visible_ids collapsed = [ "a"; "c" ]);
  assert (selected_id collapsed = "a");
  assert (collapsed.Entries.expanded = []);
  assert (not (row_by_id "a" collapsed).Entries.expanded)

let test_toggle_flips_turn_expansion () =
  let items =
    [ make_item "a" "user" "preview a";
      make_item "b" "assistant" "preview b";
      make_item "c" "user" "preview c" ]
  in
  let initial = Entries.selector ~height:10 items in
  let current = Entries.move ~height:10 (-1) initial in
  let expanded = Entries.toggle current in
  assert (visible_ids expanded = [ "a"; "b"; "c" ]);
  let collapsed = Entries.toggle expanded in
  assert (visible_ids collapsed = [ "a"; "c" ])

let test_move_clamps_over_visible_rows () =
  let items =
    [ make_item "a" "user" "alpha";
      make_item "b" "assistant" "beta";
      make_item "c" "user" "gamma";
      make_item "d" "assistant" "delta";
      make_item "e" "user" "epsilon";
      make_item "f" "assistant" "zeta" ]
  in
  let current = Entries.selector ~height:2 items in
  assert (visible_ids current = [ "a"; "c"; "e" ]);
  assert (current.Entries.selected = 2);
  assert (current.Entries.top = 1);
  assert (selected_id current = "e");
  let current = Entries.move ~height:2 (-1) current in
  assert (current.Entries.selected = 1);
  assert (current.Entries.top = 1);
  assert (selected_id current = "c");
  let current = Entries.move ~height:2 (-100) current in
  assert (current.Entries.selected = 0);
  assert (current.Entries.top = 0);
  assert (selected_id current = "a");
  let current = Entries.move ~height:2 100 current in
  assert (current.Entries.selected = 2);
  assert (current.Entries.top = 1);
  assert (selected_id current = "e");
  let empty = Entries.selector ~height:3 [] in
  assert (Array.length empty.Entries.items = 0);
  assert (Array.length empty.Entries.rows = 0);
  assert (empty.Entries.selected = 0);
  assert (empty.Entries.top = 0);
  assert (Entries.selected empty = None);
  let empty = Entries.move ~height:3 10 empty in
  assert (empty.Entries.selected = 0);
  assert (empty.Entries.top = 0);
  assert (Entries.selected empty = None)

let test_selected_returns_chosen_item () =
  let items =
    [ make_item "a" "user" "preview a";
      make_item "b" "assistant" "preview b";
      make_item "c" "user" "preview c" ]
  in
  let initial = Entries.selector ~height:10 items in
  let current = Entries.move ~height:10 (-1) initial in
  let expanded = Entries.expand current in
  let child = Entries.move ~height:10 1 expanded in
  match Entries.selected child with
  | Some item ->
    assert (item.Entries.id = "b");
    assert (item.Entries.role = "assistant");
    assert (item.Entries.preview = "preview b")
  | None -> failwith "expected the chosen child item"

let test_selector_rendering () =
  let items =
    [ make_item "a" "user" "preview a";
      make_item "b" "assistant" "preview b";
      make_item "c" "user" "preview c" ]
  in
  let collapsed = Entries.selector ~height:10 items in
  let collapsed_lines = Entries.selector_lines collapsed ~width:100 in
  assert (List.length collapsed_lines = 3);
  let title = List.hd collapsed_lines in
  let title_span = List.hd title in
  assert (title_span.Markdown.style.bold);
  assert (title_span.Markdown.text =
          "select entry (Up/Down or j/k, PageUp/PageDown, Right expand, Left collapse, Enter, Esc):");
  assert (List.map Markdown.plain (List.tl collapsed_lines) =
          [ "  + user a preview a"; ">   user c preview c" ]);
  let current = Entries.move ~height:10 (-1) collapsed in
  let expanded = Entries.expand current in
  let lines = Entries.selector_lines expanded ~width:100 in
  assert (List.map Markdown.plain (List.tl lines) =
          [ "> - user a preview a";
            "      assistant b preview b";
            "    user c preview c" ]);
  let narrow = Entries.selector_lines ~title:"A very long title" expanded ~width:12 in
  assert (List.for_all
            (fun line -> Markdown.display_width (Markdown.plain line) <= 12)
            narrow);
  assert (contains (Markdown.plain (List.hd narrow)) "...");
  assert ((List.hd (List.hd narrow)).Markdown.style.bold);
  let empty = Entries.selector ~height:2 [] in
  assert (List.length (Entries.selector_lines empty ~width:100) = 1)

let () =
  Test_support.run_tests
    [ test_active_path_rollback_excludes_old_branch;
      test_load_filters_roles_and_kinds;
      test_preview_sanitisation_and_truncation;
      test_missing_session_returns_error;
      test_tree_starts_collapsed;
      test_expand_reveals_assistant_children;
      test_collapse_hides_assistant_children_again;
      test_toggle_flips_turn_expansion;
      test_move_clamps_over_visible_rows;
      test_selected_returns_chosen_item;
      test_selector_rendering ]
