module Jsonl = Boilerplate.Jsonl
module Session = Boilerplate.Session
module View = Boilerplate.View

let ok = function
  | Ok value -> value
  | Error error -> failwith error

let value json = { Jsonl.json = json; raw = ""; line = 1; offset = 0 }

let header id =
  value
    (`Assoc
      ["type", `String "session"; "id", `String id; "version", `Int 3;
       "timestamp", `String "2026-01-01T00:00:00Z"])

let message_entry id parent role text =
  value
    (`Assoc
      ["type", `String "message"; "id", `String id;
       "parentId", (match parent with Some parent -> `String parent | None -> `Null);
       "timestamp", `String "2026-01-01T00:00:00Z";
       "message", `Assoc ["role", `String role; "content", `String text; "timestamp", `Int 0]])

let parse values =
  match Session.parse_values values with
  | Error error -> failwith error
  | Ok session -> session

let contains text fragment =
  let fragment_length = String.length fragment in
  let rec loop index =
    index + fragment_length <= String.length text
    && (String.sub text index fragment_length = fragment || loop (index + 1))
  in
  loop 0

let test_render_markdown_provenance_and_headings () =
  let session =
    parse [ header "s"; message_entry "a" None "user" "hello" ]
  in
  let markdown = ok (View.render_markdown session) in
  assert (contains markdown "# Session s");
  assert (contains markdown "<!-- entry a parent null -->");
  assert (contains markdown "## user\n\nhello\n")

let test_render_compaction_and_custom_entries () =
  let session =
    parse
      [ header "s";
        value
          (`Assoc
            ["type", `String "compaction"; "id", `String "c"; "parentId", `Null;
             "timestamp", `String "2026-01-01T00:00:00Z";
             "firstKeptEntryId", `String ""]);
        value
          (`Assoc
            ["type", `String "custom_message"; "id", `String "d";
             "parentId", `String "c"; "timestamp", `String "2026-01-01T00:00:00Z";
             "display", `Bool false]);
        value
          (`Assoc
            ["type", `String "custom_message"; "id", `String "e";
             "parentId", `String "d"; "timestamp", `String "2026-01-01T00:00:00Z";
             "display", `Bool true]);
        value
          (`Assoc
            ["type", `String "branch_summary"; "id", `String "f";
             "parentId", `String "e"; "timestamp", `String "2026-01-01T00:00:00Z"]) ]
  in
  let markdown = ok (View.render_markdown session) in
  assert (contains markdown "> Compaction: <no summary>");
  assert (not (contains markdown "<!-- entry d"));
  assert (contains markdown "> [custom_message entry]");
  assert (contains markdown "> [branch_summary entry]")

let test_hidden_custom_message_does_not_leave_separator () =
  let session =
    parse
      [ header "s";
        message_entry "a" None "user" "hello";
        value
          (`Assoc
            ["type", `String "custom_message"; "id", `String "hidden";
             "parentId", `String "a"; "timestamp", `String "2026-01-01T00:00:00Z";
             "display", `Bool false]);
        message_entry "b" (Some "hidden") "assistant" "world" ]
  in
  let markdown = ok (View.render_markdown session) in
  let expected =
    String.concat ""
      [ "# Session s\n\n";
        "<!-- entry a parent null -->\n";
        "## user\n\nhello\n\n";
        "<!-- entry b parent hidden -->\n";
        "## assistant\n\nworld\n" ]
  in
  assert (markdown = expected)

let test_render_unknown_role_and_missing_message () =
  let session =
    parse
      [ header "s";
        value
          (`Assoc
            ["type", `String "message"; "id", `String "a"; "parentId", `Null;
             "timestamp", `String "2026-01-01T00:00:00Z";
             "message", `Assoc ["content", `String "no role"; "timestamp", `Int 0]]) ]
  in
  assert (contains (ok (View.render_markdown session)) "## unknown");
  let session =
    parse
      [ header "s";
        value
          (`Assoc
            ["type", `String "message"; "id", `String "a"; "parentId", `Null;
             "timestamp", `String "2026-01-01T00:00:00Z"]) ]
  in
  match View.render_markdown session with
  | Error error -> assert (contains error "message entry has no message object")
  | Ok _ -> failwith "render_markdown accepted a message without a message object"

let test_render_context_uses_context_header () =
  let session =
    parse [ header "s"; message_entry "a" None "user" "hello" ]
  in
  let markdown = ok (View.render_context session) in
  assert (String.starts_with ~prefix:"# Context s\n\n" markdown);
  assert (contains markdown "## user")

let () =
  test_render_markdown_provenance_and_headings ();
  test_render_compaction_and_custom_entries ();
  test_hidden_custom_message_does_not_leave_separator ();
  test_render_unknown_role_and_missing_message ();
  test_render_context_uses_context_header ();
  print_endline "test_view: ok"
