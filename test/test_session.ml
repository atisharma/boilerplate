module Jsonl = Boilerplate.Jsonl
module Session = Boilerplate.Session
module Context = Boilerplate.Context
module Compaction = Boilerplate.Compaction
module Content = Boilerplate.Content
module Util = Boilerplate.Util
module Session_source = Boilerplate.Session_source
module Hidden_unicode = Boilerplate.Hidden_unicode

let value json = { Jsonl.json = json; raw = ""; line = 1; offset = 0 }

let header ?(version = 3) id =
  value
    (`Assoc
      ["type", `String "session"; "id", `String id; "version", `Int version])

let entry id parent kind =
  value
    (`Assoc
      ["type", `String kind; "id", `String id;
       "parentId", (match parent with Some parent -> `String parent | None -> `Null);
       "timestamp", `String "2026-01-01T00:00:00Z"])

let message_entry id parent role text =
  value
    (`Assoc
      ["type", `String "message"; "id", `String id;
       "parentId", (match parent with Some parent -> `String parent | None -> `Null);
       "timestamp", `String "2026-01-01T00:00:00Z";
       "message", `Assoc ["role", `String role; "content", `String text; "timestamp", `Int 0]])

let context_edit id parent target replacement =
  value
    (`Assoc
      ["type", `String "context_edit"; "id", `String id;
       "parentId", (match parent with Some parent -> `String parent | None -> `Null);
       "timestamp", `String "2026-01-01T00:00:00Z"; "targetId", `String target;
       "replacement", replacement])

let rollback_entry id parent target =
  value
    (`Assoc
      ["type", `String "custom"; "id", `String id;
       "parentId", (match parent with Some parent -> `String parent | None -> `Null);
       "timestamp", `String "2026-01-01T00:00:00Z";
       "customType", `String "boilerplate.rollback";
       "data", `Assoc ["targetId", `String target]])

let compaction id parent first_kept =
  value
    (`Assoc
      ["type", `String "compaction"; "id", `String id;
       "parentId", (match parent with Some parent -> `String parent | None -> `Null);
       "timestamp", `String "2026-01-01T00:00:00Z"; "summary", `String "summary";
       "firstKeptEntryId", `String first_kept])

let compaction_with_summary id parent first_kept summary =
  value
    (`Assoc
      ["type", `String "compaction"; "id", `String id;
       "parentId", (match parent with Some parent -> `String parent | None -> `Null);
       "timestamp", `String "2026-01-01T00:00:00Z"; "summary", `String summary;
       "firstKeptEntryId", `String first_kept])

let parse values =
  match Session.parse_values values with
  | Error error -> failwith error
  | Ok session -> session

let ok = function
  | Ok value -> value
  | Error error -> failwith error

let recovery_note =
  "Recovery: use session_search and session_read to retrieve raw entries omitted by compaction; entry ids identify raw session entries."

let count_occurrences text fragment =
  let length = String.length fragment in
  let rec loop index count =
    if index + length > String.length text then count
    else if String.sub text index length = fragment then loop (index + length) (count + 1)
    else loop (index + 1) count
  in
  loop 0 0

let contains text fragment =
  let length = String.length fragment in
  let rec loop index =
    index + length <= String.length text
    && (String.sub text index length = fragment || loop (index + 1))
  in
  loop 0

let expect_parse_error values fragment =
  match Session.parse_values values with
  | Error error -> assert (contains error fragment)
  | Ok _ -> failwith ("parse_values accepted input expected to fail with: " ^ fragment)

let ids (entries : Session.entry list) =
  List.map
    (fun entry ->
      match entry.Session.id with
      | Some id -> id
      | None -> assert false)
    entries

let test_reads_one_jsonl_record () =
  let path = Filename.temp_file "boilerplate-jsonl" ".jsonl" in
  Fun.protect
    ~finally:(fun () -> try Sys.remove path with Sys_error _ -> ())
    (fun () ->
      let channel = open_out_bin path in
      output_string channel "{\"type\":\"session\"}\n";
      close_out channel;
      match Jsonl.read_file path with
      | Error error -> failwith error
      | Ok records ->
        assert (List.length records = 1);
        assert ((List.hd records).text = "{\"type\":\"session\"}"))

let test_blank_jsonl_lines_are_ignored () =
  let path = Filename.temp_file "boilerplate-blank" ".jsonl" in
  Fun.protect
    ~finally:(fun () -> try Sys.remove path with Sys_error _ -> ())
    (fun () ->
      let channel = open_out_bin path in
      output_string channel "{\"type\":\"session\"}\n\n";
      close_out channel;
      match Jsonl.parse_file path with
      | Error error -> failwith error
      | Ok values -> assert (List.length values = 1))

let test_header_project_fields_are_preserved () =
  let raw =
    "{\"type\":\"session\",\"id\":\"s\",\"version\":3,\"projectDir\":\"/tmp/project\",\"projectReadOnly\":true,\"network\":\"lan\",\"future\":\"kept\"}"
  in
  let header_value = value (Yojson.Basic.from_string raw) in
  let header_value = { header_value with Jsonl.raw = raw } in
  let session = parse [header_value] in
  assert (session.Session.header.raw.Jsonl.raw = raw);
  assert
    (Boilerplate.Util.field "projectDir" session.Session.header.raw.Jsonl.json
    = Some (`String "/tmp/project"));
  assert
    (Boilerplate.Util.field "projectReadOnly" session.Session.header.raw.Jsonl.json
    = Some (`Bool true));
  assert (Session.network session = Some "lan")

let test_non_string_header_cwd_is_rejected () =
  let invalid_header =
    value
      (`Assoc
        ["type", `String "session"; "id", `String "s"; "version", `Int 3;
         "cwd", `Int 1])
  in
  match Session.parse_values [invalid_header] with
  | Error _ -> ()
  | Ok _ -> failwith "non-string cwd was accepted"

let test_header_only_session_has_empty_active_path () =
  let session = parse [header "empty"] in
  match Session.active_path session with
  | Error error -> failwith error
  | Ok path -> assert (path = [])

let test_active_path_uses_last_entry_as_leaf () =
  let session =
    parse
      [header "s"; entry "a" None "message"; entry "b" (Some "a") "message";
       entry "c" (Some "b") "message"; entry "d" (Some "a") "message"]
  in
  match Session.active_path session with
  | Error error -> failwith error
  | Ok path -> assert (ids path = ["a"; "d"])

let test_path_to_follows_parent_links () =
  let session =
    parse
      [header "s"; entry "a" None "message"; entry "b" (Some "a") "message";
       entry "c" (Some "b") "message"]
  in
  match Session.path_to session "c" with
  | Error error -> failwith error
  | Ok path -> assert (ids path = ["a"; "b"; "c"])

let test_usage_entries_are_not_active_or_model_context () =
  let usage =
    value
      (`Assoc
        ["type", `String "usage"; "id", `String "u"; "parentId", `String "a";
         "timestamp", `String "2026-01-01T00:00:00Z"; "modelCalls", `Int 1;
         "usage", `Assoc ["promptTokens", `Int 3]])
  in
  let session =
    parse
      [header "s"; message_entry "a" None "user" "question";
       usage; message_entry "b" (Some "u") "assistant" "answer"]
  in
  assert (ids (ok (Session.active_path session)) = ["a"; "b"]);
  let messages = ok (Context.messages session) in
  assert (List.length messages = 2);
  assert (List.map (fun message -> message.Context.role) messages = ["user"; "assistant"])

let test_usage_entry_as_latest_leaf_does_not_change_active_path () =
  let usage = entry "u" (Some "a") "usage" in
  let session = parse [header "s"; message_entry "a" None "user" "question"; usage] in
  assert (ids (ok (Session.active_path session)) = ["a"]);
  assert (List.length (ok (Context.messages session)) = 1)

let test_unknown_entry_type_is_preserved () =
  let session = parse [header "s"; entry "x" None "future_entry"] in
  match session.Session.entries with
  | [entry] -> assert (entry.Session.kind = "future_entry")
  | _ -> assert false

let test_duplicate_entry_ids_are_rejected () =
  match
    Session.parse_values
      [header "s"; entry "x" None "message"; entry "x" None "message"]
  with
  | Error _ -> ()
  | Ok _ -> failwith "duplicate entry id was accepted"

let test_context_entries_apply_compaction () =
  let session =
    parse
      [header "s"; entry "a" None "message"; entry "b" (Some "a") "message";
       entry "c" (Some "b") "message"; compaction "d" (Some "c") "b";
       entry "e" (Some "d") "message"]
  in
  let raw = ok (Session.active_path session) in
  assert (ids raw = ["a"; "b"; "c"; "d"; "e"]);
  let context = ok (Session.context_entries session) in
  assert (ids context = ["d"; "b"; "c"; "e"])

let test_compact_all_context_keeps_only_checkpoint_and_tail () =
  let session =
    parse
      [header "s"; entry "a" None "message"; entry "b" (Some "a") "message";
       compaction "c" (Some "b") ""; entry "d" (Some "c") "message"]
  in
  let context = ok (Session.context_entries session) in
  assert (ids context = ["c"; "d"])

let test_context_edit_null_omits_target_from_model_context () =
  let session =
    parse
      [header "s"; message_entry "a" None "user" "original";
       context_edit "b" (Some "a") "a" `Null]
  in
  let messages = ok (Context.messages session) in
  assert (messages = [])

let test_context_edit_replaces_projected_content () =
  let replacement = `Assoc ["content", `String "edited"] in
  let session =
    parse
      [header "s"; message_entry "a" None "user" "original";
       context_edit "b" (Some "a") "a" replacement]
  in
  let messages = ok (Context.messages session) in
  assert (List.length messages = 1);
  let content = Yojson.Basic.to_string (List.hd messages).Context.content in
  assert (contains content "edited");
  assert (not (contains content "original"))

let test_rollback_ignores_unrelated_trailing_branch () =
  let session =
    parse
      [header "s"; entry "a" None "message"; entry "b" (Some "a") "message";
       rollback_entry "r" (Some "b") "a"; entry "c" (Some "b") "message"]
  in
  let path = ok (Session.active_path session) in
  assert (ids path = ["a"])

let test_compaction_summary_collapses_whitespace () =
  let session =
    parse
      [header "s"; message_entry "a" None "user" "first\nsecond";
       message_entry "b" (Some "a") "assistant" "answer";
       message_entry "c" (Some "b") "user" "last"]
  in
  let plan = ok (Compaction.plan session ~keep_user_turns:1) in
  assert (contains plan.summary "first second")

let expect_plan_error values keep_user_turns fragment =
  match Compaction.plan (parse values) ~keep_user_turns with
  | Error error -> assert (contains error fragment)
  | Ok _ -> failwith ("Compaction.plan accepted input expected to fail with: " ^ fragment)

let test_compaction_plan_keep_edges () =
  (* Negative keep clamps to compact-all: no entry is kept. *)
  let session =
    parse
      [ header "s"; message_entry "a" None "user" "first";
        message_entry "b" (Some "a") "assistant" "answer";
        message_entry "c" (Some "b") "user" "last" ]
  in
  let plan = ok (Compaction.plan session ~keep_user_turns:(-1)) in
  assert (plan.first_kept_entry_id = "");
  assert (contains plan.summary "last");
  (* Keeping more user turns than exist is nothing to compact. *)
  expect_plan_error
    [ header "s"; message_entry "a" None "user" "first";
      message_entry "b" (Some "a") "assistant" "answer";
      message_entry "c" (Some "b") "user" "last" ]
    5 "nothing to compact";
  (* Sessions without user messages cannot compact either. *)
  expect_plan_error
    [ header "s"; message_entry "a" None "assistant" "one";
      message_entry "b" (Some "a") "assistant" "two";
      message_entry "c" (Some "b") "assistant" "three" ]
    1 "nothing to compact"

let test_nothing_to_compact_contract () =
  assert (Compaction.nothing_to_compact = "nothing to compact");
  assert (Compaction.is_nothing_to_compact Compaction.nothing_to_compact);
  assert (not (Compaction.is_nothing_to_compact "another error"))

let test_compaction_plan_previous_summary_and_caps () =
  (* A previous compaction summary is carried into the new plan. *)
  let session =
    parse
      [ header "s"; message_entry "a" None "user" "first";
        compaction "k" (Some "a") "";
        message_entry "b" (Some "k") "assistant" "answer";
        message_entry "c" (Some "b") "user" "last";
        message_entry "d" (Some "c") "assistant" "again";
        message_entry "e" (Some "d") "user" "final" ]
  in
  let plan = ok (Compaction.plan session ~keep_user_turns:1) in
  assert (String.starts_with ~prefix:"summary\n\n" plan.summary);
  (* The user-message section keeps only the last 8 user lines. *)
  let entries =
    List.mapi
      (fun index parent ->
        message_entry (Printf.sprintf "m%d" (index + 1)) parent "user"
          (Printf.sprintf "user %d" (index + 1)))
      (None :: List.init 19 (fun index -> Some (Printf.sprintf "m%d" (index + 1))))
  in
  let plan = ok (Compaction.plan (parse (header "s" :: entries)) ~keep_user_turns:1) in
  assert (contains plan.summary "- user 12");
  assert (not (contains plan.summary "- user 11"));
  (* Long lines are truncated with an ellipsis. *)
  let long = String.make 400 'x' in
  let plan =
    ok
      (Compaction.plan
         (parse
            [ header "s"; message_entry "a" None "user" long;
              message_entry "b" (Some "a") "assistant" "answer";
              message_entry "c" (Some "b") "user" "last" ])
         ~keep_user_turns:1)
  in
  assert (contains plan.summary "...");
  assert (not (contains plan.summary long))

let test_compaction_summary_entry_references () =
  let plan =
    ok
      (Compaction.plan
         (parse
            [ header "s"; message_entry "a" None "user" "first";
              message_entry "b" (Some "a") "assistant" "answer";
              message_entry "c" (Some "b") "user" "last" ])
         ~keep_user_turns:1)
  in
  assert (contains plan.summary "- first (entry a)");
  assert (contains plan.summary "- [user] first (entry a)");
  assert (contains plan.summary "- [assistant] answer (entry b)");
  assert (String.ends_with ~suffix:recovery_note plan.summary);
  assert (count_occurrences plan.summary recovery_note = 1);
  assert (contains plan.summary "session_search");
  assert (contains plan.summary "session_read");
  (* Entries without an id omit the suffix. *)
  let id_less =
    value
      (`Assoc
        ["type", `String "message"; "parentId", `Null;
         "timestamp", `String "2026-01-01T00:00:00Z";
         "message", `Assoc ["role", `String "user"; "content", `String "idless";
                            "timestamp", `Int 0]])
  in
  let plan =
    ok
      (Compaction.plan
         (parse
            [ header ~version:1 "s"; id_less;
              message_entry "b" None "assistant" "answer";
              message_entry "c" (Some "b") "user" "last" ])
         ~keep_user_turns:1)
  in
  assert (contains plan.summary "- idless");
  assert (not (contains plan.summary "(entry )"));
  assert (count_occurrences plan.summary recovery_note = 1)

let test_compaction_summary_previous_note_not_duplicated () =
  let previous_compaction =
    value
      (`Assoc
        ["type", `String "compaction"; "id", `String "k";
         "parentId", `String "a";
         "timestamp", `String "2026-01-01T00:00:00Z";
         "summary", `String ("previous summary\n\n" ^ recovery_note);
         "firstKeptEntryId", `String ""])
  in
  let plan =
    ok
      (Compaction.plan
         (parse
            [ header "s"; message_entry "a" None "user" "first";
              previous_compaction;
              message_entry "b" (Some "k") "assistant" "answer";
              message_entry "c" (Some "b") "user" "last";
              message_entry "d" (Some "c") "assistant" "again";
              message_entry "e" (Some "d") "user" "final" ])
         ~keep_user_turns:1)
  in
  assert (String.starts_with ~prefix:"previous summary\n\n" plan.summary);
  assert (String.ends_with ~suffix:recovery_note plan.summary);
  assert (count_occurrences plan.summary recovery_note = 1)

let test_compaction_summary_scrubs_embedded_recovery_note () =
  let plan =
    ok
      (Compaction.plan
         (parse
            [ header "s";
              message_entry "a" None "user"
                ("keep this before " ^ recovery_note ^ " and keep this after");
              message_entry "b" (Some "a") "assistant"
                ("assistant echo: " ^ recovery_note);
              message_entry "c" (Some "b") "user" "last" ])
         ~keep_user_turns:1)
  in
  assert (contains plan.summary "keep this before");
  assert (contains plan.summary "and keep this after");
  assert (contains plan.summary "assistant echo:");
  assert (String.ends_with ~suffix:recovery_note plan.summary);
  assert (count_occurrences plan.summary recovery_note = 1)

let test_compaction_summary_previous_multiple_trailing_notes_not_duplicated () =
  let previous_compaction =
    value
      (`Assoc
        ["type", `String "compaction"; "id", `String "k";
         "parentId", `String "a";
         "timestamp", `String "2026-01-01T00:00:00Z";
         "summary",
         `String
           ("previous summary\n\n" ^ recovery_note ^ "\n\n" ^ recovery_note
           ^ " \n " ^ recovery_note);
         "firstKeptEntryId", `String ""])
  in
  let plan =
    ok
      (Compaction.plan
         (parse
            [ header "s"; message_entry "a" None "user" "first";
              previous_compaction;
              message_entry "b" (Some "k") "assistant" "answer";
              message_entry "c" (Some "b") "user" "last";
              message_entry "d" (Some "c") "assistant" "again";
              message_entry "e" (Some "d") "user" "final" ])
         ~keep_user_turns:1)
  in
  assert (String.starts_with ~prefix:"previous summary\n\n" plan.summary);
  assert (String.ends_with ~suffix:recovery_note plan.summary);
  assert (count_occurrences plan.summary recovery_note = 1)

let test_compaction_finalize_and_handoff_prompt () =
  let summary = Compaction.finalize_summary ("draft " ^ recovery_note) in
  assert (String.starts_with ~prefix:"draft " summary);
  assert (String.ends_with ~suffix:recovery_note summary);
  assert (count_occurrences summary recovery_note = 1);
  let plan =
    ok
      (Compaction.plan
         (parse
            [ header "s"; message_entry "a" None "user" "first";
              message_entry "b" (Some "a") "assistant" "answer";
              message_entry "c" (Some "b") "user" "last" ])
         ~keep_user_turns:1)
  in
  let request = Compaction.handoff_request plan in
  assert (contains request "<draft_summary>");
  assert (contains request "## Goals");
  assert (contains request "## Next Step");
  assert (contains request "first");
  assert (not (contains request recovery_note))

let test_compaction_summary_ceiling_includes_recovery_note () =
  let summary =
    Compaction.finalize_summary (String.make (Compaction.max_summary_chars * 2) 'x')
  in
  assert (Util.utf8_length summary <= Compaction.max_summary_chars);
  assert (String.ends_with ~suffix:recovery_note summary);
  assert (count_occurrences summary recovery_note = 1);
  assert (contains summary "...");
  let unicode =
    String.concat "" (List.init 6000 (fun _ -> "\226\128\172"))
  in
  let summary = Compaction.finalize_summary unicode in
  assert (Util.utf8_length summary <= Compaction.max_summary_chars);
  assert (String.ends_with ~suffix:recovery_note summary)

let compaction_repeat_session previous =
  parse
    [ header "s";
      message_entry "a" None "user" "old user";
      message_entry "b" (Some "a") "assistant" "old answer";
      compaction_with_summary "k" (Some "b") "a" previous;
      message_entry "c" (Some "k") "user" "new user";
      message_entry "d" (Some "c") "assistant" "new answer";
      message_entry "e" (Some "d") "user" "last user" ]

let test_compaction_repeated_summary_does_not_grow () =
  let first =
    ok (Compaction.plan (compaction_repeat_session "previous") ~keep_user_turns:1)
  in
  let second =
    ok
      (Compaction.plan (compaction_repeat_session first.Compaction.summary)
         ~keep_user_turns:1)
  in
  assert (Util.utf8_length second.Compaction.summary
          <= Util.utf8_length first.Compaction.summary);
  assert (Util.utf8_length second.Compaction.summary <= Compaction.max_summary_chars);
  assert (count_occurrences second.Compaction.summary recovery_note = 1)

let test_compaction_previous_summary_is_bounded_excerpt () =
  let previous = "HEAD-" ^ String.make 5000 'p' ^ "-TAIL" in
  let plan =
    ok
      (Compaction.plan (compaction_repeat_session previous) ~keep_user_turns:1)
  in
  assert (contains plan.Compaction.summary "omitted middle");
  assert (contains plan.Compaction.summary "HEAD-");
  assert (contains plan.Compaction.summary "-TAIL");
  assert (not (contains plan.Compaction.summary (String.make 5000 'p')));
  assert (Util.utf8_length plan.Compaction.summary <= Compaction.max_summary_chars)

let test_compaction_previous_summary_keeps_next_step_after_quoted_header () =
  let previous =
    "## Findings\nQuoted header: [User Messages]\n" ^ String.make 6000 'p'
    ^ "\n## Next Step\nverify handoff\n"
  in
  let plan =
    ok (Compaction.plan (compaction_repeat_session previous) ~keep_user_turns:1)
  in
  assert (contains plan.Compaction.summary "## Next Step\nverify handoff");
  assert (contains plan.Compaction.summary "omitted middle");
  assert (Util.utf8_length plan.Compaction.summary <= Compaction.max_summary_chars)

let test_compaction_handoff_prompt_ceiling_wording () =
  assert (contains Compaction.handoff_prompt "under 14,000 characters");
  List.iter
    (fun heading -> assert (contains Compaction.handoff_prompt heading))
    ["## Goals"; "## Done and Working"; "## Tried and Rejected";
     "## Findings"; "## Files and State"; "## Next Step"]

let test_tool_call_text_preserves_name_and_arguments () =
  let message =
    `Assoc
      ["role", `String "assistant";
       "content", `List [`Assoc ["type", `String "toolCall"; "name", `String "shell";
                                  "arguments", `Assoc ["command", `String "ls"]]]]
  in
  let text = ok (Content.text message) in
  assert (contains text "shell");
  assert (contains text "ls")

let test_context_edit_dangling_target_is_rejected () =
  expect_parse_error
    [header "s"; context_edit "a" None "missing" `Null]
    "context_edit reference missing does not name a source entry"

let test_context_edit_dropped_by_compaction_is_rejected () =
  let session =
    parse
      [header "s"; message_entry "a" None "user" "a";
       message_entry "b" (Some "a") "user" "b"; compaction "c" (Some "b") "b";
       context_edit "d" (Some "c") "a" `Null]
  in
  match Session.context_entries session with
  | Error _ -> ()
  | Ok _ -> failwith "compaction-dropped edit target was accepted"

let test_context_edit_forward_reference_is_rejected () =
  let session =
    parse [header "s"; context_edit "a" None "b" `Null; message_entry "b" (Some "a") "user" "b"]
  in
  match Session.context_entries session with
  | Error _ -> ()
  | Ok _ -> failwith "forward context_edit reference was accepted"

let test_parse_values_rejects_malformed_input () =
  expect_parse_error [] "session has no header";
  expect_parse_error [ value (`Assoc []) ] "first JSONL record must be a session header";
  expect_parse_error [ header ~version:4 "s" ] "unsupported session header version";
  expect_parse_error
    [ value (`Assoc ["type", `String "session"; "version", `Int 3]) ]
    "session header requires string id and integer version";
  expect_parse_error [ header "s"; value (`Assoc []) ] "has no entry type";
  expect_parse_error
    [ header "s";
      value
        (`Assoc
          ["type", `String "message"; "id", `Int 1; "parentId", `Null;
           "timestamp", `String "2026-01-01T00:00:00Z"]) ]
    "field id must be a string or null";
  expect_parse_error
    [ header "s";
      value
        (`Assoc
          ["type", `String "message"; "id", `String "a"; "parentId", `Int 1;
           "timestamp", `String "2026-01-01T00:00:00Z"]) ]
    "field parentId must be a string or null";
  expect_parse_error
    [ header ~version:2 "s";
      value
        (`Assoc
          ["type", `String "message"; "parentId", `Null;
           "timestamp", `String "2026-01-01T00:00:00Z"]) ]
    "has no entry id";
  expect_parse_error [ header "s"; entry "s" None "message" ] "duplicate entry id s"

let test_active_path_rejects_bad_parent_links () =
  expect_parse_error [ header "s"; entry "a" (Some "missing") "message" ]
    "missing parent entry missing";
  expect_parse_error
    [ header "s"; entry "a" (Some "b") "message"; entry "b" (Some "a") "message" ]
    "entry parent cycle at";
  let session = parse [ header "s"; entry "a" None "message" ] in
  match Session.path_to session "missing" with
  | Error error -> assert (contains error "entry missing not found")
  | Ok _ -> failwith "path_to accepted an unknown entry id"

let test_rollback_selection_edges () =
  (* A non-rollback custom entry is an ordinary leaf. *)
  let session =
    parse
      [ header "s"; entry "a" None "message";
        value
          (`Assoc
            ["type", `String "custom"; "id", `String "c"; "parentId", `String "a";
             "timestamp", `String "2026-01-01T00:00:00Z";
             "customType", `String "other"; "data", `Assoc []]) ]
  in
  assert (ids (ok (Session.active_path session)) = [ "a"; "c" ]);
  (* A child of the rollback target joins the active path. *)
  let session =
    parse
      [ header "s"; entry "a" None "message"; rollback_entry "r" (Some "a") "a";
        entry "c" (Some "a") "message" ]
  in
  assert (ids (ok (Session.active_path session)) = [ "a"; "c" ]);
  (* Malformed rollback entries and missing targets fail while parsing. *)
  expect_parse_error
    [ header "s"; entry "a" None "message";
      value
        (`Assoc
          ["type", `String "custom"; "id", `String "r"; "parentId", `String "a";
           "timestamp", `String "2026-01-01T00:00:00Z";
           "customType", `String "boilerplate.rollback"]) ]
    "rollback entry requires object data";
  expect_parse_error
    [ header "s"; entry "a" None "message";
      value
        (`Assoc
          ["type", `String "custom"; "id", `String "r"; "parentId", `String "a";
           "timestamp", `String "2026-01-01T00:00:00Z";
           "customType", `String "boilerplate.rollback"; "data", `Assoc []]) ]
    "rollback entry requires string data.targetId";
  expect_parse_error
    [ header "s"; entry "a" None "message"; rollback_entry "r" (Some "a") "missing" ]
    "rollback reference missing does not name a source entry"

let test_session_read_file () =
  let path = Filename.temp_file "boilerplate-session" ".jsonl" in
  Fun.protect
    ~finally:(fun () -> try Sys.remove path with Sys_error _ -> ())
    (fun () ->
      let channel = open_out_bin path in
      output_string channel
        "{\"type\":\"session\",\"version\":3,\"id\":\"s\",\"cwd\":\"/tmp/work\"}\n";
      close_out channel;
      let session = ok (Session.read_file path) in
      assert (Session.header_id session = "s");
      assert (Session.cwd session = Some "/tmp/work");
      assert (Session.header_version session = 3);
      let expect_read_file_error path =
        match Session.read_file path with
        | Error _ -> ()
        | Ok _ -> failwith "read_file accepted input expected to fail"
      in
      let channel = open_out_bin path in
      output_string channel "not json\n";
      close_out channel;
      expect_read_file_error path;
      expect_read_file_error (path ^ ".missing"))

let test_session_read_file_replaces_invalid_utf8 () =
  let path = Filename.temp_file "boilerplate-session-utf8" ".jsonl" in
  Fun.protect
    ~finally:(fun () -> try Sys.remove path with Sys_error _ -> ())
    (fun () ->
      let channel = open_out_bin path in
      output_string channel
        "{\"type\":\"session\",\"version\":3,\"id\":\"s\",\"cwd\":\"/tmp/\xC1\x80\"}\n";
      close_out channel;
      let session = ok (Session.read_file path) in
      assert
        (Session.cwd session = Some "/tmp/\xEF\xBF\xBD\xEF\xBF\xBD"))

let test_session_read_header_ignores_later_entries () =
  let path = Filename.temp_file "boilerplate-session-header" ".jsonl" in
  Fun.protect
    ~finally:(fun () -> try Sys.remove path with Sys_error _ -> ())
    (fun () ->
      let channel = open_out_bin path in
      output_string channel
        "\n{\"type\":\"session\",\"version\":3,\"id\":\"s\",\"cwd\":\"/tmp/work\"}\nnot json\n";
      close_out channel;
      let header = ok (Session.read_header path) in
      assert (header.Session.id = "s");
      assert (header.Session.cwd = Some "/tmp/work");
      (match Jsonl.parse_first path with
      | Ok (Some value) ->
          assert (Util.string_field "id" value.Jsonl.json = Some "s")
      | _ -> failwith "parse_first did not return the session header");
      match Jsonl.parse_file path with
      | Ok _ -> failwith "parse_file accepted malformed content after the header"
      | Error _ -> ())

let expect_context_error values fragment =
  match Session.context_entries (parse values) with
  | Error error -> assert (contains error fragment)
  | Ok _ -> failwith ("context_entries accepted input expected to fail with: " ^ fragment)

let expect_context_ids values expected =
  assert (ids (ok (Session.context_entries (parse values))) = expected)

let test_compaction_error_edges () =
  expect_parse_error
    [ header "s"; entry "a" None "message";
      value
        (`Assoc
          ["type", `String "compaction"; "id", `String "c"; "parentId", `String "a";
           "timestamp", `String "2026-01-01T00:00:00Z"; "summary", `String "s"]) ]
    "compaction entry requires string firstKeptEntryId";
  expect_parse_error
    [ header "s"; entry "a" None "message";
      value
        (`Assoc
          ["type", `String "compaction"; "id", `String "c"; "parentId", `String "a";
           "timestamp", `String "2026-01-01T00:00:00Z"; "summary", `String "s";
           "firstKeptEntryId", `Int 1]) ]
    "compaction entry requires string firstKeptEntryId";
  (* A first-kept target that is not before the compaction is rejected. *)
  expect_context_error
    [ header "s"; entry "a" None "message"; compaction "c" (Some "a") "b";
      entry "b" (Some "c") "message" ]
    "compaction firstKeptEntryId is not before the compaction";
  expect_parse_error
    [ header "s"; entry "a" None "message"; compaction "c" (Some "a") "missing" ]
    "compaction reference missing does not name a source entry"

let test_compaction_selection_edges () =
  expect_context_ids
    [ header "s"; entry "a" None "message"; compaction "c" (Some "a") "" ] [ "c" ];
  (* A self-checkpoint keeps only the checkpoint and the tail. *)
  expect_context_ids
    [ header "s"; entry "a" None "message"; compaction "c" (Some "a") "c";
      entry "b" (Some "c") "message" ]
    [ "c"; "b" ];
  (* The last compaction wins; earlier entries are retained. *)
  expect_context_ids
    [ header "s"; entry "a" None "message"; entry "b" (Some "a") "message";
      compaction "c1" (Some "b") "a"; entry "d" (Some "c1") "message";
      compaction "c2" (Some "d") "b" ]
    [ "c2"; "b"; "c1"; "d" ];
  (* System messages are filtered from the retained range. *)
  expect_context_ids
    [ header "s"; message_entry "a" None "user" "one";
      message_entry "sys" (Some "a") "system" "sys";
      message_entry "b" (Some "sys") "user" "two";
      compaction "c" (Some "b") "a" ]
    [ "c"; "a"; "b" ]

let test_context_edit_error_edges () =
  expect_parse_error
    [ header "s"; entry "a" None "message";
      value
        (`Assoc
          ["type", `String "context_edit"; "id", `String "e"; "parentId", `String "a";
           "timestamp", `String "2026-01-01T00:00:00Z";
           "replacement", `Assoc ["content", `String "new"]]) ]
    "context_edit entry requires string targetId";
  expect_parse_error
    [ header "s"; entry "a" None "message";
      value
        (`Assoc
          ["type", `String "context_edit"; "id", `String "e"; "parentId", `String "a";
           "timestamp", `String "2026-01-01T00:00:00Z"; "targetId", `String "a"]) ]
    "context_edit entry requires replacement";
  expect_parse_error
    [ header "s"; entry "a" None "message";
      context_edit "e" (Some "a") "a" (`String "scalar") ]
    "context_edit replacement must be null or an object with content";
  expect_parse_error
    [ header "s"; entry "a" None "message";
      context_edit "e" (Some "a") "a" (`Assoc []) ]
    "context_edit replacement requires content";
  (* A message entry without a message object cannot be replaced. *)
  expect_context_error
    [ header "s";
      value
        (`Assoc
          ["type", `String "message"; "id", `String "a"; "parentId", `Null;
           "timestamp", `String "2026-01-01T00:00:00Z"]);
      context_edit "e" (Some "a") "a" (`Assoc ["content", `String "new"]) ]
    "message entry has no message object"

let test_context_edit_content_wrapping () =
  let session =
    parse
      [ header "s"; message_entry "a" None "assistant" "old";
        context_edit "e" (Some "a") "a" (`Assoc ["content", `String "new"]) ]
  in
  let entry = List.hd (ok (Session.context_entries session)) in
  (match Session.json entry with
   | `Assoc fields ->
     (match List.assoc_opt "message" fields with
      | Some (`Assoc message_fields) ->
        assert
          (List.assoc_opt "content" message_fields
           = Some (`List [`Assoc ["type", `String "text"; "text", `String "new"]]))
      | _ -> failwith "assistant edit lost the message object")
   | _ -> failwith "assistant edit produced a non-object entry");
  let session =
    parse
      [ header "s"; message_entry "a" None "user" "old";
        context_edit "e" (Some "a") "a" (`Assoc ["content", `String "new"]) ]
  in
  let entry = List.hd (ok (Session.context_entries session)) in
  (match Session.json entry with
   | `Assoc fields ->
     (match List.assoc_opt "message" fields with
      | Some (`Assoc message_fields) ->
        assert (List.assoc_opt "content" message_fields = Some (`String "new"))
      | _ -> failwith "user edit lost the message object")
   | _ -> failwith "user edit produced a non-object entry");
  (* Custom messages are replaced at the top level. *)
  let session =
    parse
      [ header "s";
        value
          (`Assoc
            ["type", `String "custom_message"; "id", `String "a"; "parentId", `Null;
             "timestamp", `String "2026-01-01T00:00:00Z"; "content", `String "old"]);
        context_edit "e" (Some "a") "a" (`Assoc ["content", `String "new"]) ]
  in
  let entry = List.hd (ok (Session.context_entries session)) in
  (match Session.json entry with
   | `Assoc fields ->
     assert (List.assoc_opt "content" fields = Some (`String "new"))
   | _ -> failwith "custom_message edit produced a non-object entry")

let test_context_edit_null_rejects_unsupported_kind () =
  let session =
    parse [header "s"; compaction "a" None "a"; context_edit "b" (Some "a") "a" `Null]
  in
  match Session.context_entries session with
  | Error _ -> ()
  | Ok _ -> failwith "null edit deleted an unsupported entry kind"

let test_session_subagent_header () =
  let json = Yojson.Basic.to_string in
  let marker : Session.subagent = { parent_id = "parent"; depth = 2 } in
  (* header_json emits the additive subagent field after the existing fields. *)
  assert
    (json
       (Session.header_json ~id:"s" ~cwd:"/tmp/work" ~timestamp:"T"
          ~subagent:marker ())
     = "{\"type\":\"session\",\"version\":3,\"id\":\"s\",\"timestamp\":\"T\",\"cwd\":\"/tmp/work\",\"subagent\":{\"parentId\":\"parent\",\"depth\":2}}");
  (* Without the marker the output keeps its exact previous shape. *)
  assert
    (json (Session.header_json ~id:"s" ~cwd:"/tmp/work" ~timestamp:"T" ())
     = "{\"type\":\"session\",\"version\":3,\"id\":\"s\",\"timestamp\":\"T\",\"cwd\":\"/tmp/work\"}");
  (* A header carrying the marker parses and exposes it. *)
  let session =
    parse
      [ value
          (`Assoc
            ["type", `String "session"; "id", `String "s"; "version", `Int 3;
             "subagent",
             `Assoc ["parentId", `String "parent"; "depth", `Int 2]]) ]
  in
  (match Session.subagent session with
   | Some parsed ->
     assert (parsed.Session.parent_id = "parent");
     assert (parsed.Session.depth = 2)
   | None -> failwith "subagent header marker was not parsed");
  (* An absent marker parses as None. *)
  assert (Session.subagent (parse [ header "s" ]) = None);
  (* Malformed markers are rejected with an explicit error. *)
  let malformed subagent =
    expect_parse_error
      [ value
          (`Assoc
            ["type", `String "session"; "id", `String "s"; "version", `Int 3;
             "subagent", subagent]) ]
      "invalid session header subagent"
  in
  malformed (`String "child");
  malformed (`Assoc ["parentId", `Int 1; "depth", `Int 1]);
  malformed (`Assoc ["parentId", `String ""; "depth", `Int 1]);
  malformed (`Assoc ["parentId", `String "parent"; "depth", `Int 0]);
  malformed (`Assoc ["parentId", `String "parent"; "depth", `Int (-1)]);
  malformed (`Assoc ["parentId", `String "parent"]);
  malformed (`Assoc ["depth", `Int 1])

let test_session_constructors () =
  let json = Yojson.Basic.to_string in
  assert
    (json (Session.header_json ~id:"s" ~cwd:"/tmp/work" ~timestamp:"T" ())
     = "{\"type\":\"session\",\"version\":3,\"id\":\"s\",\"timestamp\":\"T\",\"cwd\":\"/tmp/work\"}");
  assert
    (json
       (Session.header_json ~id:"s" ~cwd:"/tmp/work" ~timestamp:"T"
          ~project_dir:"/tmp/project" ~project_read_only:false ())
     = "{\"type\":\"session\",\"version\":3,\"id\":\"s\",\"timestamp\":\"T\",\"cwd\":\"/tmp/work\",\"projectDir\":\"/tmp/project\",\"projectReadOnly\":false}");
  assert
    (json
       (Session.header_json ~id:"s" ~cwd:"/tmp/work" ~timestamp:"T"
          ~parent_session:"parent.jsonl" ())
     = "{\"type\":\"session\",\"version\":3,\"id\":\"s\",\"timestamp\":\"T\",\"cwd\":\"/tmp/work\",\"parentSession\":\"parent.jsonl\"}");
  assert
    (json
       (Session.header_json ~id:"s" ~cwd:"/tmp/work" ~timestamp:"T"
          ~network:"loopback" ())
     = "{\"type\":\"session\",\"version\":3,\"id\":\"s\",\"timestamp\":\"T\",\"cwd\":\"/tmp/work\",\"network\":\"loopback\"}");
  assert
    (json
       (Session.message_json ~id:"m1" ~parent_id:None ~timestamp:"T" ~role:"user"
          ~text:"hello" ~message_timestamp:7)
     = "{\"type\":\"message\",\"id\":\"m1\",\"parentId\":null,\"timestamp\":\"T\",\"message\":{\"role\":\"user\",\"content\":\"hello\",\"timestamp\":7}}");
  assert
    (json
       (Session.message_json ~id:"m2" ~parent_id:(Some "m1") ~timestamp:"T"
          ~role:"assistant" ~text:"hi" ~message_timestamp:8)
     = "{\"type\":\"message\",\"id\":\"m2\",\"parentId\":\"m1\",\"timestamp\":\"T\",\"message\":{\"role\":\"assistant\",\"content\":[{\"type\":\"text\",\"text\":\"hi\"}],\"timestamp\":8}}");
  assert
    (json
       (Session.compaction_json ~id:"c" ~parent_id:(Some "a") ~timestamp:"T"
          ~summary:"sum" ~first_kept_entry_id:"a")
     = "{\"type\":\"compaction\",\"id\":\"c\",\"parentId\":\"a\",\"timestamp\":\"T\",\"summary\":\"sum\",\"firstKeptEntryId\":\"a\"}");
  assert
    (json
       (Session.rollback_json ~id:"r" ~parent_id:(Some "a") ~timestamp:"T"
          ~target_id:"a")
     = "{\"type\":\"custom\",\"id\":\"r\",\"parentId\":\"a\",\"timestamp\":\"T\",\"customType\":\"boilerplate.rollback\",\"data\":{\"targetId\":\"a\"}}");
  assert
    (json
       (Session.context_edit_json ~id:"e" ~parent_id:(Some "a") ~timestamp:"T"
          ~target_id:"a" ~replacement:(`Assoc ["content", `String "new"]))
     = "{\"type\":\"context_edit\",\"id\":\"e\",\"parentId\":\"a\",\"timestamp\":\"T\",\"targetId\":\"a\",\"replacement\":{\"content\":\"new\"}}");
  assert
    (json
       (Session.branch_summary_json ~id:"b" ~parent_id:None ~timestamp:"T"
          ~summary:"branch")
     = "{\"type\":\"branch_summary\",\"id\":\"b\",\"parentId\":null,\"timestamp\":\"T\",\"summary\":\"branch\"}");
  assert
    (json
       (Session.custom_message_json ~id:"c" ~parent_id:(Some "b") ~timestamp:"T"
          ~content:(`List [`String "custom"; `Int 1]))
     = "{\"type\":\"custom_message\",\"id\":\"c\",\"parentId\":\"b\",\"timestamp\":\"T\",\"content\":[\"custom\",1]}");
  assert
    (json
       (Session.usage_json ~id:"u" ~parent_id:(Some "a") ~timestamp:"T"
          ~model_calls:2 ~usage:(`Assoc ["promptTokens", `Int 3]))
     = "{\"type\":\"usage\",\"id\":\"u\",\"parentId\":\"a\",\"timestamp\":\"T\",\"modelCalls\":2,\"usage\":{\"promptTokens\":3}}");
  let metadata : Boilerplate.Model_profile.metadata =
    { provider = "local"; model_id = "model"; profile = Some "routine";
      thinking = "high" }
  in
  let usage = `Assoc ["promptTokens", `Int 3] in
  assert
    (json
       (Session.usage_json_with_metadata ~metadata ~id:"u" ~parent_id:(Some "a")
          ~timestamp:"T" ~model_calls:2 ~usage)
     = "{\"type\":\"usage\",\"id\":\"u\",\"parentId\":\"a\",\"timestamp\":\"T\",\"modelCalls\":2,\"usage\":{\"promptTokens\":3},\"model\":{\"provider\":\"local\",\"modelId\":\"model\",\"profile\":\"routine\",\"thinking\":\"high\"}}")

let test_tool_message_constructors () =
  let json = Yojson.Basic.to_string in
  let calls = ["c1", "shell", `Assoc ["command", `String "true"]] in
  assert
    (json
       (Session.tool_call_message_json ~id:"m" ~parent_id:None ~timestamp:"T"
          ~text:"" ~calls ~message_timestamp:9)
     = "{\"type\":\"message\",\"id\":\"m\",\"parentId\":null,\"timestamp\":\"T\",\"message\":{\"role\":\"assistant\",\"content\":[{\"type\":\"toolCall\",\"id\":\"c1\",\"name\":\"shell\",\"arguments\":{\"command\":\"true\"}}],\"timestamp\":9}}");
  assert
    (json
       (Session.tool_call_message_json ~id:"m" ~parent_id:(Some "p") ~timestamp:"T"
          ~text:"looking" ~calls ~message_timestamp:9)
     = "{\"type\":\"message\",\"id\":\"m\",\"parentId\":\"p\",\"timestamp\":\"T\",\"message\":{\"role\":\"assistant\",\"content\":[{\"type\":\"text\",\"text\":\"looking\"},{\"type\":\"toolCall\",\"id\":\"c1\",\"name\":\"shell\",\"arguments\":{\"command\":\"true\"}}],\"timestamp\":9}}");
  assert
    (json
       (Session.tool_result_json ~id:"r" ~parent_id:(Some "m") ~timestamp:"T"
          ~tool_call_id:"c1" ~tool_name:"shell" ~text:"out" ~is_error:false
          ~message_timestamp:10 ~details:None)
     = "{\"type\":\"message\",\"id\":\"r\",\"parentId\":\"m\",\"timestamp\":\"T\",\"message\":{\"role\":\"toolResult\",\"toolCallId\":\"c1\",\"toolName\":\"shell\",\"content\":[{\"type\":\"text\",\"text\":\"out\"}],\"isError\":false,\"timestamp\":10}}");
  assert
    (json
       (Session.tool_result_json ~id:"r" ~parent_id:(Some "m") ~timestamp:"T"
          ~tool_call_id:"c1" ~tool_name:"shell" ~text:"out" ~is_error:true
          ~message_timestamp:10 ~details:(Some (`Assoc ["k", `Int 1])))
     = "{\"type\":\"message\",\"id\":\"r\",\"parentId\":\"m\",\"timestamp\":\"T\",\"message\":{\"role\":\"toolResult\",\"toolCallId\":\"c1\",\"toolName\":\"shell\",\"content\":[{\"type\":\"text\",\"text\":\"out\"}],\"isError\":true,\"timestamp\":10,\"details\":{\"k\":1}}}")

let test_session_accessors () =
  let entry_value = entry "a" None "message" in
  let session =
    parse
      [ value
          (`Assoc
            ["type", `String "session"; "id", `String "s"; "version", `Int 2;
             "cwd", `String "/tmp/work"]);
        { entry_value with raw = "raw-line" } ]
  in
  assert (Session.header_id session = "s");
  assert (Session.cwd session = Some "/tmp/work");
  assert (Session.header_version session = 2);
  let entry = List.hd session.Session.entries in
  assert (Session.raw_line entry = "raw-line");
  assert (Session.json entry = entry.Session.raw.Jsonl.json)

let test_version_one_session_behaviour () =
  (* Version 1 sessions keep every entry in file order, including id-less
     ones, and path_to searches by prefix instead of walking parents. *)
  let id_less =
    value
      (`Assoc
        ["type", `String "message"; "parentId", `Null;
         "timestamp", `String "2026-01-01T00:00:00Z";
         "message", `Assoc ["role", `String "user"; "content", `String "one";
                            "timestamp", `Int 0]])
  in
  let session =
    parse [ header ~version:1 "s"; id_less; message_entry "b" None "user" "two";
            entry "c" (Some "b") "note" ]
  in
  assert (List.length (ok (Session.active_path session)) = 3);
  assert (List.length (ok (Session.path_to session "b")) = 2);
  let expect_path_error = function
    | Error error -> assert (contains error "entry missing not found")
    | Ok _ -> failwith "v1 path_to accepted an unknown entry id"
  in
  expect_path_error (Session.path_to session "missing");
  let context_entries = ok (Session.context_entries session) in
  assert (List.map (fun entry -> entry.Session.kind) context_entries
          = ["message"; "message"; "note"])

let expect_jsonl_error path fragment =
  match Jsonl.read_file path with
  | Error error -> assert (contains error fragment)
  | Ok _ -> failwith ("Jsonl.read_file accepted input expected to fail with: " ^ fragment)

let rec remove_tree path =
  if Sys.is_directory path then (
    Array.iter (fun name -> remove_tree (Filename.concat path name)) (Sys.readdir path);
    Unix.rmdir path)
  else Sys.remove path

let with_temp_dir f =
  let path = Filename.temp_file "boilerplate-session" "" in
  Sys.remove path;
  Unix.mkdir path 0o755;
  Fun.protect ~finally:(fun () -> remove_tree path) (fun () -> f path)

let test_jsonl_read_file_errors () =
  with_temp_dir (fun directory ->
      let path = Filename.concat directory "records.jsonl" in
      expect_jsonl_error path "No such file";
      let write_file text =
        let channel = open_out_bin path in
        output_string channel text;
        close_out channel
      in
      write_file "{\"type\":\"session\"}";
      expect_jsonl_error path "unterminated final line";
      write_file "not json\n";
      let expect_parse_file_error = function
        | Error error -> assert (contains error "JSONL line 1")
        | Ok _ -> failwith "parse_file accepted malformed JSON"
      in
      expect_parse_file_error (Jsonl.parse_file path);
      write_file (String.make (16 * 1024 * 1024 + 1) 'x' ^ "\n");
      expect_jsonl_error path "line exceeds 16777216 bytes";
      write_file "{\"type\":\"session\"}\r\n";
      match Jsonl.parse_file path with
      | Error error -> failwith ("CRLF record was rejected: " ^ error)
      | Ok values -> assert (List.length values = 1))

let test_jsonl_source_locations () =
  with_temp_dir (fun directory ->
      let path = Filename.concat directory "records.jsonl" in
      let write text =
        let channel = open_out_bin path in
        output_string channel text;
        close_out channel
      in
      let locations records =
        List.map
          (fun record ->
            (record.Jsonl.text, record.Jsonl.line, record.Jsonl.offset))
          records
      in
      write "first\n\nsecond\n";
      (match Jsonl.read_file path with
       | Error error -> failwith error
       | Ok records ->
         assert
           (locations records =
            [("first", 1, 0); ("", 2, 6); ("second", 3, 7)]));
      write (String.make 65536 'x' ^ "\nnext\n");
      (match Jsonl.read_file path with
       | Error error -> failwith error
       | Ok [first; second] ->
         assert (String.length first.Jsonl.text = 65536);
         assert (first.Jsonl.line = 1 && first.Jsonl.offset = 0);
         assert (second.Jsonl.text = "next");
         assert (second.Jsonl.line = 2 && second.Jsonl.offset = 65537)
       | Ok _ -> failwith "chunk-boundary input returned the wrong record count"))

let test_context_projection_shapes () =
  (* Compaction and branch summaries become wrapped user messages;
     custom messages keep their content; missing content defaults. *)
  let session =
    parse
      [ header "s"; message_entry "a" None "user" "first";
        value
          (`Assoc
            ["type", `String "compaction"; "id", `String "c"; "parentId", `String "a";
             "timestamp", `String "2026-01-01T00:00:00Z"; "summary", `String "old summary";
             "firstKeptEntryId", `String ""]);
        message_entry "b" (Some "c") "assistant" "answer";
        value
          (`Assoc
            ["type", `String "branch_summary"; "id", `String "d";
             "parentId", `String "b"; "timestamp", `String "2026-01-01T00:00:00Z";
             "summary", `String "branch summary"]);
        value
          (`Assoc
            ["type", `String "custom_message"; "id", `String "e";
             "parentId", `String "d"; "timestamp", `String "2026-01-01T00:00:00Z";
             "content", `String "custom text"]);
        value
          (`Assoc
            ["type", `String "custom_message"; "id", `String "f";
             "parentId", `String "e"; "timestamp", `String "2026-01-01T00:00:00Z"]);
        value
          (`Assoc
            ["type", `String "message"; "id", `String "g"; "parentId", `String "f";
             "timestamp", `String "2026-01-01T00:00:00Z";
             "message", `Assoc ["role", `String "user"; "timestamp", `Int 0]]);
        value
          (`Assoc
            ["type", `String "message"; "id", `String "h"; "parentId", `String "g";
             "timestamp", `String "2026-01-01T00:00:00Z";
             "message", `Assoc ["role", `String "system"; "timestamp", `Int 0]]) ]
  in
  let messages = ok (Context.messages session) in
  assert (List.length messages = 7);
  let at index = List.nth messages index in
  let compaction = at 0 in
  let _assistant = at 1 in
  let branch = at 2 in
  let custom = at 3 in
  let custom_empty = at 4 in
  let user = at 5 in
  let system = at 6 in
  assert (compaction.Context.role = "user");
  assert
    (Yojson.Basic.to_string compaction.Context.content
     = "[{\"type\":\"text\",\"text\":\"The conversation history before this point was compacted into the following summary:\\n\\n<summary>\\nold summary\\n</summary>\"}]");
  assert (branch.Context.role = "user");
  assert
    (Yojson.Basic.to_string branch.Context.content
     = "[{\"type\":\"text\",\"text\":\"The following is a summary of a branch that this conversation came back from:\\n\\n<summary>\\nbranch summary\\n</summary>\"}]");
  assert (custom.Context.role = "user");
  assert (custom.Context.content = `String "custom text");
  assert (custom_empty.Context.content = `List []);
  assert (user.Context.content = `List []);
  assert (system.Context.role = "system");
  assert (system.Context.content = `String "")

let test_context_projection_tool_results () =
  (* Tool results keep their id, name, and details; non-message kinds are
     skipped. *)
  let session =
    parse
      [ header "s";
        value
          (`Assoc
            ["type", `String "message"; "id", `String "a"; "parentId", `Null;
             "timestamp", `String "2026-01-01T00:00:00Z";
             "message",
             `Assoc
               ["role", `String "toolResult"; "toolCallId", `String "c1";
                "toolName", `String "web_search";
                "content", `List [`Assoc ["type", `String "text"; "text", `String "hit"]];
                "isError", `Bool false; "timestamp", `Int 0;
                "details", `Assoc ["responseId", `String "abc"]]]);
        entry "b" (Some "a") "note" ]
  in
  let messages = ok (Context.messages session) in
  assert (List.length messages = 1);
  let message = List.hd messages in
  assert (message.Context.role = "toolResult");
  assert (message.Context.tool_call_id = Some "c1");
  assert (message.Context.tool_name = Some "web_search");
  assert (message.Context.details = Some (`Assoc ["responseId", `String "abc"]));
  assert
    (Yojson.Basic.to_string message.Context.content
     = "[{\"type\":\"text\",\"text\":\"hit\"}]")

let test_parse_validation_by_version () =
  let malformed_v1 =
    [ header ~version:1 "s";
      entry "a" (Some "missing") "message";
      value
        (`Assoc
          ["type", `String "compaction"; "id", `String "c";
           "parentId", `String "a"; "timestamp", `String "2026-01-01T00:00:00Z"]);
      value
        (`Assoc
          ["type", `String "context_edit"; "id", `String "e";
           "parentId", `String "c"; "timestamp", `String "2026-01-01T00:00:00Z"]) ]
  in
  (match Session.parse_values malformed_v1 with
   | Ok session -> assert (List.length session.Session.entries = 3)
   | Error error -> failwith ("v1 structural validation rejected input: " ^ error));
  expect_parse_error
    [header ~version:1 "s"; entry "s" None "message"]
    "duplicate entry id s";
  List.iter
    (fun version ->
      expect_parse_error
        [header ~version "s"; entry "a" (Some "missing") "message"]
        "missing parent entry missing";
      expect_parse_error
        [header ~version "s"; entry "a" (Some "b") "message";
         entry "b" (Some "a") "message"]
        "entry parent cycle";
      expect_parse_error
        [header ~version "s"; compaction "c" None "missing"]
        "compaction reference missing does not name a source entry";
      expect_parse_error
        [header ~version "s"; rollback_entry "r" None "missing"]
        "rollback reference missing does not name a source entry";
      expect_parse_error
        [header ~version "s"; context_edit "e" None "missing" `Null]
        "context_edit reference missing does not name a source entry";
      expect_parse_error
        [header ~version "s"; entry "s" None "message"]
        "duplicate entry id s")
    [2; 3]

let test_context_messages_strip_tag_block () =
  let payload = "\xF3\xA0\x81\x8F" in
  let session =
    parse [header "s"; message_entry "a" None "user" ("before" ^ payload ^ "after")]
  in
  match Context.messages session with
  | Error error -> failwith error
  | Ok [message] ->
    assert (message.Context.content = `String "beforeafter")
  | Ok _ -> failwith "expected one projected message"

let test_render_entry_warn_only_count () =
  let zero_width = "\xE2\x80\x8B" in
  let session =
    parse [header "s"; message_entry "a" None "user" ("before" ^ zero_width ^ "after")]
  in
  match Session_source.render_entry_with_report 0 (List.hd session.Session.entries) with
  | Error error -> failwith error
  | Ok (text, report) ->
    assert (contains text zero_width);
    assert (List.assoc Hidden_unicode.Zero_width report.Hidden_unicode.class_counts = 1)

let () =
  test_reads_one_jsonl_record ();
  test_blank_jsonl_lines_are_ignored ();
  test_header_project_fields_are_preserved ();
  test_non_string_header_cwd_is_rejected ();
  test_header_only_session_has_empty_active_path ();
  test_active_path_uses_last_entry_as_leaf ();
  test_path_to_follows_parent_links ();
  test_usage_entries_are_not_active_or_model_context ();
  test_usage_entry_as_latest_leaf_does_not_change_active_path ();
  test_unknown_entry_type_is_preserved ();
  test_duplicate_entry_ids_are_rejected ();
  test_context_entries_apply_compaction ();
  test_compact_all_context_keeps_only_checkpoint_and_tail ();
  test_context_edit_null_omits_target_from_model_context ();
  test_context_edit_replaces_projected_content ();
  test_rollback_ignores_unrelated_trailing_branch ();
  test_compaction_summary_collapses_whitespace ();
  test_tool_call_text_preserves_name_and_arguments ();
  test_context_edit_dangling_target_is_rejected ();
  test_context_edit_dropped_by_compaction_is_rejected ();
  test_context_edit_forward_reference_is_rejected ();
  test_context_edit_null_rejects_unsupported_kind ();
  test_parse_values_rejects_malformed_input ();
  test_active_path_rejects_bad_parent_links ();
  test_rollback_selection_edges ();
  test_session_read_file ();
  test_session_read_file_replaces_invalid_utf8 ();
  test_session_read_header_ignores_later_entries ();
  test_compaction_error_edges ();
  test_compaction_selection_edges ();
  test_context_edit_error_edges ();
  test_context_edit_content_wrapping ();
  test_compaction_plan_keep_edges ();
  test_nothing_to_compact_contract ();
  test_compaction_plan_previous_summary_and_caps ();
  test_compaction_summary_entry_references ();
  test_compaction_summary_previous_note_not_duplicated ();
  test_compaction_summary_scrubs_embedded_recovery_note ();
  test_compaction_summary_previous_multiple_trailing_notes_not_duplicated ();
  test_compaction_finalize_and_handoff_prompt ();
  test_compaction_summary_ceiling_includes_recovery_note ();
  test_compaction_repeated_summary_does_not_grow ();
  test_compaction_previous_summary_is_bounded_excerpt ();
  test_compaction_previous_summary_keeps_next_step_after_quoted_header ();
  test_compaction_handoff_prompt_ceiling_wording ();
  test_session_constructors ();
  test_session_subagent_header ();
  test_tool_message_constructors ();
  test_session_accessors ();
  test_version_one_session_behaviour ();
  test_jsonl_read_file_errors ();
  test_jsonl_source_locations ();
  test_context_projection_shapes ();
  test_context_projection_tool_results ();
  test_parse_validation_by_version ();
  test_context_messages_strip_tag_block ();
  test_render_entry_warn_only_count ();
  print_endline "test_session: ok"
