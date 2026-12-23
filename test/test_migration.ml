module Jsonl = Boilerplate.Jsonl
module Session = Boilerplate.Session
module Pi_migration = Boilerplate.Pi_migration

let fixed_timestamp = "2026-12-22T01:02:03.004Z"
let parent_session = "/source/session.jsonl"
let fallback_cwd = "/fallback/work"

let read_text path =
  let channel = open_in_bin path in
  Fun.protect
    ~finally:(fun () -> close_in channel)
    (fun () -> really_input_string channel (in_channel_length channel))

let fixture_path name = Filename.concat "fixtures" name

let parse_fixture name =
  match Jsonl.parse_file (fixture_path name) with
  | Ok values -> values
  | Error error -> failwith error

let convert ~new_id values =
  Pi_migration.convert ~new_id ~parent_session ~timestamp:fixed_timestamp
    ~fallback_cwd values

let convert_fixture name new_id =
  match convert ~new_id (parse_fixture name) with
  | Ok output -> output
  | Error error -> failwith error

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

let rec remove_tree path =
  if (Unix.lstat path).Unix.st_kind = Unix.S_DIR then (
    Array.iter (fun name -> remove_tree (Filename.concat path name)) (Sys.readdir path);
    Unix.rmdir path)
  else Sys.remove path

let with_temp_dir f =
  let path = Filename.temp_file "boilerplate-migration-project" "" in
  Sys.remove path;
  Unix.mkdir path 0o755;
  Fun.protect ~finally:(fun () -> remove_tree path) (fun () -> f path)

let with_env name value f =
  let previous = Sys.getenv_opt name in
  Unix.putenv name (match value with Some value -> value | None -> "");
  Fun.protect
    ~finally:(fun () ->
      match previous with
      | Some value -> Unix.putenv name value
      | None -> Unix.putenv name "")
    f

let expect_error values new_id fragment =
  match convert ~new_id values with
  | Error error -> assert (contains error fragment)
  | Ok _ -> failwith ("conversion accepted input expected to fail: " ^ fragment)

let first_line text =
  let index = String.index text '\n' in
  String.sub text 0 (index + 1)

let body text =
  let index = String.index text '\n' in
  String.sub text (index + 1) (String.length text - index - 1)

let values_of_output output =
  String.split_on_char '\n' output
  |> List.filter (fun line -> line <> "")
  |> List.mapi (fun index raw ->
         { Jsonl.json = Yojson.Basic.from_string raw;
           raw;
           line = index + 1;
           offset = 0 })

let output_session output = ok (Session.parse_values (values_of_output output))

let ids (session : Session.t) =
  List.map
    (fun (entry : Session.entry) ->
      match entry.Session.id with
      | Some id -> id
      | None -> assert false)
    session.entries

let parents (session : Session.t) =
  List.map (fun (entry : Session.entry) -> entry.Session.parent_id) session.entries

let field name json =
  match json with
  | `Assoc fields -> List.assoc_opt name fields
  | _ -> None

let string_field name json =
  match field name json with
  | Some (`String value) -> Some value
  | _ -> None

let source_body name =
  parse_fixture name
  |> List.tl
  |> List.map (fun (value : Jsonl.value) -> value.raw ^ "\n")
  |> String.concat ""

let json_value json =
  { Jsonl.json = json; raw = Yojson.Basic.to_string json; line = 1; offset = 0 }

let header_value version id =
  json_value
    (`Assoc
      ["type", `String "session"; "version", `Int version; "id", `String id])

let entry_value kind id parent fields =
  let id_fields =
    match id with
    | Some id -> ["id", `String id]
    | None -> []
  in
  json_value
    (`Assoc
      (["type", `String kind] @ id_fields
       @ ["parentId", (match parent with Some parent -> `String parent | None -> `Null)]
       @ fields))

let test_fixture_descriptors () =
  let positive = ["v1_idless"; "v1_with_ids"; "v2_valid"; "v3_valid"] in
  let negative =
    [ "v2_missing_id";
      "v2_duplicate_id";
      "v2_header_collision";
      "v2_missing_parent";
      "v2_cycle";
      "v2_malformed_reference";
      "v1_duplicate_id";
      "v1_unmapped_reference" ]
  in
  List.iter
    (fun name ->
      let output = convert_fixture (name ^ ".jsonl") "dest" in
      assert (String.length output > 0);
      assert (String.trim (read_text (fixture_path (name ^ ".expected"))) = "ok"))
    positive;
  List.iter
    (fun name ->
      let descriptor =
        String.trim (read_text (fixture_path (name ^ ".expected")))
      in
      assert (String.starts_with ~prefix:"error:" descriptor);
      let fragment =
        String.sub descriptor 6 (String.length descriptor - 6)
      in
      expect_error (parse_fixture (name ^ ".jsonl")) "dest" fragment)
    negative

let test_fixed_timestamp_and_header_fields () =
  let output = convert_fixture "v2_valid.jsonl" "dest-v2" in
  assert
    (first_line output
     = "{\"type\":\"session\",\"version\":3,\"id\":\"dest-v2\",\"timestamp\":\"2026-12-22T01:02:03.004Z\",\"cwd\":\"/v2/work\",\"network\":\"off\",\"parentSession\":\"/source/session.jsonl\"}\n");
  let header = List.hd (values_of_output output) in
  assert (field "extra" header.Jsonl.json = None);
  assert (field "ignored" header.Jsonl.json = None);
  let output = convert_fixture "v3_valid.jsonl" "dest-v3" in
  assert
    (first_line output
     = "{\"type\":\"session\",\"version\":3,\"id\":\"dest-v3\",\"timestamp\":\"2026-12-22T01:02:03.004Z\",\"cwd\":\"/fallback/work\",\"network\":\"off\",\"parentSession\":\"/source/session.jsonl\"}\n")

let test_project_header_uses_current_environment () =
  with_temp_dir (fun project ->
      with_env "BOILERPLATE_PROJECT_DIR" (Some project) (fun () ->
        with_env "BOILERPLATE_PROJECT_READ_ONLY" (Some " TrUe ") (fun () ->
          let output = convert_fixture "v2_valid.jsonl" "dest-project" in
          let header = List.hd (values_of_output output) in
          assert
            (field "projectDir" header.Jsonl.json
            = Some (`String (Unix.realpath project)));
          assert (field "projectReadOnly" header.Jsonl.json = Some (`Bool true)))))

let test_project_header_absent_without_invocation () =
  with_env "BOILERPLATE_PROJECT_DIR" None (fun () ->
    with_env "BOILERPLATE_PROJECT_READ_ONLY" None (fun () ->
      let output = convert_fixture "v2_valid.jsonl" "dest-isolated" in
      let header = List.hd (values_of_output output) in
      assert (field "projectDir" header.Jsonl.json = None);
      assert (field "projectReadOnly" header.Jsonl.json = None)))

let test_raw_lines_are_preserved () =
  List.iter
    (fun (name, new_id) ->
      let output = convert_fixture (name ^ ".jsonl") new_id in
      let expected = source_body (name ^ ".jsonl") in
      if body output <> expected then
        failwith
          (name ^ " raw body mismatch\nEXPECTED:\n" ^ expected ^ "\nACTUAL:\n" ^ body output);
      assert (body output = expected))
    ["v1_with_ids", "dest-v1-ids"; "v2_valid", "dest-v2"; "v3_valid", "dest-v3"];
  let output = convert_fixture "v2_valid.jsonl" "dest-v2" in
  assert (contains output "future_entry");
  assert (contains output "customType");
  let output = convert_fixture "v3_valid.jsonl" "dest-v3" in
  assert (contains output "unknown")

let test_v1_deterministic_ids_parents_and_references () =
  let output = convert_fixture "v1_idless.jsonl" "dest-v1" in
  let session = output_session output in
  assert
    (ids session
     = [ "imported-1";
         "imported-2-2";
         "imported-3-3";
         "imported-2";
         "imported-3";
         "imported-3-2";
         "target";
         "imported-8";
         "imported-9";
         "imported-10" ]);
  assert
    (parents session
     = [ None;
         Some "imported-1";
         Some "imported-2-2";
         Some "imported-3-3";
         Some "imported-2";
         Some "imported-3";
         Some "imported-3-2";
         Some "target";
         Some "imported-8";
         Some "imported-9" ]);
  let entries = session.Session.entries in
  let compaction = List.nth entries 1 in
  assert (string_field "firstKeptEntryId" (Session.json compaction) = Some "target");
  let rollback = List.nth entries 7 in
  (match field "data" (Session.json rollback) with
   | Some (`Assoc data) ->
     assert (List.assoc_opt "targetId" data = Some (`String "target"))
   | _ -> assert false);
  let context_edit = List.nth entries 8 in
  assert (string_field "targetId" (Session.json context_edit) = Some "target");
  let empty_compaction = List.nth entries 9 in
  assert (string_field "firstKeptEntryId" (Session.json empty_compaction) = Some "");
  let source_entries = List.tl (parse_fixture "v1_idless.jsonl") in
  let output_lines = String.split_on_char '\n' output in
  List.iter
    (fun index ->
      let raw = (List.nth source_entries index).Jsonl.raw in
      assert (List.mem raw output_lines))
    [3; 4; 5; 6];
  let golden = read_text (fixture_path "v1_idless_dest_v1.golden") in
  if output <> golden then
    failwith
      ("v1_idless golden mismatch\nEXPECTED:\n" ^ golden ^ "\nACTUAL:\n" ^ output);
  assert (output = golden)

let test_v1_generated_ids_avoid_destination () =
  let output = convert_fixture "v1_idless.jsonl" "imported-1" in
  let session = output_session output in
  assert (List.hd (ids session) = "imported-1-2");
  assert (not (List.mem "imported-1" (ids session)));
  let header_collision =
    ok
      (convert ~new_id:"dest"
         [header_value 1 "imported-1";
          entry_value "message" None None []])
  in
  assert (ids (output_session header_collision) = ["imported-1-2"])

let test_destination_collisions_and_invalid_ids () =
  expect_error (parse_fixture "v1_with_ids.jsonl") "a"
    "destination id a collides with an entry id";
  expect_error (parse_fixture "v2_valid.jsonl") "m1"
    "destination id m1 collides with an entry id";
  expect_error
    [header_value 3 "source"; entry_value "message" (Some "e") None []]
    "e" "destination id e collides with an entry id";
  List.iter
    (fun new_id ->
      expect_error (parse_fixture "v3_valid.jsonl") new_id "invalid new session id")
    [""; "."; ".."; "bad/id"; "white space"]

let test_header_id_collisions_for_every_version () =
  List.iter
    (fun version ->
      expect_error
        [header_value version "same";
         entry_value "message" (Some "same") None []]
        "dest" "duplicate entry id")
    [1; 2; 3]

let test_graph_validation_for_v2_and_v3 () =
  List.iter
    (fun version ->
      expect_error
        [header_value version "source";
         entry_value "message" (Some "a") (Some "missing") []]
        "dest" "missing parent entry missing";
      expect_error
        [header_value version "source";
         entry_value "message" (Some "a") (Some "b") [];
         entry_value "message" (Some "b") (Some "a") []]
        "dest" "entry parent cycle";
      expect_error
        [header_value version "source";
         entry_value "message" (Some "a") (Some "a") []]
        "dest" "entry parent cycle")
    [2; 3]

let test_malformed_reference_shapes_for_every_version () =
  let target = entry_value "message" (Some "a") None [] in
  let rollback_type = "boilerplate.rollback" in
  let cases =
    [ entry_value "compaction" (Some "c") (Some "a") [], "firstKeptEntryId";
      entry_value "compaction" (Some "c") (Some "a")
        ["firstKeptEntryId", `Int 1],
      "firstKeptEntryId";
      entry_value "custom" (Some "c") (Some "a")
        ["customType", `String rollback_type; "data", `Null],
      "rollback entry requires object data";
      entry_value "custom" (Some "c") (Some "a")
        ["customType", `String rollback_type;
         "data", `Assoc ["targetId", `Int 1]],
      "rollback entry requires string data.targetId";
      entry_value "context_edit" (Some "c") (Some "a")
        ["replacement", `Null],
      "context_edit entry requires string targetId";
      entry_value "context_edit" (Some "c") (Some "a")
        ["targetId", `String "a"],
      "context_edit entry requires replacement";
      entry_value "context_edit" (Some "c") (Some "a")
        ["targetId", `String "a"; "replacement", `String "bad"],
      "context_edit replacement must be null or an object with content";
      entry_value "context_edit" (Some "c") (Some "a")
        ["targetId", `String "a"; "replacement", `Assoc []],
      "context_edit replacement requires content" ]
  in
  List.iter
    (fun version ->
      List.iter
        (fun (bad_entry, fragment) ->
          expect_error [header_value version "source"; target; bad_entry] "dest" fragment)
        cases)
    [1; 2; 3]

let test_missing_references_for_every_version () =
  let target = entry_value "message" (Some "a") None [] in
  let cases =
    [ entry_value "compaction" (Some "c") (Some "a")
        ["firstKeptEntryId", `String "missing"];
      entry_value "custom" (Some "c") (Some "a")
        ["customType", `String "boilerplate.rollback";
         "data", `Assoc ["targetId", `String "missing"]];
      entry_value "context_edit" (Some "c") (Some "a")
        ["targetId", `String "missing"; "replacement", `Null] ]
  in
  List.iter
    (fun version ->
      List.iter
        (fun bad_entry ->
          expect_error [header_value version "source"; target; bad_entry] "dest"
            "does not name a source entry")
        cases;
      expect_error
        [header_value version "source"; target;
         entry_value "compaction" (Some "c") (Some "a")
           ["firstKeptEntryId", `String "source"]]
        "dest" "does not name a source entry")
    [1; 2; 3]

let test_v1_ignores_parent_graph () =
  let values =
    [header_value 1 "source";
     entry_value "message" (Some "a") (Some "b") [];
     entry_value "message" (Some "b") (Some "a") []]
  in
  let output = ok (convert ~new_id:"dest" values) in
  assert (parents (output_session output) = [None; Some "a"])

let () =
  test_fixture_descriptors ();
  test_fixed_timestamp_and_header_fields ();
  test_project_header_uses_current_environment ();
  test_project_header_absent_without_invocation ();
  test_raw_lines_are_preserved ();
  test_v1_deterministic_ids_parents_and_references ();
  test_v1_generated_ids_avoid_destination ();
  test_destination_collisions_and_invalid_ids ();
  test_header_id_collisions_for_every_version ();
  test_graph_validation_for_v2_and_v3 ();
  test_malformed_reference_shapes_for_every_version ();
  test_missing_references_for_every_version ();
  test_v1_ignores_parent_graph ();
  print_endline "test_migration: ok"
