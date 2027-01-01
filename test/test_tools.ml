module Tools = Boilerplate.Tools
module Model = Boilerplate.Model
module Tool = Boilerplate.Tool
module Fetch = Boilerplate.Fetch
module Web = Boilerplate.Web
module Rerank = Boilerplate.Rerank
module Agent_loop = Boilerplate.Agent_loop
module Search_store = Boilerplate.Search_store
module Cancel = Boilerplate.Cancel
module Sandbox = Boilerplate.Sandbox

let ok = function
  | Ok value -> value
  | Error error -> failwith error

let rec remove_tree path =
  if (Unix.lstat path).Unix.st_kind = Unix.S_DIR then (
    Array.iter (fun name -> remove_tree (Filename.concat path name)) (Sys.readdir path);
    Unix.rmdir path)
  else Sys.remove path

let with_temp_dir f =
  let path = Filename.temp_file "boilerplate-tools" "" in
  Sys.remove path;
  Unix.mkdir path 0o755;
  Fun.protect ~finally:(fun () -> remove_tree path) (fun () -> f path)

let with_env name value f =
  let previous = Sys.getenv_opt name in
  (match value with
   | Some value -> Unix.putenv name value
   | None -> Unix.putenv name "");
  Fun.protect
    ~finally:(fun () ->
      match previous with
      | Some value -> Unix.putenv name value
      | None -> Unix.putenv name "")
    (fun () -> f ())

let with_envs assignments f =
  let previous = List.map (fun (name, _) -> name, Sys.getenv_opt name) assignments in
  List.iter
    (fun (name, value) ->
      Unix.putenv name (match value with Some value -> value | None -> ""))
    assignments;
  Fun.protect
    ~finally:(fun () ->
      List.iter
        (fun (name, value) ->
          Unix.putenv name (match value with Some value -> value | None -> ""))
        previous)
    f

let write path text =
  let channel = open_out_bin path in
  output_string channel text;
  close_out channel

let read path =
  let channel = open_in_bin path in
  Fun.protect
    ~finally:(fun () -> close_in channel)
    (fun () -> really_input_string channel (in_channel_length channel))

let contains text fragment =
  let length = String.length fragment in
  let rec loop index =
    index + length <= String.length text
    && (String.sub text index length = fragment || loop (index + 1))
  in
  loop 0

let call name arguments = { Model.argument_error = None; Model.id = "call"; name; arguments }

let edit ~session_dir ~id arguments =
  Tools.execute ~session_dir ~id ~call:(call "edit_file" arguments)

let search ~session_dir ~id arguments =
  Tools.execute ~session_dir ~id ~call:(call "search_files" arguments)

let make_workspace session_dir id =
  let workspace = Filename.concat session_dir (id ^ ".workspace") in
  Unix.mkdir workspace 0o755;
  workspace

let use_fake_sandbox session_dir =
  let sandbox = Filename.concat session_dir "fake-sandbox" in
  write sandbox
    "#!/bin/sh\nsession_dir=$1\nworkspace=$2\nshift 2\nif [ -n \"${BOILERPLATE_PROJECT_DIR:-}\" ]; then\n  workspace=$BOILERPLATE_PROJECT_DIR\nfi\ncd \"$workspace\"\nprintf '%s\\n' \"$@\" > \"$session_dir/argv.log\"\nexec \"$@\"\n";
  Unix.chmod sandbox 0o755;
  Unix.putenv "BOILERPLATE_SANDBOX" sandbox

let with_fake_sandbox session_dir f =
  let previous = Sys.getenv_opt "BOILERPLATE_SANDBOX" in
  use_fake_sandbox session_dir;
  Fun.protect
    ~finally:(fun () ->
      match previous with
      | Some value -> Unix.putenv "BOILERPLATE_SANDBOX" value
      | None -> Unix.putenv "BOILERPLATE_SANDBOX" "")
    f

let use_results_fake_sandbox session_dir =
  let sandbox = Filename.concat session_dir "fake-results-sandbox" in
  write sandbox
    "#!/bin/bash\nsession_dir=$1\nworkspace=$2\nshift 2\ncd \"$workspace\"\nprintf '%s\\n' \"$@\" > \"$session_dir/argv.log\"\nargs=()\nfor arg in \"$@\"; do\n  if [[ \"$arg\" == /opt/boilerplate-results/* ]]; then\n    arg=\"$BOILERPLATE_RESULTS_DIR/${arg#/opt/boilerplate-results/}\"\n  fi\n  args+=(\"$arg\")\ndone\nexec \"${args[@]}\"\n";
  Unix.chmod sandbox 0o755;
  Unix.putenv "BOILERPLATE_SANDBOX" sandbox

let expect_error fragment result =
  match result with
  | Error error -> assert (contains error fragment)
  | Ok _ -> failwith ("expected Error containing: " ^ fragment)

let expect_error_exact expected result =
  match result with
  | Error error -> assert (error = expected)
  | Ok _ -> failwith ("expected Error: " ^ expected)

let json_field name = function
  | `Assoc fields -> List.assoc_opt name fields
  | _ -> None

let json_list_field name json =
  match json_field name json with
  | Some (`List values) -> values
  | _ -> failwith ("expected JSON array field: " ^ name)

let json_string_field name json =
  match json_field name json with
  | Some (`String value) -> value
  | _ -> failwith ("expected JSON string field: " ^ name)

let recovery_payload error =
  match String.index_opt error '\n' with
  | None -> failwith "recovery error has no payload"
  | Some index ->
    let start = index + 1 in
    Yojson.Basic.from_string
      (String.sub error start (String.length error - start))

let json_int_field name json =
  match json_field name json with
  | Some (`Int value) -> value
  | _ -> failwith ("expected JSON integer field: " ^ name)

let output_json output = Yojson.Basic.from_string output.Tool.stdout

let result_urls entry =
  List.map (fun result -> json_string_field "url" result)
    (json_list_field "results" entry)

let test_result title url position =
  { Rerank.title; url; content = title ^ " content"; score = 0.0; position }

let test_search ~winner ~providers results =
  { Web.output =
      { Tool.stdout = "search output"; stderr = ""; exit_code = 0; truncated = false };
    has_results = results <> []; result_count = List.length results; results; notes = [];
    search_id = Some "search-id"; winner; providers }

let test_fetch_success url text response_id =
  let detailed =
    { Fetch.output =
        { Tool.stdout = text; stderr = ""; exit_code = 0; truncated = false };
      response_id = Some response_id; text; url }
  in
  { Fetch.url = url; output = Ok detailed }

let test_fetch_failure url error = { Fetch.url = url; output = Error error }

let test_combined_search_details_grouping () =
  with_temp_dir (fun directory ->
      Unix.putenv "BOILERPLATE_SEARCH_CACHE" (Filename.concat directory "cache");
      Unix.putenv "SEARCH_STATS_PATH" (Filename.concat directory "stats.jsonl");
      let first_url = "https://93.184.216.34/first" in
      let other_first_url = "https://93.184.216.35/other-first" in
      let second_url = "https://93.184.216.36/second" in
      let first_mwmbl =
        test_search ~winner:(Some "mwmbl") ~providers:["mwmbl"]
          [test_result "First mwmbl" first_url 0]
      in
      let second =
        test_search ~winner:(Some "searxng") ~providers:["searxng"]
          [test_result "Second" second_url 0]
      in
      let first_mojeek =
        test_search ~winner:(Some "mojeek") ~providers:["mojeek"]
          [test_result "First mojeek" other_first_url 1]
      in
      let details =
        Tools.combined_search_details ~query:"first"
          ["first", Ok first_mwmbl; "second", Ok second;
           "first", Ok first_mojeek; "first", Error "provider failed";
           "first", Error "second failure"]
          []
      in
      let queries = json_list_field "queries" details in
      assert (List.length queries = 2);
      let first = List.nth queries 0 in
      let second_entry = List.nth queries 1 in
      assert (json_string_field "query" first = "first");
      assert (json_string_field "query" second_entry = "second");
      assert (json_list_field "providers" first =
                [`String "mojeek"; `String "mwmbl"]);
      assert (json_list_field "providers" second_entry = [`String "searxng"]);
      assert (result_urls first = [first_url; other_first_url]);
      assert (result_urls second_entry = [second_url]);
      assert (json_field "error" first =
                Some (`String "provider failed; second failure"));
      assert (json_field "fetches" first = None);
      assert (json_field "fetches" second_entry = None))

let test_combined_search_details_fetch_attribution () =
  with_temp_dir (fun directory ->
      Unix.putenv "BOILERPLATE_SEARCH_CACHE" (Filename.concat directory "cache");
      Unix.putenv "SEARCH_STATS_PATH" (Filename.concat directory "stats.jsonl");
      let first_url = "https://93.184.216.34/first" in
      let second_url = "https://93.184.216.36/second" in
      let first_search =
        test_search ~winner:(Some "mwmbl") ~providers:["mwmbl"]
          [test_result "First" first_url 0]
      in
      let second_search =
        test_search ~winner:(Some "searxng") ~providers:["searxng"]
          [test_result "Second" second_url 0]
      in
      let fetch_items =
        [test_fetch_success first_url "First body" "first-response";
         test_fetch_failure second_url "fetch failed"]
      in
      let details =
        Tools.combined_search_details ~query:"first"
          ["first", Ok first_search; "second", Ok second_search] fetch_items
      in
      let first = List.nth (json_list_field "queries" details) 0 in
      let second = List.nth (json_list_field "queries" details) 1 in
      let first_fetches =
        match json_field "fetches" first with
        | Some value -> value
        | None -> failwith "first query has no fetch details"
      in
      let second_fetches =
        match json_field "fetches" second with
        | Some value -> value
        | None -> failwith "second query has no fetch details"
      in
      let first_urls = json_list_field "urls" first_fetches in
      let second_urls = json_list_field "urls" second_fetches in
      assert (List.length first_urls = 1);
      assert (List.length second_urls = 1);
      assert (json_string_field "url" (List.hd first_urls) = first_url);
      assert (json_string_field "url" (List.hd second_urls) = second_url);
      assert (json_field "error" (List.hd first_urls) = Some `Null);
      assert (json_string_field "error" (List.hd second_urls) = "fetch failed");
      assert (json_field "responseId" second_fetches = Some `Null);
      assert (match json_field "responseId" first_fetches with
              | Some (`String _) -> true | _ -> false);
      assert (match json_field "fetchId" details with
              | Some (`String _) -> true | _ -> false))

let test_file_tools () =
  with_temp_dir (fun directory ->
      let workspace = Filename.concat directory "demo.workspace" in
      Unix.mkdir workspace 0o755;
      let sandbox = Filename.concat directory "fake-sandbox" in
      write sandbox "#!/bin/sh\nsession_dir=$1\nworkspace=$2\nshift 2\ncd \"$workspace\"\nexec \"$@\"\n";
      Unix.chmod sandbox 0o755;
      Unix.putenv "BOILERPLATE_SANDBOX" sandbox;
      let write_result =
        Tools.execute ~session_dir:directory ~id:"demo"
          ~call:(call "write_file"
                   (`Assoc ["path", `String "note.txt"; "content", `String "hello world"]))
        |> ok
      in
      assert (write_result.Tool.exit_code = 0);
      assert
        (write_result.Tool.stdout =
         "write_file note.txt: created; lines=1; characters=11; bytes=11\n"
         ^ "wrote note.txt: +1/0\n");
      assert (read (Filename.concat workspace "note.txt") = "hello world");
      let read_result =
        Tools.execute ~session_dir:directory ~id:"demo"
          ~call:(call "read_file" (`Assoc ["path", `String "note.txt"]))
        |> ok
      in
      assert (read_result.Tool.stdout = "hello world");
      let search_result =
        Tools.execute ~session_dir:directory ~id:"demo"
          ~call:(call "search_files" (`Assoc ["pattern", `String "hello"]))
        |> ok
      in
      assert (contains search_result.Tool.stdout "note.txt");
      let overwrite_path = Filename.concat workspace "overwrite.txt" in
      write overwrite_path "old\n";
      let overwrite_result =
        Tools.execute ~session_dir:directory ~id:"demo"
          ~call:(call "write_file"
                   (`Assoc ["path", `String "overwrite.txt";
                            "content", `String "new\nlines"]))
        |> ok
      in
      assert (overwrite_result.Tool.exit_code = 0);
      assert
        (overwrite_result.Tool.stdout =
         "write_file overwrite.txt: overwrote; lines=2; characters=9; bytes=9\n"
         ^ "wrote overwrite.txt: +2/1\n");
      assert (read overwrite_path = "new\nlines");
      match
        Tools.execute ~session_dir:directory ~id:"demo"
          ~call:(call "read_file" (`Assoc ["path", `String "../secret"]))
      with
      | Error _ -> ()
      | Ok _ -> failwith "file-tool traversal was accepted")

let test_file_tools_absolute_write_line_count () =
  with_temp_dir (fun directory ->
      let id = "absolute-write" in
      let workspace = make_workspace directory id in
      with_fake_sandbox directory (fun () ->
          with_envs
            [ "BOILERPLATE_SANDBOX_READ_WRITE_MOUNTS",
              Some (Yojson.Basic.to_string (`List [ `String workspace ]));
              "BOILERPLATE_SANDBOX_READ_ONLY_MOUNTS", Some "[]";
              "BOILERPLATE_SANDBOX_SECRETS_MOUNTS", Some "[]";
              "BOILERPLATE_PROJECT_DIR", None;
              "BOILERPLATE_PROJECT_READ_ONLY", None;
              "BOILERPLATE_DOCS_DIR", None ]
            (fun () ->
              let path = Filename.concat workspace "absolute.txt" in
              let write_absolute content =
                ok
                  (Tools.execute ~session_dir:directory ~id
                     ~call:
                       (call "write_file"
                          (`Assoc [ "path", `String path;
                                    "content", `String content ])))
              in
              let first = write_absolute "first\n" in
              assert (first.Tool.exit_code = 0);
              assert
                (first.Tool.stdout =
                 Printf.sprintf
                   "write_file %s: created; lines=1; characters=6; bytes=6\n"
                   path
                 ^ Printf.sprintf "wrote %s: +1/0\n" path);
              let second = write_absolute "second\nthird\n" in
              assert (second.Tool.exit_code = 0);
              assert
                (second.Tool.stdout =
                 Printf.sprintf
                   "write_file %s: overwrote; lines=2; characters=13; bytes=13\n"
                   path
                 ^ Printf.sprintf "wrote %s: +2/1\n" path);
              assert (read path = "second\nthird\n"))))

let test_file_tools_mounted_roots () =
  with_temp_dir (fun directory ->
      ignore (make_workspace directory "demo");
      with_fake_sandbox directory (fun () ->
          let rw = Filename.concat directory "rw" in
          let ro = Filename.concat directory "ro" in
          let secrets = Filename.concat directory "secrets" in
          let outside = Filename.concat directory "outside" in
          List.iter (fun path -> Unix.mkdir path 0o755) [ rw; ro; secrets; outside ];
          let ro_file = Filename.concat ro "ro.txt" in
          let rw_file = Filename.concat rw "new.txt" in
          let secret = Filename.concat outside "secret.txt" in
          let secrets_file = Filename.concat secrets "token.txt" in
          let escape = Filename.concat rw "escape" in
          let dangling = Filename.concat rw "dangling" in
          write ro_file "readonly";
          write secrets_file "secret-token";
          write secret "secret";
          Unix.symlink secret escape;
          Unix.symlink (Filename.concat outside "missing.txt") dangling;
          with_envs
            [ "BOILERPLATE_SANDBOX_READ_WRITE_MOUNTS",
              Some (Yojson.Basic.to_string (`List [ `String rw ]));
              "BOILERPLATE_SANDBOX_READ_ONLY_MOUNTS",
              Some (Yojson.Basic.to_string (`List [ `String ro ]));
              "BOILERPLATE_SANDBOX_SECRETS_MOUNTS",
              Some (Yojson.Basic.to_string (`List [ `String secrets ]));
              "BOILERPLATE_PROJECT_DIR", None;
              "BOILERPLATE_PROJECT_READ_ONLY", None;
              "BOILERPLATE_DOCS_DIR", None ]
            (fun () ->
              let execute name args =
                Tools.execute ~session_dir:directory ~id:"demo"
                  ~call:(call name args)
              in
              let wrote =
                ok (execute "write_file"
                      (`Assoc [ "path", `String rw_file; "content", `String "hello world" ]))
              in
              assert (wrote.Tool.exit_code = 0);
              assert (read rw_file = "hello world");
              assert
                ((ok (execute "read_file" (`Assoc [ "path", `String rw_file ]))).Tool.stdout
                 = "hello world");
              let edited =
                ok (edit ~session_dir:directory ~id:"demo"
                      (`Assoc [ "path", `String rw_file;
                                "oldText", `String "world";
                                "newText", `String "mounts" ]))
              in
              assert (edited.Tool.exit_code = 0);
              assert (read rw_file = "hello mounts");
              assert
                ((ok (execute "read_file" (`Assoc [ "path", `String ro_file ]))).Tool.stdout
                 = "readonly");
              assert
                (contains
                   (ok (execute "search_files"
                          (`Assoc [ "pattern", `String "readonly"; "path", `String ro ]))).Tool.stdout
                   "readonly");
              assert
                ((ok (execute "read_file" (`Assoc [ "path", `String secrets_file ]))).Tool.stdout
                 = "secret-token");
              expect_error "not in a read-write mount"
                (execute "write_file"
                   (`Assoc [ "path", `String secrets_file; "content", `String "no" ]));
              expect_error "not in a read-write mount"
                (execute "write_file"
                   (`Assoc [ "path", `String (Filename.concat ro "denied.txt");
                             "content", `String "no" ]));
              expect_error "not in a read-write mount"
                (edit ~session_dir:directory ~id:"demo"
                   (`Assoc [ "path", `String ro_file;
                             "oldText", `String "readonly";
                             "newText", `String "no" ]));
              expect_error "configured mounts"
                (execute "read_file" (`Assoc [ "path", `String secret ]));
              expect_error "configured mounts"
                (execute "read_file" (`Assoc [ "path", `String escape ]));
              expect_error "symlink escape"
                (execute "write_file"
                   (`Assoc [ "path", `String dangling; "content", `String "no" ]));
              expect_error "configured mounts"
                (edit ~session_dir:directory ~id:"demo"
                   (`Assoc [ "path", `String escape;
                             "oldText", `String "secret";
                             "newText", `String "no" ]));
              expect_error "configured mounts"
                (edit ~session_dir:directory ~id:"demo"
                   (`Assoc [ "path", `String secret;
                             "oldText", `String "secret";
                             "newText", `String "no" ]));
              expect_error "traversal"
                (execute "write_file"
                   (`Assoc [ "path", `String (Filename.concat rw "../outside/denied.txt");
                             "content", `String "no" ])))))

let test_file_tools_overlapping_mounts () =
  with_temp_dir (fun directory ->
      ignore (make_workspace directory "demo");
      with_fake_sandbox directory (fun () ->
          let outer = Filename.concat directory "outer" in
          let inner = Filename.concat outer "inner" in
          Unix.mkdir outer 0o755;
          Unix.mkdir inner 0o755;
          let inner_file = Filename.concat inner "data.txt" in
          write inner_file "read only";
          with_envs
            [ "BOILERPLATE_SANDBOX_READ_WRITE_MOUNTS",
              Some (Yojson.Basic.to_string (`List [ `String outer ]));
              "BOILERPLATE_SANDBOX_READ_ONLY_MOUNTS",
              Some (Yojson.Basic.to_string (`List [ `String inner ]));
              "BOILERPLATE_PROJECT_DIR", None;
              "BOILERPLATE_PROJECT_READ_ONLY", None;
              "BOILERPLATE_DOCS_DIR", None ]
            (fun () ->
              let execute name args =
                Tools.execute ~session_dir:directory ~id:"demo"
                  ~call:(call name args)
              in
              assert
                ((ok (execute "read_file" (`Assoc [ "path", `String inner_file ]))).Tool.stdout
                 = "read only");
              expect_error "not in a read-write mount"
                (execute "write_file"
                   (`Assoc [ "path", `String (Filename.concat inner "new.txt");
                             "content", `String "no" ]));
              expect_error "not in a read-write mount"
                (edit ~session_dir:directory ~id:"demo"
                   (`Assoc [ "path", `String inner_file;
                             "oldText", `String "read only";
                             "newText", `String "no" ]));
              let outer_file = Filename.concat outer "allowed.txt" in
              let wrote =
                ok (execute "write_file"
                      (`Assoc [ "path", `String outer_file; "content", `String "yes" ]))
              in
              assert (wrote.Tool.exit_code = 0);
              assert (read outer_file = "yes"));
          with_envs
            [ "BOILERPLATE_SANDBOX_READ_WRITE_MOUNTS",
              Some (Yojson.Basic.to_string (`List [ `String inner ]));
              "BOILERPLATE_SANDBOX_READ_ONLY_MOUNTS",
              Some (Yojson.Basic.to_string (`List [ `String inner ]));
              "BOILERPLATE_PROJECT_DIR", None;
              "BOILERPLATE_PROJECT_READ_ONLY", None;
              "BOILERPLATE_DOCS_DIR", None ]
            (fun () ->
              let wrote =
                ok (Tools.execute ~session_dir:directory ~id:"demo"
                      ~call:(call "write_file"
                               (`Assoc [ "path", `String inner_file;
                                         "content", `String "writable tie" ])))
              in
              assert (wrote.Tool.exit_code = 0);
              assert (read inner_file = "writable tie"))))

let test_edit_file_read_only_project_with_mount () =
  with_temp_dir (fun directory ->
      ignore (make_workspace directory "demo");
      let project = Filename.concat directory "project" in
      let rw = Filename.concat directory "rw" in
      Unix.mkdir project 0o755;
      Unix.mkdir rw 0o755;
      write (Filename.concat project "local.txt") "project";
      let mount_file = Filename.concat rw "mount.txt" in
      write mount_file "old";
      with_fake_sandbox directory (fun () ->
          with_envs
            [ "BOILERPLATE_PROJECT_DIR", Some project;
              "BOILERPLATE_PROJECT_READ_ONLY", Some "true";
              "BOILERPLATE_SANDBOX_READ_WRITE_MOUNTS",
              Some (Yojson.Basic.to_string (`List [ `String rw ]));
              "BOILERPLATE_DOCS_DIR", None ]
            (fun () ->
              let edited =
                ok (edit ~session_dir:directory ~id:"demo"
                      (`Assoc [ "path", `String mount_file;
                                "oldText", `String "old";
                                "newText", `String "new" ]))
              in
              assert (edited.Tool.exit_code = 0);
              assert (read mount_file = "new");
              expect_error "project is read-only"
                (edit ~session_dir:directory ~id:"demo"
                   (`Assoc [ "path", `String "local.txt";
                             "oldText", `String "project";
                             "newText", `String "no" ])))))

let test_read_file_paging () =
  with_temp_dir (fun directory ->
      let id = "paging" in
      let workspace = make_workspace directory id in
      write (Filename.concat workspace "lines.txt") "zero\none\ntwo\nthree\n";
      with_fake_sandbox directory (fun () ->
        with_env "BOILERPLATE_PROJECT_DIR" None (fun () ->
          let read_file fields =
            Tools.execute ~session_dir:directory ~id
              ~call:(call "read_file" (`Assoc (("path", `String "lines.txt") :: fields)))
          in
          let page =
            ok (read_file ["offset", `Int 1; "limit", `Int 2])
          in
          assert
            (page.Tool.stdout =
             "one\ntwo\n[read_file truncated: total_lines=4; next_offset=3]\n");
          assert page.Tool.truncated;
          let last_page = ok (read_file ["offset", `Int 2; "limit", `Int 2]) in
          assert (last_page.Tool.stdout = "two\nthree\n");
          assert (not last_page.Tool.truncated);
          let default_page = ok (read_file ["offset", `Int 0]) in
          assert (contains default_page.Tool.stdout "zero\none\ntwo\nthree\n");
          assert (not default_page.Tool.truncated);
          let many_lines =
            String.concat "\n"
              (List.init 401 (fun index -> Printf.sprintf "line-%d" index))
            ^ "\n"
          in
          write (Filename.concat workspace "many.txt") many_lines;
          let default_limit =
            ok
              (Tools.execute ~session_dir:directory ~id
                 ~call:
                   (call "read_file"
                      (`Assoc ["path", `String "many.txt"; "offset", `Int 0])))
          in
          assert (contains default_limit.Tool.stdout "line-399\n");
          assert (not (contains default_limit.Tool.stdout "line-400\n"));
          assert
            (contains default_limit.Tool.stdout
               "[read_file truncated: total_lines=401; next_offset=400]");
          assert default_limit.Tool.truncated)))

let test_read_file_paging_errors () =
  with_temp_dir (fun directory ->
      let id = "paging-errors" in
      let workspace = make_workspace directory id in
      write (Filename.concat workspace "lines.txt") "zero\none\n";
      write (Filename.concat workspace "empty.txt") "";
      write (Filename.concat workspace "unterminated.txt") "zero\none";
      with_fake_sandbox directory (fun () ->
        with_env "BOILERPLATE_PROJECT_DIR" None (fun () ->
          let read_file path fields =
            Tools.execute ~session_dir:directory ~id
              ~call:
                (call "read_file"
                   (`Assoc (("path", `String path) :: fields)))
          in
          expect_error_exact "offset 2 is beyond end of file (total 2 lines)"
            (read_file "lines.txt" ["offset", `Int 2]);
          expect_error_exact "offset 1 is beyond end of file (total 0 lines)"
            (read_file "empty.txt" ["offset", `Int 1]);
          let empty = ok (read_file "empty.txt" ["offset", `Int 0]) in
          assert (empty.Tool.stdout = "");
          assert (not empty.Tool.truncated);
          List.iter
            (fun value ->
              expect_error_exact "offset must be a non-negative integer"
                (read_file "lines.txt" ["offset", value]))
            [`Int (-1); `String "0"; `Bool true];
          List.iter
            (fun value ->
              expect_error_exact "limit must be an integer between 1 and 2000"
                (read_file "lines.txt" ["limit", value]))
            [`Int 0; `Int 2001; `Int (-1); `String "1"; `Bool true];
          let first = ok (read_file "lines.txt" ["limit", `Int 1]) in
          assert
            (first.Tool.stdout =
             "zero\n[read_file truncated: total_lines=2; next_offset=1]\n");
          assert first.Tool.truncated;
          let all = ok (read_file "lines.txt" ["limit", `Int 2000]) in
          assert (all.Tool.stdout = "zero\none\n");
          assert (not all.Tool.truncated);
          let unterminated =
            ok (read_file "unterminated.txt" ["offset", `Int 1; "limit", `Int 1])
          in
          assert (unterminated.Tool.stdout = "one");
          assert (not unterminated.Tool.truncated))))

let test_read_file_byte_paging () =
  with_temp_dir (fun directory ->
      let id = "byte-paging" in
      let workspace = make_workspace directory id in
      let content =
        String.init 10_000 (fun index ->
            Char.chr (Char.code 'a' + (index mod 26)))
      in
      write (Filename.concat workspace "long.txt") content;
      write (Filename.concat workspace "empty.txt") "";
      with_fake_sandbox directory (fun () ->
        with_env "BOILERPLATE_PROJECT_DIR" None (fun () ->
          let read_file path fields =
            Tools.execute ~session_dir:directory ~id
              ~call:
                (call "read_file"
                   (`Assoc (("path", `String path) :: fields)))
          in
          let middle =
            ok
              (read_file "long.txt"
                 ["byteOffset", `Int 1000; "byteLimit", `Int 1000])
          in
          assert
            (middle.Tool.stdout
            = String.sub content 1000 1000
              ^ "\n[read_file truncated: total_bytes=10000; next_offset=2000]\n");
          assert middle.Tool.truncated;
          let tail =
            ok
              (read_file "long.txt"
                 ["byteOffset", `Int 9500; "byteLimit", `Int 1000])
          in
          assert (tail.Tool.stdout = String.sub content 9500 500);
          assert (not tail.Tool.truncated);
          let exact =
            ok
              (read_file "long.txt"
                 ["byteOffset", `Int 9000; "byteLimit", `Int 1000])
          in
          assert (exact.Tool.stdout = String.sub content 9000 1000);
          assert (not exact.Tool.truncated);
          let defaulted =
            ok (read_file "long.txt" ["byteOffset", `Int 0])
          in
          assert
            (defaulted.Tool.stdout
            = String.sub content 0 8000
              ^ "\n[read_file truncated: total_bytes=10000; next_offset=8000]\n");
          assert defaulted.Tool.truncated;
          let empty = ok (read_file "empty.txt" ["byteOffset", `Int 0]) in
          assert (empty.Tool.stdout = "");
          assert (not empty.Tool.truncated);
          expect_error_exact "offset 1 is beyond end of file (total 0 bytes)"
            (read_file "empty.txt" ["byteOffset", `Int 1]);
          expect_error_exact "offset 10000 is beyond end of file (total 10000 bytes)"
            (read_file "long.txt" ["byteOffset", `Int 10000]);
          List.iter
            (fun value ->
              expect_error_exact "byteOffset must be a non-negative integer"
                (read_file "long.txt" ["byteOffset", value]))
            [`Int (-1); `String "0"; `Bool true];
          List.iter
            (fun value ->
              expect_error_exact
                "byteLimit must be an integer between 1 and 1000000"
                (read_file "long.txt" ["byteLimit", value]))
            [`Int 0; `Int 1000001; `Int (-1); `String "1"; `Bool true];
          expect_error_exact
            "offset/limit cannot be combined with byteOffset/byteLimit"
            (read_file "long.txt" ["offset", `Int 0; "byteOffset", `Int 0]);
          expect_error_exact
            "offset/limit cannot be combined with byteOffset/byteLimit"
            (read_file "long.txt" ["limit", `Int 1; "byteLimit", `Int 1]);
          expect_error_exact "byteOffset is too large for byteLimit"
            (read_file "long.txt"
               ["byteOffset", `Int max_int; "byteLimit", `Int 1]))))

let test_read_file_invalid_utf8_byte_page () =
  with_temp_dir (fun directory ->
      let id = "invalid-utf8-byte-page" in
      let workspace = make_workspace directory id in
      write (Filename.concat workspace "invalid.txt") "\xC1\x80";
      with_fake_sandbox directory (fun () ->
        with_env "BOILERPLATE_PROJECT_DIR" None (fun () ->
            let page =
              ok
                (Tools.execute ~session_dir:directory ~id
                   ~call:
                     (call "read_file"
                        (`Assoc
                           ["path", `String "invalid.txt"; "byteOffset", `Int 0;
                            "byteLimit", `Int 2])))
            in
            assert (Boilerplate.Session_source.valid_utf8 page.Tool.stdout);
            assert (page.Tool.stdout = "\xEF\xBF\xBD\xEF\xBF\xBD"))))

let test_read_file_hidden_unicode_byte_boundary () =
  with_temp_dir (fun directory ->
      let id = "hidden-byte-boundary" in
      let workspace = make_workspace directory id in
      let payload = "\xF3\xA0\x81\x8F" in
      write (Filename.concat workspace "hidden.txt") ("abc" ^ payload ^ "def");
      with_fake_sandbox directory (fun () ->
        with_env "BOILERPLATE_PROJECT_DIR" None (fun () ->
            let read fields =
              Tools.execute ~session_dir:directory ~id
                ~call:
                  (call "read_file"
                     (`Assoc (("path", `String "hidden.txt") :: fields)))
            in
            let page = ok (read ["byteOffset", `Int 4; "byteLimit", `Int 2]) in
            assert (page.Tool.stdout = "\n[read_file truncated: total_bytes=10; next_offset=6]\n");
            assert page.Tool.truncated;
            assert (contains page.Tool.stderr "tag-block count=1 offsets=3");
            assert (not (contains page.Tool.stdout "\xA0\x81"));
            let whole = ok (read []) in
            assert (whole.Tool.stdout = "abcdef");
            assert (contains whole.Tool.stderr "tag-block count=1 offsets=3"))))

let test_read_file_hidden_unicode_line_page_offsets () =
  with_temp_dir (fun directory ->
      let id = "hidden-line-boundary" in
      let workspace = make_workspace directory id in
      let payload = "\xF3\xA0\x81\x8F" in
      write (Filename.concat workspace "hidden.txt")
        ("zero\nbefore" ^ payload ^ "after\nlast\n");
      with_fake_sandbox directory (fun () ->
        with_env "BOILERPLATE_PROJECT_DIR" None (fun () ->
            let page =
              ok
                (Tools.execute ~session_dir:directory ~id
                   ~call:
                     (call "read_file"
                        (`Assoc
                           ["path", `String "hidden.txt"; "offset", `Int 1;
                            "limit", `Int 1])))
            in
            assert
              (page.Tool.stdout
              = "beforeafter\n[read_file truncated: total_lines=3; next_offset=2]\n");
            assert (contains page.Tool.stderr "tag-block count=1 offsets=11"))))

let test_read_file_hidden_unicode_large_file_pages () =
  with_temp_dir (fun directory ->
      let id = "hidden-large-pages" in
      let workspace = make_workspace directory id in
      let payload = "\xF3\xA0\x81\x8F" in
      let padding = String.make (1024 * 1024 + 17) 'x' in
      write (Filename.concat workspace "bytes.txt")
        ("abc" ^ payload ^ "def" ^ padding);
      write (Filename.concat workspace "lines.txt")
        ("before" ^ payload ^ "after\nlast\n" ^ padding);
      with_fake_sandbox directory (fun () ->
        with_env "BOILERPLATE_PROJECT_DIR" None (fun () ->
            let read name fields =
              Tools.execute ~session_dir:directory ~id
                ~call:
                  (call "read_file"
                     (`Assoc (("path", `String name) :: fields)))
            in
            let byte_page =
              ok (read "bytes.txt" ["byteOffset", `Int 4; "byteLimit", `Int 2])
            in
            assert (byte_page.Tool.exit_code = 0);
            assert (contains byte_page.Tool.stderr "tag-block count=1 offsets=3");
            assert (not (contains byte_page.Tool.stdout "\xA0\x81"));
            let line_page =
              ok (read "lines.txt" ["offset", `Int 0; "limit", `Int 1])
            in
            assert (line_page.Tool.exit_code = 0);
            assert
              (line_page.Tool.stdout
              = "beforeafter\n[read_file truncated: total_lines=3; next_offset=1]\n");
            assert (contains line_page.Tool.stderr "tag-block count=1 offsets=6"))))

let test_tool_output_formatter_strips_tag_block () =
  let payload = "\xF3\xA0\x81\x8F" in
  let output =
    { Tool.stdout = "before" ^ payload ^ "after"; stderr = "";
      exit_code = 0; truncated = false }
  in
  let text = Tools.output_text output in
  assert (contains text "beforeafter");
  assert (not (contains text payload));
  assert (contains text "tag-block count=1 offsets=6")

let test_tool_error_strips_and_reports_tag_block () =
  let payload = "\xF3\xA0\x81\x8F" in
  match
    Tools.execute ~session_dir:"" ~id:"error"
      ~call:(call ("unsupported" ^ payload) (`Assoc []))
  with
  | Ok _ -> failwith "unsupported tool unexpectedly succeeded"
  | Error error ->
    assert (not (contains error payload));
    assert (contains error "tag-block count=1 offsets=29")

let test_hidden_unicode_write_and_edit () =
  with_temp_dir (fun directory ->
      let id = "hidden-file-tools" in
      let workspace = make_workspace directory id in
      let payload = "\xF3\xA0\x81\x8F" in
      with_fake_sandbox directory (fun () ->
        with_env "BOILERPLATE_PROJECT_DIR" None (fun () ->
            let written =
              ok
                (Tools.execute ~session_dir:directory ~id
                   ~call:
                     (call "write_file"
                        (`Assoc
                           ["path", `String "note.txt";
                            "content", `String ("before" ^ payload ^ "after")])))
            in
            assert (read (Filename.concat workspace "note.txt") = "beforeafter");
            assert (contains written.Tool.stderr "tag-block count=1 offsets=6");
            write (Filename.concat workspace "note.txt")
              ("before" ^ payload ^ "after");
            let edited =
              ok
                (edit ~session_dir:directory ~id
                   (`Assoc
                      ["path", `String "note.txt"; "oldText", `String "before";
                       "newText", `String "start"]))
            in
            assert (read (Filename.concat workspace "note.txt") = "startafter");
            assert (contains edited.Tool.stderr "tag-block count=1 offsets=6"))))

let test_read_file_repeat_whole_stub () =
  with_temp_dir (fun directory ->
      let id = "repeat-whole" in
      let workspace = make_workspace directory id in
      let path = Filename.concat workspace "note.txt" in
      write path "zero\none\n";
      with_fake_sandbox directory (fun () ->
        with_env "BOILERPLATE_PROJECT_DIR" None (fun () ->
          let read_note () =
            Tools.execute ~session_dir:directory ~id
              ~call:(call "read_file" (`Assoc ["path", `String "note.txt"]))
          in
          let first = ok (read_note ()) in
          assert (first.Tool.stdout = "zero\none\n");
          let second = ok (read_note ()) in
          assert
            (second.Tool.stdout =
             "[file: note.txt ... unchanged since last read (whole file, 9 bytes). The body is already in context; request a different range to read more.]\n");
          assert (not (contains second.Tool.stdout "zero\none"));
          write path "changed\n";
          let third = ok (read_note ()) in
          assert (third.Tool.stdout = "changed\n"))))

let test_read_file_repeat_line_range_stub () =
  with_temp_dir (fun directory ->
      let id = "repeat-line-range" in
      let workspace = make_workspace directory id in
      write (Filename.concat workspace "lines.txt") "zero\none\ntwo\n";
      with_fake_sandbox directory (fun () ->
        with_env "BOILERPLATE_PROJECT_DIR" None (fun () ->
          let read_range offset limit =
            Tools.execute ~session_dir:directory ~id
              ~call:
                (call "read_file"
                   (`Assoc
                      ["path", `String "lines.txt"; "offset", `Int offset;
                       "limit", `Int limit]))
          in
          let read_page offset = read_range offset 1 in
          let first = ok (read_page 0) in
          assert (contains first.Tool.stdout "zero\n");
          let second = ok (read_page 0) in
          assert
            (second.Tool.stdout =
             "[file: lines.txt ... unchanged since last read (lines from 1 (requested limit 1), 13 bytes). The body is already in context; request a different range to read more.]\n");
          assert (not (contains second.Tool.stdout "zero\n"));
          let other = ok (read_page 1) in
          assert (contains other.Tool.stdout "one\n");
          let wide = ok (read_range 1 10) in
          assert (wide.Tool.stdout = "one\ntwo\n");
          let repeated_wide = ok (read_range 1 10) in
          assert
            (repeated_wide.Tool.stdout =
             "[file: lines.txt ... unchanged since last read (lines from 2 (requested limit 10), 13 bytes). The body is already in context; request a different range to read more.]\n"))))

let test_read_file_repeat_byte_range_stub () =
  with_temp_dir (fun directory ->
      let id = "repeat-byte-range" in
      let workspace = make_workspace directory id in
      write (Filename.concat workspace "bytes.txt") "abcdef";
      with_fake_sandbox directory (fun () ->
        with_env "BOILERPLATE_PROJECT_DIR" None (fun () ->
          let read_page offset =
            Tools.execute ~session_dir:directory ~id
              ~call:
                (call "read_file"
                   (`Assoc
                      ["path", `String "bytes.txt"; "byteOffset", `Int offset;
                       "byteLimit", `Int 2]))
          in
          let first = ok (read_page 1) in
          assert
            (first.Tool.stdout =
             "bc\n[read_file truncated: total_bytes=6; next_offset=3]\n");
          let second = ok (read_page 1) in
          assert (contains second.Tool.stdout "already in context");
          assert (not (contains second.Tool.stdout "bc"));
          let other = ok (read_page 3) in
          assert
            (other.Tool.stdout =
             "de\n[read_file truncated: total_bytes=6; next_offset=5]\n"))))

let test_read_file_repeat_symlink_target () =
  with_temp_dir (fun directory ->
      let id = "repeat-symlink" in
      let workspace = make_workspace directory id in
      let target = Filename.concat workspace "target.txt" in
      write target "target-body\n";
      Unix.symlink "target.txt" (Filename.concat workspace "link.txt");
      with_fake_sandbox directory (fun () ->
        with_env "BOILERPLATE_PROJECT_DIR" None (fun () ->
          let read_link () =
            Tools.execute ~session_dir:directory ~id
              ~call:(call "read_file" (`Assoc ["path", `String "link.txt"]))
          in
          let first = ok (read_link ()) in
          assert (first.Tool.stdout = "target-body\n");
          let second = ok (read_link ()) in
          assert (contains second.Tool.stdout "already in context");
          write target "changed-target\n";
          let third = ok (read_link ()) in
          assert (third.Tool.stdout = "changed-target\n"))))

let test_read_file_compaction_reset () =
  with_temp_dir (fun directory ->
      let id = "repeat-compaction-reset" in
      let workspace = make_workspace directory id in
      write (Filename.concat workspace "note.txt") "body\n";
      with_fake_sandbox directory (fun () ->
        with_env "BOILERPLATE_PROJECT_DIR" None (fun () ->
          let read_note () =
            Tools.execute ~session_dir:directory ~id
              ~call:(call "read_file" (`Assoc ["path", `String "note.txt"]))
          in
          ignore (ok (read_note ()));
          assert
            (contains (ok (read_note ())).Tool.stdout "already in context");
          (* No visible result remains after compaction or message-cap eviction. *)
          Boilerplate.Read_tracker.reconcile ~session_dir:directory ~id
            ~visible_results:[];
          assert ((ok (read_note ())).Tool.stdout = "body\n"))))

let test_read_file_resume_reset () =
  with_temp_dir (fun directory ->
      let id = "repeat-resume-reset" in
      let workspace = make_workspace directory id in
      write (Filename.concat workspace "note.txt") "body\n";
      with_fake_sandbox directory (fun () ->
        with_env "BOILERPLATE_PROJECT_DIR" None (fun () ->
          let read_note () =
            Tools.execute ~session_dir:directory ~id
              ~call:(call "read_file" (`Assoc ["path", `String "note.txt"]))
          in
          ignore (ok (read_note ()));
          assert
            (contains (ok (read_note ())).Tool.stdout "already in context");
          Boilerplate.Read_tracker.reset ~session_dir:directory ~id;
          assert ((ok (read_note ())).Tool.stdout = "body\n"))))

let test_read_file_schema_paging () =
  let schema =
    List.find
      (fun schema ->
        match json_field "function" schema with
        | Some function_json ->
          json_field "name" function_json = Some (`String "read_file")
        | None -> false)
      Tools.schemas
  in
  let text = Yojson.Basic.to_string schema in
  List.iter
    (fun fragment -> assert (contains text fragment))
    ["offset"; "limit"; "byteOffset"; "byteLimit"; "2000"; "400"; "8000";
     "1000000"; "Zero-based line offset"; "Zero-based byte offset"];
  let property =
    match json_field "function" schema with
    | Some function_json -> (
      match json_field "parameters" function_json with
      | Some parameters -> (
        match json_field "properties" parameters with
        | Some properties -> json_field "byteLimit" properties
        | None -> None)
      | None -> None)
    | None -> None
  in
  assert
    (match property with
    | Some property ->
      json_field "default" property = Some (`Int 8000)
      && json_field "maximum" property = Some (`Int 1_000_000)
    | None -> false)

let test_results_path_alias () =
  with_temp_dir (fun directory ->
      let id = "results-alias" in
      ignore (make_workspace directory id);
      let results = Filename.concat directory (id ^ ".results") in
      Unix.mkdir results 0o700;
      write (Filename.concat results "saved.txt") "saved needle\n";
      let previous_sandbox = Sys.getenv_opt "BOILERPLATE_SANDBOX" in
      use_results_fake_sandbox directory;
      Fun.protect
        ~finally:(fun () ->
          match previous_sandbox with
          | Some value -> Unix.putenv "BOILERPLATE_SANDBOX" value
          | None -> Unix.putenv "BOILERPLATE_SANDBOX" "")
        (fun () ->
          with_env "BOILERPLATE_PROJECT_DIR" None (fun () ->
            let read_output =
              ok
                (Tools.execute ~session_dir:directory ~id
                   ~call:
                     (call "read_file"
                        (`Assoc
                           ["path", `String ".boilerplate-results/saved.txt"])))
            in
            assert (read_output.Tool.stdout = "saved needle\n");
            assert
              (contains (read (Filename.concat directory "argv.log"))
                 "/opt/boilerplate-results/saved.txt");
            let search =
              ok
                (Tools.execute ~session_dir:directory ~id
                   ~call:
                     (call "search_files"
                        (`Assoc
                           ["pattern", `String "needle";
                            "path", `String ".boilerplate-results/saved.txt"])))
            in
            assert (contains search.Tool.stdout "saved needle");
            assert
              (contains (read (Filename.concat directory "argv.log"))
                 "/opt/boilerplate-results/saved.txt"))))

let test_results_pointer_read_exempt () =
  with_temp_dir (fun directory ->
      let id = "pointer-read" in
      let workspace = make_workspace directory id in
      let large = String.make 17000 'x' in
      write (Filename.concat workspace "large.txt") large;
      write (Filename.concat workspace ".boilerplate-results-other.txt") large;
      let results = Filename.concat directory (id ^ ".results") in
      let previous_sandbox = Sys.getenv_opt "BOILERPLATE_SANDBOX" in
      use_results_fake_sandbox directory;
      Fun.protect
        ~finally:(fun () ->
          match previous_sandbox with
          | Some value -> Unix.putenv "BOILERPLATE_SANDBOX" value
          | None -> Unix.putenv "BOILERPLATE_SANDBOX" "")
        (fun () ->
          with_env "BOILERPLATE_PROJECT_DIR" None (fun () ->
            let shell_output =
              ok
                (Tools.execute ~session_dir:directory ~id
                   ~call:
                     (call "shell"
                        (`Assoc
                           ["command",
                            `String "printf '%17000s' '' | tr ' ' x"])))
            in
            assert shell_output.Tool.truncated;
            let pointer =
              List.find
                (fun word ->
                  String.starts_with ~prefix:".boilerplate-results/" word)
                (String.split_on_char ' ' shell_output.Tool.stdout)
            in
            let read_file path extra_fields =
              Tools.execute ~session_dir:directory ~id
                ~call:
                  (call "read_file"
                     (`Assoc (("path", `String path) :: extra_fields)))
            in
            let restored = ok (read_file pointer []) in
            assert (restored.Tool.stdout = large);
            assert (not restored.Tool.truncated);
            assert (Array.length (Sys.readdir results) = 1);
            let page =
              ok
                (read_file pointer
                   ["byteOffset", `Int 1000; "byteLimit", `Int 1000])
            in
            assert
              (page.Tool.stdout
              = String.make 1000 'x'
                ^ "\n[read_file truncated: total_bytes=17000; next_offset=2000]\n");
            assert page.Tool.truncated;
            let other = ok (read_file ".boilerplate-results-other.txt" []) in
            assert other.Tool.truncated;
            assert (contains other.Tool.stdout "Full output saved to .boilerplate-results/");
            assert (Array.length (Sys.readdir results) = 2))))

let test_search_schema () =
  let schema =
    List.find
      (fun schema ->
        match json_field "function" schema with
        | Some function_json ->
          json_field "name" function_json = Some (`String "search_files")
        | None -> false)
      Tools.schemas
  in
  let text = Yojson.Basic.to_string schema in
  List.iter
    (fun fragment -> assert (contains text fragment))
    ["regex"; "files_with_matches"; "count"; "contextLines"; "glob";
     "limit"; "offset"; "maxColumns"; "200"; "500"]

let test_search_default_argv () =
  with_temp_dir (fun directory ->
      let id = "search-default-argv" in
      let workspace = make_workspace directory id in
      write (Filename.concat workspace "note.txt") "hello\n";
      with_fake_sandbox directory (fun () ->
        with_env "BOILERPLATE_PROJECT_DIR" None (fun () ->
          let output =
            ok
              (search ~session_dir:directory ~id
                 (`Assoc ["pattern", `String "hello"; "path", `String "."]))
          in
          assert (output.Tool.exit_code = 0);
          assert
            (read (Filename.concat directory "argv.log") =
             "/usr/bin/rg\n--fixed-strings\n--line-number\n--\nhello\n.\n"))))

let test_search_regex () =
  with_temp_dir (fun directory ->
      let id = "search-regex" in
      let workspace = make_workspace directory id in
      write (Filename.concat workspace "a.txt") "literal a.b\nalpha\n";
      write (Filename.concat workspace "b.txt") "axb\nalpha\n";
      with_fake_sandbox directory (fun () ->
        with_env "BOILERPLATE_PROJECT_DIR" None (fun () ->
          let fixed =
            ok
              (search ~session_dir:directory ~id
                 (`Assoc ["pattern", `String "a.b"; "path", `String "."]))
          in
          assert (contains fixed.Tool.stdout "literal a.b");
          assert (not (contains fixed.Tool.stdout "axb"));
          let regex =
            ok
              (search ~session_dir:directory ~id
                 (`Assoc
                    ["pattern", `String "a.b"; "path", `String ".";
                     "regex", `Bool true]))
          in
          assert (contains regex.Tool.stdout "axb");
          let argv = read (Filename.concat directory "argv.log") in
          assert (not (contains argv "--fixed-strings")))))

let test_search_modes () =
  with_temp_dir (fun directory ->
      let id = "search-modes" in
      let workspace = make_workspace directory id in
      write (Filename.concat workspace "a.txt") "alpha beta\nalpha gamma\n";
      write (Filename.concat workspace "b.txt") "alpha delta\n";
      with_fake_sandbox directory (fun () ->
        with_env "BOILERPLATE_PROJECT_DIR" None (fun () ->
          let files =
            ok
              (search ~session_dir:directory ~id
                 (`Assoc
                    ["pattern", `String "alpha"; "path", `String ".";
                     "mode", `String "files_with_matches"]))
          in
          assert (contains files.Tool.stdout "a.txt");
          assert (contains files.Tool.stdout "b.txt");
          assert (not (contains files.Tool.stdout "alpha beta"));
          let counts =
            ok
              (search ~session_dir:directory ~id
                 (`Assoc
                    ["pattern", `String "alpha"; "path", `String ".";
                     "mode", `String "count"]))
          in
          assert (contains counts.Tool.stdout "a.txt:2");
          assert (contains counts.Tool.stdout "b.txt:1"))))

let test_search_context_and_glob () =
  with_temp_dir (fun directory ->
      let id = "search-context-glob" in
      let workspace = make_workspace directory id in
      write (Filename.concat workspace "a.txt") "zero\none\ntwo\nthree\nfour\n";
      write (Filename.concat workspace "b.txt") "two\n";
      with_fake_sandbox directory (fun () ->
        with_env "BOILERPLATE_PROJECT_DIR" None (fun () ->
          let context =
            ok
              (search ~session_dir:directory ~id
                 (`Assoc
                    ["pattern", `String "two"; "path", `String "a.txt";
                     "contextLines", `Int 1]))
          in
          assert (contains context.Tool.stdout "2-one");
          assert (contains context.Tool.stdout "3:two");
          assert (contains context.Tool.stdout "4-three");
          assert (not (contains context.Tool.stdout "5:four"));
          let glob =
            ok
              (search ~session_dir:directory ~id
                 (`Assoc
                    ["pattern", `String "two"; "path", `String ".";
                     "glob", `String "a.txt"]))
          in
          assert (contains glob.Tool.stdout "a.txt");
          assert (not (contains glob.Tool.stdout "b.txt")))))

let test_search_max_columns () =
  with_temp_dir (fun directory ->
      let id = "search-max-columns" in
      let workspace = make_workspace directory id in
      write (Filename.concat workspace "a.txt") "abcdefghij\n";
      with_fake_sandbox directory (fun () ->
        with_env "BOILERPLATE_PROJECT_DIR" None (fun () ->
          let output =
            ok
              (search ~session_dir:directory ~id
                 (`Assoc
                    ["pattern", `String "abcdef"; "path", `String "a.txt";
                     "maxColumns", `Int 5]))
          in
          assert
            (contains output.Tool.stdout "abcde [... omitted end of long line]");
          assert (not (contains output.Tool.stdout "abcdefghij")))))

let test_search_pagination () =
  with_temp_dir (fun directory ->
      let id = "search-pagination" in
      let workspace = make_workspace directory id in
      List.iter
        (fun name -> write (Filename.concat workspace name) "needle\n")
        ["a.txt"; "b.txt"; "c.txt"];
      with_fake_sandbox directory (fun () ->
        with_env "BOILERPLATE_PROJECT_DIR" None (fun () ->
          let first =
            ok
              (search ~session_dir:directory ~id
                 (`Assoc
                    ["pattern", `String "needle"; "path", `String ".";
                     "limit", `Int 2]))
          in
          assert (first.Tool.exit_code = 0);
          assert first.Tool.truncated;
          assert
            (contains first.Tool.stdout
               "... truncated after 2 results; use offset 2 to continue.");
          let second =
            ok
              (search ~session_dir:directory ~id
                 (`Assoc
                    ["pattern", `String "needle"; "path", `String ".";
                     "limit", `Int 2; "offset", `Int 2]))
          in
          assert (second.Tool.exit_code = 0);
          assert (not second.Tool.truncated);
          assert (contains second.Tool.stdout "needle");
          assert
            (not
               (contains second.Tool.stdout "... truncated after")))))

let test_search_pagination_does_not_hide_matches_in_one_file () =
  with_temp_dir (fun directory ->
      let id = "search-one-file-pagination" in
      let workspace = make_workspace directory id in
      write (Filename.concat workspace "matches.txt")
        "needle 1\nneedle 2\nneedle 3\nneedle 4\nneedle 5\n";
      with_fake_sandbox directory (fun () ->
        with_env "BOILERPLATE_PROJECT_DIR" None (fun () ->
          let page offset =
            ok
              (search ~session_dir:directory ~id
                 (`Assoc
                    ["pattern", `String "needle"; "path", `String ".";
                     "limit", `Int 2; "offset", `Int offset]))
          in
          let first = page 0 in
          let second = page 2 in
          let third = page 4 in
          assert (first.Tool.truncated);
          assert
            (contains first.Tool.stdout
               "... truncated after 2 results; use offset 2 to continue.");
          assert (second.Tool.truncated);
          assert
            (contains second.Tool.stdout
               "... truncated after 2 results; use offset 4 to continue.");
          assert (not third.Tool.truncated);
          assert (not (contains third.Tool.stdout "... truncated after"));
          assert (contains third.Tool.stdout "needle 5");
          assert
            (not (contains (read (Filename.concat directory "argv.log")) "-m\n")))))

let test_search_no_match_exit_status () =
  with_temp_dir (fun directory ->
      let id = "search-no-match" in
      let workspace = make_workspace directory id in
      write (Filename.concat workspace "a.txt") "present\n";
      with_fake_sandbox directory (fun () ->
        with_env "BOILERPLATE_PROJECT_DIR" None (fun () ->
          let output =
            ok
              (search ~session_dir:directory ~id
                 (`Assoc ["pattern", `String "absent"; "path", `String "."]))
          in
          assert (output.Tool.exit_code = 1);
          assert (output.Tool.stdout = "");
          assert (output.Tool.stderr = "");
          assert (not output.Tool.truncated))))

let test_search_invalid_arguments () =
  with_temp_dir (fun directory ->
      let id = "search-invalid" in
      ignore (make_workspace directory id);
      let arguments fields =
        `Assoc (["pattern", `String "needle"; "path", `String "."] @ fields)
      in
      let check expected fields =
        expect_error_exact expected (search ~session_dir:directory ~id (arguments fields))
      in
      List.iter
        (fun value -> check "regex must be a boolean" ["regex", value])
        [`String "yes"; `Int 1; `Null];
      check "mode must be one of content, files_with_matches, count"
        ["mode", `String "invalid-mode"];
      List.iter
        (fun value ->
          check "contextLines must be an integer between 0 and 5"
            ["contextLines", value])
        [`Int (-1); `Int 6; `String "1"];
      check "contextLines is only valid in content mode"
        ["mode", `String "count"; "contextLines", `Int 1];
      List.iter
        (fun value ->
          check "glob must be a non-empty string without NUL" ["glob", value])
        [`String ""; `String "bad\000glob"];
      check "glob must be a string" ["glob", `Int 1];
      List.iter
        (fun value -> check "limit must be an integer between 1 and 200" ["limit", value])
        [`Int 0; `Int 201; `String "1"];
      List.iter
        (fun value ->
          check "offset must be a non-negative integer" ["offset", value])
        [`Int (-1); `String "0"];
      List.iter
        (fun value ->
          check "maxColumns must be an integer between 1 and 500"
            ["maxColumns", value])
        [`Int 0; `Int 501; `String "5"];
      check "offset is too large for limit"
        ["offset", `Int max_int; "limit", `Int 200];
      expect_error_exact "path must be a string"
        (search ~session_dir:directory ~id
           (`Assoc ["pattern", `String "needle"; "path", `Int 1])))

let test_large_output_offload () =
  with_temp_dir (fun directory ->
      let id = "large-output" in
      let workspace = make_workspace directory id in
      let large =
        String.make 2000 'h' ^ String.make 13000 'm' ^ String.make 2000 't'
      in
      write (Filename.concat workspace "large.txt") large;
      with_fake_sandbox directory (fun () ->
        with_env "BOILERPLATE_PROJECT_DIR" None (fun () ->
          let output =
            ok
              (Tools.execute ~session_dir:directory ~id
                 ~call:
                   (call "shell"
                      (`Assoc ["command", `String "cat large.txt"])))
          in
          assert output.Tool.truncated;
          assert (output.Tool.exit_code = 0);
          assert (output.Tool.stderr = "");
          assert (contains output.Tool.stdout ".boilerplate-results/");
          assert (contains output.Tool.stdout "original size: 17000 characters");
          let newline = String.index output.Tool.stdout '\n' in
          let excerpt =
            String.sub output.Tool.stdout (newline + 1)
              (String.length output.Tool.stdout - newline - 1)
          in
          assert
            (excerpt
            = String.make 2000 'h'
              ^ "\n[... omitted middle: 13000 characters ...]\n"
              ^ String.make 2000 't');
          assert (not (contains output.Tool.stdout directory));
          let results = Filename.concat directory (id ^ ".results") in
          assert ((Unix.lstat results).Unix.st_kind = Unix.S_DIR);
          assert ((Unix.lstat results).Unix.st_perm = 0o700);
          let names = Array.to_list (Sys.readdir results) in
          assert (List.length names = 1);
          let filename = List.hd names in
          assert (Filename.basename filename = filename);
          let saved = Filename.concat results filename in
          assert ((Unix.lstat saved).Unix.st_perm = 0o600);
          assert (read saved = large))))

let test_large_output_offload_detailed () =
  with_temp_dir (fun directory ->
      let id = "detailed-large-output" in
      ignore (make_workspace directory id);
      with_fake_sandbox directory (fun () ->
        with_env "BOILERPLATE_PROJECT_DIR" None (fun () ->
          let output, _ =
            ok
              (Tools.execute_with_models_detailed ~provider_model:"" ~models_path:""
                 ~session_dir:directory ~id
                 ~call:
                   (call "shell"
                      (`Assoc
                         ["command",
                          `String
                            "printf '%17000s' '' | tr ' ' x"])))
          in
          assert output.Tool.truncated;
          assert (contains output.Tool.stdout ".boilerplate-results/");
          assert (output.Tool.stderr = ""))))

let test_large_output_save_failure () =
  with_temp_dir (fun directory ->
      let id = "save-failure" in
      ignore (make_workspace directory id);
      with_fake_sandbox directory (fun () ->
        let sandbox = Filename.concat directory "fake-sandbox" in
        write sandbox
          "#!/bin/sh\nsession_dir=$1\nworkspace=$2\nshift 2\nprintf '%17000s' '' | tr ' ' x\nprintf 'not a directory' > \"$session_dir/save-failure.results\"\n";
        Unix.chmod sandbox 0o755;
        with_env "BOILERPLATE_PROJECT_DIR" None (fun () ->
          let output =
            ok
              (Tools.execute ~session_dir:directory ~id
                 ~call:(call "shell" (`Assoc ["command", `String "ignored"])))
          in
          assert (output.Tool.stdout = String.make 17000 'x');
          assert (output.Tool.stderr = "");
          assert (output.Tool.exit_code = 0);
          assert (not output.Tool.truncated);
          assert
            ((Unix.lstat (Filename.concat directory (id ^ ".results")))
               .Unix.st_kind = Unix.S_REG))))

let test_shell_uses_bash () =
  with_temp_dir (fun directory ->
      let id = "bash-shell" in
      ignore (make_workspace directory id);
      with_fake_sandbox directory (fun () ->
        with_env "BOILERPLATE_PROJECT_DIR" None (fun () ->
          with_env "BASH_ENV" (Some "/nonexistent/bash-env") (fun () ->
            let output =
              ok
                (Tools.execute ~session_dir:directory ~id
                   ~call:
                     (call "shell"
                        (`Assoc
                           [ "command",
                             `String
                               "printf '%s;' \"${BASH_ENV-unset}\"; set -o pipefail; [[ a == a ]] && printf bash-ok" ])))
            in
            assert (output.Tool.stdout = "unset;bash-ok");
            assert (output.Tool.stderr = "");
            assert (output.Tool.exit_code = 0)))))

let test_small_output_unchanged () =
  with_temp_dir (fun directory ->
      let id = "small-output" in
      ignore (make_workspace directory id);
      with_fake_sandbox directory (fun () ->
        with_env "BOILERPLATE_PROJECT_DIR" None (fun () ->
          let output =
            ok
              (Tools.execute ~session_dir:directory ~id
                 ~call:(call "shell" (`Assoc ["command", `String "printf small"])))
          in
          assert (output.Tool.stdout = "small");
          assert (output.Tool.stderr = "");
          assert (not output.Tool.truncated);
          assert (not (Sys.file_exists (Filename.concat directory (id ^ ".results")))))))

let test_output_threshold_boundary () =
  with_temp_dir (fun directory ->
      let exact_id = "threshold-exact" in
      let over_id = "threshold-over" in
      ignore (make_workspace directory exact_id);
      ignore (make_workspace directory over_id);
      with_fake_sandbox directory (fun () ->
        with_env "BOILERPLATE_PROJECT_DIR" None (fun () ->
          let run id width =
            let command = Printf.sprintf "printf '%%%ds' '' | tr ' ' x" width in
            ok
              (Tools.execute ~session_dir:directory ~id
                 ~call:(call "shell" (`Assoc ["command", `String command])))
          in
          let exact = run exact_id 16000 in
          assert (exact.Tool.stdout = String.make 16000 'x');
          assert (not exact.Tool.truncated);
          assert
            (not
               (Sys.file_exists
                  (Filename.concat directory (exact_id ^ ".results"))));
          let over = run over_id 16001 in
          assert over.Tool.truncated;
          assert (contains over.Tool.stdout "original size: 16001 characters");
          assert (contains over.Tool.stdout "omitted middle: 12001 characters");
          assert (contains over.Tool.stdout (String.make 2000 'x'));
          assert (not (contains over.Tool.stdout (String.make 2001 'x'))))))

let test_output_threshold_utf8_boundary () =
  with_temp_dir (fun directory ->
      let id = "threshold-utf8" in
      let workspace = make_workspace directory id in
      let accented = String.concat "" (List.init 7500 (fun _ -> "\xC3\xA9")) in
      let large = accented ^ String.make 2000 'm' ^ accented in
      write (Filename.concat workspace "utf8.txt") large;
      with_fake_sandbox directory (fun () ->
        with_env "BOILERPLATE_PROJECT_DIR" None (fun () ->
          let output =
            ok
              (Tools.execute ~session_dir:directory ~id
                 ~call:(call "shell" (`Assoc ["command", `String "cat utf8.txt"])))
          in
          assert output.Tool.truncated;
          assert (contains output.Tool.stdout "original size: 17000 characters");
          let newline = String.index output.Tool.stdout '\n' in
          let excerpt =
            String.sub output.Tool.stdout (newline + 1)
              (String.length output.Tool.stdout - newline - 1)
          in
          let head = String.concat "" (List.init 2000 (fun _ -> "\xC3\xA9")) in
          assert
            (excerpt
            = head ^ "\n[... omitted middle: 13000 characters ...]\n" ^ head))))

let test_project_file_tools () =
  with_temp_dir (fun directory ->
      let id = "project-files" in
      let workspace = make_workspace directory id in
      let project = Filename.concat directory "project" in
      Unix.mkdir project 0o755;
      with_fake_sandbox directory (fun () ->
        with_env "BOILERPLATE_PROJECT_DIR" (Some project) (fun () ->
          with_env "BOILERPLATE_PROJECT_READ_ONLY" (Some "false") (fun () ->
            let write_result =
              ok
                (Tools.execute ~session_dir:directory ~id
                   ~call:
                     (call "write_file"
                        (`Assoc
                           ["path", `String "note.txt";
                            "content", `String "project text"])))
            in
            assert (write_result.Tool.exit_code = 0);
            assert (read (Filename.concat project "note.txt") = "project text");
            assert (not (Sys.file_exists (Filename.concat workspace "note.txt")));
            let read_result =
              ok
                (Tools.execute ~session_dir:directory ~id
                   ~call:(call "read_file" (`Assoc ["path", `String "note.txt"])))
            in
            assert (read_result.Tool.stdout = "project text");
            let shell_result =
              ok
                (Tools.execute ~session_dir:directory ~id
                   ~call:
                     (call "shell"
                        (`Assoc ["command", `String "printf shell > shell.txt"])))
            in
            assert (shell_result.Tool.exit_code = 0);
            assert (read (Filename.concat project "shell.txt") = "shell");
            let search_result =
              ok
                (Tools.execute ~session_dir:directory ~id
                   ~call:(call "search_files" (`Assoc ["pattern", `String "project"])))
            in
            assert (contains search_result.Tool.stdout "note.txt")))))

let test_edit_file_schema () =
  let schema =
    List.find_opt
      (fun schema ->
        match json_field "function" schema with
        | Some function_json -> (
          match json_field "name" function_json with
          | Some (`String "edit_file") -> true
          | _ -> false)
        | None -> false)
      Tools.schemas
  in
  match schema with
  | None -> failwith "edit_file schema is missing"
  | Some schema ->
    let function_json =
      match json_field "function" schema with
      | Some value -> value
      | None -> failwith "edit_file function schema is missing"
    in
    let description = json_string_field "description" function_json in
    assert (contains description "Replace exact text");
    assert (contains description "lint");
    let parameters =
      match json_field "parameters" function_json with
      | Some value -> value
      | None -> failwith "edit_file parameters are missing"
    in
    let properties =
      match json_field "properties" parameters with
      | Some (`Assoc fields) -> fields
      | _ -> failwith "edit_file properties are missing"
    in
    let property_type name =
      match List.assoc_opt name properties with
      | Some (`Assoc fields) -> (
        match List.assoc_opt "type" fields with
        | Some (`String value) -> value
        | _ -> failwith ("edit_file property has no type: " ^ name))
      | _ -> failwith ("edit_file property is missing: " ^ name)
    in
    assert (property_type "path" = "string");
    assert (property_type "oldText" = "string");
    assert (property_type "newText" = "string");
    assert (property_type "replaceAll" = "boolean");
    assert (property_type "lint" = "string");
    assert (property_type "timeout_seconds" = "integer");
    assert (List.length properties = 6);
    assert (List.assoc_opt "old_string" properties = None);
    assert (List.assoc_opt "new_string" properties = None);
    assert (List.assoc_opt "replace_all" properties = None);
    (match List.assoc_opt "replaceAll" properties with
     | Some (`Assoc fields) ->
       assert (List.assoc_opt "default" fields = Some (`Bool false))
     | _ -> failwith "replaceAll property is missing");
    assert
      (json_list_field "required" parameters =
       [`String "path"; `String "oldText"; `String "newText"])

let test_edit_file_unique_replace () =
  with_temp_dir (fun directory ->
      let id = "edit-unique" in
      let workspace = make_workspace directory id in
      let path = Filename.concat workspace "note.txt" in
      write path "first\nold second\nlast\n";
      Unix.putenv "BOILERPLATE_SANDBOX" "";
      let output =
        ok
          (edit ~session_dir:directory ~id
             (`Assoc
                ["path", `String "note.txt";
                 "oldText", `String "old";
                 "newText", `String "new";
                 "lint", `String ""]))
      in
      assert (output.Tool.exit_code = 0);
      assert (output.Tool.stderr = "");
      assert
        (output.Tool.stdout =
         "edited note.txt: replaced 1 occurrence(s); first at line 2\n");
      assert (read path = "first\nnew second\nlast\n"))

let test_edit_file_rejects_ambiguous_replacement () =
  with_temp_dir (fun directory ->
      let id = "edit-ambiguous" in
      let workspace = make_workspace directory id in
      let path = Filename.concat workspace "note.txt" in
      write path "old old";
      expect_error_exact
        "oldText occurs 2 times in note.txt; provide more context or set replaceAll=true"
        (edit ~session_dir:directory ~id
           (`Assoc
              ["path", `String "note.txt";
               "oldText", `String "old"; "newText", `String "new"]));
      assert (read path = "old old"))

let test_edit_file_rejects_missing_old_text () =
  with_temp_dir (fun directory ->
      let id = "edit-missing-old" in
      let workspace = make_workspace directory id in
      let path = Filename.concat workspace "note.txt" in
      write path "content";
      expect_error "oldText was not found in note.txt"
        (edit ~session_dir:directory ~id
           (`Assoc
              ["path", `String "note.txt";
               "oldText", `String "absent"; "newText", `String "new"]));
      expect_error "oldText must be a string"
        (edit ~session_dir:directory ~id
           (`Assoc ["path", `String "note.txt"; "newText", `String "new"]));
      assert (read path = "content"))

let test_edit_file_recovery_near_match () =
  with_temp_dir (fun directory ->
      let id = "edit-recovery-near" in
      let workspace = make_workspace directory id in
      let path = Filename.concat workspace "note.txt" in
      let original = "zero\n  beta gamma  \r\nlast\n" in
      write path original;
      match
        edit ~session_dir:directory ~id
          (`Assoc
             ["path", `String "note.txt"; "oldText", `String "beta gamma\n";
              "newText", `String "new"])
      with
      | Ok _ -> failwith "fuzzy edit was applied"
      | Error error ->
        let payload = recovery_payload error in
        assert (json_string_field "status" payload = "candidate_found");
        let candidates = json_list_field "candidates" payload in
        assert (List.length candidates = 1);
        let candidate = List.hd candidates in
        assert (json_int_field "startLine" candidate = 2);
        assert (json_int_field "endLine" candidate = 2);
        assert (json_string_field "actualText" candidate = "  beta gamma  \r\n");
        assert (read path = original))

let test_edit_file_recovery_ambiguous () =
  with_temp_dir (fun directory ->
      let id = "edit-recovery-ambiguous" in
      let workspace = make_workspace directory id in
      let path = Filename.concat workspace "note.txt" in
      let original = "  alpha\n  beta\n\n  alpha\n  beta\n" in
      write path original;
      match
        edit ~session_dir:directory ~id
          (`Assoc
             ["path", `String "note.txt"; "oldText", `String "alpha\nbeta";
              "newText", `String "new"])
      with
      | Ok _ -> failwith "ambiguous fuzzy edit was applied"
      | Error error ->
        let payload = recovery_payload error in
        assert (json_string_field "status" payload = "ambiguous");
        let candidates = json_list_field "candidates" payload in
        assert (List.length candidates = 2);
        assert (read path = original))

let test_edit_file_recovery_mixed_ambiguous () =
  with_temp_dir (fun directory ->
      let id = "edit-recovery-mixed" in
      let workspace = make_workspace directory id in
      let path = Filename.concat workspace "note.txt" in
      let original = "  alpha\n  beta\n\n  alpha\n  gamma\n" in
      write path original;
      match
        edit ~session_dir:directory ~id
          (`Assoc
             ["path", `String "note.txt"; "oldText", `String "alpha\nbeta";
              "newText", `String "new"])
      with
      | Ok _ -> failwith "mixed ambiguous edit was applied"
      | Error error ->
        let payload = recovery_payload error in
        assert (json_string_field "status" payload = "ambiguous");
        assert (List.length (json_list_field "candidates" payload) = 2);
        assert (read path = original))

let test_edit_file_recovery_preserves_blank_edges () =
  with_temp_dir (fun directory ->
      let id = "edit-recovery-blank-edges" in
      let workspace = make_workspace directory id in
      let path = Filename.concat workspace "note.txt" in
      let original = "\n  alpha\n\n  beta\n\n" in
      write path original;
      match
        edit ~session_dir:directory ~id
          (`Assoc
             ["path", `String "note.txt";
              "oldText", `String "\nalpha\n\nbeta\n\n";
              "newText", `String "new"])
      with
      | Ok _ -> failwith "blank-edge edit was applied"
      | Error error ->
        let payload = recovery_payload error in
        let candidate = List.hd (json_list_field "candidates" payload) in
        assert (json_string_field "actualText" candidate = original);
        assert (read path = original))

let test_edit_file_recovery_leading_blank_edges_respect_window () =
  with_temp_dir (fun directory ->
      let id = "edit-recovery-leading-blank-window" in
      let workspace = make_workspace directory id in
      let path = Filename.concat workspace "note.txt" in
      let blanks count = String.concat "" (List.init count (fun _ -> "\n")) in
      let original =
        blanks 38 ^ "alpha beta gamma\n\ndelta epsilon zeta\n"
      in
      let old_text =
        blanks 38 ^ "alpha beta gamma\ndelta epsilon zeta"
      in
      write path original;
      match
        edit ~session_dir:directory ~id
          (`Assoc
             ["path", `String "note.txt"; "oldText", `String old_text;
              "newText", `String "new"])
      with
      | Ok _ -> failwith "over-window blank-edge edit was applied"
      | Error error ->
        let payload = recovery_payload error in
        let candidates = json_list_field "candidates" payload in
        assert (List.length candidates = 1);
        let candidate = List.hd candidates in
        assert (json_int_field "startLine" candidate = 2);
        assert (json_int_field "endLine" candidate = 41);
        assert (read path = original))

let test_edit_file_recovery_generic_short_search () =
  with_temp_dir (fun directory ->
      let id = "edit-recovery-short" in
      let workspace = make_workspace directory id in
      let path = Filename.concat workspace "note.txt" in
      write path "content";
      match
        edit ~session_dir:directory ~id
          (`Assoc
             ["path", `String "note.txt"; "oldText", `String "absent";
              "newText", `String "new"])
      with
      | Ok _ -> failwith "short search edit was applied"
      | Error error ->
        let payload = recovery_payload error in
        assert (json_string_field "status" payload = "no_candidate");
        assert (json_list_field "candidates" payload = []);
        assert (read path = "content"))

let test_edit_file_recovery_budget () =
  with_temp_dir (fun directory ->
      let id = "edit-recovery-budget" in
      let workspace = make_workspace directory id in
      let path = Filename.concat workspace "note.txt" in
      write path "content";
      let old_text =
        String.concat "\n"
          (List.init 41 (fun index -> Printf.sprintf "line_%d_value" index))
      in
      match
        edit ~session_dir:directory ~id
          (`Assoc
             ["path", `String "note.txt"; "oldText", `String old_text;
              "newText", `String "new"])
      with
      | Ok _ -> failwith "over-budget edit was applied"
      | Error error ->
        let payload = recovery_payload error in
        assert (json_string_field "status" payload = "budget_exceeded");
        assert (read path = "content"))

let test_edit_file_recovery_payload_cap () =
  with_temp_dir (fun directory ->
      let id = "edit-recovery-cap" in
      let workspace = make_workspace directory id in
      let path = Filename.concat workspace "note.txt" in
      let long = String.make 5000 'x' in
      write path (long ^ "\n");
      match
        edit ~session_dir:directory ~id
          (`Assoc
             ["path", `String "note.txt"; "oldText", `String (long ^ "\n\n");
              "newText", `String "new"])
      with
      | Ok _ -> failwith "over-budget recovery edit was applied"
      | Error error ->
        let payload = recovery_payload error in
        assert (json_string_field "status" payload = "budget_exceeded");
        assert (Boilerplate.Util.utf8_length (Yojson.Basic.to_string payload) <= 3600);
        assert (read path = long ^ "\n"))

let test_edit_file_rejects_empty_old_text () =
  with_temp_dir (fun directory ->
      let id = "edit-empty-old" in
      let workspace = make_workspace directory id in
      let path = Filename.concat workspace "note.txt" in
      write path "content";
      expect_error_exact "oldText must be a non-empty string"
        (edit ~session_dir:directory ~id
           (`Assoc
              ["path", `String "note.txt";
               "oldText", `String ""; "newText", `String "new"]));
      assert (read path = "content"))

let test_edit_file_replace_all () =
  with_temp_dir (fun directory ->
      let id = "edit-replace-all" in
      let workspace = make_workspace directory id in
      let path = Filename.concat workspace "note.txt" in
      write path "old\nold old\n";
      let output =
        ok
          (edit ~session_dir:directory ~id
             (`Assoc
                ["path", `String "note.txt";
                 "oldText", `String "old"; "newText", `String "new";
                 "replaceAll", `Bool true]))
      in
      assert (output.Tool.exit_code = 0);
      assert (contains output.Tool.stdout "replaced 3 occurrence(s)");
      assert (contains output.Tool.stdout "first at line 1");
      assert (read path = "new\nnew new\n"))

let test_edit_file_deletes_text () =
  with_temp_dir (fun directory ->
      let id = "edit-delete" in
      let workspace = make_workspace directory id in
      let path = Filename.concat workspace "note.txt" in
      write path "before old after";
      let output =
        ok
          (edit ~session_dir:directory ~id
             (`Assoc
                ["path", `String "note.txt";
                 "oldText", `String "old"; "newText", `String ""]))
      in
      assert (output.Tool.exit_code = 0);
      assert (read path = "before  after"))

let test_edit_file_rejects_unsafe_paths () =
  with_temp_dir (fun directory ->
      let id = "edit-unsafe" in
      let workspace = make_workspace directory id in
      let outside = Filename.concat directory "outside" in
      Unix.mkdir outside 0o755;
      let outside_file = Filename.concat outside "secret.txt" in
      write outside_file "old";
      let target = Filename.concat workspace "target.txt" in
      write target "old";
      Unix.symlink "target.txt" (Filename.concat workspace "link.txt");
      Unix.symlink outside (Filename.concat workspace "escape");
      let run path =
        edit ~session_dir:directory ~id
          (`Assoc
             ["path", `String path;
              "oldText", `String "old"; "newText", `String "new"])
      in
      expect_error "tool path contains traversal" (run "../outside/secret.txt");
      expect_error "configured mounts" (run outside_file);
      expect_error "tool path must be a non-empty relative path" (run "");
      expect_error "is not a regular file" (run "link.txt");
      expect_error "tool path escapes the workspace" (run "escape/secret.txt");
      assert (read outside_file = "old");
      assert (read target = "old"))

let test_edit_file_rejects_non_regular_and_missing_files () =
  with_temp_dir (fun directory ->
      let id = "edit-file-types" in
      let workspace = make_workspace directory id in
      Unix.mkdir (Filename.concat workspace "folder") 0o755;
      let run path =
        edit ~session_dir:directory ~id
          (`Assoc
             ["path", `String path;
              "oldText", `String "old"; "newText", `String "new"])
      in
      expect_error "folder is not a regular file" (run "folder");
      expect_error "missing.txt" (run "missing.txt");
      assert (not (Sys.file_exists (Filename.concat workspace "missing.txt"))))

let test_edit_file_preserves_permissions () =
  with_temp_dir (fun directory ->
      let id = "edit-permissions" in
      let workspace = make_workspace directory id in
      let path = Filename.concat workspace "note.txt" in
      write path "old";
      Unix.chmod path 0o640;
      ignore
        (ok
           (edit ~session_dir:directory ~id
              (`Assoc
                 ["path", `String "note.txt";
                  "oldText", `String "old"; "newText", `String "new"])));
      assert ((Unix.lstat path).Unix.st_perm = 0o640);
      assert (read path = "new"))

let test_edit_file_accepts_aliases () =
  with_temp_dir (fun directory ->
      let id = "edit-aliases" in
      let workspace = make_workspace directory id in
      let path = Filename.concat workspace "note.txt" in
      write path "old old";
      let output =
        ok
          (edit ~session_dir:directory ~id
             (`Assoc
                ["path", `String "note.txt";
                 "old_string", `String "old"; "new_string", `String "new";
                 "replace_all", `Bool true]))
      in
      assert (output.Tool.exit_code = 0);
      assert (contains output.Tool.stdout "replaced 2 occurrence(s)");
      assert (read path = "new new"))

let test_edit_file_rejects_wrong_optional_types () =
  with_temp_dir (fun directory ->
      let id = "edit-optional-types" in
      let workspace = make_workspace directory id in
      let path = Filename.concat workspace "note.txt" in
      write path "old";
      let run extra =
        edit ~session_dir:directory ~id
          (`Assoc
             (["path", `String "note.txt"; "oldText", `String "old";
               "newText", `String "new"] @ extra))
      in
      expect_error_exact "replaceAll must be a boolean" (run ["replaceAll", `Int 1]);
      expect_error_exact "replaceAll must be a boolean"
        (run ["replace_all", `String "yes"]);
      expect_error_exact "lint must be a string" (run ["lint", `Bool true]);
      assert (read path = "old"))

let test_edit_file_rejects_oversized_files () =
  with_temp_dir (fun directory ->
      let id = "edit-oversized" in
      let workspace = make_workspace directory id in
      let path = Filename.concat workspace "large.txt" in
      let fd = Unix.openfile path [Unix.O_WRONLY; Unix.O_CREAT; Unix.O_TRUNC] 0o600 in
      Fun.protect
        ~finally:(fun () -> Unix.close fd)
        (fun () ->
          ignore (Unix.lseek fd (16 * 1024 * 1024) Unix.SEEK_SET);
          assert (Unix.write fd (Bytes.of_string "x") 0 1 = 1));
      let size = (Unix.lstat path).Unix.st_size in
      assert (size > 16 * 1024 * 1024);
      expect_error "large.txt exceeds 16777216 bytes"
        (edit ~session_dir:directory ~id
           (`Assoc
              ["path", `String "large.txt";
               "oldText", `String "x"; "newText", `String "y"]));
      assert ((Unix.lstat path).Unix.st_size = size))

let test_edit_file_project_read_write () =
  with_temp_dir (fun directory ->
      let id = "project-edit" in
      let workspace = make_workspace directory id in
      let project = Filename.concat directory "project" in
      Unix.mkdir project 0o755;
      let project_path = Filename.concat project "note.txt" in
      let workspace_path = Filename.concat workspace "note.txt" in
      write project_path "old";
      write workspace_path "workspace old";
      with_fake_sandbox directory (fun () ->
        with_env "BOILERPLATE_PROJECT_DIR" (Some project) (fun () ->
          with_env "BOILERPLATE_PROJECT_READ_ONLY" (Some "0") (fun () ->
            let output =
              ok
                (edit ~session_dir:directory ~id
                   (`Assoc
                      ["path", `String "note.txt";
                       "oldText", `String "old"; "newText", `String "new";
                       "lint", `String "printf '%s' \"$PWD\""]))
            in
            assert (output.Tool.exit_code = 0);
            assert (contains output.Tool.stdout project);
            assert (read project_path = "new");
            assert (read workspace_path = "workspace old")))))

let test_edit_file_project_root_allows_nested_paths () =
  with_temp_dir (fun directory ->
      let path = Filename.concat directory "note.txt" in
      write path "old";
      let relative = String.sub path 1 (String.length path - 1) in
      with_env "BOILERPLATE_PROJECT_DIR" (Some "/") (fun () ->
        with_env "BOILERPLATE_PROJECT_READ_ONLY" (Some "false") (fun () ->
          let output =
            ok
              (edit ~session_dir:directory ~id:"root-project"
                 (`Assoc
                    ["path", `String relative; "oldText", `String "old";
                     "newText", `String "new"]))
          in
          assert (output.Tool.exit_code = 0);
          assert (read path = "new"))))

let test_edit_file_project_without_workspace () =
  with_temp_dir (fun directory ->
      let id = "project-no-workspace" in
      let workspace = make_workspace directory id in
      Unix.rmdir workspace;
      let project = Filename.concat directory "project" in
      Unix.mkdir project 0o755;
      let path = Filename.concat project "note.txt" in
      write path "old";
      with_fake_sandbox directory (fun () ->
        with_env "BOILERPLATE_PROJECT_DIR" (Some project) (fun () ->
          with_env "BOILERPLATE_PROJECT_READ_ONLY" (Some "false") (fun () ->
            let output =
              ok
                (edit ~session_dir:directory ~id
                   (`Assoc
                      ["path", `String "note.txt";
                       "oldText", `String "old"; "newText", `String "new";
                       "lint", `String "printf '%s' \"$PWD\""]))
            in
            assert (output.Tool.exit_code = 0);
            assert (contains output.Tool.stdout project);
            assert (read path = "new")))))

let test_edit_file_allows_nested_session_paths () =
  with_temp_dir (fun directory ->
      let project = directory in
      let sessions = Filename.concat project "sessions" in
      Unix.mkdir sessions 0o755;
      let secret = Filename.concat sessions "secret.txt" in
      write secret "old";
      let link = Filename.concat project "sessions-link" in
      Unix.symlink sessions link;
      with_env "BOILERPLATE_PROJECT_DIR" (Some project) (fun () ->
        with_env "BOILERPLATE_PROJECT_READ_ONLY" (Some "false") (fun () ->
          let run path =
            edit ~session_dir:sessions ~id:"nested"
              (`Assoc
                 ["path", `String path; "oldText", `String "old";
                  "newText", `String "new"])
          in
          let output = ok (run "sessions/secret.txt") in
          assert (output.Tool.exit_code = 0);
          assert (read secret = "new");
          write secret "old";
          let output = ok (run "sessions-link/secret.txt") in
          assert (output.Tool.exit_code = 0);
          assert (read secret = "new"))))

let test_edit_file_project_read_only () =
  with_temp_dir (fun directory ->
      let id = "project-read-only" in
      let _workspace = make_workspace directory id in
      let project = Filename.concat directory "project" in
      Unix.mkdir project 0o755;
      let path = Filename.concat project "note.txt" in
      write path "old";
      with_env "BOILERPLATE_PROJECT_DIR" (Some project) (fun () ->
        with_env "BOILERPLATE_PROJECT_READ_ONLY" (Some "true") (fun () ->
          expect_error_exact "project is read-only"
            (edit ~session_dir:directory ~id
               (`Assoc
                  ["path", `String "note.txt";
                   "oldText", `String "old"; "newText", `String "new"]));
          assert (read path = "old"))))

let test_edit_file_project_rejects_unsafe_paths () =
  with_temp_dir (fun directory ->
      let id = "project-unsafe" in
      let _workspace = make_workspace directory id in
      let project = Filename.concat directory "project" in
      let outside = Filename.concat directory "outside" in
      Unix.mkdir project 0o755;
      Unix.mkdir outside 0o755;
      let outside_file = Filename.concat outside "secret.txt" in
      write outside_file "old";
      Unix.symlink outside (Filename.concat project "escape");
      Unix.symlink outside_file (Filename.concat project "link.txt");
      with_env "BOILERPLATE_PROJECT_DIR" (Some project) (fun () ->
        with_env "BOILERPLATE_PROJECT_READ_ONLY" (Some "false") (fun () ->
          let run path =
            edit ~session_dir:directory ~id
              (`Assoc
                 ["path", `String path;
                  "oldText", `String "old"; "newText", `String "new"])
          in
          expect_error "tool path contains traversal" (run "../outside/secret.txt");
          expect_error "tool path escapes the project" (run "escape/secret.txt");
          expect_error "is not a regular file" (run "link.txt");
          assert (read outside_file = "old"))))

let test_edit_file_lint_success () =
  with_temp_dir (fun directory ->
      let id = "edit-lint-success" in
      let workspace = make_workspace directory id in
      let path = Filename.concat workspace "note.txt" in
      write path "old";
      use_fake_sandbox directory;
      let output =
        ok
          (edit ~session_dir:directory ~id
             (`Assoc
                ["path", `String "note.txt";
                 "oldText", `String "old"; "newText", `String "new";
                 "lint", `String "printf 'lint-ok:%s' \"$PWD\""]))
      in
      assert (output.Tool.exit_code = 0);
      assert (output.Tool.stderr = "");
      assert (contains output.Tool.stdout "edited note.txt");
      assert (contains output.Tool.stdout "lint: lint-ok:");
      assert (contains output.Tool.stdout workspace);
      assert (read path = "new"))

let test_edit_file_lint_uses_bash () =
  with_temp_dir (fun directory ->
      let id = "edit-lint-bash" in
      let workspace = make_workspace directory id in
      let path = Filename.concat workspace "note.txt" in
      write path "old";
      use_fake_sandbox directory;
      with_env "BASH_ENV" (Some "/nonexistent/bash-env") (fun () ->
          let output =
            ok
              (edit ~session_dir:directory ~id
                 (`Assoc
                    ["path", `String "note.txt";
                     "oldText", `String "old"; "newText", `String "new";
                     "lint",
                     `String
                       "printf '%s;' \"${BASH_ENV-unset}\"; [[ ok == ok ]] && printf 'lint-bash'"]))
          in
          assert (output.Tool.exit_code = 0);
          assert (contains output.Tool.stdout "lint: unset;lint-bash")))

let test_edit_file_lint_failure_keeps_edit () =
  with_temp_dir (fun directory ->
      let id = "edit-lint-failure" in
      let workspace = make_workspace directory id in
      let path = Filename.concat workspace "note.txt" in
      write path "old";
      use_fake_sandbox directory;
      let output =
        ok
          (edit ~session_dir:directory ~id
             (`Assoc
                ["path", `String "note.txt";
                 "oldText", `String "old"; "newText", `String "new";
                 "lint",
                 `String "printf 'lint-out'; printf 'lint-err' >&2; exit 7"]))
      in
      assert (output.Tool.exit_code = 7);
      assert (contains output.Tool.stdout "edited note.txt");
      assert (contains output.Tool.stdout "lint: lint-out");
      assert (contains output.Tool.stderr "lint: lint-err");
      assert (read path = "new"))

let test_edit_file_lint_execution_error_keeps_edit () =
  with_temp_dir (fun directory ->
      let id = "edit-lint-error" in
      let workspace = make_workspace directory id in
      let path = Filename.concat workspace "note.txt" in
      write path "old";
      let missing_sandbox = Filename.concat directory "missing-sandbox" in
      Unix.putenv "BOILERPLATE_SANDBOX" missing_sandbox;
      let output =
        ok
          (edit ~session_dir:directory ~id
             (`Assoc
                ["path", `String "note.txt";
                 "oldText", `String "old"; "newText", `String "new";
                 "lint", `String "printf should-not-run"]))
      in
      assert (output.Tool.exit_code = 125);
      assert
        (output.Tool.stderr =
         Printf.sprintf "lint: %s must be an absolute existing executable"
           missing_sandbox);
      assert (not (contains output.Tool.stdout "should-not-run"));
      assert (read path = "new"))

let test_output_text () =
  let output ~truncated ~stdout ~stderr ~exit_code =
    { Tool.stdout; stderr; exit_code; truncated }
  in
  assert
    (Tools.output_text
       (output ~truncated:false ~stdout:"out" ~stderr:"" ~exit_code:0)
     = "out");
  assert
    (Tools.output_text
       (output ~truncated:false ~stdout:"" ~stderr:"err" ~exit_code:0)
     = "err");
  assert
    (Tools.output_text
       (output ~truncated:false ~stdout:"out" ~stderr:"err" ~exit_code:0)
     = "out\nerr");
  assert
    (Tools.output_text
       (output ~truncated:false ~stdout:"" ~stderr:"" ~exit_code:7)
     = "[exit 7]");
  assert
    (Tools.output_text
       (output ~truncated:false ~stdout:"out" ~stderr:"" ~exit_code:3)
     = "out\n[exit 3]");
  assert
    (Tools.output_text
       (output ~truncated:true ~stdout:"out" ~stderr:"" ~exit_code:3)
     = "out\n[exit 3]")

let test_path_and_array_validation () =
  with_temp_dir (fun directory ->
      let workspace = Filename.concat directory "demo.workspace" in
      Unix.mkdir workspace 0o755;
      let sandbox = Filename.concat directory "fake-sandbox" in
      write sandbox "#!/bin/sh\nshift 2\nexec \"$@\"\n";
      Unix.chmod sandbox 0o755;
      Unix.putenv "BOILERPLATE_SANDBOX" sandbox;
      let expect_error fragment result =
        match result with
        | Error error -> assert (contains error fragment)
        | Ok _ -> failwith ("expected Error containing: " ^ fragment)
      in
      let read_file path =
        Tools.execute ~session_dir:directory ~id:"demo"
          ~call:(call "read_file" (`Assoc ["path", `String path]))
      in
      expect_error "tool path must be a non-empty relative path" (read_file "");
      expect_error "configured mounts" (read_file "/abs");
      expect_error "tool path contains traversal" (read_file "a/../b");
      expect_error "empty" (read_file "a//b");
      expect_error "backslashes" (read_file "a\\b");
      expect_error "path must be a string"
        (Tools.execute ~session_dir:directory ~id:"demo"
           ~call:(call "read_file" (`Assoc ["path", `Int 1])));
      (* Non-string elements and non-array JSON are rejected for urls. *)
      expect_error "expected an array of strings"
        (Tools.execute ~session_dir:directory ~id:"demo"
           ~call:(call "fetch_content" (`Assoc ["urls", `String "[1,2]"])));
      expect_error "expected an array of strings"
        (Tools.execute ~session_dir:directory ~id:"demo"
           ~call:(call "fetch_content" (`Assoc ["urls", `String "{}"])));
      expect_error "Invalid token"
        (Tools.execute ~session_dir:directory ~id:"demo"
           ~call:(call "fetch_content" (`Assoc ["urls", `String "not json"]))))

let test_docs_path_alias () =
  with_temp_dir (fun directory ->
      let workspace = Filename.concat directory "demo.workspace" in
      Unix.mkdir workspace 0o755;
      let sandbox = Filename.concat directory "fake-sandbox" in
      write sandbox "#!/bin/sh\nshift 2\nprintf '%s\\n' \"$@\"\n";
      Unix.chmod sandbox 0o755;
      Unix.putenv "BOILERPLATE_SANDBOX" sandbox;
      with_temp_dir (fun docs_parent ->
          let docs = Filename.concat docs_parent "docs" in
          Unix.mkdir docs 0o755;
          write (Filename.concat docs "index.md") "# Docs\n";
          with_env "BOILERPLATE_DOCS_DIR" (Some docs) (fun () ->
              let read =
                ok
                  (Tools.execute ~session_dir:directory ~id:"demo"
                     ~call:
                       (call "read_file"
                          (`Assoc
                             ["path", `String ".boilerplate-docs/index.md"])))
              in
              assert
                (contains read.Tool.stdout "/opt/boilerplate-docs/index.md");
              let search =
                ok
                  (Tools.execute ~session_dir:directory ~id:"demo"
                     ~call:
                       (call "search_files"
                          (`Assoc
                             ["pattern", `String "docs";
                              "path", `String ".boilerplate-docs"])))
              in
              assert (contains search.Tool.stdout "/opt/boilerplate-docs"));
          with_env "BOILERPLATE_DOCS_DIR" None (fun () ->
              let read =
                ok
                  (Tools.execute ~session_dir:directory ~id:"demo"
                     ~call:
                       (call "read_file"
                          (`Assoc
                             ["path", `String ".boilerplate-docs/index.md"])))
              in
              assert (contains read.Tool.stdout ".boilerplate-docs/index.md");
              assert (not (contains read.Tool.stdout "/opt/boilerplate-docs")))))

let test_dot_path_components () =
  with_temp_dir (fun directory ->
      let id = "dot-paths" in
      let workspace = make_workspace directory id in
      Unix.mkdir (Filename.concat workspace "a") 0o755;
      Unix.mkdir (Filename.concat workspace "sub") 0o755;
      write (Filename.concat workspace "sub/note.txt") "nested hello";
      with_fake_sandbox directory (fun () ->
        with_env "BOILERPLATE_PROJECT_DIR" None (fun () ->
          let read_file path =
            Tools.execute ~session_dir:directory ~id
              ~call:(call "read_file" (`Assoc ["path", `String path]))
          in
          let write_file path content =
            Tools.execute ~session_dir:directory ~id
              ~call:
                (call "write_file"
                   (`Assoc ["path", `String path; "content", `String content]))
          in
          let written = ok (write_file "./note.txt" "dot write") in
          assert (written.Tool.exit_code = 0);
          assert (read (Filename.concat workspace "note.txt") = "dot write");
          let read_result = ok (read_file "./note.txt") in
          assert (read_result.Tool.stdout = "dot write");
          let _ = ok (write_file "a/./b" "old") in
          let edited =
            ok
              (edit ~session_dir:directory ~id
                 (`Assoc
                    ["path", `String "a/./b"; "oldText", `String "old";
                     "newText", `String "new"]))
          in
          assert (edited.Tool.exit_code = 0);
          assert (read (Filename.concat workspace "a/b") = "new");
          let nested_read = ok (read_file "a/./b") in
          assert (nested_read.Tool.stdout = "new");
          let found =
            ok
              (Tools.execute ~session_dir:directory ~id
                 ~call:
                   (call "search_files"
                      (`Assoc ["pattern", `String "nested"; "path", `String "./sub"])))
          in
          assert (contains found.Tool.stdout "nested"))))

let test_web_search_schema () =
  let schema = Yojson.Basic.to_string Tools.web_search_schema in
  assert (contains schema "queries");
  assert (contains schema "array");
  assert (contains schema "numResults");
  assert (contains schema "minimum");
  assert (contains schema "maximum");
  assert (contains schema "20");
  assert (contains schema "provider");
  assert (contains schema "command");
  assert (not (contains schema "ddg"));
  let fetch_schema = Yojson.Basic.to_string Tools.fetch_content_schema in
  List.iter
    (fun field -> assert (contains fetch_schema field))
    ["urls"; "responseId"; "offset"; "limit"; "findText"; "findMode";
     "With responseId only"; "searches the entire retained text";
     "0-based character position"; "number of matches to skip";
     "0 returns all remaining bytes";
     "Content not found."; "No matches in requested range";
     "Showing matches A-B of T."; "[i] position P: <matched>";
     "context: <context>"; "50 matches and 65,536 bytes";
     "ASCII case-insensitive"; "UTF-8 aligned"];
  assert (contains (Yojson.Basic.to_string Tools.web_search_schema) "includeContent");
  assert (contains (Yojson.Basic.to_string Tools.web_search_schema) "domainFilter");
  assert (contains (Yojson.Basic.to_string Tools.web_search_schema) "recencyFilter");
  assert (contains schema "cannot be combined");
  assert (contains fetch_schema "cannot be combined");
  let schema_for name =
    List.find
      (fun schema ->
        match json_field "function" schema with
        | Some function_json ->
          json_field "name" function_json = Some (`String name)
        | None -> false)
      Tools.schemas
  in
  List.iter
    (fun name ->
      let text = Yojson.Basic.to_string (schema_for name) in
      assert (contains text "timeout_seconds");
      assert (contains text "default 30 seconds"))
    [ "shell"; "read_file"; "write_file"; "edit_file"; "search_files" ]

let test_web_search_provider_validation () =
  with_temp_dir (fun directory ->
      Unix.putenv "BOILERPLATE_SEARCH_COMMAND" "";
      let execute provider =
        Tools.execute ~session_dir:directory ~id:"demo"
          ~call:
            (call "web_search"
               (`Assoc ["query", `String "test"; "provider", provider]))
      in
      expect_error "unknown search provider: ddg" (execute (`String "ddg"));
      expect_error "command: not configured" (execute (`String "command"));
      expect_error "unknown search provider: bogus"
        (execute (`List [`String "command"; `String "bogus"])))
let test_web_search_input_conflicts () =
  with_temp_dir (fun directory ->
      Unix.putenv "BOILERPLATE_SEARCH_COMMAND" "";
      let execute fields =
        Tools.execute ~session_dir:directory ~id:"demo"
          ~call:(call "web_search" (`Assoc fields))
      in
      expect_error_exact "query and queries cannot be combined"
        (execute ["query", `String "one"; "queries", `List [`String "two"]]))

let test_fetch_retained_content () =
  with_temp_dir (fun directory ->
      Unix.putenv "BOILERPLATE_SEARCH_CACHE" (Filename.concat directory "cache");
      let search_text = "Search result\nalpha beta gamma" in
      let fetch_text = "alpha beta gamma" in
      let search_id = ok (Search_store.save_search ~query:"q" ~text:search_text) in
      let fetch_id =
        ok (Search_store.save_fetch ~url:"https://example.com" ~text:fetch_text)
      in
      let execute id fields =
        Tools.execute ~session_dir:directory ~id:"demo"
          ~call:(call "fetch_content"
                   (`Assoc (("responseId", `String id) :: fields)))
      in
      let search_output = ok (execute search_id []) in
      assert (search_output.Tool.stdout = search_text);
      let fetch_output = ok (execute fetch_id []) in
      assert (fetch_output.Tool.stdout = fetch_text);
      let page = ok (execute fetch_id ["offset", `Int 1; "limit", `Int 3]) in
      assert (page.Tool.stdout = "lph");
      let unlimited =
        ok (execute fetch_id ["offset", `Int 6; "limit", `Int 0])
      in
      assert (unlimited.Tool.stdout = "beta gamma");
      let found = ok (execute fetch_id ["findText", `String "BETA"]) in
      assert (contains found.Tool.stdout "Showing matches 1-1 of 1.");
      assert (contains found.Tool.stdout "position 6: beta");
      assert (contains found.Tool.stdout "context: alpha beta gamma");
      let exact =
        ok
          (execute fetch_id
             ["findText", `String "BETA"; "findMode", `String "exact"])
      in
      assert (exact.Tool.stdout = "Content not found.");
      let search_found =
        ok (execute search_id ["findText", `String "ALPHA"])
      in
      assert (contains search_found.Tool.stdout "alpha");
      let repeated_id =
        ok
          (Search_store.save_fetch ~url:"https://example.com/repeat"
             ~text:"alpha beta alpha gamma alpha")
      in
      let page =
        ok
          (execute repeated_id
             ["findText", `String "alpha"; "offset", `Int 1; "limit", `Int 1])
      in
      assert (contains page.Tool.stdout "Showing matches 2-2 of 3.");
      assert (contains page.Tool.stdout "[2] position 11: alpha"))

let test_fetch_retained_content_errors () =
  with_temp_dir (fun directory ->
      Unix.putenv "BOILERPLATE_SEARCH_CACHE" (Filename.concat directory "cache");
      let id = ok (Search_store.save_fetch ~url:"https://example.com" ~text:"body") in
      let execute fields =
        Tools.execute ~session_dir:directory ~id:"demo"
          ~call:(call "fetch_content" (`Assoc fields))
      in
      expect_error_exact "responseId cannot be combined with url or urls"
        (execute ["responseId", `String id; "url", `String "https://example.com"]);
      expect_error_exact "responseId cannot be combined with url or urls"
        (execute ["responseId", `String id; "urls", `List []]);
      expect_error_exact "url and urls cannot be combined"
        (execute ["url", `String "https://example.com"; "urls", `List []]);
      List.iter
        (fun (field, value) ->
          expect_error_exact (field ^ " requires responseId")
            (execute ["url", `String "https://example.com"; field, value]))
        ["offset", `Int 0; "limit", `Int 0; "findText", `String "x";
         "findMode", `String "exact"];
      expect_error_exact "responseId must be a non-empty string"
        (execute ["responseId", `String ""]);
      expect_error_exact "responseId must be a string"
        (execute ["responseId", `Int 1]);
      expect_error "invalid cache ID"
        (execute ["responseId", `String "../secret"]);
      expect_error "cannot resolve responseId"
        (execute ["responseId", `String "../secret"]);
      expect_error "missing.json"
        (execute ["responseId", `String "missing"]);
      expect_error "offset must be a non-negative integer"
        (execute ["responseId", `String id; "offset", `Int (-1)]);
      expect_error "limit must be a non-negative integer"
        (execute ["responseId", `String id; "limit", `Int (-1)]);
      expect_error "findText must be a string"
        (execute ["responseId", `String id; "findText", `Int 1]);
      expect_error_exact "findMode must be exact or case-insensitive"
        (execute ["responseId", `String id; "findMode", `String "invalid"]);
      expect_error_exact "findMode requires findText"
        (execute ["responseId", `String id; "findMode", `String "exact"]))

let test_tool_timeout_override () =
  with_temp_dir (fun directory ->
      let id = "timeout" in
      ignore (make_workspace directory id);
      with_env "BOILERPLATE_PROJECT_DIR" None (fun () ->
        with_env "BOILERPLATE_TOOL_TIMEOUT" (Some "5") (fun () ->
          with_fake_sandbox directory (fun () ->
            let shell extra =
              Tools.execute ~session_dir:directory ~id
                ~call:
                  (call "shell"
                     (`Assoc (("command", `String "sleep 2") :: extra)))
            in
            expect_error_exact "timeout_seconds must be a positive integer"
              (shell [ "timeout_seconds", `Int 0 ]);
            match shell [ "timeout_seconds", `Int 1 ] with
            | Ok output -> assert (output.Tool.exit_code = 124)
            | Error error -> failwith error))))

let test_persistent_process_validation () =
  let find_schema schemas name =
    List.find_opt
      (fun schema ->
        match json_field "function" schema with
        | Some function_json -> json_string_field "name" function_json = name
        | None -> false)
      schemas
  in
  let properties schema =
    let function_json =
      match json_field "function" schema with
      | Some value -> value
      | None -> failwith "function schema is missing"
    in
    let parameters =
      match json_field "parameters" function_json with
      | Some value -> value
      | None -> failwith "parameters schema is missing"
    in
    match json_field "properties" parameters with
    | Some (`Assoc fields) -> fields
    | _ -> failwith "properties schema is missing"
  in
  let shell_properties =
    properties (Option.get (find_schema Tools.schemas "shell"))
  in
  assert (List.assoc_opt "persistent" shell_properties <> None);
  assert (List.assoc_opt "id" shell_properties <> None);
  let process_properties =
    properties (Option.get (find_schema Tools.schemas "process"))
  in
  assert (List.assoc_opt "action" process_properties <> None);
  assert (List.assoc_opt "id" process_properties <> None);
  let subagent = ok (Tools.subagent_capability ~tools:["shell"]) in
  let subagent_shell = Option.get (find_schema subagent.Agent_loop.schemas "shell") in
  let subagent_properties = properties subagent_shell in
  assert (List.assoc_opt "persistent" subagent_properties = None);
  assert (List.assoc_opt "id" subagent_properties = None);
  assert (find_schema subagent.Agent_loop.schemas "process" = None);
  expect_error "unknown subagent tool: process"
    (Tools.subagent_capability ~tools:["process"]);
  with_temp_dir (fun directory ->
      let id = "validation" in
      ignore (make_workspace directory id);
      with_env "BOILERPLATE_PROJECT_DIR" None (fun () ->
        with_env "BOILERPLATE_SANDBOX_NETWORK" (Some "off") (fun () ->
          with_fake_sandbox directory (fun () ->
            let execute name arguments =
              Tools.execute ~session_dir:directory ~id ~call:(call name arguments)
            in
            let shell arguments = execute "shell" (`Assoc arguments) in
            let process arguments = execute "process" (`Assoc arguments) in
            expect_error "persistent shell requires a non-empty id"
              (shell ["command", `String "true"; "persistent", `Bool true]);
            expect_error "persistent shell requires a non-empty id"
              (shell
                 ["command", `String "true"; "persistent", `Bool true;
                  "id", `String ""]);
            expect_error "id is only valid when persistent is true"
              (shell ["command", `String "true"; "id", `String "job"]);
            expect_error "persistent must be a boolean"
              (shell
                 ["command", `String "true"; "persistent", `String "true";
                  "id", `String "job"]);
            expect_error "timeout_seconds must be a positive integer"
              (shell
                 ["command", `String "true"; "persistent", `Bool true;
                  "id", `String "job"; "timeout_seconds", `Int 0]);
            expect_error "shell does not accept pid"
              (shell
                 ["command", `String "true"; "persistent", `Bool true;
                  "id", `String "job"; "pid", `Int 1]);
            expect_error "process action must be status|output|stop"
              (process ["action", `String "invalid"; "id", `String "job"]);
            expect_error "process does not accept pid field"
              (process
                 ["action", `String "status"; "id", `String "job";
                  "pid", `Int 1]);
            expect_error "subagent tool is not allowed: shell"
              (subagent.Agent_loop.execute_detailed ~store:(Boilerplate.Store.jsonl ~session_dir:directory) ~provider_model:""
                 ~models_path:"" ~session_dir:directory ~id
                 ~call:
                   (call "shell"
                      (`Assoc
                         ["command", `String "true"; "persistent", `Bool true;
                          "id", `String "job"])));
            expect_error "subagent tool is not allowed: process"
              (subagent.Agent_loop.execute_detailed ~store:(Boilerplate.Store.jsonl ~session_dir:directory) ~provider_model:""
                 ~models_path:"" ~session_dir:directory ~id
                 ~call:
                   (call "process"
                      (`Assoc ["action", `String "status"; "id", `String "job"])));
            expect_error "unknown persistent process: missing"
              (process ["action", `String "status"; "id", `String "missing"])))))

let test_persistent_process_lifecycle () =
  Test_support.run_isolated (fun () ->
      with_temp_dir (fun directory ->
          let id = "lifecycle" in
          ignore (make_workspace directory id);
          ignore (make_workspace directory "other");
          ignore (make_workspace directory "cap");
          with_env "BOILERPLATE_PROJECT_DIR" None (fun () ->
            with_env "BOILERPLATE_SANDBOX_NETWORK" (Some "off") (fun () ->
              with_fake_sandbox directory (fun () ->
                let execute ~owner name arguments =
                  Tools.execute ~session_dir:directory ~id:owner
                    ~call:(call name arguments)
                in
                let start_for owner process_id command extra =
                  ok
                    (execute ~owner "shell"
                       (`Assoc
                          (["command", `String command;
                            "persistent", `Bool true; "id", `String process_id]
                           @ extra)))
                in
                let control_for owner action process_id =
                  ok
                    (execute ~owner "process"
                       (`Assoc
                          ["action", `String action; "id", `String process_id]))
                in
                let start = start_for id in
                let control = control_for id in
                let wait_for action process_id predicate =
                  let deadline = Unix.gettimeofday () +. 5.0 in
                  let rec loop () =
                    let json = output_json (control action process_id) in
                    if predicate json then json
                    else if Unix.gettimeofday () >= deadline then
                      failwith ("timed out waiting for process " ^ process_id)
                    else (
                      ignore (Unix.select [] [] [] 0.05);
                      loop ())
                  in
                  loop ()
                in
                let wait_status process_id expected =
                  wait_for "status" process_id (fun json ->
                      json_string_field "status" json = expected)
                in
                ignore (start "job" "printf ready; sleep 30" []);
                let output =
                  wait_for "output" "job" (fun json ->
                      contains (json_string_field "stdout" json) "ready")
                in
                assert (json_string_field "id" output = "job");
                assert (json_field "stdout_bytes" output <> None);
                expect_error "duplicate persistent process id"
                  (execute ~owner:id "shell"
                     (`Assoc
                        ["command", `String "true"; "persistent", `Bool true;
                         "id", `String "job"]));
                expect_error "unknown persistent process: job"
                  (Tools.execute ~session_dir:directory ~id:"other"
                     ~call:
                       (call "process"
                          (`Assoc
                             ["action", `String "status"; "id", `String "job"])));
                let stopped = output_json (control "stop" "job") in
                assert (json_string_field "status" stopped = "stopped");
                assert (json_field "alreadyFinished" stopped = Some (`Bool false));
                let stopped_again = output_json (control "stop" "job") in
                assert (json_field "alreadyFinished" stopped_again = Some (`Bool true));
                ignore (start "timeout" "sleep 30" ["timeout_seconds", `Int 1]);
                ignore (wait_status "timeout" "timed_out");
                ignore (start "cancel" "sleep 30" []);
                Fun.protect ~finally:Cancel.reset_cancel (fun () ->
                    Cancel.request_cancel ();
                    let json = output_json (control "status" "cancel") in
                    assert (json_string_field "status" json = "running"));
                ignore (control "stop" "cancel");
                with_env "BOILERPLATE_TOOL_TIMEOUT" (Some "1") (fun () ->
                    ignore (start "no-deadline" "sleep 2" []);
                    ignore (Unix.select [] [] [] 1.2);
                    let json = output_json (control "status" "no-deadline") in
                    assert (json_string_field "status" json = "running");
                    ignore (control "stop" "no-deadline"));
                let cap_ids = List.init 8 (fun index -> Printf.sprintf "cap-%d" index) in
                List.iter
                  (fun process_id -> ignore (start_for "cap" process_id "sleep 30" []))
                  cap_ids;
                expect_error "persistent process registry is full"
                  (execute ~owner:"cap" "shell"
                     (`Assoc
                        ["command", `String "sleep 30"; "persistent", `Bool true;
                         "id", `String "cap-8"]));
                List.iter
                  (fun process_id -> ignore (control_for "cap" "stop" process_id))
                  cap_ids)))))

let test_persistent_process_evicts_terminal_entries () =
  Test_support.run_isolated (fun () ->
      with_temp_dir (fun directory ->
          let id = "eviction" in
          ignore (make_workspace directory id);
          with_env "BOILERPLATE_PROJECT_DIR" None (fun () ->
            with_env "BOILERPLATE_SANDBOX_NETWORK" (Some "off") (fun () ->
              with_fake_sandbox directory (fun () ->
                let start process_id command =
                  ok
                    (Sandbox.start_persistent ~session_dir:directory ~id
                       ~process_id ~timeout_seconds:None
                       ~argv:(Boilerplate.Util.bash_argv command))
                in
                let status process_id =
                  ok
                    (Sandbox.persistent_status ~session_dir:directory ~id
                       ~process_id)
                in
                let wait_exited process_id =
                  let deadline = Unix.gettimeofday () +. 5.0 in
                  let rec loop () =
                    let snapshot = status process_id in
                    match snapshot.Sandbox.process_status with
                    | Sandbox.Exited -> ()
                    | Sandbox.Running when Unix.gettimeofday () < deadline ->
                      ignore (Unix.select [] [] [] 0.05);
                      loop ()
                    | Sandbox.Running ->
                      failwith ("timed out waiting for " ^ process_id)
                    | Sandbox.Timed_out | Sandbox.Stopped ->
                      failwith ("unexpected terminal state for " ^ process_id)
                  in
                  loop ()
                in
                ignore (start "job-0" "sleep 30");
                let stopped, already_finished =
                  ok
                    (Sandbox.stop_persistent ~session_dir:directory ~id
                       ~process_id:"job-0")
                in
                assert (stopped.Sandbox.process_status = Sandbox.Stopped);
                assert (not already_finished);
                List.iter
                  (fun index ->
                    let process_id = Printf.sprintf "job-%d" index in
                    ignore (start process_id "true");
                    wait_exited process_id)
                  (List.init 7 (fun index -> index + 1));
                ignore (start "job-8" "sleep 30");
                expect_error "unknown persistent process: job-0"
                  (Sandbox.persistent_status ~session_dir:directory ~id
                     ~process_id:"job-0");
                ignore (start "job-0" "sleep 30");
                expect_error "unknown persistent process: job-1"
                  (Sandbox.persistent_status ~session_dir:directory ~id
                     ~process_id:"job-1");
                ignore
                  (Sandbox.stop_persistent ~session_dir:directory ~id
                     ~process_id:"job-8");
                ignore
                  (Sandbox.stop_persistent ~session_dir:directory ~id
                     ~process_id:"job-0"))))))

let with_exhausted_nofile f =
  let pid = Unix.getpid () in
  let read_soft () =
    let channel =
      Unix.open_process_in
        (Printf.sprintf
           "/usr/bin/prlimit --pid %d --nofile --output SOFT --noheadings" pid)
    in
    let value = input_line channel |> String.trim in
    ignore (Unix.close_process_in channel);
    int_of_string value
  in
  let set_soft value =
    let status =
      Sys.command
        (Printf.sprintf "/usr/bin/prlimit --pid %d --nofile=%d:" pid value)
    in
    assert (status = 0)
  in
  let original = read_soft () in
  let limit = min 64 original in
  let descriptors = ref [] in
  Fun.protect
    ~finally:(fun () ->
      List.iter
        (fun fd ->
          try Unix.close fd with Unix.Unix_error _ -> ())
        !descriptors;
      set_soft original)
    (fun () ->
      set_soft limit;
      let rec fill () =
        try
          let fd = Unix.openfile "/dev/null" [Unix.O_RDONLY] 0 in
          descriptors := fd :: !descriptors;
          fill ()
        with Unix.Unix_error ((Unix.EMFILE | Unix.ENFILE), _, _) -> ()
      in
      fill ();
      f ())

let test_persistent_process_failed_start_preserves_terminal_entries () =
  Test_support.run_isolated (fun () ->
      with_temp_dir (fun directory ->
          let id = "failed-start" in
          ignore (make_workspace directory id);
          with_envs
            ["BOILERPLATE_PROJECT_DIR", None;
             "BOILERPLATE_SANDBOX_NETWORK", Some "off"]
            (fun () ->
              with_fake_sandbox directory (fun () ->
                  let start process_id =
                    ok
                      (Sandbox.start_persistent ~session_dir:directory ~id
                         ~process_id ~timeout_seconds:None
                         ~argv:(Boilerplate.Util.bash_argv "true"))
                  in
                  let status process_id =
                    ok
                      (Sandbox.persistent_status ~session_dir:directory ~id
                         ~process_id)
                  in
                  let rec wait_exited process_id =
                    let snapshot = status process_id in
                    match snapshot.Sandbox.process_status with
                    | Sandbox.Exited -> ()
                    | Sandbox.Running ->
                      ignore (Unix.select [] [] [] 0.05);
                      wait_exited process_id
                    | Sandbox.Timed_out | Sandbox.Stopped ->
                      failwith ("unexpected terminal state for " ^ process_id)
                  in
                  List.iter
                    (fun index ->
                      let process_id = Printf.sprintf "job-%d" index in
                      ignore (start process_id);
                      wait_exited process_id)
                    (List.init 8 (fun index -> index));
                  with_exhausted_nofile (fun () ->
                      match
                        Sandbox.start_persistent ~session_dir:directory ~id
                          ~process_id:"failed" ~timeout_seconds:None
                          ~argv:(Boilerplate.Util.bash_argv "true")
                      with
                      | Error _ -> ()
                      | Ok _ -> failwith "expected persistent start to fail");
                  let snapshot = status "job-0" in
                  assert (snapshot.Sandbox.process_status = Sandbox.Exited)))))

let test_persistent_process_signals_group_before_reaping () =
  Test_support.run_isolated (fun () ->
      with_temp_dir (fun directory ->
          let id = "ordering" in
          ignore (make_workspace directory id);
          with_envs
            ["BOILERPLATE_PROJECT_DIR", None;
             "BOILERPLATE_SANDBOX_NETWORK", Some "off"]
            (fun () ->
              with_fake_sandbox directory (fun () ->
                  let script = Filename.concat directory "ordering.sh" in
                  let observed = Filename.concat directory "ordering.observed" in
                  let ready = Filename.concat directory "ordering.ready" in
                  write script
                    {|#!/bin/sh
if [ "$1" = descendant ]; then
  leader=$2
  observed=$3
  ready=$4
  trap 'if [ -e /proc/$leader/stat ]; then printf present > "$observed"; else printf absent > "$observed"; fi; exit 0' TERM
  : > "$ready"
  while :; do sleep 1; done
fi
observed=$1
ready=$2
leader=$$
/bin/sh "$0" descendant "$leader" "$observed" "$ready" &
while [ ! -e "$ready" ]; do sleep 0.01; done
exit 0
|};
                  Unix.chmod script 0o755;
                  ignore
                    (Sandbox.start_persistent ~session_dir:directory ~id
                       ~process_id:"ordered" ~timeout_seconds:None
                       ~argv:["/bin/sh"; script; observed; ready]);
                  let deadline = Unix.gettimeofday () +. 5.0 in
                  let rec wait_for_observation () =
                    if Sys.file_exists observed && read observed <> "" then ()
                    else if Unix.gettimeofday () >= deadline then
                      failwith "timed out waiting for process-group observation"
                    else (
                      ignore (Unix.select [] [] [] 0.05);
                      wait_for_observation ())
                  in
                  wait_for_observation ();
                  assert (read observed = "present");
                  let snapshot =
                    ok
                      (Sandbox.persistent_status ~session_dir:directory ~id
                         ~process_id:"ordered")
                  in
                  assert (snapshot.Sandbox.process_status = Sandbox.Exited)))))

let test_persistent_process_terminal_drain_is_bounded () =
  Test_support.run_isolated (fun () ->
      with_temp_dir (fun directory ->
          let id = "drain" in
          ignore (make_workspace directory id);
          with_envs
            ["BOILERPLATE_PROJECT_DIR", None;
             "BOILERPLATE_SANDBOX_NETWORK", Some "off"]
            (fun () ->
              with_fake_sandbox directory (fun () ->
                  let script = Filename.concat directory "drain.sh" in
                  let writer_pid = Filename.concat directory "drain.writer.pid" in
                  write script
                    {|#!/bin/sh
if [ "$1" = writer ]; then
  pid_file=$2
  trap '' TERM PIPE
  echo $$ > "$pid_file"
  while :; do printf x; done
fi
pid_file=$1
/usr/bin/setsid /bin/sh "$0" writer "$pid_file" &
while [ ! -s "$pid_file" ]; do sleep 0.01; done
exit 0
|};
                  Unix.chmod script 0o755;
                  let kill_writer () =
                    try
                      let pid = int_of_string (String.trim (read writer_pid)) in
                      Unix.kill pid Sys.sigkill
                    with _ -> ()
                  in
                  let writer_ready () =
                    try String.trim (read writer_pid) <> "" with _ -> false
                  in
                  let main_pid = Unix.getpid () in
                  match Unix.fork () with
                  | 0 ->
                    Unix.sleep 8;
                    kill_writer ();
                    (try Unix.kill main_pid Sys.sigkill with _ -> ());
                    Unix._exit 0
                  | watchdog ->
                    Fun.protect
                      ~finally:(fun () ->
                        kill_writer ();
                        (try Unix.kill watchdog Sys.sigkill with _ -> ());
                        (try ignore (Unix.waitpid [] watchdog) with _ -> ()))
                      (fun () ->
                        ignore
                          (Sandbox.start_persistent ~session_dir:directory ~id
                             ~process_id:"escaped-writer" ~timeout_seconds:None
                             ~argv:["/bin/sh"; script; writer_pid]);
                        let deadline = Unix.gettimeofday () +. 5.0 in
                        let rec wait_for_writer () =
                          if writer_ready () then ()
                          else if Unix.gettimeofday () >= deadline then
                            failwith "timed out waiting for escaped writer"
                          else (
                            ignore (Unix.select [] [] [] 0.05);
                            wait_for_writer ())
                        in
                        wait_for_writer ();
                        let started = Unix.gettimeofday () in
                        let snapshot =
                          ok
                            (Sandbox.persistent_status ~session_dir:directory ~id
                               ~process_id:"escaped-writer")
                        in
                        assert (snapshot.Sandbox.process_status = Sandbox.Exited);
                        assert (Unix.gettimeofday () -. started < 6.0))))))

let with_injected_watcher_exception start f =
  let main_thread = Thread.id (Thread.self ()) in
  let signal_seen = ref false in
  let handler _ =
    if Thread.id (Thread.self ()) <> main_thread then (
      signal_seen := true;
      raise (Failure "injected persistent watcher failure"))
  in
  let previous_handler = Sys.signal Sys.sigusr1 (Sys.Signal_handle handler) in
  let previous_mask = ref None in
  Fun.protect
    ~finally:(fun () ->
      (match !previous_mask with
       | Some mask -> ignore (Thread.sigmask Unix.SIG_SETMASK mask)
       | None -> ());
      Sys.set_signal Sys.sigusr1 previous_handler)
    (fun () ->
      ignore (start ());
      previous_mask :=
        Some (Thread.sigmask Unix.SIG_BLOCK [Sys.sigusr1]);
      f signal_seen)

let test_persistent_process_watcher_recovers_from_exception () =
  Test_support.run_isolated (fun () ->
      with_temp_dir (fun directory ->
          let id = "watcher" in
          ignore (make_workspace directory id);
          with_envs
            ["BOILERPLATE_PROJECT_DIR", None;
             "BOILERPLATE_SANDBOX_NETWORK", Some "off"]
            (fun () ->
              with_fake_sandbox directory (fun () ->
                  let pid_file = Filename.concat directory "watcher.pid" in
                  let main_thread = Thread.id (Thread.self ()) in
                  let signal_seen = ref false in
                  let handler _ =
                    if Thread.id (Thread.self ()) <> main_thread then (
                      signal_seen := true;
                      raise (Failure "injected persistent watcher failure"))
                  in
                  let previous_handler =
                    Sys.signal Sys.sigusr1 (Sys.Signal_handle handler)
                  in
                  ignore
                    (ok
                       (Sandbox.start_persistent ~session_dir:directory ~id
                          ~process_id:"watched" ~timeout_seconds:(Some 2)
                          ~argv:
                            ["/bin/sh"; "-c";
                             "echo $$ > \"$1\"; sleep 30"; "watcher-test"; pid_file]));
                  let previous_mask =
                    Thread.sigmask Unix.SIG_BLOCK [Sys.sigusr1]
                  in
                  Fun.protect
                    ~finally:(fun () ->
                      ignore (Thread.sigmask Unix.SIG_SETMASK previous_mask);
                      Sys.set_signal Sys.sigusr1 previous_handler;
                      ignore
                        (Sandbox.stop_persistent ~session_dir:directory ~id
                           ~process_id:"watched"))
                    (fun () ->
                      let pid_deadline = Unix.gettimeofday () +. 2.0 in
                      let rec read_pid_when_ready () =
                        match
                          (try
                             Some (int_of_string (String.trim (read pid_file)))
                           with _ -> None)
                        with
                        | Some pid -> pid
                        | None when Unix.gettimeofday () < pid_deadline ->
                          ignore (Unix.select [] [] [] 0.01);
                          read_pid_when_ready ()
                        | None -> failwith "timed out waiting for watched PID"
                      in
                      let pid = read_pid_when_ready () in
                      Unix.kill (Unix.getpid ()) Sys.sigusr1;
                      let signal_deadline = Unix.gettimeofday () +. 2.0 in
                      let rec wait_for_signal () =
                        if !signal_seen then ()
                        else if Unix.gettimeofday () >= signal_deadline then
                          failwith "watcher did not receive injected exception"
                        else (
                          ignore (Unix.select [] [] [] 0.01);
                          wait_for_signal ())
                      in
                      wait_for_signal ();
                      let reap_deadline = Unix.gettimeofday () +. 5.0 in
                      let rec wait_for_reap () =
                        let alive =
                          try
                            Unix.kill pid 0;
                            true
                          with Unix.Unix_error (Unix.ESRCH, _, _) -> false
                        in
                        if not alive then ()
                        else if Unix.gettimeofday () >= reap_deadline then
                          failwith "watcher stopped enforcing the deadline"
                        else (
                          ignore (Unix.select [] [] [] 0.05);
                          wait_for_reap ())
                      in
                      wait_for_reap ();
                      let snapshot =
                        ok
                          (Sandbox.persistent_status ~session_dir:directory ~id
                             ~process_id:"watched")
                      in
                      assert (snapshot.Sandbox.process_status = Sandbox.Timed_out))))))

let test_persistent_process_running_output_snapshot_after_watcher_exception () =
  Test_support.run_isolated (fun () ->
      with_temp_dir (fun directory ->
          let id = "running-output" in
          ignore (make_workspace directory id);
          with_envs
            ["BOILERPLATE_PROJECT_DIR", None;
             "BOILERPLATE_SANDBOX_NETWORK", Some "off"]
            (fun () ->
              with_fake_sandbox directory (fun () ->
                  let go = Filename.concat directory "running-output.go" in
                  let written = Filename.concat directory "running-output.written" in
                  let command =
                    "while [ ! -e \"$1\" ]; do sleep 0.01; done; printf ready; : > \"$2\"; sleep 30"
                  in
                  with_injected_watcher_exception
                    (fun () ->
                      Sandbox.start_persistent ~session_dir:directory ~id
                        ~process_id:"running" ~timeout_seconds:None
                        ~argv:
                          ["/bin/sh"; "-c"; command; "running-output-test"; go;
                           written])
                    (fun signal_seen ->
                      Fun.protect
                        ~finally:(fun () ->
                          ignore
                            (Sandbox.stop_persistent ~session_dir:directory ~id
                               ~process_id:"running"))
                        (fun () ->
                          Unix.kill (Unix.getpid ()) Sys.sigusr1;
                          let signal_deadline = Unix.gettimeofday () +. 2.0 in
                          let rec wait_for_signal () =
                            if !signal_seen then ()
                            else if Unix.gettimeofday () >= signal_deadline then
                              failwith "watcher did not receive output-test exception"
                            else (
                              ignore (Unix.select [] [] [] 0.01);
                              wait_for_signal ())
                          in
                          wait_for_signal ();
                          Thread.delay 0.1;
                          write go "";
                          let write_deadline = Unix.gettimeofday () +. 2.0 in
                          let rec wait_for_write () =
                            if Sys.file_exists written then ()
                            else if Unix.gettimeofday () >= write_deadline then
                              failwith "timed out waiting for running output"
                            else (
                              ignore (Unix.select [] [] [] 0.01);
                              wait_for_write ())
                          in
                          wait_for_write ();
                          let snapshot =
                            ok
                              (Sandbox.persistent_output ~session_dir:directory ~id
                                 ~process_id:"running")
                          in
                          assert (contains snapshot.Sandbox.process_stdout "ready")))))))

let test_persistent_process_output_bound () =
  Test_support.run_isolated (fun () ->
      with_temp_dir (fun directory ->
          let id = "bounded" in
          ignore (make_workspace directory id);
          with_env "BOILERPLATE_PROJECT_DIR" None (fun () ->
            with_env "BOILERPLATE_SANDBOX_NETWORK" (Some "off") (fun () ->
              with_fake_sandbox directory (fun () ->
                let start process_id command =
                  ok
                    (Sandbox.start_persistent ~session_dir:directory ~id
                       ~process_id ~timeout_seconds:None
                       ~argv:(Boilerplate.Util.bash_argv command))
                in
                let rec wait_for_exit process_id =
                  let snapshot =
                    ok
                      (Sandbox.persistent_status ~session_dir:directory ~id
                         ~process_id)
                  in
                  match snapshot.Sandbox.process_status with
                  | Sandbox.Exited -> snapshot
                  | Sandbox.Running ->
                    ignore (Unix.select [] [] [] 0.05);
                    wait_for_exit process_id
                  | Sandbox.Timed_out | Sandbox.Stopped ->
                    failwith ("unexpected terminal state for " ^ process_id)
                in
                ignore (start "stdin" "/bin/cat");
                let stdin_result = wait_for_exit "stdin" in
                assert (stdin_result.Sandbox.process_stdout = "");
                ignore
                  (start "large" "/usr/bin/head -c 1100000 /dev/zero");
                ignore (wait_for_exit "large");
                let output =
                  ok
                    (Sandbox.persistent_output ~session_dir:directory ~id
                       ~process_id:"large")
                in
                assert output.Sandbox.process_truncated;
                assert (output.Sandbox.stdout_bytes = Sandbox.max_output_bytes);
                assert (String.length output.Sandbox.process_stdout
                        <= Sandbox.max_output_bytes));
              ))))

let test_memory_recall_schemas () =
  let names =
    List.filter_map
      (fun schema ->
        match json_field "function" schema with
        | Some function_json -> (
          match json_field "name" function_json with
          | Some (`String name) -> Some name
          | _ -> None)
        | None -> None)
      Tools.schemas
  in
  List.iter
    (fun name -> assert (List.mem name names))
    ["memory_read"; "memory_write"; "memory_edit"; "memory_forget";
     "memory_delete"; "scratchpad"; "memory_search";
     "session_list"; "session_search"; "session_read"];
  let write_text = Yojson.Basic.to_string Tools.memory_write_schema in
  assert (contains write_text "long_term");
  assert (contains write_text "overwrite");
  assert (contains write_text "content");
  assert (contains write_text "subject");
  assert (contains (Yojson.Basic.to_string Tools.memory_read_schema) "subject");
  let edit_text = Yojson.Basic.to_string Tools.memory_edit_schema in
  assert (contains edit_text "oldText");
  assert (contains edit_text "newText");
  assert (contains edit_text "replaceAll");
  assert (contains edit_text "subject");
  let forget_text = Yojson.Basic.to_string Tools.memory_forget_schema in
  assert (contains forget_text "oldText");
  assert (contains forget_text "replaceAll");
  assert (contains forget_text "subject");
  let delete_text = Yojson.Basic.to_string Tools.memory_delete_schema in
  assert (contains delete_text "confirm");
  assert (contains delete_text "subject");
  let search_text = Yojson.Basic.to_string Tools.memory_search_schema in
  assert (contains search_text "minimum");
  assert (contains search_text "20");
  let session_search_text = Yojson.Basic.to_string Tools.session_search_schema in
  assert (contains session_search_text "\"since\"");
  assert (contains session_search_text "\"until\"");
  assert (contains session_search_text "\"session_id\"");
  let session_function =
    match json_field "function" Tools.session_search_schema with
    | Some value -> value
    | None -> failwith "session_search function is missing"
  in
  let session_parameters =
    match json_field "parameters" session_function with
    | Some value -> value
    | None -> failwith "session_search parameters are missing"
  in
  let session_properties =
    match json_field "properties" session_parameters with
    | Some value -> value
    | None -> failwith "session_search properties are missing"
  in
  let session_mode =
    match json_field "mode" session_properties with
    | Some value -> value
    | None -> failwith "session_search mode is missing"
  in
  assert
    (json_list_field "enum" session_mode
     = [ `String "or"; `String "and"; `String "phrase" ]);
  assert (json_field "default" session_mode = Some (`String "or"));
  let read_text = Yojson.Basic.to_string Tools.session_read_schema in
  assert (contains read_text "offset");
  assert (contains read_text "50");
  match
    List.find_opt
      (fun schema ->
        match json_field "function" schema with
        | Some function_json ->
          json_string_field "name" function_json = "scratchpad"
        | None -> false)
      Tools.schemas
  with
  | None -> failwith "scratchpad schema is missing"
  | Some schema -> (
    let function_json =
      match json_field "function" schema with
      | Some value -> value
      | None -> failwith "scratchpad schema has no function"
    in
    let parameters =
      match json_field "parameters" function_json with
      | Some value -> value
      | None -> failwith "scratchpad schema has no parameters"
    in
    let properties =
      match json_field "properties" parameters with
      | Some value -> value
      | None -> failwith "scratchpad properties are missing"
    in
    let action =
      match json_field "action" properties with
      | Some value -> value
      | None -> failwith "scratchpad action is missing"
    in
    assert
      (json_list_field "enum" action
      = [`String "list"; `String "add"; `String "update"; `String "remove"]);
    List.iter
      (fun name -> assert (json_field name properties <> None))
      ["text"; "id"; "ids"; "done"; "position"];
    assert (json_list_field "required" parameters = [`String "action"]);
    let ids =
      match json_field "ids" properties with
      | Some value -> value
      | None -> failwith "scratchpad ids is missing"
    in
    assert (json_field "minItems" ids = Some (`Int 1));
    let position =
      match json_field "position" properties with
      | Some value -> value
      | None -> failwith "scratchpad position is missing"
    in
    assert (json_field "minimum" position = Some (`Int 0)))

let test_memory_recall_dispatch () =
  with_temp_dir (fun directory ->
      Unix.putenv "BOILERPLATE_SEARCH_CACHE" (Filename.concat directory "cache");
      let root = Filename.concat directory "memory" in
      Unix.putenv "BOILERPLATE_MEMORY" root;
      let written =
        ok
          (Tools.execute ~session_dir:directory ~id:"demo"
             ~call:(call "memory_write"
                      (`Assoc
                         ["target", `String "note"; "path", `String "tool.md";
                          "content", `String "dispatch"])))
      in
      assert (written.Tool.exit_code = 0);
      assert (read (Filename.concat root "notes/tool.md") = "dispatch");
      let edited =
        ok
          (Tools.execute ~session_dir:directory ~id:"demo"
             ~call:(call "memory_edit"
                      (`Assoc
                         ["target", `String "note"; "path", `String "tool.md";
                          "oldText", `String "dispatch"; "newText", `String "edited"])))
      in
      assert (edited.Tool.exit_code = 0);
      assert (read (Filename.concat root "notes/tool.md") = "edited");
      let forgotten =
        ok
          (Tools.execute ~session_dir:directory ~id:"demo"
             ~call:(call "memory_forget"
                      (`Assoc
                         ["target", `String "note"; "path", `String "tool.md";
                          "oldText", `String "edited"])))
      in
      assert (forgotten.Tool.exit_code = 0);
      assert (read (Filename.concat root "notes/tool.md") = "");
      let deleted =
        ok
          (Tools.execute ~session_dir:directory ~id:"demo"
             ~call:(call "memory_delete"
                      (`Assoc
                         ["target", `String "note"; "path", `String "tool.md";
                          "confirm", `Bool true])))
      in
      assert (deleted.Tool.exit_code = 0);
      assert (not (Sys.file_exists (Filename.concat root "notes/tool.md")));
      let added =
        ok
          (Tools.execute ~session_dir:directory ~id:"demo"
             ~call:(call "scratchpad"
                      (`Assoc
                         ["action", `String "add"; "id", `String "combined";
                          "text", `String "item"])))
      in
      assert (added.Tool.stdout = "added combined\n");
      let updated =
        ok
          (Tools.execute ~session_dir:directory ~id:"demo"
             ~call:(call "scratchpad"
                      (`Assoc
                         ["action", `String "update"; "id", `String "combined";
                          "done", `Bool true])))
      in
      assert (updated.Tool.stdout = "updated combined\n");
      let removed =
        ok
          (Tools.execute ~session_dir:directory ~id:"demo"
             ~call:(call "scratchpad"
                      (`Assoc ["action", `String "remove"; "id", `String "combined"])))
      in
      assert (removed.Tool.stdout = "removed combined\n");
      assert (read (Filename.concat root "SCRATCHPAD.md") = "");
      let listed =
        ok
          (Tools.execute ~session_dir:directory ~id:"demo"
             ~call:(call "session_list" (`Assoc [])))
      in
      assert (contains listed.Tool.stdout "No sessions found.");
      let searched =
        ok
          (Tools.execute ~session_dir:directory ~id:"demo"
             ~call:(call "session_search"
                      (`Assoc
                         ["query", `String "absent";
                          "since", `String "2026-01-01";
                          "until", `String "2026-01-02"])))
      in
      assert (searched.Tool.stdout = "No matches found.\nTotal matches: 0\nPage 1\n"))

let test_default_capability () =
  let { Tools.schemas = capability_schemas;
        execute = capability_execute;
        execute_detailed = capability_execute_detailed;
        output_text = capability_output_text } =
    Tools.default_capability
  in
  assert (capability_schemas = Tools.schemas);
  let outputs =
    [ { Tool.stdout = "out"; stderr = ""; exit_code = 0; truncated = false };
      { Tool.stdout = ""; stderr = "err"; exit_code = 0; truncated = false };
      { Tool.stdout = ""; stderr = ""; exit_code = 7; truncated = false };
      { Tool.stdout = "out"; stderr = "err"; exit_code = 3; truncated = true } ]
  in
  List.iter
    (fun output -> assert (capability_output_text output = Tools.output_text output))
    outputs;
  with_temp_dir (fun directory ->
      let workspace = Filename.concat directory "demo.workspace" in
      Unix.mkdir workspace 0o755;
      let sandbox = Filename.concat directory "fake-sandbox" in
      write sandbox "#!/bin/sh\nsession_dir=$1\nworkspace=$2\nshift 2\ncd \"$workspace\"\nexec \"$@\"\n";
      Unix.chmod sandbox 0o755;
      Unix.putenv "BOILERPLATE_SANDBOX" sandbox;
      let shell_call =
        call "shell" (`Assoc ["command", `String "printf capability"])
      in
      let direct =
        Tools.execute ~session_dir:directory ~id:"demo" ~call:shell_call
      in
      let injected =
        capability_execute ~session_dir:directory ~id:"demo" ~call:shell_call
      in
      assert (injected = direct);
      let direct_detailed =
        Tools.execute_with_models_detailed ~provider_model:"injected/provider"
          ~models_path:"injected-models.json" ~session_dir:directory ~id:"demo"
          ~call:shell_call
      in
      let injected_detailed =
        capability_execute_detailed
          ~store:(Boilerplate.Store.jsonl ~session_dir:directory)
          ~provider_model:"injected/provider" ~models_path:"injected-models.json"
          ~session_dir:directory ~id:"demo"
          ~call:shell_call
      in
      assert (injected_detailed = direct_detailed);
      let unsupported_call = call "unsupported" (`Assoc []) in
      let direct_error =
        Tools.execute ~session_dir:directory ~id:"demo" ~call:unsupported_call
      in
      let injected_error =
        capability_execute ~session_dir:directory ~id:"demo" ~call:unsupported_call
      in
      assert (injected_error = direct_error);
      (match injected_error with
       | Error error -> assert (error = "unsupported tool: unsupported")
       | Ok _ -> failwith "default capability accepted an unsupported tool");
      let direct_detailed_error =
        Tools.execute_with_models_detailed ~provider_model:"injected/provider"
          ~models_path:"injected-models.json" ~session_dir:directory ~id:"demo"
          ~call:unsupported_call
      in
      let injected_detailed_error =
        capability_execute_detailed
          ~store:(Boilerplate.Store.jsonl ~session_dir:directory)
          ~provider_model:"injected/provider" ~models_path:"injected-models.json"
          ~session_dir:directory ~id:"demo"
          ~call:unsupported_call
      in
      assert (injected_detailed_error = direct_detailed_error);
      match injected_detailed_error with
      | Error error -> assert (error = "unsupported tool: unsupported")
      | Ok _ -> failwith "default detailed capability accepted an unsupported tool")

let test_combined_search_details_legacy_duplicate_url () =
  with_temp_dir (fun directory ->
      Unix.putenv "BOILERPLATE_SEARCH_CACHE" (Filename.concat directory "cache");
      Unix.putenv "SEARCH_STATS_PATH" (Filename.concat directory "stats.jsonl");
      let shared_url = "https://93.184.216.34/shared" in
      let first =
        test_search ~winner:(Some "mwmbl") ~providers:["mwmbl"]
          [test_result "First" shared_url 0]
      in
      let second =
        test_search ~winner:(Some "searxng") ~providers:["searxng"]
          [test_result "Second" shared_url 0]
      in
      let fetch_items =
        [test_fetch_success shared_url "Shared body" "shared-response"]
      in
      let details =
        Tools.combined_search_details ~query:"first"
          ["first", Ok first; "second", Ok second] fetch_items
      in
      let queries = json_list_field "queries" details in
      let first_entry = List.nth queries 0 in
      let second_entry = List.nth queries 1 in
      let first_fetches =
        match json_field "fetches" first_entry with
        | Some fetches -> fetches
        | None -> failwith "duplicate URL was not attributed to first query"
      in
      let first_urls = json_list_field "urls" first_fetches in
      assert (List.length first_urls = 1);
      assert (json_string_field "url" (List.hd first_urls) = shared_url);
      assert (json_field "fetches" second_entry = None);
      let orphan_url = "https://93.184.216.99/orphan" in
      let orphan =
        test_fetch_success orphan_url "Orphan body" "orphan-response"
      in
      let fallback =
        Tools.combined_search_details ~query:"first"
          ["first", Error "first failed"; "second", Ok second] [orphan]
      in
      let queries = json_list_field "queries" fallback in
      let first_entry = List.nth queries 0 in
      let second_entry = List.nth queries 1 in
      let first_fetches =
        match json_field "fetches" first_entry with
        | Some fetches -> fetches
        | None -> failwith "orphan URL did not fall back to first query"
      in
      let first_urls = json_list_field "urls" first_fetches in
      assert (List.length first_urls = 1);
      assert (json_string_field "url" (List.hd first_urls) = orphan_url);
      assert (json_field "fetches" second_entry = None))

let test_single_search_details_shape () =
  with_temp_dir (fun directory ->
      Unix.putenv "BOILERPLATE_SEARCH_CACHE" (Filename.concat directory "cache");
      Unix.putenv "SEARCH_STATS_PATH" (Filename.concat directory "stats.jsonl");
      Unix.putenv "BOILERPLATE_RERANK_URL" "";
      let curl = Filename.concat directory "fake-curl" in
      write curl
        "#!/bin/sh\nout=\nargs=\"$@\"\nwhile [ $# -gt 0 ]; do\n  case \"$1\" in\n    --output) out=$2; shift 2 ;;\n    *) shift ;;\n  esac\ndone\ncase \"$args\" in\n  *\"/search\"*)\n    printf '%s' '{\"results\":[{\"title\":\"Single\",\"url\":\"https://93.184.216.34\",\"content\":\"Single content\"}]}' > \"$out\" ;;\n  *)\n    printf '%s' '<html><body><p>Single fetch</p></body></html>' > \"$out\" ;;\nesac\n";
      Unix.chmod curl 0o755;
      Unix.putenv "CURL" curl;
      Unix.putenv "BOILERPLATE_SEARCH_URL" "http://127.0.0.1:9/search";
      let _output, metadata =
        ok
          (Tools.execute_with_models_detailed ~provider_model:"test" ~models_path:"test"
             ~session_dir:directory ~id:"demo"
             ~call:(call "web_search"
                      (`Assoc
                         ["query", `String "single"; "provider", `String "searxng";
                          "includeContent", `Bool true])))
      in
      match metadata with
      | None -> failwith "single search has no details"
      | Some details ->
        let top_fields =
          match details with
          | `Assoc fields -> fields
          | _ -> failwith "single search details are not an object"
        in
        assert (List.map fst top_fields = ["responseId"; "fetchId"; "queries"]);
        assert (match json_field "responseId" details with
                | Some (`String _) -> true | _ -> false);
        assert (match json_field "fetchId" details with
                | Some (`String _) -> true | _ -> false);
        let queries = json_list_field "queries" details in
        assert (List.length queries = 1);
        let entry = List.hd queries in
        let entry_fields =
          match entry with
          | `Assoc fields -> fields
          | _ -> failwith "single query details are not an object"
        in
        assert
          (List.map fst entry_fields =
             ["query"; "answer"; "error"; "provider"; "providers"; "results"]);
        assert (json_field "error" entry = Some `Null);
        assert (json_field "fetches" entry = None);
        assert (json_string_field "provider" entry = "searxng");
        assert (result_urls entry = ["https://93.184.216.34"]))

let test_subagent_schema_allowlist_and_summary () =
  let schema =
    List.find_opt
      (fun schema ->
        match json_field "function" schema with
        | Some function_json -> json_string_field "name" function_json = "subagent"
        | None -> false)
      Tools.schemas
  in
  match schema with
  | None -> failwith "subagent schema is missing"
  | Some schema ->
    let function_json =
      match json_field "function" schema with
      | Some value -> value
      | None -> failwith "subagent function schema is missing"
    in
    let parameters =
      match json_field "parameters" function_json with
      | Some value -> value
      | None -> failwith "subagent parameters are missing"
    in
    let properties =
      match json_field "properties" parameters with
      | Some (`Assoc fields) -> fields
      | _ -> failwith "subagent properties are missing"
    in
    (match List.assoc_opt "tools" properties with
     | Some (`Assoc fields) -> (
       match List.assoc_opt "type" fields with
       | Some (`String "array") -> (
         match List.assoc_opt "items" fields with
         | Some (`Assoc items) ->
           assert (List.assoc_opt "type" items = Some (`String "string"))
         | _ -> failwith "subagent tools items schema is missing")
       | _ -> failwith "subagent tools must be an array")
     | _ -> failwith "subagent tools property is missing");
    (match List.assoc_opt "timeout_seconds" properties with
     | Some (`Assoc fields) -> (
       assert (List.assoc_opt "type" fields = Some (`String "integer"));
       assert (List.assoc_opt "minimum" fields = Some (`Int 1));
       let description =
         match List.assoc_opt "description" fields with
         | Some (`String value) -> value
         | _ -> failwith "subagent timeout description is missing"
       in
       assert (contains description "Optional parent-set timeout");
       assert (contains description "[subagent] timeout_seconds");
       assert (contains description "BOILERPLATE_SUBAGENT_TIMEOUT");
       assert (contains description "this call"))
     | _ -> failwith "subagent timeout_seconds property is missing");
    assert (json_list_field "required" parameters = []);
    let capability =
      ok (Tools.subagent_capability ~tools:["shell"; "read_file"])
    in
    let names =
      List.filter_map
        (fun schema ->
          match json_field "function" schema with
          | Some function_json -> (
            match json_field "name" function_json with
            | Some (`String name) -> Some name
            | _ -> None)
          | None -> None)
        capability.Agent_loop.schemas
    in
    assert (names = ["shell"; "read_file"]);
    let web_capability =
      ok (Tools.subagent_capability ~tools:["web_search"; "fetch_content"])
    in
    let web_names =
      List.filter_map
        (fun schema ->
          match json_field "function" schema with
          | Some function_json -> (
            match json_field "name" function_json with
            | Some (`String name) -> Some name
            | _ -> None)
          | None -> None)
        web_capability.Agent_loop.schemas
    in
    assert (web_names = ["web_search"; "fetch_content"]);
    expect_error "unknown subagent tool: not_a_tool"
      (Tools.subagent_capability ~tools:["not_a_tool"]);
    expect_error "nested subagent delegation is not allowed"
      (Tools.subagent_capability ~tools:["subagent"]);
    let read_only = ok (Tools.subagent_capability ~tools:["read_file"]) in
    with_temp_dir (fun directory ->
        let marker = Filename.concat directory "must-not-exist" in
        let shell_call =
          call "shell"
            (`Assoc ["command", `String ("printf bad > " ^ marker)])
        in
        expect_error "subagent tool is not allowed: shell"
          (read_only.Agent_loop.execute_detailed ~store:(Boilerplate.Store.jsonl ~session_dir:directory) ~provider_model:"p/m"
             ~models_path:"unused" ~session_dir:directory ~id:"child"
             ~call:shell_call);
        expect_error "subagent tool is not allowed: subagent"
          (read_only.Agent_loop.execute_detailed ~store:(Boilerplate.Store.jsonl ~session_dir:directory) ~provider_model:"p/m"
             ~models_path:"unused" ~session_dir:directory ~id:"child"
             ~call:(call "subagent" (`Assoc [])));
        assert (not (Sys.file_exists marker)));
    let subagent_call tools =
      { Model.argument_error = None; Model.id = "call"; name = "subagent";
        arguments =
          `Assoc
            ["tasks", `List [`String "one"; `String "two"];
             "tools", `List tools] }
    in
    let output = { Tool.stdout = ""; stderr = ""; exit_code = 0; truncated = false } in
    let timeout_call =
      { Model.argument_error = None; Model.id = "call"; name = "subagent";
        arguments =
          `Assoc
            ["tasks", `List [`String "one"; `String "two"];
             "timeout_seconds", `Int 5] }
    in
    assert
      (Agent_loop.tool_result_summary timeout_call output
       = Some "subagent tasks=2 task=\"one\" timeout=5s depth=0 max_depth=1 (ok)");
    assert
      (Agent_loop.tool_result_summary
         (subagent_call [`String "read_file"; `String "edit_file"]) output
       = Some "subagent tasks=2 task=\"one\" tools=read_file,edit_file depth=0 max_depth=1 (ok)");
    assert
      (Agent_loop.tool_result_summary (subagent_call []) output
       = Some "subagent tasks=2 task=\"one\" tools=0 depth=0 max_depth=1 (ok)");
    assert
      (Agent_loop.tool_result_summary
         (subagent_call [`String "bad\\nname"]) output
       = Some "subagent tasks=2 task=\"one\" tools=invalid depth=0 max_depth=1 (ok)");
    assert
      (Agent_loop.tool_result_summary
         (subagent_call (List.init 20 (fun _ -> `String "shell"))) output
       = Some "subagent tasks=2 task=\"one\" tools=invalid depth=0 max_depth=1 (ok)");
    with_temp_dir (fun directory ->
        let execute tools =
          Tools.execute_with_models_detailed ~provider_model:""
            ~models_path:"" ~session_dir:directory ~id:"parent"
            ~call:
              (call "subagent"
                 (`Assoc
                    ["tasks", `List [`String "x"];
                     "tools", tools]))
        in
        expect_error "unknown subagent tool: not_a_tool"
          (execute (`List [`String "not_a_tool"]));
        expect_error "nested subagent delegation is not allowed"
          (execute (`List [`String "subagent"]));
        expect_error "subagent tools must be an array of strings"
          (execute (`String "shell")))

let test_subagent_timeout_argument_validation () =
  Test_support.run_isolated (fun () ->
      with_temp_dir (fun directory ->
          let config = Filename.concat directory "models.json" in
          write config
            "{\"providers\":{\"local\":{\"baseUrl\":\"http://127.0.0.1:9/v1\",\"models\":[{\"id\":\"model\"}]}}}";
          let curl = Filename.concat directory "ok-curl" in
          write curl
            "#!/bin/sh\nout=\nwhile [ $# -gt 0 ]; do\n  case \"$1\" in\n    --output) out=$2; shift 2 ;;\n    *) shift ;;\n  esac\ndone\nprintf '%s' '{\"choices\":[{\"message\":{\"role\":\"assistant\",\"content\":\"ok\"}}]}' > \"$out\"\n";
          Unix.chmod curl 0o755;
          Unix.putenv "CURL" curl;
          Unix.putenv "BOILERPLATE_SUBAGENT_TIMEOUT" "10";
          Unix.putenv "BOILERPLATE_SUBAGENT_MAX_DEPTH" "1";
          Unix.putenv "BOILERPLATE_SUBAGENT_DEPTH" "0";
          Unix.putenv "BOILERPLATE_SUBAGENT_LINEAGE" "";
          Unix.putenv "BOILERPLATE_PROFILE" "";
          Unix.putenv "BOILERPLATE_PROFILES" "";
          let execute timeout =
            let fields = ["tasks", `List [`String "task"]] in
            let fields =
              match timeout with
              | None -> fields
              | Some value -> fields @ ["timeout_seconds", value]
            in
            Tools.execute_with_models_detailed ~provider_model:"local/model"
              ~models_path:config ~session_dir:directory ~id:"parent"
              ~call:(call "subagent" (`Assoc fields))
          in
          let assert_timeout expected result =
            let _, details = ok result in
            let details =
              match details with
              | Some details -> details
              | None -> failwith "subagent result details are missing"
            in
            assert (json_field "timeout_seconds" details = Some (`Int expected))
          in
          assert_timeout 10 (execute None);
          assert_timeout 5 (execute (Some (`Int 5)));
          List.iter
            (fun value ->
              expect_error_exact "timeout_seconds must be a positive integer"
                (execute (Some value)))
            [`Int 0; `Int (-1); `Float 5.0; `String "5"; `Bool true; `Null];
          assert (Sys.getenv_opt "BOILERPLATE_SUBAGENT_TIMEOUT" = Some "10")))

let test_subagent_profile_validation () =
  Test_support.run_isolated (fun () ->
      with_temp_dir (fun directory ->
          let config = Filename.concat directory "models.json" in
          write config
            "{\"providers\":{\"local\":{\"baseUrl\":\"http://127.0.0.1:9/v1\",\"models\":[{\"id\":\"model\"}]}}}";
          Unix.putenv "BOILERPLATE_PROFILE" "";
          Unix.putenv "BOILERPLATE_PROFILES"
            "{\"routine\":{\"provider\":\"local\",\"model\":\"model\",\"thinking\":\"off\"}}";
          Unix.putenv "BOILERPLATE_SUBAGENT_TIMEOUT" "10";
          let curl = Filename.concat directory "fake-curl" in
          write curl
            "#!/bin/sh\nout=\nwhile [ $# -gt 0 ]; do\n  case \"$1\" in\n    --output) out=$2; shift 2 ;;\n    *) shift ;;\n  esac\ndone\nprintf '%s' '{\"choices\":[{\"message\":{\"content\":\"ok\"}}]}' > \"$out\"\n";
          Unix.chmod curl 0o755;
          Unix.putenv "CURL" curl;
          let call profile =
            { Model.argument_error = None; Model.id = "call"; name = "subagent";
              arguments =
                `Assoc
                  ["tasks", `List [`String "task"];
                   "profile", `String profile] }
          in
          (match
             Tools.execute_with_models ~provider_model:"" ~models_path:config
               ~session_dir:directory ~id:"parent" ~call:(call "missing")
           with
           | Error error -> assert (contains error "unknown model profile")
           | Ok _ -> failwith "unknown subagent profile was accepted");
          let schema = Yojson.Basic.to_string Tools.subagent_schema in
          assert (contains schema "\"profile\"");
          assert (contains schema "\"thinking\"");
          (match
             Tools.execute_with_models ~provider_model:"local/model" ~models_path:config
               ~session_dir:directory ~id:"parent" ~call:(call "BAD!!")
           with
           | Error error -> assert (contains error "invalid profile name")
           | Ok _ -> failwith "invalid subagent profile was accepted");
          (match
             Tools.execute_with_models ~provider_model:"local/model" ~models_path:config
               ~session_dir:directory ~id:"parent" ~call:(call "missing")
           with
           | Error error -> assert (contains error "unknown model profile")
           | Ok _ -> failwith "unknown subagent profile was accepted");
          let output =
            ok
              (Tools.execute_with_models ~provider_model:"local/model"
                 ~models_path:config ~session_dir:directory ~id:"parent"
                 ~call:(call "routine"))
          in
          assert (contains output.Tool.stdout "ok")))

let test_skill_schemas () =
  let names =
    List.map
      (fun schema ->
        match json_field "function" schema with
        | Some function_json -> json_string_field "name" function_json
        | None -> failwith "tool schema has no function")
      Tools.schemas
  in
  assert
    (names =
       ["shell"; "process"; "read_file"; "view_image"; "write_file"; "edit_file"; "search_files";
        "web_search"; "fetch_content"; "subagent"; "skill_list"; "skill_read";
        "memory_read"; "memory_write"; "memory_edit"; "memory_forget";
        "memory_delete"; "scratchpad"; "todo"; "memory_search";
        "session_list"; "session_search"; "session_read"; "state";
        "compact_context"]);
  let parameters schema =
    match json_field "function" schema with
    | Some function_json -> (
      match json_field "parameters" function_json with
      | Some parameters -> parameters
      | None -> failwith "parameters are missing")
    | None -> failwith "function is missing"
  in
  assert (json_list_field "required" (parameters Tools.skill_list_schema) = []);
  assert (json_list_field "required" (parameters Tools.skill_read_schema) =
            [`String "name"])

let test_skill_tools () =
  with_temp_dir (fun directory ->
      let root = Filename.concat directory "skills" in
      Unix.mkdir root 0o755;
      let demo = Filename.concat root "demo" in
      Unix.mkdir demo 0o755;
      write (Filename.concat demo "SKILL.md")
        "---\nname: demo\ndescription: Demo skill\n---\nDemo instructions.\n";
      let references = Filename.concat demo "references" in
      Unix.mkdir references 0o755;
      write (Filename.concat references "ref.txt") "reference text";
      let invalid = Filename.concat root "Invalid" in
      Unix.mkdir invalid 0o755;
      write (Filename.concat invalid "SKILL.md")
        "---\nname: Invalid\ndescription: Invalid skill\n---\n";
      with_env "BOILERPLATE_SKILLS" (Some root) (fun () ->
          let list_output =
            ok
              (Tools.execute ~session_dir:directory ~id:"skills"
                 ~call:(call "skill_list" (`Assoc [])))
          in
          assert (list_output.Tool.exit_code = 0);
          assert (contains list_output.Tool.stdout "## Skills");
          assert (contains list_output.Tool.stdout "- demo: Demo skill");
          assert (contains list_output.Tool.stdout "Diagnostics:");
          assert (contains list_output.Tool.stdout "Invalid:");
          let read_output =
            ok
              (Tools.execute ~session_dir:directory ~id:"skills"
                 ~call:(call "skill_read" (`Assoc ["name", `String "demo"])))
          in
          assert (contains read_output.Tool.stdout "Demo instructions.");
          let resource_output =
            ok
              (Tools.execute ~session_dir:directory ~id:"skills"
                 ~call:(call "skill_read"
                          (`Assoc ["name", `String "demo";
                                   "path", `String "references/ref.txt"])))
          in
          assert (resource_output.Tool.stdout = "reference text");
          expect_error "name must be a string"
            (Tools.execute ~session_dir:directory ~id:"skills"
               ~call:(call "skill_read" (`Assoc [])));
          expect_error "traversal"
            (Tools.execute ~session_dir:directory ~id:"skills"
               ~call:(call "skill_read"
                        (`Assoc ["name", `String "demo";
                                 "path", `String "../secret"])))))

let test_skill_resource_warnings () =
  with_temp_dir (fun directory ->
      let root = Filename.concat directory "skills" in
      Unix.mkdir root 0o755;
      let demo = Filename.concat root "demo" in
      Unix.mkdir demo 0o755;
      write (Filename.concat demo "SKILL.md")
        "---\nname: demo\ndescription: Demo skill\n---\nThe companion WRITING.md and SHARED.md are missing. See [missing-link](missing-link.md#section) and `missing-code.txt`.\n";
      with_env "BOILERPLATE_SKILLS" (Some root) (fun () ->
          let read_skill () =
            ok
              (Tools.execute ~session_dir:directory ~id:"skills"
                 ~call:(call "skill_read" (`Assoc ["name", `String "demo"])))
          in
          let output = (read_skill ()).Tool.stdout in
          assert (contains output "Incomplete skill resources:");
          assert (contains output "WRITING.md");
          assert (contains output "SHARED.md");
          assert (contains output "missing-link.md");
          assert (contains output "missing-code.txt");
          List.iter
            (fun name -> write (Filename.concat demo name) "restored")
            ["WRITING.md"; "SHARED.md"; "missing-link.md"; "missing-code.txt"];
          let restored = (read_skill ()).Tool.stdout in
          assert (not (contains restored "Incomplete skill resources:"))))

let test_state_tool () =
  with_temp_dir (fun directory ->
      ignore
        (ok
           (Boilerplate.Store.create ~session_dir:directory ~id:"state-demo"
              ~cwd:"/tmp/work"));
      ignore
        (ok
           (Boilerplate.Store.append_message ~session_dir:directory
              ~id:"state-demo" ~role:"user" ~text:"Inspect state"));
      let output =
        ok
          (Tools.execute ~session_dir:directory ~id:"state-demo"
             ~call:(call "state" (`Assoc [])))
      in
      let json = Yojson.Basic.from_string output.Tool.stdout in
      assert (json_string_field "sessionId" json = "state-demo");
      assert (json_string_field "sessionName" json = "Inspect state");
      assert (json_field "contextMessages" json = Some (`Int 1));
      assert (json_field "contextCompacted" json = Some (`Bool false));
      assert (json_field "credentialsGranted" json = Some (`Bool false));
      assert
        (match json_field "network" json with
         | Some network -> json_string_field "mode" network <> ""
         | None -> false);
      assert
        (match json_field "mounts" json with
         | Some (`List mounts) ->
           List.exists
             (fun mount -> json_string_field "path" mount = "/workspace")
             mounts
         | _ -> false);
      assert
        (match json_field "rerank" json with
         | Some rerank -> json_string_field "validity" rerank <> ""
         | None -> false);
      let metadata =
        { Boilerplate.Model_profile.provider = "local"; model_id = "model";
          profile = Some "routine"; thinking = "high" }
      in
      let usage =
        { Boilerplate.Model.prompt_tokens = Some 10;
          completion_tokens = Some 5; total_tokens = Some 15;
          cached_prompt_tokens = Some 1; cache_creation_tokens = Some 0; cost = None }
      in
      let projected =
        ok
          (Boilerplate.State_snapshot.project ~metadata ~usage ~model_calls:2
             ~session_dir:directory ~id:"state-demo" ())
      in
      assert
        (match json_field "model" projected with
         | Some model ->
           json_string_field "provider" model = "local"
           && json_string_field "modelId" model = "model"
         | None -> false);
      assert (json_string_field "profile" projected = "routine");
      assert (json_string_field "thinking" projected = "high");
      assert (json_field "modelCalls" projected = Some (`Int 2));
      assert
        (match json_field "usage" projected with
         | Some usage -> json_field "totalTokens" usage = Some (`Int 15)
         | None -> false))

let test_state_secrets_and_mount_errors () =
  with_temp_dir (fun directory ->
      ignore
        (ok
           (Boilerplate.Store.create ~session_dir:directory ~id:"state-runtime"
              ~cwd:"/tmp/work"));
      let secret = Test_support.project_file "dune-project" in
      let secrets =
        Yojson.Basic.to_string (`List [`String secret])
      in
      with_envs
        [ ("BOILERPLATE_PROJECT_DIR", None);
          ("BOILERPLATE_PROJECT_READ_ONLY", None);
          ("BOILERPLATE_SANDBOX_NETWORK", Some "lan");
          ("BOILERPLATE_SANDBOX_SECRETS_MOUNTS", Some secrets);
          ("BOILERPLATE_SANDBOX_READ_ONLY_MOUNTS", Some "[]");
          ("BOILERPLATE_SANDBOX_READ_WRITE_MOUNTS", Some "[]");
          ("BOILERPLATE_SANDBOX_PATH_PREPEND", Some "[]");
          ("BOILERPLATE_DOCS_DIR", None) ]
        (fun () ->
          let projected =
            ok
              (Boilerplate.State_snapshot.project ~session_dir:directory
                 ~id:"state-runtime" ())
          in
          assert (json_field "valid" projected = Some (`Bool true));
          let mounts =
            match json_field "mounts" projected with
            | Some (`List mounts) -> mounts
            | _ -> failwith "state has no mounts array"
          in
          let entry =
            match
              List.find_opt
                (fun mount -> json_string_field "path" mount = Unix.realpath secret)
                mounts
            with
            | Some entry -> entry
            | None -> failwith "secrets mount is missing from state"
          in
          assert (json_string_field "kind" entry = "secrets");
          assert (json_string_field "source" entry = "secrets");
          assert (json_string_field "access" entry = "read-only");
          assert (json_field "readOnly" entry = Some (`Bool true));
          with_env "BOILERPLATE_SANDBOX_READ_ONLY_MOUNTS"
            (Some "[\"/definitely/missing/boilerplate-state-mount\"]")
            (fun () ->
              let invalid =
                ok
                  (Boilerplate.State_snapshot.project ~session_dir:directory
                     ~id:"state-runtime" ())
              in
              assert (json_field "valid" invalid = Some (`Bool false));
              match json_field "error" invalid with
              | Some (`String error) ->
                assert (contains error "boilerplate-state-mount")
              | _ -> failwith "state has no mount error")))

let validation_tool_env ~block validator f =
  let json =
    `Assoc
      [ "reject",
        `Assoc
          [ "block", `Bool block;
            "extensions", `List [ `String ".txt" ];
            "command", `List [ `String validator; `String "{file}" ] ] ]
    |> Yojson.Basic.to_string
  in
  with_env "BOILERPLATE_VALIDATION" (Some json) f

let validation_reject_script directory =
  let path = Filename.concat directory "validation-reject.sh" in
  write path "#!/bin/sh\nprintf 'validation diagnostic\\n' >&2\nexit 9\n";
  Unix.chmod path 0o755;
  path

let without_project f =
  with_envs
    [ ("BOILERPLATE_PROJECT_DIR", None);
      ("BOILERPLATE_PROJECT_READ_ONLY", None) ]
    f

let test_validation_write_blocking () =
  with_temp_dir (fun directory ->
    let id = "validation-write-block" in
    let workspace = make_workspace directory id in
    with_fake_sandbox directory (fun () ->
      without_project (fun () ->
        let validator = validation_reject_script directory in
        let target = Filename.concat workspace "note.txt" in
        let result =
          validation_tool_env ~block:true validator (fun () ->
            Tools.execute ~session_dir:directory ~id
              ~call:
                (call "write_file"
                   (`Assoc
                      [ "path", `String "note.txt";
                        "content", `String "rejected" ])))
        in
        (match result with
         | Error error -> assert (contains error "validation reject failed")
         | Ok _ -> failwith "blocking write validation was ignored");
        assert (not (Sys.file_exists target))
      )
    )
  )

let test_validation_edit_blocking () =
  with_temp_dir (fun directory ->
    let id = "validation-edit-block" in
    let workspace = make_workspace directory id in
    let target = Filename.concat workspace "note.txt" in
    write target "old";
    without_project (fun () ->
      let validator = validation_reject_script directory in
      let result =
        validation_tool_env ~block:true validator (fun () ->
          edit ~session_dir:directory ~id
            (`Assoc
               [ "path", `String "note.txt"; "oldText", `String "old";
                 "newText", `String "new" ]))
      in
      (match result with
       | Error error -> assert (contains error "validation reject failed")
       | Ok _ -> failwith "blocking edit validation was ignored");
      assert (read target = "old")
    )
  )

let test_validation_write_warning () =
  with_temp_dir (fun directory ->
    let id = "validation-write-warning" in
    let workspace = make_workspace directory id in
    with_fake_sandbox directory (fun () ->
      without_project (fun () ->
        let validator = validation_reject_script directory in
        let result =
          validation_tool_env ~block:false validator (fun () ->
            Tools.execute ~session_dir:directory ~id
              ~call:
                (call "write_file"
                   (`Assoc
                      [ "path", `String "note.txt";
                        "content", `String "accepted" ])))
        in
        let output = ok result in
        assert (output.Tool.exit_code = 0);
        assert
          (contains output.Tool.stdout
             "validation warning reject: validation diagnostic");
        assert (read (Filename.concat workspace "note.txt") = "accepted")
      )
    )
  )

let test_validation_write_warning_does_not_echo_content () =
  with_temp_dir (fun directory ->
    let id = "validation-write-no-echo" in
    let workspace = make_workspace directory id in
    with_fake_sandbox directory (fun () ->
      without_project (fun () ->
        let validator = Filename.concat directory "validation-echo.sh" in
        write validator "#!/bin/sh\nprintf 'secret-body\\n' >&2\nexit 9\n";
        Unix.chmod validator 0o755;
        let result =
          validation_tool_env ~block:false validator (fun () ->
            Tools.execute ~session_dir:directory ~id
              ~call:
                (call "write_file"
                   (`Assoc
                      ["path", `String "note.txt"; "content", `String "secret-body"])))
        in
        let output = ok result in
        assert (contains output.Tool.stdout "validation warning");
        assert (not (contains output.Tool.stdout "secret-body"));
        assert (not (contains output.Tool.stderr "secret-body"));
        assert (read (Filename.concat workspace "note.txt") = "secret-body"))))

let test_validation_edit_warning_preserves_lint () =
  with_temp_dir (fun directory ->
    let id = "validation-edit-warning" in
    let workspace = make_workspace directory id in
    let target = Filename.concat workspace "note.txt" in
    write target "old";
    with_fake_sandbox directory (fun () ->
      without_project (fun () ->
        let validator = validation_reject_script directory in
        let result =
          validation_tool_env ~block:false validator (fun () ->
            edit ~session_dir:directory ~id
              (`Assoc
                 [ "path", `String "note.txt"; "oldText", `String "old";
                   "newText", `String "new"; "lint", `String "printf lint-output" ]))
        in
        let output = ok result in
        assert (contains output.Tool.stdout "edited note.txt");
        assert
          (contains output.Tool.stdout
             "validation warning reject: validation diagnostic");
        assert (contains output.Tool.stdout "lint: lint-output");
        assert (read target = "new")
      )
    )
  )

let () =
  test_state_tool ();
  test_state_secrets_and_mount_errors ();
  test_skill_schemas ();
  test_skill_tools ();
  test_skill_resource_warnings ();
  test_subagent_timeout_argument_validation ();
  test_subagent_profile_validation ();
  test_output_text ();
  test_path_and_array_validation ();
  test_docs_path_alias ();
  test_results_path_alias ();
  test_results_pointer_read_exempt ();
  test_search_schema ();
  test_search_default_argv ();
  test_search_regex ();
  test_search_modes ();
  test_search_context_and_glob ();
  test_search_max_columns ();
  test_search_pagination ();
  test_search_pagination_does_not_hide_matches_in_one_file ();
  test_search_no_match_exit_status ();
  test_search_invalid_arguments ();
  test_read_file_schema_paging ();
  test_read_file_paging ();
  test_read_file_paging_errors ();
  test_read_file_byte_paging ();
  test_read_file_invalid_utf8_byte_page ();
  test_read_file_hidden_unicode_byte_boundary ();
  test_read_file_hidden_unicode_line_page_offsets ();
  test_read_file_hidden_unicode_large_file_pages ();
  test_tool_output_formatter_strips_tag_block ();
  test_tool_error_strips_and_reports_tag_block ();
  test_hidden_unicode_write_and_edit ();
  test_read_file_repeat_whole_stub ();
  test_read_file_repeat_line_range_stub ();
  test_read_file_repeat_byte_range_stub ();
  test_read_file_repeat_symlink_target ();
  test_read_file_compaction_reset ();
  test_read_file_resume_reset ();
  test_large_output_offload ();
  test_large_output_offload_detailed ();
  test_large_output_save_failure ();
  test_shell_uses_bash ();
  test_small_output_unchanged ();
  test_output_threshold_boundary ();
  test_output_threshold_utf8_boundary ();
  test_dot_path_components ();
  test_file_tools ();
  test_file_tools_absolute_write_line_count ();
  test_file_tools_mounted_roots ();
  test_file_tools_overlapping_mounts ();
  test_edit_file_read_only_project_with_mount ();
  test_project_file_tools ();
  test_validation_write_blocking ();
  test_validation_edit_blocking ();
  test_validation_write_warning ();
  test_validation_write_warning_does_not_echo_content ();
  test_validation_edit_warning_preserves_lint ();
  test_edit_file_schema ();
  test_edit_file_unique_replace ();
  test_edit_file_rejects_ambiguous_replacement ();
  test_edit_file_rejects_missing_old_text ();
  test_edit_file_recovery_near_match ();
  test_edit_file_recovery_ambiguous ();
  test_edit_file_recovery_mixed_ambiguous ();
  test_edit_file_recovery_preserves_blank_edges ();
  test_edit_file_recovery_leading_blank_edges_respect_window ();
  test_edit_file_recovery_generic_short_search ();
  test_edit_file_recovery_budget ();
  test_edit_file_recovery_payload_cap ();
  test_edit_file_rejects_empty_old_text ();
  test_edit_file_replace_all ();
  test_edit_file_deletes_text ();
  test_edit_file_rejects_unsafe_paths ();
  test_edit_file_rejects_non_regular_and_missing_files ();
  test_edit_file_preserves_permissions ();
  test_edit_file_accepts_aliases ();
  test_edit_file_rejects_wrong_optional_types ();
  test_edit_file_rejects_oversized_files ();
  test_edit_file_project_read_write ();
  test_edit_file_project_root_allows_nested_paths ();
  test_edit_file_project_without_workspace ();
  test_edit_file_allows_nested_session_paths ();
  test_edit_file_project_read_only ();
  test_edit_file_project_rejects_unsafe_paths ();
  test_edit_file_lint_success ();
  test_edit_file_lint_uses_bash ();
  test_edit_file_lint_failure_keeps_edit ();
  test_edit_file_lint_execution_error_keeps_edit ();
  test_web_search_schema ();
  Test_support.run_isolated test_web_search_provider_validation;
  test_web_search_input_conflicts ();
  test_fetch_retained_content ();
  test_fetch_retained_content_errors ();
  test_tool_timeout_override ();
  print_endline "before validation";
  test_persistent_process_validation ();
  print_endline "before lifecycle";
  test_persistent_process_lifecycle ();
  print_endline "before eviction";
  test_persistent_process_evicts_terminal_entries ();
  test_persistent_process_failed_start_preserves_terminal_entries ();
  print_endline "before ordering";
  test_persistent_process_signals_group_before_reaping ();
  print_endline "before drain";
  test_persistent_process_terminal_drain_is_bounded ();
  print_endline "before watcher";
  test_persistent_process_watcher_recovers_from_exception ();
  print_endline "before running output";
  test_persistent_process_running_output_snapshot_after_watcher_exception ();
  print_endline "before output bound";
  test_persistent_process_output_bound ();
  test_subagent_schema_allowlist_and_summary ();
  test_memory_recall_schemas ();
  test_memory_recall_dispatch ();
  test_default_capability ();
  test_combined_search_details_grouping ();
  test_combined_search_details_fetch_attribution ();
  test_combined_search_details_legacy_duplicate_url ();
  test_single_search_details_shape ();
  print_endline "test_tools: ok"
