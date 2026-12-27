module Image = Boilerplate.Image
module Content = Boilerplate.Content
module Model = Boilerplate.Model
module Context = Boilerplate.Context
module Session = Boilerplate.Session
module Compaction = Boilerplate.Compaction
module View = Boilerplate.View
module Agent_loop = Boilerplate.Agent_loop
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

let expect_error result fragment =
  match result with
  | Error error -> assert (contains error fragment)
  | Ok _ -> failwith ("expected Error containing: " ^ fragment)

let rec remove_tree path =
  if (Unix.lstat path).Unix.st_kind = Unix.S_DIR then (
    Array.iter (fun name -> remove_tree (Filename.concat path name)) (Sys.readdir path);
    Unix.rmdir path)
  else Sys.remove path

let with_temp_dir f =
  let path = Filename.temp_file "boilerplate-image-test" "" in
  Sys.remove path;
  Unix.mkdir path 0o755;
  Fun.protect ~finally:(fun () -> remove_tree path) (fun () -> f path)

let write path text =
  let channel = open_out_bin path in
  Fun.protect ~finally:(fun () -> close_out channel) (fun () -> output_string channel text)

let png_raw = "\137PNG\013\010\026\010pixel"
let jpeg_raw = "\255\216\255\224jpeg"
let webp_raw = "RIFF\004\000\000\000WEBPwebp"
let gif_raw = "GIF89apixel"

let image ?(raw = png_raw) mime_type =
  ok (Image.validate ~mime_type ~data:(Image.encode_base64 raw))

let test_base64_and_sniffing () =
  let raw = "\000\001\002\253\254\255binary" in
  assert (ok (Image.decode_base64 (Image.encode_base64 raw)) = raw);
  assert (ok (Image.decode_base64 "AA==") = "\000");
  expect_error (Image.decode_base64 "") "must not be empty";
  expect_error (Image.decode_base64 "A") "multiple of four";
  expect_error (Image.decode_base64 "!!!!") "invalid character";
  expect_error (Image.decode_base64 "AA=A") "padding";
  expect_error (Image.decode_base64 "A===") "padding is only allowed at the end";
  expect_error (Image.decode_base64 "====") "padding is only allowed at the end";
  expect_error (Image.decode_base64 "AB==") "canonical";
  expect_error (Image.decode_base64 (String.make (Image.max_base64_bytes + 4) 'A'))
    "exceeds";
  assert (ok (Image.sniff_mime png_raw) = "image/png");
  assert (ok (Image.sniff_mime jpeg_raw) = "image/jpeg");
  assert (ok (Image.sniff_mime webp_raw) = "image/webp");
  assert (ok (Image.sniff_mime gif_raw) = "image/gif");
  expect_error (Image.sniff_mime "not an image") "unsupported image format";
  expect_error (Image.sniff_mime "") "must not be empty";
  expect_error (Image.sniff_mime (String.make (Image.max_raw_bytes + 1) 'x')) "exceeds";
  assert ((image "image/jpeg" ~raw:jpeg_raw).Image.byte_size = String.length jpeg_raw);
  assert ((image "image/webp" ~raw:webp_raw).Image.mime_type = "image/webp");
  assert ((image "image/gif" ~raw:gif_raw).Image.mime_type = "image/gif");
  expect_error (Image.validate ~mime_type:"image/png" ~data:(Image.encode_base64 jpeg_raw))
    "does not match";
  expect_error (Image.validate ~mime_type:"image/tiff" ~data:"AA==") "unsupported image MIME"

let test_json_placeholder_and_limits () =
  let image = image "image/png" in
  let json = Image.to_json image in
  assert (ok (Image.of_json json) = image);
  assert (Image.data_uri image =
            "data:image/png;base64," ^ Image.encode_base64 png_raw);
  assert (contains (Image.placeholder image) "image/png");
  assert (not (contains (Image.placeholder image) image.Image.data));
  expect_error (Image.of_json (`Assoc ["type", `String "image"; "src", `String "x"]))
    "unknown fields";
  expect_error (Image.of_json (`Assoc ["type", `String "image";
                                      "mimeType", `String "image/png"])) "string data";
  let content count = `List (List.init count (fun _ -> Image.to_json image)) in
  assert (ok (Image.validate_content (`String "old")) = 0);
  expect_error (Image.validate_content (`Int 1)) "string or an array";
  expect_error (Image.validate_message_content ~role:"user" (`Assoc []))
    "string or an array";
  assert (ok (Image.validate_custom_content (`Assoc ["legacy", `Int 1])) = 0);
  assert (ok (Image.validate_custom_content `Null) = 0);
  expect_error
    (Image.validate_custom_content (`List [Image.to_json image]))
    "image content";
  assert (ok (Image.validate_content (content 4)) = 4);
  expect_error (Image.validate_content (content 5)) "exceeds 4 images";
  expect_error
    (Image.validate_request ~supports_images:true
       [("user", content 4); ("user", content 4); ("user", content 1)])
    "exceeds 8 images";
  expect_error (Image.validate_request ~supports_images:false [("user", content 1)])
    "does not support image input";
  ok
    (Image.validate_request ~supports_images:true
       [("user", content 4); ("user", content 4)]);
  let invalid_content = `Assoc ["legacy", `Int 1] in
  expect_error
    (Image.validate_request ~supports_images:false
       [("user", `String "text"); ("user", invalid_content)])
    "string or an array"

let test_confined_file_loading () =
  with_temp_dir (fun directory ->
      let root = Filename.concat directory "root" in
      Unix.mkdir root 0o755;
      let outside = Filename.concat directory "outside.png" in
      write outside png_raw;
      let inside = Filename.concat root "inside.png" in
      write inside png_raw;
      let loaded = ok (Image.load_path ~root ~relative_only:true "inside.png") in
      assert (loaded.Image.byte_size = String.length png_raw);
      let absolute = ok (Image.load_path ~root ~relative_only:false inside) in
      assert (absolute.Image.mime_type = "image/png");
      expect_error (Image.load_path ~root ~relative_only:true inside) "relative path";
      expect_error (Image.load_path ~root ~relative_only:false outside) "escapes";
      expect_error (Image.load_path ~root ~relative_only:true "../outside.png") "traversal";
      expect_error (Image.load_path ~root ~relative_only:true ".") "regular file";
      let link = Filename.concat root "link.png" in
      Unix.symlink outside link;
      expect_error (Image.load_path ~root ~relative_only:true "link.png") "escapes";
      let unsupported = Filename.concat root "note.txt" in
      write unsupported "plain text";
      expect_error (Image.load_path ~root ~relative_only:true "note.txt") "unsupported";
      let huge = Filename.concat root "huge.png" in
      write huge (png_raw ^ String.make Image.max_raw_bytes 'x');
      expect_error (Image.load_path ~root ~relative_only:true "huge.png") "exceeds";
      let sessions = Filename.concat root "sessions" in
      Unix.mkdir sessions 0o755;
      write (Filename.concat sessions "secret.png") png_raw;
      write (Filename.concat root "visible.png") png_raw;
      Unix.symlink (Filename.concat sessions "secret.png")
        (Filename.concat root "session-link.png");
      assert
        (ok
           (Image.load_path ~root ~relative_only:true "sessions/secret.png")
         = loaded);
      assert
        (ok (Image.load_path ~root ~relative_only:true "session-link.png") = loaded);
      assert
        (ok (Image.load_path ~root ~relative_only:true "visible.png") = loaded);
      ())

let registry_with_input directory input =
  let path = Filename.concat directory "models.json" in
  let input_field =
    match input with
    | None -> ""
    | Some value -> ",\"input\":" ^ value
  in
  write path
    ("{\"providers\":{\"local\":{\"baseUrl\":\"http://127.0.0.1:9/v1\","
     ^ "\"apiKey\":\"local\",\"models\":[{\"id\":\"model\"" ^ input_field
     ^ "}]}}}");
  path

let message content =
  { Context.role = "user"; content; tool_call_id = None; tool_name = None;
    tool_calls = []; details = None; thinking = None }

let test_registry_and_model_serialization () =
  with_temp_dir (fun directory ->
      let missing = ok (Model.load ~path:(registry_with_input directory None)
                         ~provider_model:"local/model") in
      assert (not missing.Model.supports_images);
      let text = ok (Model.load ~path:(registry_with_input directory (Some "[\"text\"]"))
                       ~provider_model:"local/model") in
      assert (not text.Model.supports_images);
      let path = registry_with_input directory (Some "[\"text\",\"image\"]") in
      let config = ok (Model.load ~path ~provider_model:"local/model") in
      assert config.Model.supports_images;
      let image = image "image/png" in
      let content = Image.make_user_content ~text:"look" [image] in
      let request =
        ok (Model.request_json config [message content] [])
        |> Yojson.Basic.to_string
      in
      assert (contains request "\"type\":\"image_url\"");
      assert (contains request "data:image/png;base64,");
      assert (contains request "look");
      let old = ok (Model.request_json config [message (`String "old")] []) in
      assert (contains (Yojson.Basic.to_string old) "\"content\":\"old\"");
      let unsupported =
        ok (Model.load ~path:(registry_with_input directory (Some "[\"text\"]"))
              ~provider_model:"local/model")
      in
      expect_error (Model.request_json unsupported [message content] [])
        "does not support image input";
      let malformed_content =
        `List [`Assoc ["type", `String "image"]]
      in
      expect_error (Model.request_json config [message malformed_content] [])
        "mimeType";
      let bad_path = registry_with_input directory (Some "[\"video\"]") in
      expect_error (Model.load ~path:bad_path ~provider_model:"local/model") "unknown capability";
      let wrong_path = registry_with_input directory (Some "\"image\"") in
      expect_error (Model.load ~path:wrong_path ~provider_model:"local/model")
        "array of strings";
      let non_string_path = registry_with_input directory (Some "[1]") in
      expect_error (Model.load ~path:non_string_path ~provider_model:"local/model")
        "array of strings";
      let assistant_message =
        { (message content) with Context.role = "assistant" }
      in
      expect_error (Model.request_json config [assistant_message] [])
        "user message";
      let many_messages =
        List.init 3
          (fun _ ->
            message (`List (List.init 4 (fun _ -> Image.to_json image))))
      in
      expect_error (Model.request_json config many_messages []) "exceeds 8 images";
      ())

let jsonl_value json = { Jsonl.json = json; raw = ""; line = 1; offset = 0 }

let session_header () =
  jsonl_value
    (`Assoc ["type", `String "session"; "id", `String "s"; "version", `Int 3;
            "timestamp", `String "2026-01-01T00:00:00Z"])

let session_message id parent role content =
  jsonl_value
    (`Assoc ["type", `String "message"; "id", `String id;
            "parentId", (match parent with Some value -> `String value | None -> `Null);
            "timestamp", `String "2026-01-01T00:00:00Z";
            "message", `Assoc ["role", `String role; "content", content;
                               "timestamp", `Int 0]])

let test_projection_compaction_and_estimates () =
  let image = image ~raw:(png_raw ^ String.make 2048 'x') "image/png" in
  let content = Image.make_user_content ~text:"look" [image] in
  let session =
    ok
      (Session.parse_values
         [session_header ();
          session_message "a" None "user" content;
          session_message "b" (Some "a") "assistant" (`String "answer");
          session_message "c" (Some "b") "user" (`String "next")])
  in
  let messages = ok (Context.messages session) in
  let first = List.hd messages in
  let text = ok (Content.answer_text (`Assoc ["content", first.Context.content])) in
  assert (contains text "look");
  assert (contains text "[image: image/png");
  assert (not (contains text image.Image.data));
  let markdown = ok (View.render_markdown session) in
  assert (contains markdown "[image: image/png");
  assert (not (contains markdown image.Image.data));
  let plan = ok (Compaction.plan session ~keep_user_turns:0) in
  assert (contains plan.Compaction.summary "[image: image/png");
  assert (not (contains plan.Compaction.summary image.Image.data));
  let image_message = message content in
  let raw_estimate = (String.length (Yojson.Basic.to_string content) + 3) / 4 in
  assert (Agent_loop.estimate_tokens [image_message] < raw_estimate);
  let malformed =
    ok
      (Session.parse_values
         [session_header ();
          session_message "a" None "user"
            (`List [`Assoc ["type", `String "image"; "src", `String "x"]])])
  in
  expect_error (Context.messages malformed) "image content";
  let scalar =
    ok
      (Session.parse_values
         [session_header (); session_message "scalar" None "user" (`Int 1)])
  in
  expect_error (Context.messages scalar) "string or an array";
  let non_user_session =
    ok
      (Session.parse_values
         [session_header (); session_message "a" None "assistant" content])
  in
  expect_error (Context.messages non_user_session) "user messages";
  let safe = Content.display_content content |> Yojson.Basic.to_string in
  assert (contains safe "[image: image/png");
  assert (not (contains safe image.Image.data))

let () =
  test_base64_and_sniffing ();
  test_json_placeholder_and_limits ();
  test_confined_file_loading ();
  test_registry_and_model_serialization ();
  test_projection_compaction_and_estimates ();
  print_endline "test_image: ok"
