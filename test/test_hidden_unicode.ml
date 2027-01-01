module Hidden_unicode = Boilerplate.Hidden_unicode
module Jsonl = Boilerplate.Jsonl
module Tool = Boilerplate.Tool

let contains text fragment =
  let length = String.length fragment in
  let rec loop index =
    index + length <= String.length text
    && (String.sub text index length = fragment || loop (index + 1))
  in
  loop 0

let test_tag_block_is_stripped_without_decoding () =
  (* U+E004F U+E004B is a benign two-character marker, written as bytes. *)
  let payload = "\xF3\xA0\x81\x8F\xF3\xA0\x81\x8B" in
  let input = "before" ^ payload ^ "after" in
  let output, report = Hidden_unicode.clean input in
  assert (output = "beforeafter");
  assert (List.length report.Hidden_unicode.findings = 2);
  assert
    (List.map
       (fun finding ->
         finding.Hidden_unicode.class_, finding.Hidden_unicode.offset)
       report.Hidden_unicode.findings
     = [ Hidden_unicode.Tag_block, 6; Hidden_unicode.Tag_block, 10 ]);
  let diagnostic = Hidden_unicode.summary report in
  assert (contains diagnostic "tag-block count=2 offsets=6,10");
  assert (contains diagnostic "U+E004F");
  assert (not (contains diagnostic "before"));
  assert (not (contains diagnostic "after"))

let test_other_invisible_classes_warn_only () =
  let input = "A\xE2\x80\x8B\xC2\xAD\xEF\xBB\xBF\x01Z" in
  let output, report = Hidden_unicode.clean input in
  assert (output = input);
  let actual =
    List.map
      (fun finding ->
        finding.Hidden_unicode.class_, finding.Hidden_unicode.offset)
      report.Hidden_unicode.findings
  in
  assert
    (actual =
       [ Hidden_unicode.Zero_width, 1;
         Hidden_unicode.Soft_hyphen, 4;
         Hidden_unicode.Bom, 6;
         Hidden_unicode.Control, 9 ]);
  let diagnostic = Hidden_unicode.summary report in
  assert (contains diagnostic "warn zero-width count=1 offsets=1");
  assert (contains diagnostic "warn soft-hyphen count=1 offsets=4");
  assert (contains diagnostic "warn BOM count=1 offsets=6");
  assert (contains diagnostic "warn control count=1 offsets=9")

let test_bidi_and_clean_unicode () =
  let bidi = "X\xE2\x80\xAEZ" in
  let output, report = Hidden_unicode.clean bidi in
  assert (output = bidi);
  assert (List.length report.Hidden_unicode.findings = 1);
  assert
    ((List.hd report.Hidden_unicode.findings).Hidden_unicode.class_
     = Hidden_unicode.Bidi);
  let legitimate = "\xC3\xA9 \xE4\xB8\xAD \xE2\x94\x80 \xCE\xA3" in
  let output, report = Hidden_unicode.clean legitimate in
  assert (output = legitimate);
  assert (report.Hidden_unicode.findings = []);
  let plain = "tab\tline\ncarriage\r" in
  let output, report = Hidden_unicode.clean plain in
  assert (output = plain);
  assert (report.Hidden_unicode.findings = [])

let test_combine_json_counts_literal_and_escaped_once () =
  let literal_zero_width = "\xE2\x80\x8B" in
  let literal_tag_block = "\xF3\xA0\x81\x8F" in
  let raw =
    "{\"text\":\"" ^ literal_zero_width ^ literal_tag_block
    ^ "\\u200B\\uDB40\\uDC4F\"}"
  in
  let cleaned, raw_report = Hidden_unicode.clean raw in
  let json = Yojson.Basic.from_string cleaned in
  let _, decoded_report = Hidden_unicode.clean_json json in
  let report = Hidden_unicode.combine_json raw_report decoded_report in
  assert (List.assoc Hidden_unicode.Zero_width report.Hidden_unicode.class_counts = 2);
  assert (List.assoc Hidden_unicode.Tag_block report.Hidden_unicode.class_counts = 2)

let test_summary_append_is_idempotent () =
  let payload = "\xF3\xA0\x81\x8F" in
  let _, report = Hidden_unicode.clean payload in
  let once = Hidden_unicode.append_summary "body" report in
  let twice = Hidden_unicode.append_summary once report in
  assert (twice = once)

let test_json_and_offsets () =
  let payload = "\xF3\xA0\x81\x8F" in
  let json = `Assoc [ "nested", `List [ `String ("x" ^ payload ^ "y") ] ] in
  let cleaned, report = Hidden_unicode.clean_json json in
  assert (cleaned = `Assoc [ "nested", `List [ `String "xy" ] ]);
  assert (List.length report.Hidden_unicode.findings = 1);
  let shifted = Hidden_unicode.offset_report 20 report in
  assert
    ((List.hd shifted.Hidden_unicode.findings).Hidden_unicode.offset = 21)

let test_invalid_utf8_is_replaced () =
  let invalid = "a\xC1\x80b" in
  let output, _ = Hidden_unicode.clean invalid in
  assert (output = "a\xEF\xBF\xBD\xEF\xBF\xBDb");
  let encoded = Jsonl.encode (`String invalid) in
  assert (encoded = "\"a\xEF\xBF\xBD\xEF\xBF\xBDb\"\n");
  let page, _ = Hidden_unicode.clean_range invalid ~offset:1 ~limit:2 in
  assert (page = "\xEF\xBF\xBD\xEF\xBF\xBD")

let test_range_replaces_split_utf8_character () =
  let input = "\xC2\x80" in
  let page, _ = Hidden_unicode.clean_range input ~offset:0 ~limit:1 in
  assert (page = "\xEF\xBF\xBD");
  let page, _ = Hidden_unicode.clean_range input ~offset:1 ~limit:1 in
  assert (page = "\xEF\xBF\xBD");
  let page, _ = Hidden_unicode.clean_range input ~offset:0 ~limit:2 in
  assert (page = input);
  let input = "\xF0\x9F\x98\x80" in
  List.iter
    (fun (offset, limit) ->
      let page, _ = Hidden_unicode.clean_range input ~offset ~limit in
      assert (page = "\xEF\xBF\xBD"))
    [0, 2; 1, 2; 2, 2; 3, 1];
  let page, _ = Hidden_unicode.clean_range input ~offset:0 ~limit:4 in
  assert (page = input)

let test_range_handles_split_tag_sequence () =
  let payload = "\xF3\xA0\x81\x8F" in
  let input = "abc" ^ payload ^ "def" in
  let page, report = Hidden_unicode.clean_range input ~offset:4 ~limit:2 in
  assert (page = "");
  assert (List.length report.Hidden_unicode.findings = 1);
  assert
    ((List.hd report.Hidden_unicode.findings).Hidden_unicode.offset = 3);
  let page, report = Hidden_unicode.clean_range input ~offset:7 ~limit:3 in
  assert (page = "def");
  assert (report.Hidden_unicode.findings = []);
  let page, report = Hidden_unicode.clean_range input ~offset:4 ~limit:0 in
  assert (page = "");
  assert (report.Hidden_unicode.findings = [])

let test_combined_report_labels_stream_coordinates () =
  let payload = "\xF3\xA0\x81\x8F" in
  let output =
    { Tool.stdout = payload; stderr = "\xE2\x80\x8B";
      exit_code = 0; truncated = false }
  in
  let _, report = Hidden_unicode.clean_tool_output_with_report output in
  let diagnostic = Hidden_unicode.summary report in
  assert (contains diagnostic "stdout:");
  assert (contains diagnostic "stderr:")

let test_combined_report_labels_json_field_coordinates () =
  let payload = "\xF3\xA0\x81\x8F" in
  let _, field_report = Hidden_unicode.clean_json (`String payload) in
  let output =
    { Tool.stdout = payload; stderr = ""; exit_code = 0; truncated = false }
  in
  let _, stream_report = Hidden_unicode.clean_tool_output_with_report output in
  let diagnostic =
    Hidden_unicode.summary (Hidden_unicode.combine field_report stream_report)
  in
  assert (contains diagnostic "json-field:");
  assert (contains diagnostic "stdout:")

let test_combined_report_is_bounded_without_losing_count () =
  let payload = "\xF3\xA0\x81\x8F" in
  let _, one = Hidden_unicode.clean payload in
  let report =
    List.fold_left
      (fun combined _ -> Hidden_unicode.combine combined one)
      Hidden_unicode.empty (List.init 75 (fun _ -> ()))
  in
  assert (List.length report.Hidden_unicode.findings <= 64);
  assert (contains (Hidden_unicode.summary report) "tag-block count=75")

let test_capped_report_retains_dropped_coordinate_labels () =
  let payload = "\xF3\xA0\x81\x8F" in
  let _, first =
    Hidden_unicode.clean ~coordinate:"first"
      (String.concat "" (List.init 64 (fun _ -> payload)))
  in
  let _, second = Hidden_unicode.clean ~coordinate:"second" payload in
  let report = Hidden_unicode.combine first second in
  let diagnostic = Hidden_unicode.summary report in
  assert (List.length report.Hidden_unicode.findings = 64);
  assert (contains diagnostic "tag-block count=65");
  assert (contains diagnostic "first:");
  assert (contains diagnostic "second:")

let () =
  test_tag_block_is_stripped_without_decoding ();
  test_other_invisible_classes_warn_only ();
  test_combine_json_counts_literal_and_escaped_once ();
  test_bidi_and_clean_unicode ();
  test_summary_append_is_idempotent ();
  test_json_and_offsets ();
  test_invalid_utf8_is_replaced ();
  test_range_replaces_split_utf8_character ();
  test_range_handles_split_tag_sequence ();
  test_combined_report_labels_stream_coordinates ();
  test_combined_report_labels_json_field_coordinates ();
  test_combined_report_is_bounded_without_losing_count ();
  test_capped_report_retains_dropped_coordinate_labels ();
  print_endline "test_hidden_unicode: ok"
