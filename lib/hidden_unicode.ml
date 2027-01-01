type finding_class =
  | Tag_block
  | Zero_width
  | Bidi
  | Soft_hyphen
  | Bom
  | Control

type finding = {
  class_ : finding_class;
  code_point : int;
  offset : int;
  coordinate : string;
}

type report = {
  findings : finding list;
  reversed_findings : finding list;
  class_counts : (finding_class * int) list;
  coordinate_counts : (string * finding_class * int) list;
}

let classes = [ Tag_block; Zero_width; Bidi; Soft_hyphen; Bom; Control ]
let max_findings = 64
let max_report_items = 8
let empty_counts = List.map (fun class_ -> class_, 0) classes
let empty =
  { findings = [];
    reversed_findings = [];
    class_counts = empty_counts;
    coordinate_counts = [] }

let in_range value first last = value >= first && value <= last

let classify code_point =
  if in_range code_point 0xE0000 0xE007F then Some Tag_block
  else if in_range code_point 0x200B 0x200F
          || in_range code_point 0x2060 0x2064
          || code_point = 0x180E
    then Some Zero_width
  else if in_range code_point 0x202A 0x202E
          || in_range code_point 0x2066 0x2069
    then Some Bidi
  else if code_point = 0x00AD then Some Soft_hyphen
  else if code_point = 0xFEFF then Some Bom
  else if
    (code_point <= 0x1F && not (List.mem code_point [ 0x09; 0x0A; 0x0D ]))
    || in_range code_point 0x7F 0x9F
  then Some Control
  else None

let take count values =
  let rec loop count acc = function
    | [] -> List.rev acc
    | _ when count = 0 -> List.rev acc
    | value :: rest -> loop (count - 1) (value :: acc) rest
  in
  loop count [] values

let add_coordinate_count counts coordinate class_ count =
  let rec loop acc = function
    | [] -> List.rev ((coordinate, class_, count) :: acc)
    | (other_coordinate, other_class, other_count) :: rest
      when other_coordinate = coordinate && other_class = class_ ->
      List.rev_append acc
        ((other_coordinate, other_class, other_count + count) :: rest)
    | item :: rest -> loop (item :: acc) rest
  in
  loop [] counts

let make_report reversed_findings class_counts coordinate_counts =
  { findings = List.rev reversed_findings;
    reversed_findings;
    class_counts;
    coordinate_counts }

type report_builder = {
  mutable reversed_findings : finding list;
  mutable retained : int;
  mutable class_counts : (finding_class * int) list;
  mutable coordinate_counts : (string * finding_class * int) list;
}

let new_report_builder () =
  { reversed_findings = [];
    retained = 0;
    class_counts = empty_counts;
    coordinate_counts = [] }

let add_finding builder finding =
  builder.class_counts <-
    List.map
      (fun (class_, count) ->
        if class_ = finding.class_ then class_, count + 1 else class_, count)
      builder.class_counts;
  builder.coordinate_counts <-
    add_coordinate_count builder.coordinate_counts finding.coordinate
      finding.class_ 1;
  if builder.retained < max_findings then (
    builder.reversed_findings <- finding :: builder.reversed_findings;
    builder.retained <- builder.retained + 1)

let finish_builder builder =
  make_report builder.reversed_findings builder.class_counts
    builder.coordinate_counts

let tag_block_only (report : report) =
  let keep finding = finding.class_ = Tag_block in
  { findings = List.filter keep report.findings;
    reversed_findings = List.filter keep report.reversed_findings;
    class_counts =
      List.map
        (fun (class_, count) ->
          class_, if class_ = Tag_block then count else 0)
        report.class_counts;
    coordinate_counts =
      List.filter (fun (_, class_, _) -> class_ = Tag_block)
        report.coordinate_counts }

let replacement_char = "\xEF\xBF\xBD"

let clean ?(coordinate = "text") text =
  let length = String.length text in
  let output = Buffer.create length in
  let builder = new_report_builder () in
  let copy_from = ref 0 in
  let replace_invalid index =
    Buffer.add_substring output text !copy_from (index - !copy_from);
    Buffer.add_string output replacement_char;
    copy_from := index + 1
  in
  let record class_ code_point index =
    add_finding builder
      { class_; code_point; offset = index; coordinate }
  in
  let rec scan index =
    if index < length then
      let decoded = String.get_utf_8_uchar text index in
      if not (Uchar.utf_decode_is_valid decoded) then (
        replace_invalid index;
        scan (index + 1))
      else
        let code_point = Uchar.to_int (Uchar.utf_decode_uchar decoded) in
        let next = index + Uchar.utf_decode_length decoded in
        (match classify code_point with
         | Some Tag_block ->
           record Tag_block code_point index;
           Buffer.add_substring output text !copy_from (index - !copy_from);
           copy_from := next
         | Some class_ -> record class_ code_point index
         | None -> ());
        scan next
  in
  scan 0;
  if !copy_from = 0 then text, finish_builder builder
  else (
    Buffer.add_substring output text !copy_from (length - !copy_from);
    Buffer.contents output, finish_builder builder)

let clean_range ?(coordinate = "text") text ~offset ~limit =
  assert (limit >= 0);
  let length = String.length text in
  let start = max 0 offset in
  let finish =
    if start >= length || limit > length - start then length
    else start + limit
  in
  let output = Buffer.create (max 0 (finish - start)) in
  let builder = new_report_builder () in
  let add_bytes index next =
    let first = max index start in
    let last = min next finish in
    if first < last then
      if first = index && last = next then
        Buffer.add_substring output text first (last - first)
      else
        for _ = first to last - 1 do
          Buffer.add_string output replacement_char
        done
  in
  let replace_invalid index =
    if start <= index && index < finish then
      Buffer.add_string output replacement_char
  in
  let record class_ code_point index next =
    if start < finish && index < finish && next > start then
      add_finding builder
        { class_; code_point; offset = index; coordinate }
  in
  let rec scan index =
    if index < length then
      let decoded = String.get_utf_8_uchar text index in
      if not (Uchar.utf_decode_is_valid decoded) then (
        replace_invalid index;
        scan (index + 1))
      else
        let code_point = Uchar.to_int (Uchar.utf_decode_uchar decoded) in
        let next = index + Uchar.utf_decode_length decoded in
        (match classify code_point with
         | Some Tag_block -> record Tag_block code_point index next
         | Some class_ ->
           record class_ code_point index next;
           add_bytes index next
         | None -> add_bytes index next);
        scan next
  in
  scan 0;
  Buffer.contents output, finish_builder builder

let strip text = fst (clean text)

let rec clean_json json =
  match json with
  | `String text ->
    let text, report = clean ~coordinate:"json-field" text in
    `String text, report
  | `Assoc fields ->
    let report = ref empty in
    let fields =
      List.map
        (fun (name, value) ->
          let name, name_report = clean ~coordinate:"json-field" name in
          let value, value_report = clean_json value in
          report := combine !report (combine name_report value_report);
          name, value)
        fields
    in
    `Assoc fields, !report
  | `List values ->
    let report = ref empty in
    let values =
      List.map
        (fun value ->
          let value, value_report = clean_json value in
          report := combine !report value_report;
          value)
        values
    in
    `List values, !report
  | _ -> json, empty

and combine (left : report) (right : report) =
  let class_counts =
    List.map2
      (fun (class_, left_count) (other_class, right_count) ->
        assert (class_ = other_class);
        class_, left_count + right_count)
      left.class_counts right.class_counts
  in
  let coordinate_counts =
    List.fold_left
      (fun counts (coordinate, class_, count) ->
        add_coordinate_count counts coordinate class_ count)
      left.coordinate_counts right.coordinate_counts
  in
  if List.length left.findings >= max_findings then
    { left with class_counts; coordinate_counts }
  else
    let remaining = max_findings - List.length left.findings in
    let right_findings = take remaining right.findings in
    let reversed_findings =
      List.rev_append right_findings left.reversed_findings
    in
    make_report reversed_findings class_counts coordinate_counts

let combine_json raw decoded = combine (tag_block_only raw) decoded

let offset_report ?coordinate offset (report : report) =
  let update finding =
    { finding with
      offset = finding.offset + offset;
      coordinate =
        (match coordinate with Some value -> value | None -> finding.coordinate) }
  in
  let coordinate_counts =
    match coordinate with
    | None -> report.coordinate_counts
    | Some value ->
      List.fold_left
        (fun counts (_, class_, count) ->
          add_coordinate_count counts value class_ count)
        [] report.coordinate_counts
  in
  { report with
    findings = List.map update report.findings;
    reversed_findings = List.map update report.reversed_findings;
    coordinate_counts }

let class_name = function
  | Tag_block -> "tag-block"
  | Zero_width -> "zero-width"
  | Bidi -> "bidi"
  | Soft_hyphen -> "soft-hyphen"
  | Bom -> "BOM"
  | Control -> "control"

let class_summary class_ findings count ~mixed_coordinates ~coordinate_counts =
  let label finding value =
    if mixed_coordinates then finding.coordinate ^ ":" ^ value else value
  in
  let offsets =
    List.map (fun finding -> label finding (string_of_int finding.offset)) findings
  in
  let code_points =
    List.map
      (fun finding -> label finding (Printf.sprintf "U+%04X" finding.code_point))
      findings
  in
  let displayed = min max_report_items (List.length offsets) in
  let omitted = if count > displayed then "..." else "" in
  let offset_text =
    if displayed = 0 then "..."
    else String.concat "," (take max_report_items offsets) ^ omitted
  in
  let code_point_text =
    if displayed = 0 then "..."
    else String.concat "," (take max_report_items code_points) ^ omitted
  in
  let coordinate_text =
    if not mixed_coordinates || List.length findings = count then ""
    else
      let labels =
        List.map
          (fun (coordinate, _, count) ->
            Printf.sprintf "%s:%d" coordinate count)
          coordinate_counts
      in
      let displayed = take max_report_items labels in
      let omitted =
        if List.length labels > max_report_items then "..." else ""
      in
      " coordinates=" ^ String.concat "," displayed ^ omitted
  in
  let action = if class_ = Tag_block then "stripped " else "warn " in
  Printf.sprintf "%s%s count=%d offsets=%s codepoints=%s%s" action
    (class_name class_) count offset_text code_point_text coordinate_text

let summary (report : report) =
  let coordinates =
    List.fold_left
      (fun acc (coordinate, _, count) ->
        if count > 0 && not (List.mem coordinate acc) then acc @ [ coordinate ]
        else acc)
      [] report.coordinate_counts
  in
  let mixed_coordinates = List.length coordinates > 1 in
  let parts =
    List.filter_map
      (fun class_ ->
        let count = List.assoc class_ report.class_counts in
        if count = 0 then None
        else
          let findings =
            List.filter (fun finding -> finding.class_ = class_) report.findings
          in
          let coordinate_counts =
            List.filter
              (fun (_, other_class, count) ->
                other_class = class_ && count > 0)
              report.coordinate_counts
          in
          Some
            (class_summary class_ findings count ~mixed_coordinates
               ~coordinate_counts))
      classes
  in
  if parts = [] then ""
  else "[hidden-unicode: " ^ String.concat "; " parts ^ "]\n"

let append_summary text report =
  let addition = summary report in
  let already_reported =
    let wanted = String.trim addition in
    wanted <> ""
    && List.exists
         (fun line -> String.trim line = wanted)
         (String.split_on_char '\n' text)
  in
  if addition = "" || already_reported then text
  else
    let separator =
      if text = "" || String.ends_with ~suffix:"\n" text then "" else "\n"
    in
    text ^ separator ^ addition

let clean_tool_output_with_report output =
  let stdout, stdout_report = clean ~coordinate:"stdout" output.Tool.stdout in
  let stderr, stderr_report = clean ~coordinate:"stderr" output.Tool.stderr in
  let report = combine stdout_report stderr_report in
  { output with Tool.stdout = stdout; Tool.stderr = stderr }, report

let clean_tool_output output =
  let output, report = clean_tool_output_with_report output in
  { output with
    Tool.stderr = append_summary output.Tool.stderr report }

let with_hidden_report report output =
  let output = clean_tool_output output in
  { output with
    Tool.stderr = append_summary output.Tool.stderr report }

let hidden_error report error =
  let error, error_report = clean ~coordinate:"error" error in
  append_summary error (combine report error_report)
