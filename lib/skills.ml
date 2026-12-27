let ( let* ) = Result.bind

let max_file_bytes = 4 * 1024 * 1024
let max_frontmatter_bytes = 64 * 1024

type entry = {
  name : string;
  description : string;
  directory : string;
}

type diagnostic = {
  skill : string;
  message : string;
}

type catalogue = {
  entries : entry list;
  diagnostics : diagnostic list;
}

type yaml_value =
  | Null
  | Boolean of bool
  | Number of string
  | Scalar of string
  | Mapping of (string * yaml_value) list
  | Sequence of yaml_value list

type source_line = {
  number : int;
  text : string;
}

type loaded_skill = {
  entry : entry;
  content : string;
}

exception Yaml_error of string

let yaml_fail line message =
  raise (Yaml_error (Printf.sprintf "line %d: %s" line.number message))

let configured_root () =
  match Sys.getenv_opt "BOILERPLATE_SKILLS" with
  | Some root when root <> "" -> root
  | _ -> "./skills"

let has_prefix prefix value =
  let length = String.length prefix in
  length <= String.length value && String.sub value 0 length = prefix

let path_within root path =
  if root = "/" then has_prefix "/" path
  else path = root || has_prefix (root ^ "/") path

let unix_error path operation error =
  Printf.sprintf "%s: %s: %s" path operation (Unix.error_message error)

let resolve_directory path =
  try
    let resolved = Unix.realpath path in
    if (Unix.lstat resolved).Unix.st_kind = Unix.S_DIR then Ok resolved
    else Error (path ^ " is not a directory")
  with
  | Unix.Unix_error (error, operation, _) ->
    Error (unix_error path operation error)
  | Sys_error message -> Error message

let resolve_regular ~boundary path =
  try
    let resolved = Unix.realpath path in
    if not (path_within boundary resolved) || resolved = boundary then
      Error (path ^ " escapes the resolved skill directory")
    else if (Unix.lstat resolved).Unix.st_kind <> Unix.S_REG then
      Error (path ^ " is not a regular file")
    else Ok resolved
  with
  | Unix.Unix_error (error, operation, _) ->
    Error (unix_error path operation error)
  | Sys_error message -> Error message

let read_regular ~boundary path =
  let* resolved = resolve_regular ~boundary path in
  Util.read_text ~max_bytes:max_file_bytes
    ~max_message:(Printf.sprintf "%s exceeds %d bytes" path max_file_bytes)
    resolved

let indentation line =
  let rec count index =
    if index = String.length line.text then index
    else
      match line.text.[index] with
      | ' ' -> count (index + 1)
      | '\t' -> yaml_fail line "tabs are not allowed for indentation"
      | _ -> index
  in
  count 0

let ignored line =
  let text = String.trim line.text in
  text = "" || (text <> "" && text.[0] = '#')

let numeric_scalar text =
  let length = String.length text in
  let rec digits index count =
    if index < length && text.[index] >= '0' && text.[index] <= '9' then
      digits (index + 1) (count + 1)
    else index, count
  in
  let start =
    if length > 0 && (text.[0] = '+' || text.[0] = '-') then 1 else 0
  in
  let index, integer_count = digits start 0 in
  if integer_count = 0 then false
  else
    let index, fraction_count =
      if index < length && text.[index] = '.' then digits (index + 1) 0
      else index, 0
    in
    let index, exponent_count =
      if index < length && (text.[index] = 'e' || text.[index] = 'E') then
        let marker = index in
        let next = index + 1 in
        let next =
          if next < length && (text.[next] = '+' || text.[next] = '-') then next + 1
          else next
        in
        let next, count = digits next 0 in
        if count = 0 then marker, 0 else next, count
      else index, 0
    in
    index = length && integer_count + fraction_count + exponent_count > 0

let sentinel_candidates =
  [ '^'; '~'; ';'; '='; '_' ]
  @ List.init 26 (fun index -> Char.chr (Char.code 'a' + index))
  @ List.init 26 (fun index -> Char.chr (Char.code 'A' + index))

let choose_sentinel text =
  List.find_opt (fun candidate -> not (String.contains text candidate))
    sentinel_candidates

let colon_needs_protection line index =
  let length = String.length line in
  index < length && line.[index] = ':'
  && (index + 1 = length || line.[index + 1] = ' ' || line.[index + 1] = '\t')

let sequence_item_line line =
  let length = String.length line in
  let rec skip index =
    if index < length && (line.[index] = ' ' || line.[index] = '\t') then
      skip (index + 1)
    else index
  in
  let index = skip 0 in
  index < length && line.[index] = '-'
  && (index + 1 = length || line.[index + 1] = ' ' || line.[index + 1] = '\t')

let first_mapping_colon line =
  let length = String.length line in
  let rec loop index single double flow =
    if index >= length then None
    else if single then
      if line.[index] = '\'' then
        if index + 1 < length && line.[index + 1] = '\'' then
          loop (index + 2) true false flow
        else loop (index + 1) false false flow
      else loop (index + 1) true false flow
    else if double then
      if line.[index] = '\\' && index + 1 < length then
        loop (index + 2) false true flow
      else if line.[index] = '"' then loop (index + 1) false false flow
      else loop (index + 1) false true flow
    else
      match line.[index] with
      | '\'' -> loop (index + 1) true false flow
      | '"' -> loop (index + 1) false true flow
      | '[' | '{' -> loop (index + 1) false false (flow + 1)
      | ']' | '}' -> loop (index + 1) false false (max 0 (flow - 1))
      | '#' when index = 0 || line.[index - 1] = ' ' || line.[index - 1] = '\t' ->
        None
      | ':' when flow = 0 && colon_needs_protection line index -> Some index
      | _ -> loop (index + 1) false false flow
  in
  loop 0 false false 0

let protect_line sentinel line =
  let bytes = Bytes.of_string line in
  let rec protect index =
    if index < Bytes.length bytes then (
      if colon_needs_protection line index then Bytes.set bytes index sentinel;
      protect (index + 1))
  in
  let () =
    if sequence_item_line line then protect 0
    else
      match first_mapping_colon line with
      | Some colon -> protect (colon + 1)
      | None -> protect 0
  in
  Bytes.to_string bytes

let normalize_yaml_text sentinel lines =
  String.concat "\n"
    (Array.to_list
       (Array.map
          (fun (line : source_line) -> protect_line sentinel line.text)
          lines))

type yaml_context =
  | Root_context
  | Mapping_value_context
  | Sequence_item_context

type event_parser = {
  parser : Yaml.Stream.parser;
  lines : source_line array;
  first_line : int;
  text : string;
  sentinel : char;
  mutable last_pos : Yaml.Stream.Event.pos option;
}

let restore_scalar state value =
  String.map (fun character -> if character = state.sentinel then ':' else character) value

let event_line state (mark : Yaml.Stream.Mark.t) =
  if mark.line >= 0 && mark.line < Array.length state.lines then
    state.lines.(mark.line)
  else { number = state.first_line + mark.line; text = "" }

let event_fail state (mark : Yaml.Stream.Mark.t) message =
  yaml_fail (event_line state mark) message

let line_fail state line message =
  yaml_fail { number = state.first_line + line; text = "" } message

let next_event state hint =
  try
    match Yaml.Stream.do_parse state.parser with
    | Ok (event, pos) ->
      state.last_pos <- Some pos;
      event, pos
    | Error (`Msg message) ->
      line_fail state hint ("malformed YAML: " ^ message)
  with Invalid_argument message -> line_fail state hint message

let following_line (pos : Yaml.Stream.Event.pos) =
  let mark = pos.end_mark in
  if mark.column = 0 then mark.line else mark.line + 1

let next_hint state fallback =
  match state.last_pos with
  | Some pos -> following_line pos
  | None -> fallback

let raw_event_text state (pos : Yaml.Stream.Event.pos) =
  let start = pos.start_mark.index in
  let finish = pos.end_mark.index in
  if start >= 0 && start <= finish && finish <= String.length state.text then
    Some (String.sub state.text start (finish - start))
  else if pos.start_mark.line = pos.end_mark.line then
    let line = (event_line state pos.start_mark).text in
    let start = pos.start_mark.column in
    let finish = pos.end_mark.column in
    if start >= 0 && start <= finish && finish <= String.length line then
      Some (String.sub line start (finish - start))
    else None
  else None

let validate_double_quoted state (pos : Yaml.Stream.Event.pos) raw =
  let length = String.length raw in
  let rec loop index =
    if index < length then
      if raw.[index] = '\\' then
        if index + 1 >= length then
          event_fail state pos.start_mark "unterminated escape sequence"
        else
          match raw.[index + 1] with
          | '0' | 'b' | 't' | 'n' | 'f' | 'r' | '"' | '/' | '\\' ->
            loop (index + 2)
          | _ -> event_fail state pos.start_mark "unsupported escape sequence"
      else loop (index + 1)
  in
  loop 0

let validate_block_header state (pos : Yaml.Stream.Event.pos) =
  let line = event_line state pos.start_mark in
  let column = pos.start_mark.column in
  if column < 0 || column >= String.length line.text then
    event_fail state pos.start_mark "empty block scalar header";
  let text = String.sub line.text column (String.length line.text - column) in
  if text = "" then event_fail state pos.start_mark "empty block scalar header";
  let style = text.[0] in
  if style <> '>' && style <> '|' then
    event_fail state pos.start_mark "invalid block scalar header";
  let rest = String.trim (String.sub text 1 (String.length text - 1)) in
  let rest =
    if rest <> "" && (rest.[0] = '-' || rest.[0] = '+') then
      String.trim (String.sub rest 1 (String.length rest - 1))
    else rest
  in
  if rest <> "" && rest.[0] <> '#' then
    event_fail state pos.start_mark "unsupported block scalar header"

let validate_scalar state context (pos : Yaml.Stream.Event.pos) (scalar : Yaml.scalar) =
  if scalar.anchor <> None || scalar.tag <> None then
    event_fail state pos.start_mark "anchors and tags are unsupported";
  match scalar.style with
  | (`Plain | `Single_quoted | `Double_quoted) as style ->
    if pos.start_mark.line <> pos.end_mark.line then
      event_fail state pos.start_mark
        (match style with
         | `Plain -> "multiline scalars are unsupported"
         | _ -> "multiline quoted scalars are unsupported");
    if style = `Double_quoted then
      (match raw_event_text state pos with
       | Some raw -> validate_double_quoted state pos raw
       | None -> event_fail state pos.start_mark "unsupported or malformed YAML scalar")
  | `Literal | `Folded ->
    if context <> Mapping_value_context then
      event_fail state pos.start_mark
        "block scalars are only supported as mapping values";
    validate_block_header state pos
  | `Any -> event_fail state pos.start_mark "unsupported or malformed YAML scalar"

let normalize_scalar state value (style : Yaml.scalar_style) =
  let value = restore_scalar state value in
  match style with
  | `Plain ->
    if value = "" || value = "~" || value = "null" || value = "Null"
       || value = "NULL" then Null
    else if value = "true" || value = "True" || value = "TRUE" then Boolean true
    else if value = "false" || value = "False" || value = "FALSE" then Boolean false
    else if numeric_scalar value then Number value
    else Scalar value
  | `Single_quoted | `Double_quoted | `Literal | `Folded -> Scalar value
  | `Any -> assert false

let explicit_mapping_key state (pos : Yaml.Stream.Event.pos) =
  let line = event_line state pos.start_mark in
  let column = pos.start_mark.column in
  if column < 0 || column > String.length line.text then false
  else
    let prefix = String.trim (String.sub line.text 0 column) in
    prefix = "?" || has_prefix "? " prefix

let mapping_key state (pos : Yaml.Stream.Event.pos) (scalar : Yaml.scalar) =
  validate_scalar state Root_context pos scalar;
  (match scalar.style with
   | `Plain | `Single_quoted | `Double_quoted -> ()
   | _ -> event_fail state pos.start_mark "non-scalar mapping keys are unsupported");
  if scalar.value = "" then event_fail state pos.start_mark "empty mapping key";
  if explicit_mapping_key state pos then
    event_fail state pos.start_mark "non-scalar mapping keys are unsupported";
  restore_scalar state scalar.value

let validate_collection state (pos : Yaml.Stream.Event.pos) anchor tag
    (style : Yaml.layout_style) =
  if anchor <> None || tag <> None then
    event_fail state pos.start_mark "anchors and tags are unsupported";
  match style with
  | `Block -> ()
  | `Flow -> event_fail state pos.start_mark "flow collections are unsupported"
  | `Any -> event_fail state pos.start_mark "unsupported or malformed YAML collection"

let rec parse_node state context event pos =
  match event with
  | Yaml.Stream.Event.Scalar scalar ->
    validate_scalar state context pos scalar;
    normalize_scalar state scalar.value scalar.style
  | Yaml.Stream.Event.Mapping_start _ -> parse_mapping state event pos
  | Yaml.Stream.Event.Sequence_start _ -> parse_sequence state event pos
  | Yaml.Stream.Event.Alias _ ->
    event_fail state pos.start_mark "aliases are unsupported"
  | _ -> event_fail state pos.start_mark "unexpected YAML event"

and parse_mapping state (event : Yaml.Stream.Event.t) pos =
  let anchor, tag, style =
    match event with
    | Yaml.Stream.Event.Mapping_start fields ->
      fields.anchor, fields.tag, fields.style
    | _ -> assert false
  in
  validate_collection state pos anchor tag style;
  let rec loop acc first =
    let hint =
      if first then pos.start_mark.line
      else next_hint state pos.start_mark.line
    in
    let key_event, key_pos = next_event state hint in
    match key_event with
    | Yaml.Stream.Event.Mapping_end -> Mapping (List.rev acc)
    | Yaml.Stream.Event.Scalar key_scalar ->
      let key = mapping_key state key_pos key_scalar in
      if List.exists (fun (existing, _) -> existing = key) acc then
        event_fail state key_pos.start_mark ("duplicate mapping key: " ^ key);
      let value_event, value_pos = next_event state key_pos.start_mark.line in
      let value = parse_node state Mapping_value_context value_event value_pos in
      loop ((key, value) :: acc) false
    | Yaml.Stream.Event.Alias _ ->
      event_fail state key_pos.start_mark "aliases are unsupported"
    | Yaml.Stream.Event.Mapping_start _ | Yaml.Stream.Event.Sequence_start _ ->
      event_fail state key_pos.start_mark "non-scalar mapping keys are unsupported"
    | _ -> event_fail state key_pos.start_mark "expected a scalar mapping key"
  in
  loop [] true

and parse_sequence state (event : Yaml.Stream.Event.t) pos =
  let anchor, tag, style =
    match event with
    | Yaml.Stream.Event.Sequence_start fields ->
      fields.anchor, fields.tag, fields.style
    | _ -> assert false
  in
  validate_collection state pos anchor tag style;
  let rec loop acc first =
    let hint =
      if first then pos.start_mark.line
      else next_hint state pos.start_mark.line
    in
    let item_event, item_pos = next_event state hint in
    match item_event with
    | Yaml.Stream.Event.Sequence_end -> Sequence (List.rev acc)
    | _ ->
      let value = parse_node state Sequence_item_context item_event item_pos in
      loop (value :: acc) false
  in
  loop [] true

let parse_stream state =
  let stream_event, _ = next_event state 0 in
  match stream_event with
  | Yaml.Stream.Event.Stream_start _ ->
    let document_event, document_pos = next_event state 0 in
    (match document_event with
     | Yaml.Stream.Event.Document_start { version; implicit } ->
       if version <> None || not implicit then
         event_fail state document_pos.start_mark "unsupported YAML document";
       let root_event, root_pos = next_event state 0 in
       let value = parse_node state Root_context root_event root_pos in
       (match value with
        | Mapping _ -> ()
        | _ -> event_fail state root_pos.start_mark "frontmatter must be a mapping");
       let document_end, document_end_pos =
         next_event state (next_hint state 0)
       in
       (match document_end with
        | Yaml.Stream.Event.Document_end { implicit } when implicit -> ()
        | Yaml.Stream.Event.Document_end _ ->
          event_fail state document_end_pos.start_mark "unsupported YAML document"
        | Yaml.Stream.Event.Document_start _ ->
          event_fail state document_end_pos.start_mark
            "multiple YAML documents are unsupported"
        | _ -> event_fail state document_end_pos.start_mark "expected end of YAML document");
       let stream_end, stream_end_pos = next_event state (next_hint state 0) in
       (match stream_end with
        | Yaml.Stream.Event.Stream_end -> value
        | Yaml.Stream.Event.Document_start _ ->
          event_fail state stream_end_pos.start_mark
            "multiple YAML documents are unsupported"
        | _ -> event_fail state stream_end_pos.start_mark "unexpected content after YAML document")
     | Yaml.Stream.Event.Stream_end -> raise (Yaml_error "empty YAML frontmatter")
     | _ -> event_fail state document_pos.start_mark "expected a YAML document")
  | _ -> line_fail state 0 "expected a YAML stream"

let parse_yaml ~first_line text =
  let lines =
    String.split_on_char '\n' text
    |> List.mapi (fun index line ->
           let line =
             if String.length line > 0
                && line.[String.length line - 1] = '\r' then
               String.sub line 0 (String.length line - 1)
             else line
           in
           { number = index + first_line; text = line })
    |> Array.of_list
  in
  let sentinel = choose_sentinel text in
  let rec first_content index =
    if index = Array.length lines then None
    else if ignored lines.(index) then first_content (index + 1)
    else Some lines.(index)
  in
  try
    match first_content 0 with
    | None -> Error "empty YAML frontmatter"
    | Some line ->
      if indentation line <> 0 then
        Error "frontmatter must start at indentation zero"
      else
        match sentinel with
        | None -> Error (Printf.sprintf "line %d: no available YAML sentinel" first_line)
        | Some sentinel ->
          let text = normalize_yaml_text sentinel lines ^ "\n" in
          (match Yaml.Stream.parser text with
           | Error (`Msg message) ->
             Error (Printf.sprintf "line %d: %s" first_line message)
           | Ok parser ->
             let state =
               { parser; lines; first_line; text; sentinel; last_pos = None }
             in
             Ok (parse_stream state))
  with
  | Yaml_error message -> Error message
  | Invalid_argument message ->
    Error (Printf.sprintf "line %d: %s" first_line message)

let utf8_length text =
  let length = String.length text in
  let continuation index =
    index < length
    && let code = Char.code text.[index] in
       code land 0xc0 = 0x80
  in
  let code index = Char.code text.[index] in
  let rec loop index count =
    if index = length then Some count
    else
      let first = code index in
      if first <= 0x7f then loop (index + 1) (count + 1)
      else if first >= 0xc2 && first <= 0xdf && continuation (index + 1) then
        loop (index + 2) (count + 1)
      else if first >= 0xe0 && first <= 0xef
              && continuation (index + 1) && continuation (index + 2) then
        let second = code (index + 1) in
        if (first = 0xe0 && second < 0xa0)
           || (first = 0xed && second >= 0xa0) then None
        else loop (index + 3) (count + 1)
      else if first >= 0xf0 && first <= 0xf4
              && continuation (index + 1) && continuation (index + 2)
              && continuation (index + 3) then
        let second = code (index + 1) in
        if (first = 0xf0 && second < 0x90)
           || (first = 0xf4 && second >= 0x90) then None
        else loop (index + 4) (count + 1)
      else None
  in
  loop 0 0

let valid_name name =
  let length = String.length name in
  let valid_character = function
    | 'a'..'z' | '0'..'9' -> true
    | '-' -> true
    | _ -> false
  in
  let rec characters index previous_hyphen =
    if index = length then not previous_hyphen
    else
      let character = name.[index] in
      valid_character character
      && not (character = '-' && (index = 0 || previous_hyphen))
      && characters (index + 1) (character = '-')
  in
  length >= 1 && length <= 64 && characters 0 false

let field name = function
  | Mapping fields -> List.assoc_opt name fields
  | _ -> None

let validate_frontmatter ~parent_name frontmatter =
  let* name =
    match field "name" frontmatter with
    | Some (Scalar name) -> Ok name
    | Some _ -> Error "name must be a string"
    | None -> Error "frontmatter is missing required name"
  in
  let* () =
    if not (valid_name name) then
      Error "name must be 1-64 lowercase alphanumeric characters or hyphens, without leading, trailing, or consecutive hyphens"
    else if name <> parent_name then
      Error (Printf.sprintf "name %s does not match parent directory %s" name parent_name)
    else Ok ()
  in
  let* description =
    match field "description" frontmatter with
    | Some (Scalar description) -> Ok description
    | Some _ -> Error "description must be a string"
    | None -> Error "frontmatter is missing required description"
  in
  let* () =
    match utf8_length description with
    | None -> Error "description must be valid UTF-8"
    | Some _ when String.trim description = "" ->
      Error "description must not be empty"
    | Some length when length < 1 || length > 1024 ->
      Error "description must contain 1-1024 characters"
    | Some _ -> Ok ()
  in
  let* () =
    match field "license" frontmatter with
    | None | Some (Scalar _) -> Ok ()
    | Some _ -> Error "license must be a string"
  in
  let* () =
    match field "compatibility" frontmatter with
    | None -> Ok ()
    | Some (Scalar compatibility) -> (
      match utf8_length compatibility with
      | None -> Error "compatibility must be valid UTF-8"
      | Some length when String.trim compatibility = "" || length > 500 ->
        Error "compatibility must contain 1-500 characters"
      | Some _ -> Ok ())
    | Some _ -> Error "compatibility must be a string"
  in
  let* () =
    match field "metadata" frontmatter with
    | None | Some (Mapping _) -> Ok ()
    | Some _ -> Error "metadata must be a mapping"
  in
  let* () =
    match field "allowed-tools" frontmatter with
    | None -> Ok ()
    | Some (Scalar _) -> Ok ()
    | Some (Sequence values) ->
      if List.for_all (function Scalar _ -> true | _ -> false) values then Ok ()
      else Error "allowed-tools sequence must contain only strings"
    | Some _ -> Error "allowed-tools must be a string or a sequence of strings"
  in
  Ok (name, description)

let parse_skill_text ~parent_name text =
  let lines = String.split_on_char '\n' text in
  let clean line =
    if String.length line > 0 && line.[String.length line - 1] = '\r' then
      String.sub line 0 (String.length line - 1)
    else line
  in
  match lines with
  | first :: rest when clean first = "---" ->
    let initial_size = String.length first + if rest = [] then 0 else 1 in
    let rec find_closing acc size = function
      | [] -> Error "unterminated frontmatter"
      | line :: remaining ->
        let clean_line = clean line in
        let size =
          size + String.length line + if remaining = [] then 0 else 1
        in
        if size > max_frontmatter_bytes then Error "frontmatter exceeds 65536 bytes"
        else if clean_line = "---" then Ok (List.rev acc, remaining)
        else find_closing (clean_line :: acc) size remaining
    in
    (match find_closing [] initial_size rest with
     | Error error -> Error error
     | Ok (frontmatter_lines, _) ->
       let frontmatter_text = String.concat "\n" frontmatter_lines in
       (match parse_yaml ~first_line:2 frontmatter_text with
        | Error error -> Error ("malformed YAML frontmatter: " ^ error)
        | Ok frontmatter -> validate_frontmatter ~parent_name frontmatter))
  | _ -> Error "missing YAML frontmatter"

let load_skill ~parent_name ~directory =
  let path = Filename.concat directory "SKILL.md" in
  let* text = read_regular ~boundary:directory path in
  let* name, description = parse_skill_text ~parent_name text in
  Ok { entry = { name; description; directory }; content = text }

let resolve_configured_root () =
  let configured = configured_root () in
  match resolve_directory configured with
  | Ok root -> Ok root
  | Error error -> Error ("cannot read skills root " ^ configured ^ ": " ^ error)

type skill_candidate =
  | No_skill
  | Skill_candidate
  | Candidate_error of string

let skill_candidate path =
  let skill_path = Filename.concat path "SKILL.md" in
  try
    ignore (Unix.lstat skill_path);
    Skill_candidate
  with
  | Unix.Unix_error ((Unix.ENOENT | Unix.ENOTDIR), _, _) -> No_skill
  | Unix.Unix_error (error, operation, argument) ->
    Candidate_error
      (Printf.sprintf "%s: %s %s: %s" skill_path operation argument
         (Unix.error_message error))
  | Sys_error message -> Candidate_error (skill_path ^ ": " ^ message)

let discover () =
  let configured = configured_root () in
  let* root = resolve_configured_root () in
  try
    let names = Sys.readdir root |> Array.to_list |> List.sort String.compare in
    let rec load_all entries diagnostics = function
      | [] -> Ok { entries = List.sort (fun a b -> String.compare a.name b.name) entries;
                   diagnostics = List.rev diagnostics }
      | name :: rest ->
        let path = Filename.concat root name in
        let candidate =
          try
            let kind = (Unix.lstat path).Unix.st_kind in
            Ok (if kind = Unix.S_DIR || kind = Unix.S_LNK then Some path else None)
          with Unix.Unix_error (error, operation, argument) ->
            Error
              (Printf.sprintf "%s: %s %s: %s" path operation argument
                 (Unix.error_message error))
        in
        (match candidate with
         | Error error ->
           load_all entries ({ skill = name; message = error } :: diagnostics) rest
         | Ok None -> load_all entries diagnostics rest
         | Ok (Some path) -> (
           match skill_candidate path with
           | No_skill -> load_all entries diagnostics rest
           | Candidate_error error ->
             load_all entries ({ skill = name; message = error } :: diagnostics) rest
           | Skill_candidate -> (
             match resolve_directory path with
             | Error error ->
               load_all entries
                 ({ skill = name; message = error } :: diagnostics) rest
             | Ok directory -> (
               match load_skill ~parent_name:name ~directory with
               | Ok { entry; _ } -> load_all (entry :: entries) diagnostics rest
               | Error error ->
                 load_all entries
                   ({ skill = name; message = error } :: diagnostics) rest))))
    in
    load_all [] [] names
  with
  | Unix.Unix_error (error, operation, argument) ->
    Error
      (Printf.sprintf "cannot read skills root %s: %s %s: %s" configured operation
         argument (Unix.error_message error))
  | Sys_error message -> Error ("cannot read skills root " ^ configured ^ ": " ^ message)

let list () = discover ()

let valid_relative_path path =
  if path = "" || not (Filename.is_relative path) || String.contains path '\000'
     || String.contains path '\\' then
    Error "skill resource path must be a non-empty relative path"
  else
    let rec check = function
      | [] -> Ok ()
      | ".." :: _ -> Error "skill resource path contains traversal"
      | _ :: rest -> check rest
    in
    check (String.split_on_char '/' path)

type read_result = {
  content : string;
  warnings : string list;
}

let max_resource_references = 128

let text_contains text fragment =
  let length = String.length fragment in
  let rec loop index =
    index + length <= String.length text
    && (String.sub text index length = fragment || loop (index + 1))
  in
  loop 0

let starts_with text prefix =
  let length = String.length prefix in
  length <= String.length text && String.sub text 0 length = prefix

let find_character text character start =
  let rec loop index =
    if index >= String.length text then None
    else if text.[index] = character then Some index
    else loop (index + 1)
  in
  loop start

let known_extension path =
  let basename = Filename.basename path in
  match String.rindex_opt basename '.' with
  | None -> false
  | Some index ->
    let extension =
      String.lowercase_ascii
        (String.sub basename index (String.length basename - index))
    in
    List.mem extension
      [".md"; ".txt"; ".json"; ".toml"; ".yaml"; ".yml"; ".py";
       ".sh"; ".ml"; ".mli"; ".hy"; ".html"; ".csv"; ".sql"]

let normalize_reference ~require_extension raw =
  let without_anchor =
    match String.index_opt raw '#' with
    | Some index -> String.sub raw 0 index
    | None -> raw
  in
  let length = String.length without_anchor in
  let valid_character character =
    match character with
    | 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '_' | '-' | '.' | '/' | '+' ->
      true
    | _ -> false
  in
  let rec valid_characters index =
    index = length
    || (valid_character without_anchor.[index] && valid_characters (index + 1))
  in
  let rec strip_current directory =
    if starts_with directory "./" then
      strip_current
        (String.sub directory 2 (String.length directory - 2))
    else directory
  in
  let path = strip_current without_anchor in
  let components = String.split_on_char '/' path in
  let basename = Filename.basename path in
  if path = ""
     || basename = ""
     || basename.[0] = '.'
     || not (Filename.is_relative path)
     || not (valid_characters 0)
     || List.exists (fun component -> component = "" || component = "..") components
     || (require_extension && not (known_extension path))
  then None
  else Some path

let companion_context line start finish =
  let before_length = min start 80 in
  let before =
    String.lowercase_ascii
      (String.sub line (start - before_length) before_length)
  in
  let after_length = min (String.length line - finish) 50 in
  let after =
    String.lowercase_ascii (String.sub line finish after_length)
  in
  let cues =
    [ "companion"; "sibling"; "loaded alongside"; "referenced" ]
  in
  List.exists
    (fun cue -> text_contains before cue || text_contains after cue)
    cues

let prose_context line start finish =
  let before_length = min start 80 in
  let before =
    String.lowercase_ascii
      (String.sub line (start - before_length) before_length)
  in
  let after_length = min (String.length line - finish) 50 in
  let after =
    String.lowercase_ascii (String.sub line finish after_length)
  in
  companion_context line start finish
  || List.exists
       (fun cue -> text_contains before cue || text_contains after cue)
       ["canonical list"; "house list"]

let code_reference_allowed ~root ~base ~line ~start ~finish raw =
  let explicit_current_directory = starts_with raw "./" in
  let local_directory =
    match String.index_opt raw '/' with
    | None -> false
    | Some slash ->
      let first = String.sub raw 0 slash in
      List.mem first ["references"; "scripts"]
      && (try
            Sys.is_directory
              (Filename.concat (Filename.concat root base) first)
          with Sys_error _ -> false)
  in
  explicit_current_directory || local_directory
  || companion_context line start finish

let collect_references ~root ~base content =
  let references = ref [] in
  let count = ref 0 in
  let add ~require_extension ~allow raw =
    if allow && !count < max_resource_references then
      match normalize_reference ~require_extension raw with
      | None -> ()
      | Some path ->
        if not (List.mem path !references) then (
          references := path :: !references;
          incr count)
  in
  let token_character character =
    match character with
    | 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '_' | '-' | '.' | '/' -> true
    | _ -> false
  in
  let scan_prose masked line =
    let length = Bytes.length masked in
    let rec loop index =
      if index >= length then ()
      else if Bytes.get masked index |> token_character
              && (index = 0 || not (Bytes.get masked (index - 1) |> token_character))
      then (
        let rec finish cursor =
          if cursor < length && Bytes.get masked cursor |> token_character then
            finish (cursor + 1)
          else cursor
        in
        let ending = finish index in
        let token = Bytes.sub_string masked index (ending - index) in
        let rec strip_sentence_period value =
          let length = String.length value in
          if length > 0 && value.[length - 1] = '.' then
            strip_sentence_period
              (String.sub value 0 (length - 1))
          else value
        in
        let token = strip_sentence_period token in
        let explicit_current_directory = starts_with token "./" in
        let has_directory = String.contains token '/' in
        if prose_context line index ending
           && (not has_directory || explicit_current_directory)
        then add ~require_extension:true ~allow:true token;
        loop ending)
      else loop (index + 1)
    in
    loop 0
  in
  let scan_line line =
    let masked = Bytes.of_string line in
    let length = String.length line in
    let rec loop index =
      if index >= length then ()
      else if line.[index] = '`' then (
        match find_character line '`' (index + 1) with
        | None -> loop (index + 1)
        | Some closing ->
          let code = String.sub line (index + 1) (closing - index - 1) in
          add ~require_extension:true
            ~allow:(code_reference_allowed ~root ~base ~line ~start:index
                      ~finish:(closing + 1) code)
            code;
          Bytes.fill masked index (closing - index + 1) ' ';
          loop (closing + 1))
      else if line.[index] = '[' then (
        match find_character line ']' (index + 1) with
        | None -> loop (index + 1)
        | Some label_end ->
          let rec opening cursor =
            if cursor < length && (line.[cursor] = ' ' || line.[cursor] = '\t') then
              opening (cursor + 1)
            else cursor
          in
          let opening = opening (label_end + 1) in
          if opening >= length || line.[opening] <> '(' then loop (index + 1)
          else
            (match find_character line ')' (opening + 1) with
             | None -> loop (index + 1)
             | Some target_end ->
               let target = String.sub line (opening + 1) (target_end - opening - 1) in
               let target = String.trim target in
               let target =
                 if String.length target >= 2
                    && target.[0] = '<'
                    && target.[String.length target - 1] = '>'
                 then
                   String.sub target 1 (String.length target - 2)
                 else
                   match String.index_opt target ' ' with
                   | Some space -> String.sub target 0 space
                   | None -> target
               in
               add ~require_extension:false
                 ~allow:(code_reference_allowed ~root ~base ~line ~start:index
                           ~finish:(target_end + 1) target)
                 target;
               Bytes.fill masked index (target_end - index + 1) ' ';
               loop (target_end + 1)))
      else loop (index + 1)
    in
    loop 0;
    scan_prose masked line
  in
  let rec scan_lines fence = function
    | [] -> ()
    | line :: rest ->
      let trimmed = String.trim line in
      let marker =
        if starts_with trimmed "```" then Some '`'
        else if starts_with trimmed "~~~" then Some '~'
        else None
      in
      (match fence, marker with
       | Some expected, Some actual when expected = actual -> scan_lines None rest
       | Some _, _ -> scan_lines fence rest
       | None, Some marker -> scan_lines (Some marker) rest
       | None, None ->
         scan_line line;
         scan_lines None rest)
  in
  scan_lines None (String.split_on_char '\n' content);
  List.rev !references

let missing_resources ~root ~base content =
  collect_references ~root ~base content
  |> List.filter_map (fun reference ->
         let relative =
           if base = "." then reference else Filename.concat base reference
         in
         let path = Filename.concat root relative in
         match resolve_regular ~boundary:root path with
         | Ok _ -> None
         | Error _ -> Some relative)
  |> List.sort_uniq String.compare

let is_markdown_path path =
  let length = String.length path in
  length >= 3
  && String.sub path (length - 3) 3 = ".md"

let render_read_result result =
  match result.warnings with
  | [] -> result.content
  | warnings ->
    let separator =
      if result.content = ""
         || result.content.[String.length result.content - 1] = '\n'
      then ""
      else "\n"
    in
    result.content ^ separator ^ "Incomplete skill resources: "
    ^ String.concat ", " warnings ^ "\n"

let read_detailed ~name ?path () =
  let* () =
    if valid_name name then Ok ()
    else Error "invalid skill name"
  in
  let relative = match path with None -> "SKILL.md" | Some path -> path in
  let* () = valid_relative_path relative in
  let* root = resolve_configured_root () in
  let candidate = Filename.concat root name in
  let* directory = resolve_directory candidate in
  let* loaded = load_skill ~parent_name:name ~directory in
  let* content =
    if relative = "SKILL.md" then Ok loaded.content
    else read_regular ~boundary:directory (Filename.concat directory relative)
  in
  let warnings =
    if is_markdown_path relative then
      missing_resources ~root:directory ~base:(Filename.dirname relative) content
    else []
  in
  Ok { content; warnings }

let read ~name ?path () =
  let* result = read_detailed ~name ?path () in
  Ok result.content

let one_line text =
  let buffer = Buffer.create (String.length text) in
  String.iter
    (fun character ->
      Buffer.add_char buffer (if character = '\n' || character = '\r' then ' ' else character))
    text;
  String.trim (Buffer.contents buffer)

let render_entries entries =
  let lines =
    List.map
      (fun entry -> "- " ^ entry.name ^ ": " ^ one_line entry.description)
      entries
  in
  "## Skills\n" ^ String.concat "\n" lines ^ if lines = [] then "" else "\n"

let format_catalogue catalogue =
  let section = render_entries catalogue.entries in
  match catalogue.diagnostics with
  | [] -> section
  | diagnostics ->
    let lines =
      List.map
        (fun diagnostic ->
          one_line diagnostic.skill ^ ": " ^ one_line diagnostic.message)
        diagnostics
    in
    section ^ "\nDiagnostics:\n" ^ String.concat "\n" lines ^ "\n"

let catalogue_section_with_root () =
  let* catalogue = list () in
  let* root = resolve_configured_root () in
  Ok (render_entries catalogue.entries, root)

let catalogue_section () =
  let* section, _root = catalogue_section_with_root () in
  Ok section
