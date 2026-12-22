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
  match Sys.getenv_opt "OCAML_AGENT_SKILLS" with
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

let sequence_line line indent =
  let length = String.length line.text in
  length > indent
  && line.text.[indent] = '-'
  && (length = indent + 1
      || line.text.[indent + 1] = ' '
      || line.text.[indent + 1] = '\t')

type parser = {
  lines : source_line array;
  mutable index : int;
}

let current parser = parser.lines.(parser.index)
let finished parser = parser.index >= Array.length parser.lines

let rec skip_ignored parser =
  if not (finished parser) && ignored (current parser) then (
    parser.index <- parser.index + 1;
    skip_ignored parser)

let find_colon text start =
  let rec search index =
    if index >= String.length text then None
    else if text.[index] = ':' then Some index
    else search (index + 1)
  in
  search start

let plain_scalar text line =
  let length = String.length text in
  let rec comment index =
    if index >= length then length
    else if text.[index] = '#'
            && (index = 0
                || text.[index - 1] = ' '
                || text.[index - 1] = '\t') then index
    else comment (index + 1)
  in
  let finish = comment 0 in
  String.trim (String.sub text 0 finish)
  |> fun value ->
  if value = "" then yaml_fail line "expected a scalar value";
  value

let single_quoted text line =
  let length = String.length text in
  let buffer = Buffer.create length in
  let rec loop index =
    if index >= length then yaml_fail line "unterminated single-quoted scalar"
    else if text.[index] = '\'' then
      if index + 1 < length && text.[index + 1] = '\'' then (
        Buffer.add_char buffer '\'';
        loop (index + 2))
      else (
        let rest = String.trim (String.sub text (index + 1) (length - index - 1)) in
        if rest <> "" && rest.[0] <> '#' then
          yaml_fail line "unexpected text after single-quoted scalar";
        Buffer.contents buffer)
    else (
      Buffer.add_char buffer text.[index];
      loop (index + 1))
  in
  loop 1

let double_quoted text line =
  let length = String.length text in
  let buffer = Buffer.create length in
  let escaped = function
    | '0' -> Some '\000'
    | 'b' -> Some '\b'
    | 't' -> Some '\t'
    | 'n' -> Some '\n'
    | 'f' -> Some '\014'
    | 'r' -> Some '\r'
    | '"' -> Some '"'
    | '/' -> Some '/'
    | '\\' -> Some '\\'
    | _ -> None
  in
  let rec loop index =
    if index >= length then yaml_fail line "unterminated double-quoted scalar"
    else
      match text.[index] with
      | '"' ->
        let rest = String.trim (String.sub text (index + 1) (length - index - 1)) in
        if rest <> "" && rest.[0] <> '#' then
          yaml_fail line "unexpected text after double-quoted scalar";
        Buffer.contents buffer
      | '\\' ->
        if index + 1 >= length then yaml_fail line "unterminated escape sequence";
        (match escaped text.[index + 1] with
         | Some character ->
           Buffer.add_char buffer character;
           loop (index + 2)
         | None -> yaml_fail line "unsupported escape sequence")
      | character ->
        Buffer.add_char buffer character;
        loop (index + 1)
  in
  loop 1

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

let scalar text line =
  if text = "" then yaml_fail line "expected a scalar value"
  else
    match text.[0] with
    | '\'' -> Scalar (single_quoted text line)
    | '"' -> Scalar (double_quoted text line)
    | '[' | '{' | '&' | '*' | '!' | '%' | '@' | '`' ->
      yaml_fail line "unsupported or malformed YAML scalar"
    | _ ->
      let value = plain_scalar text line in
      if value = "~" || value = "null" || value = "Null" || value = "NULL" then Null
      else if value = "true" || value = "True" || value = "TRUE" then Boolean true
      else if value = "false" || value = "False" || value = "FALSE" then Boolean false
      else if numeric_scalar value then Number value
      else Scalar value

let block_header text line =
  if text = "" then yaml_fail line "empty block scalar header";
  let style = text.[0] in
  if style <> '>' && style <> '|' then yaml_fail line "invalid block scalar header";
  let rest = String.trim (String.sub text 1 (String.length text - 1)) in
  let chomp, rest =
    if rest <> "" && (rest.[0] = '-' || rest.[0] = '+') then
      rest.[0], String.trim (String.sub rest 1 (String.length rest - 1))
    else ' ', rest
  in
  if rest <> "" && rest.[0] <> '#' then
    yaml_fail line "unsupported block scalar header";
  style, chomp

let remove_trailing_newlines text =
  let rec last index =
    if index < 0 then -1
    else if text.[index] = '\n' then last (index - 1)
    else index
  in
  let index = last (String.length text - 1) in
  if index < 0 then "" else String.sub text 0 (index + 1)

let fold lines =
  let buffer = Buffer.create 256 in
  let rec loop = function
    | [] -> ()
    | [line] -> Buffer.add_string buffer line
    | line :: next :: rest ->
      Buffer.add_string buffer line;
      if line = "" then (
        if next = "" then Buffer.add_char buffer '\n')
      else if next = "" then Buffer.add_char buffer '\n'
      else Buffer.add_char buffer ' ';
      loop (next :: rest)
  in
  loop lines;
  Buffer.contents buffer

let parse_block parser parent_indent header header_line =
  let style, chomp = block_header header header_line in
  let rec collect acc =
    if finished parser then List.rev acc
    else
      let line = current parser in
      if String.trim line.text = "" then (
        parser.index <- parser.index + 1;
        collect ({ line with text = "" } :: acc))
      else
        let indent = indentation line in
        if indent <= parent_indent then List.rev acc
        else (
          parser.index <- parser.index + 1;
          collect (line :: acc))
  in
  let source_lines = collect [] in
  let content_indent =
    List.fold_left
      (fun minimum line ->
        if String.trim line.text = "" then minimum
        else min minimum (indentation line))
      max_int source_lines
  in
  if source_lines <> [] && content_indent <= parent_indent then
    yaml_fail (current parser) "invalid block scalar indentation";
  let lines =
    List.map
      (fun line ->
        if String.trim line.text = "" then ""
        else String.sub line.text content_indent
          (String.length line.text - content_indent))
      source_lines
  in
  let core =
    match style with
    | '|' -> String.concat "\n" lines
    | '>' -> fold lines
    | _ -> yaml_fail header_line "invalid block scalar header"
  in
  let with_final_newline = if lines = [] then "" else core ^ "\n" in
  match chomp with
  | '-' -> remove_trailing_newlines with_final_newline
  | '+' -> with_final_newline
  | _ ->
    let stripped = remove_trailing_newlines with_final_newline in
    if stripped = "" then "" else stripped ^ "\n"

let rec parse_mapping parser indent =
  skip_ignored parser;
  let rec loop acc =
    skip_ignored parser;
    if finished parser then Mapping (List.rev acc)
    else
      let line = current parser in
      let line_indent = indentation line in
      if line_indent < indent || sequence_line line indent then Mapping (List.rev acc)
      else if line_indent > indent then yaml_fail line "unexpected indentation"
      else
        (match find_colon line.text indent with
         | None -> yaml_fail line "expected a key followed by ':'"
         | Some colon ->
           let key =
             String.trim (String.sub line.text indent (colon - indent))
           in
           if key = "" then yaml_fail line "empty mapping key";
           if List.exists (fun (existing, _) -> existing = key) acc then
             yaml_fail line ("duplicate mapping key: " ^ key);
           let rest =
             String.trim
               (String.sub line.text (colon + 1) (String.length line.text - colon - 1))
           in
           parser.index <- parser.index + 1;
           let value =
             if rest = "" || rest.[0] = '#' then (
               skip_ignored parser;
               if finished parser then Null
               else
                 let next = current parser in
                 let next_indent = indentation next in
                 if next_indent > indent
                    || (next_indent = indent && sequence_line next indent) then
                   parse_node parser next_indent
                 else Null)
             else if rest.[0] = '>' || rest.[0] = '|' then
               Scalar (parse_block parser indent rest line)
             else scalar rest line
           in
           loop ((key, value) :: acc))
  in
  loop []

and parse_sequence parser indent =
  skip_ignored parser;
  let rec loop acc =
    skip_ignored parser;
    if finished parser then Sequence (List.rev acc)
    else
      let line = current parser in
      let line_indent = indentation line in
      if line_indent < indent || not (sequence_line line indent) then
        Sequence (List.rev acc)
      else if line_indent > indent then yaml_fail line "unexpected indentation"
      else
        let rest =
          String.trim
            (String.sub line.text (indent + 1) (String.length line.text - indent - 1))
        in
        parser.index <- parser.index + 1;
        let value =
          if rest = "" || rest.[0] = '#' then (
            skip_ignored parser;
            if finished parser then Null
            else
              let next = current parser in
              let next_indent = indentation next in
              if next_indent > indent then parse_node parser next_indent else Null)
          else scalar rest line
        in
        loop (value :: acc)
  in
  loop []

and parse_node parser indent =
  skip_ignored parser;
  if finished parser then Null
  else if sequence_line (current parser) indent then parse_sequence parser indent
  else parse_mapping parser indent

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
  let parser = { lines; index = 0 } in
  try
    skip_ignored parser;
    if finished parser then Error "empty YAML frontmatter"
    else if indentation (current parser) <> 0 then Error "frontmatter must start at indentation zero"
    else
      let value = parse_mapping parser 0 in
      skip_ignored parser;
      if finished parser then Ok value
      else Error (Printf.sprintf "line %d: unexpected content" (current parser).number)
  with Yaml_error message -> Error message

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
