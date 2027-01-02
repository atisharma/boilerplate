
let ( let* ) = Result.bind

type capability = {
  schemas : Yojson.Basic.t list;
  execute :
    session_dir:string -> id:string -> call:Model.tool_call ->
    (Tool.output, string) result;
  execute_detailed :
    store:Store.capability ->
    provider_model:string -> models_path:string -> session_dir:string -> id:string ->
    call:Model.tool_call ->
    (Tool.output * Yojson.Basic.t option, string) result;
  output_text : Tool.output -> string;
}

let function_schema name description properties required =
  `Assoc
    ["type", `String "function";
     "function", `Assoc ["name", `String name; "description", `String description;
                         "parameters", `Assoc ["type", `String "object";
                                               "properties", properties;
                                               "required", `List required]]]

let string_property = `Assoc ["type", `String "string"]

let described description property =
  match property with
  | `Assoc fields -> `Assoc (fields @ ["description", `String description])
  | property -> property

let timeout_property =
  described
    "Optional positive timeout in seconds for this tool call; overrides [sandbox] tool_timeout_seconds / BOILERPLATE_TOOL_TIMEOUT (default 30 seconds)"
    (`Assoc ["type", `String "integer"; "minimum", `Int 1])

let edit_timeout_property =
  described
    "Optional positive timeout in seconds for the post-edit lint command; overrides [sandbox] tool_timeout_seconds / BOILERPLATE_TOOL_TIMEOUT (default 30 seconds)"
    (`Assoc ["type", `String "integer"; "minimum", `Int 1])

let shell_timeout_property =
  described
    "Optional positive timeout in seconds; persistent calls have no deadline when omitted, while one-shot calls override [sandbox] tool_timeout_seconds / BOILERPLATE_TOOL_TIMEOUT (default 30 seconds)"
    (`Assoc ["type", `String "integer"; "minimum", `Int 1])

let one_shot_shell_schema =
  function_schema "shell" "Run a shell command in the attached project or session workspace"
    (`Assoc ["command", string_property; "timeout_seconds", timeout_property])
    [`String "command"]

let shell_schema =
  function_schema "shell" "Run a shell command in the attached project or session workspace"
    (`Assoc
       ["command", string_property;
        "timeout_seconds", shell_timeout_property;
        "persistent",
        described
          "Start a session-scoped persistent command and return immediately; requires a non-empty id and has no default timeout"
          (`Assoc ["type", `String "boolean"; "default", `Bool false]);
        "id",
        described
          "Required non-empty stable ID for a persistent command; invalid for one-shot calls"
          string_property])
    [`String "command"]

let process_schema =
  function_schema "process"
    "Inspect output from, or stop, a persistent shell command"
    (`Assoc
       ["action",
        `Assoc
          ["type", `String "string";
           "enum", `List (List.map (fun action -> `String action) ["status"; "output"; "stop"])];
        "id",
        described "ID of a persistent command owned by this session" string_property])
    [`String "action"; `String "id"]

let read_schema =
  function_schema "read_file"
    "Read a file from the attached project or session workspace, a configured sandbox mount, read-only .boilerplate-docs documentation, or .boilerplate-results; optional offset/limit pages whole lines, and byteOffset/byteLimit pages raw bytes for long lines; cannot combine the two modes"
    (`Assoc
       ["path", string_property;
        "offset",
        described "Zero-based line offset; default 0; cannot combine with byteOffset/byteLimit"
          (`Assoc ["type", `String "integer"; "minimum", `Int 0; "default", `Int 0]);
        "limit",
        described "Lines per page when offset or limit is supplied; 1..2000, default 400"
          (`Assoc
             ["type", `String "integer"; "minimum", `Int 1; "maximum", `Int 2000;
              "default", `Int 400]);
        "byteOffset",
        described "Zero-based byte offset for byte paging; default 0; cannot combine with offset/limit"
          (`Assoc ["type", `String "integer"; "minimum", `Int 0; "default", `Int 0]);
        "byteLimit",
        described "Bytes per page when byteOffset or byteLimit is supplied; 1..1000000, default 8000"
          (`Assoc
             ["type", `String "integer"; "minimum", `Int 1; "maximum", `Int 1_000_000;
              "default", `Int 8_000]);
        "timeout_seconds", timeout_property])
    [`String "path"]

let view_image_schema =
  function_schema "view_image"
    "Load a PNG, JPEG, WebP, or GIF image from the attached project or session workspace"
    (`Assoc ["path", string_property]) [`String "path"]

let write_schema =
  function_schema "write_file" "Write a file in the attached project, session workspace, or a configured read-write sandbox mount"
    (`Assoc
       ["path", string_property; "content", string_property;
        "timeout_seconds", timeout_property])
    [`String "path"; `String "content"]

let edit_schema =
  function_schema "edit_file"
    "Replace exact text in an attached project, workspace, or configured read-write sandbox mount file; optionally run a lint command after editing"
    (`Assoc
       ["path", string_property;
        "oldText", string_property;
        "newText", string_property;
        "replaceAll",
        `Assoc ["type", `String "boolean"; "default", `Bool false];
        "lint", string_property;
        "timeout_seconds", edit_timeout_property])
    [`String "path"; `String "oldText"; `String "newText"]

let search_schema =
  function_schema "search_files"
    "Search files in the attached project or session workspace, a configured sandbox mount, or the read-only .boilerplate-docs documentation path"
    (`Assoc
       ["pattern", string_property; "path", string_property;
        "regex",
        described "Treat pattern as an rg regex instead of a fixed string (default false)"
          (`Assoc ["type", `String "boolean"; "default", `Bool false]);
        "mode",
        described "Result mode: content, files_with_matches, or count (default content)"
          (`Assoc
             ["type", `String "string";
              "enum", `List [`String "content"; `String "files_with_matches"; `String "count"];
              "default", `String "content"]);
        "contextLines",
        described "Content-mode context lines around each match, from 0 through 5 (default 0)"
          (`Assoc
             ["type", `String "integer"; "minimum", `Int 0; "maximum", `Int 5;
              "default", `Int 0]);
        "glob",
        described "Optional non-empty rg glob without NUL"
          (`Assoc ["type", `String "string"; "minLength", `Int 1]);
        "limit",
        described "Maximum result lines returned, from 1 through 200 (default 100)"
          (`Assoc
             ["type", `String "integer"; "minimum", `Int 1; "maximum", `Int 200;
              "default", `Int 100]);
        "offset",
        described "Non-negative number of result lines to skip (default 0)"
          (`Assoc ["type", `String "integer"; "minimum", `Int 0; "default", `Int 0]);
        "maxColumns",
        described "Optional maximum columns per line, from 1 through 500"
          (`Assoc
             ["type", `String "integer"; "minimum", `Int 1; "maximum", `Int 500]);
        "timeout_seconds", timeout_property])
    [`String "pattern"]

let web_search_schema =
  function_schema "web_search"
    "Search the web through the configured providers; query and queries are mutually exclusive"
    (`Assoc ["query", described "Single query; cannot be combined with queries" string_property;
            "queries",
            described "Multiple queries; cannot be combined with query"
              (`Assoc
                 ["anyOf",
                  `List [`Assoc ["type", `String "string"];
                         `Assoc ["type", `String "array"; "items", string_property]]]);
            "numResults",
            `Assoc ["type", `String "integer"; "minimum", `Int 1; "maximum", `Int 20];
            "includeContent", `Assoc ["type", `String "boolean"];
            "domainFilter",
            `Assoc
              ["anyOf",
               `List [`Assoc ["type", `String "string"];
                      `Assoc ["type", `String "array"; "items", string_property]]];
            "recencyFilter",
            `Assoc
              ["type", `String "string";
               "enum", `List [`String "day"; `String "week"; `String "month"; `String "year"]];
            "provider",
            `Assoc
              ["description",
               `String "auto, all, mwmbl, mojeek, kagi, command, or searxng";
               "anyOf",
               `List [`Assoc ["type", `String "string"];
                      `Assoc ["type", `String "array"; "items", string_property]]]])
    []

let string_or_array_schema =
  `Assoc
    ["anyOf",
     `List [`Assoc ["type", `String "string"];
            `Assoc ["type", `String "array"; "items", string_property]]]

let int_property =
  `Assoc ["type", `String "integer"; "minimum", `Int 0]

let enum_property values =
  `Assoc ["type", `String "string"; "enum", `List (List.map (fun value -> `String value) values)]

let fetch_content_schema =
  function_schema "fetch_content"
    "Fetch web pages or read retained search/fetched content. With responseId and findText, searches the entire retained text without source windowing, pages matches with offset/limit, returns matched source text (clipped to 200 bytes), 0-based Unicode character position, and bounded escaped context (up to 200 preceding and 500 following bytes, UTF-8 aligned, ellipses when clipped). findMode defaults to ASCII case-insensitive; exact is case-sensitive. No matches returns 'Content not found.'; an offset past the match count returns 'No matches in requested range (offset N, total M).'; match pages start with 'Showing matches A-B of T.' then '[i] position P: <matched>' and '    context: <context>'. A page is capped at 50 matches and 65,536 bytes with a truncation notice naming the next offset. url and urls are mutually exclusive"
    (`Assoc
       ["url", described "Single URL; cannot be combined with urls" string_property;
        "urls", described "Multiple URLs; cannot be combined with url" string_or_array_schema;
        "responseId",
        described "Retained search or fetched cache ID; excludes url and urls"
          string_property;
        "offset",
        described
          "With responseId only; non-negative byte offset into stored text, or number of matches to skip when findText is present"
          int_property;
        "limit",
        described
          "With responseId only; non-negative maximum bytes without findText or matches with findText; 0 returns all remaining bytes or all matches subject to the page cap"
          int_property;
        "findText",
        described
          "With responseId only; searches the entire retained text and returns each matched text, 0-based character position, and bounded escaped context; ASCII case-insensitive by default"
          string_property;
        "findMode",
        described
          "With responseId and findText only; exact (case-sensitive) or case-insensitive (default; ASCII folding)"
          (enum_property ["exact"; "case-insensitive"])])
    []

let bounded_int_property ~default ~minimum ~maximum =
  let fields =
    ["type", `String "integer"; "minimum", `Int minimum; "maximum", `Int maximum]
  in
  let fields =
    match default with
    | None -> fields
    | Some value -> fields @ ["default", `Int value]
  in
  `Assoc fields

let memory_read_schema =
  function_schema "memory_read"
    "Read confined memory, notes, subjects, daily UTC logs, arbitrary root files, or list the memory tree"
    (`Assoc
       ["target",
        enum_property ["long_term"; "scratchpad"; "daily"; "note"; "subject"; "file"; "list"];
        "date", string_property; "path", string_property])
    [`String "target"]

let memory_write_schema =
  function_schema "memory_write"
    "Append or atomically overwrite confined long-term, daily UTC, notes/, or subjects/ memory content"
    (`Assoc
       ["target", enum_property ["long_term"; "daily"; "note"; "subject"];
        "content", string_property;
        "mode",
        `Assoc
          ["type", `String "string";
           "enum", `List [`String "append"; `String "overwrite"];
           "default", `String "append"];
        "date", string_property; "path", string_property])
    [`String "target"; `String "content"]

let memory_edit_schema =
  function_schema "memory_edit"
    "Replace exact text in confined long-term, daily UTC, notes/, or subjects/ memory; requires a unique match unless replaceAll is true"
    (`Assoc
       ["target", enum_property ["long_term"; "daily"; "note"; "subject"];
        "date", string_property; "path", string_property;
        "oldText", string_property; "newText", string_property;
        "replaceAll",
        `Assoc ["type", `String "boolean"; "default", `Bool false]])
    [`String "target"; `String "oldText"; `String "newText"]

let memory_forget_schema =
  function_schema "memory_forget"
    "Remove exact text from confined memory by replacing it with an empty string; requires a unique match unless replaceAll is true"
    (`Assoc
       ["target", enum_property ["long_term"; "daily"; "note"; "subject"];
        "date", string_property; "path", string_property;
        "oldText", string_property;
        "replaceAll",
        `Assoc ["type", `String "boolean"; "default", `Bool false]])
    [`String "target"; `String "oldText"]

let memory_delete_schema =
  function_schema "memory_delete"
    "Delete an entire confined long-term, daily UTC, notes/, or subjects/ memory file; confirm must be true"
    (`Assoc
       ["target", enum_property ["long_term"; "daily"; "note"; "subject"];
        "date", string_property; "path", string_property;
        "confirm", `Assoc ["type", `String "boolean"]])
    [`String "target"; `String "confirm"]

let scratchpad_schema =
  function_schema "scratchpad"
    "Maintain stable-ID markdown checkbox items in SCRATCHPAD.md with list, add, update, and remove"
    (`Assoc
       ["action", enum_property ["list"; "add"; "update"; "remove"];
        "text", string_property; "id", string_property;
        "ids",
        `Assoc
          ["type", `String "array"; "items", string_property;
           "minItems", `Int 1];
        "done", `Assoc ["type", `String "boolean"];
        "position",
        `Assoc ["type", `String "integer"; "minimum", `Int 0]])
    [`String "action"]

let todo_schema =
  function_schema "todo"
    "Manage a session-scoped todo list stored as durable session entries with list, add, update, and remove"
    (`Assoc
       ["action", enum_property ["list"; "add"; "update"; "remove"];
        "text", string_property; "id", string_property;
        "status",
        `Assoc
          ["type", `String "string";
           "enum", `List [`String "pending"; `String "in_progress";
                          `String "completed"; `String "cancelled"]];
        "done", `Assoc ["type", `String "boolean"];
        "ids",
        `Assoc
          ["type", `String "array"; "items", string_property;
           "minItems", `Int 1]])
    [`String "action"]

let memory_search_schema =
  function_schema "memory_search"
    "Search bounded Markdown memory files using case-insensitive whole words with simple s/es stemming"
    (`Assoc
       ["query", string_property;
        "limit", bounded_int_property ~default:(Some 5) ~minimum:1 ~maximum:20])
    [`String "query"]

let session_list_schema =
  function_schema "session_list"
    "List session JSONL files newest first, including raw entry counts for valid sessions"
    (`Assoc []) []

let session_search_schema =
  function_schema "session_search"
    "Search rendered raw session entries and text workspace artifacts read-only with SQLite FTS5, optional UTC bounds, reranking, recency boost, and paging"
    (`Assoc
       ["query", string_property;
        "mode",
        described "Match mode: or (default), and, or exact phrase"
          (`Assoc
             ["type", `String "string";
              "enum", `List [ `String "or"; `String "and"; `String "phrase" ];
              "default", `String "or" ]);
        "limit", bounded_int_property ~default:(Some 5) ~minimum:1 ~maximum:20;
        "page",
        described "1-based result page (default 1)"
          (`Assoc
             ["type", `String "integer"; "minimum", `Int 1; "default", `Int 1]);
        "since",
        described "Inclusive lower bound as an ISO 8601 UTC timestamp"
          string_property;
        "until",
        described "Exclusive upper bound as an ISO 8601 UTC timestamp"
          string_property;
        "session_id",
        described "Optional session id or non-empty array of session ids; restricts entries and their workspace artifacts"
          (`Assoc
             ["oneOf",
              `List
                [ string_property;
                  `Assoc
                    ["type", `String "array"; "items", string_property;
                     "minItems", `Int 1] ]])])
    [`String "query"]

let session_read_schema =
  function_schema "session_read"
    "Read a bounded page of raw session entries by zero-based raw offset or entry_id"
    (`Assoc
       ["id", string_property;
        "entry_id",
        described "Select exactly one raw entry; cannot be combined with offset, limit, or tail"
          string_property;
        "offset",
        described "Zero-based raw entry offset; cannot be combined with entry_id or tail"
          (`Assoc ["type", `String "integer"; "minimum", `Int 0]);
        "limit",
        described "Page size from 1 through 50 (default 20); cannot be combined with entry_id or tail"
          (bounded_int_property ~default:(Some 20) ~minimum:1 ~maximum:50);
        "tail",
        described "Select the last message entry only; cannot be combined with entry_id, offset, or limit"
          (`Assoc ["type", `String "boolean"; "default", `Bool false])])
    [`String "id"]

let state_schema =
  function_schema "state"
    "Return bounded read-only state for the active session and run (model, sandbox network and mounts, reranker status, counters, compaction)"
    (`Assoc []) []

let compact_context_schema =
  function_schema "compact_context"
    "Compact older conversation context at an opportune time; optionally keep recent user turns"
    (`Assoc
       ["keep_user_turns",
        `Assoc ["type", `String "integer"; "minimum", `Int 0; "default", `Int 1]])
    []

let subagent_schema =
  function_schema "subagent"
    "Run blocking tasks or start, resume, inspect, steer, cancel, read, wait, and list roles for process-scoped child subagents"
    (`Assoc
       ["action",
        `Assoc
          ["type", `String "string";
           "enum", `List (List.map (fun action -> `String action)
                              ["run"; "start"; "resume"; "status"; "steer"; "cancel";
                               "read"; "wait"; "roles"]);
           "default", `String "run";
           "description",
           `String "run blocks and returns replies (default); start returns running handles without waiting; resume starts a new child from id's transcript; status inspects tracked children; steer queues a message for one running child; cancel terminates one child; read returns a bounded page of a child's transcript; wait blocks until a tracked child finishes or the wait deadline passes; roles lists configured subagent roles"];
        "tasks",
        `Assoc
          ["type", `String "array"; "items", string_property; "minItems", `Int 1;
           "description",
           `String "Required for run, start, and resume; run accepts batches of four, start and resume accept at most four tasks"];
        "resume_from",
        described
          "Optional previous child session id for run/start; copies its non-usage transcript entries into the new child"
          string_property;
        "id",
        described
          "Optional filter for status; required for resume, steer, cancel, read, and wait; identifies a child id or sessionId"
          string_property;
        "entry_id",
        described "For read: select exactly one raw entry; cannot be combined with offset, limit, or tail"
          string_property;
        "offset",
        described "For read: zero-based raw entry offset; cannot be combined with entry_id or tail"
          (`Assoc ["type", `String "integer"; "minimum", `Int 0]);
        "limit",
        described "For read: page size from 1 through 50 (default 20); cannot be combined with entry_id or tail"
          (bounded_int_property ~default:(Some 20) ~minimum:1 ~maximum:50);
        "tail",
        described "For read: select the last message entry only; cannot be combined with entry_id, offset, or limit"
          (`Assoc ["type", `String "boolean"; "default", `Bool false]);
        "reason",
        described "For cancel: optional reason recorded as cancelReason; at most 256 bytes"
          (`Assoc ["type", `String "string"; "maxLength", `Int 256]);
        "message",
        described
          "Required non-empty steering text for steer; at most 4096 bytes; queued only for the selected running child"
          (`Assoc ["type", `String "string"; "maxLength", `Int 4096]);
        "tools",
        `Assoc
          ["type", `String "array"; "items", string_property;
           "description",
           `String "Optional allowlist for run/start; omitted uses the agent role allowlist when present, otherwise all standard tools except subagent and process; persistent shell calls are rejected; explicit empty grants no tools"];
        "agent",
        described
          "Optional named subagent role for run/start; explicit tools, profile, and thinking override role defaults"
          string_property;
        "profile", string_property;
        "thinking",
        `Assoc
          ["type", `String "string";
           "enum", `List (List.map (fun level -> `String level) Model_profile.levels)];
        "timeout_seconds",
        `Assoc
          ["type", `String "integer"; "minimum", `Int 1;
           "description",
           `String "Optional parent-set timeout in seconds: for run and start, overrides [subagent] timeout_seconds and BOILERPLATE_SUBAGENT_TIMEOUT for this call (default 600 seconds); for wait, the wait deadline is now plus this many seconds (default: the child's own deadline)"]])
    []

let skill_list_schema =
  function_schema "skill_list" "List validated read-only skills and diagnostics"
    (`Assoc []) []

let skill_read_schema =
  function_schema "skill_read" "Read a skill or one of its confined resources"
    (`Assoc ["name", string_property; "path", string_property])
    [`String "name"]

let schemas =
  [shell_schema; process_schema; read_schema; view_image_schema; write_schema; edit_schema; search_schema;
   web_search_schema; fetch_content_schema; subagent_schema; skill_list_schema; skill_read_schema;
   memory_read_schema; memory_write_schema; memory_edit_schema; memory_forget_schema;
   memory_delete_schema; scratchpad_schema; todo_schema; memory_search_schema;
   session_list_schema; session_search_schema; session_read_schema; state_schema;
   compact_context_schema]

let schema_name schema =
  match Util.field "function" schema with
  | Some function_json -> Util.string_field "name" function_json
  | None -> None

let subagent_tool_names =
  schemas
  |> List.filter_map schema_name
  |> List.filter (fun name -> name <> "subagent" && name <> "process")

let parse_subagent_tools_values values =
  let rec parse = function
    | [] -> Ok []
    | `String name :: rest -> (
      match parse rest with
      | Error error -> Error error
      | Ok names -> Ok (name :: names))
    | _ -> Error "subagent tools must be an array of strings"
  in
  parse values

let parse_subagent_tools_option arguments =
  match Util.field "tools" arguments with
  | None -> Ok None
  | Some (`List values) -> Result.map Option.some (parse_subagent_tools_values values)
  | Some _ -> Error "subagent tools must be an array of strings"

let validate_subagent_tools tools =
  let* depth = Subagent_depth.current_depth () in
  let* max_depth = Subagent_depth.max_depth () in
  let rec validate = function
    | [] -> Ok ()
    | name :: rest ->
      if List.mem name ("subagent" :: subagent_tool_names) then validate rest
      else Error ("unknown subagent tool: " ^ name)
  in
  let* () = validate tools in
  Subagent_depth.validate_allowlist ~depth ~max_depth ~tools

let required_string name arguments =
  match Util.field name arguments with
  | Some (`String value) -> Ok value
  | _ -> Error (Printf.sprintf "%s must be a string" name)

let parse_string_array value =
  try
    match Yojson.Basic.from_string value with
    | `List values ->
      let rec parse = function
        | [] -> Ok []
        | `String value :: rest -> (
          match parse rest with
          | Error error -> Error error
          | Ok values -> Ok (value :: values))
        | _ -> Error "expected an array of strings"
      in
      parse values
    | _ -> Error "expected an array of strings"
  with Yojson.Json_error message -> Error message

let valid_relative_path path =
  if path = "" || Filename.is_relative path = false || String.contains path '\000' then
    Error "tool path must be a non-empty relative path"
  else if String.contains path '\\' then
    Error "tool path must not contain backslashes"
  else
    let rec check = function
      | [] -> Ok ()
      | ".." :: _ -> Error "tool path contains traversal"
      | "" :: _ -> Error "tool path contains an empty component"
      | _ :: rest -> check rest
    in
    check (String.split_on_char '/' path)

let results_mount_name = ".boilerplate-results"
let results_sandbox_mount = "/opt/boilerplate-results"

let tool_path path =
  if path = Docs.mount_name then Docs.sandbox_mount
  else if String.starts_with ~prefix:(Docs.mount_name ^ "/") path then
    Docs.sandbox_mount
    ^ String.sub path (String.length Docs.mount_name)
        (String.length path - String.length Docs.mount_name)
  else path

let docs_tool_path path =
  match Docs.resolve () with
  | Error error -> Error error
  | Ok None -> Ok path
  | Ok (Some _) -> Ok (tool_path path)

let is_results_path path =
  path = results_mount_name
  || String.starts_with ~prefix:(results_mount_name ^ "/") path

let results_tool_path path =
  if path = results_mount_name then results_sandbox_mount
  else if is_results_path path then
    results_sandbox_mount
    ^ String.sub path (String.length results_mount_name)
        (String.length path - String.length results_mount_name)
  else path

let file_tool_path path =
  let* path = docs_tool_path path in
  Ok (results_tool_path path)

let optional_int name arguments =
  match Util.field name arguments with
  | None -> Ok None
  | Some (`Int value) when value >= 0 -> Ok (Some value)
  | _ -> Error (name ^ " must be a non-negative integer")

let optional_positive_int name arguments =
  match Util.field name arguments with
  | None -> Ok None
  | Some (`Int value) when value > 0 -> Ok (Some value)
  | _ -> Error (name ^ " must be a positive integer")

let optional_read_limit arguments =
  match Util.field "limit" arguments with
  | None -> Ok None
  | Some (`Int value) when value >= 1 && value <= 2000 -> Ok (Some value)
  | Some _ -> Error "limit must be an integer between 1 and 2000"

let byte_page_default = 8_000
let byte_page_maximum = 1_000_000

let optional_byte_limit arguments =
  match Util.field "byteLimit" arguments with
  | None -> Ok None
  | Some (`Int value) when value >= 1 && value <= byte_page_maximum ->
    Ok (Some value)
  | Some _ ->
    Error
      (Printf.sprintf "byteLimit must be an integer between 1 and %d"
         byte_page_maximum)

let optional_string name arguments =
  match Util.field name arguments with
  | None -> Ok None
  | Some (`String value) -> Ok (Some value)
  | _ -> Error (name ^ " must be a string")

let edit_max_bytes = 16 * 1024 * 1024

let field_with_alias name alias arguments =
  match Util.field name arguments with
  | Some value -> Some value
  | None -> Util.field alias arguments

let required_aliased_string name alias arguments =
  match field_with_alias name alias arguments with
  | Some (`String value) -> Ok value
  | _ -> Error (name ^ " must be a string")

let optional_replace_all arguments =
  match field_with_alias "replaceAll" "replace_all" arguments with
  | None -> Ok false
  | Some (`Bool value) -> Ok value
  | Some _ -> Error "replaceAll must be a boolean"

let canonical_directory path =
  try
    let resolved = Unix.realpath path in
    if (Unix.lstat resolved).Unix.st_kind = Unix.S_DIR then Ok resolved
    else Error (path ^ " is not a directory")
  with
  | Unix.Unix_error (error, operation, argument) ->
    Error
      (Printf.sprintf "%s: %s %s: %s" path operation argument
         (Unix.error_message error))
  | Sys_error message -> Error message

let canonical_workspace session_dir id =
  let* session_dir = canonical_directory session_dir in
  let path = Filename.concat session_dir (id ^ ".workspace") in
  let* workspace = canonical_directory path in
  if Filename.dirname workspace <> session_dir
     || Filename.basename workspace <> id ^ ".workspace" then
    Error "workspace escapes the session directory"
  else Ok (session_dir, workspace)

let path_within root path =
  let prefix = if root = "/" then "/" else root ^ "/" in
  let length = String.length prefix in
  path = root
  || (String.length path >= length && String.sub path 0 length = prefix)

let unix_error operation argument error =
  Printf.sprintf "%s %s: %s" operation argument (Unix.error_message error)

let canonical_path path =
  try Ok (Unix.realpath path) with
  | Unix.Unix_error (error, operation, argument) ->
    Error
      (Printf.sprintf "%s: %s" path (unix_error operation argument error))
  | Sys_error message -> Error message

let rec check_no_symlink_ancestors path =
  let parent = Filename.dirname path in
  if parent = path then Ok ()
  else
    match Unix.lstat parent with
    | { Unix.st_kind = Unix.S_LNK; _ } ->
      Error (parent ^ " is a symlink escape")
    | _ -> check_no_symlink_ancestors parent
    | exception Unix.Unix_error (Unix.ENOENT, _, _) ->
      check_no_symlink_ancestors parent
    | exception _ -> Ok ()

let valid_absolute_mount_path ~writable path =
  let* () =
    if path = "" || Filename.is_relative path || String.contains path '\000'
       || String.contains path '\\' then
      Error "tool path must be a non-empty absolute path without backslashes"
    else Ok ()
  in
  let components =
    String.split_on_char '/' (String.sub path 1 (String.length path - 1))
  in
  let rec check = function
    | [] -> Ok ()
    | ".." :: _ -> Error "tool path contains traversal"
    | "" :: _ -> Error "tool path contains an empty component"
    | _ :: rest -> check rest
  in
  let* () = check components in
  let* mounts = Sandbox.visible_mounts () in
  let* canonical =
    match canonical_path path with
    | Ok resolved -> Ok resolved
    | Error _ -> (
      let* () =
        match
          try Ok ((Unix.lstat path).Unix.st_kind) with
          | Unix.Unix_error (Unix.ENOENT, _, _) -> Ok Unix.S_REG
          | Unix.Unix_error (error, operation, argument) ->
            Error (unix_error operation argument error)
          | Sys_error message -> Error message
        with
        | Ok Unix.S_LNK -> Error (path ^ " is a symlink escape")
        | Ok _ -> Ok ()
        | Error error -> Error (path ^ ": " ^ error)
      in
      match canonical_path (Filename.dirname path) with
      | Ok parent -> Ok (Filename.concat parent (Filename.basename path))
      | Error _ -> (
        (* Path and parent not resolvable in this namespace. Walk up the
           directory tree to detect symlinks in existing ancestors before
           falling back to the raw path. *)
        let* () = check_no_symlink_ancestors path in
        Ok path))
  in
  let effective =
    List.fold_left
      (fun best mount ->
        if path_within mount.Sandbox.path canonical then
          match best with
          | None -> Some mount
          | Some current ->
            let current_len = String.length current.Sandbox.path in
            let mount_len = String.length mount.Sandbox.path in
            if mount_len > current_len
               || (mount_len = current_len
                   && mount.Sandbox.access = "read-write")
            then Some mount
            else best
        else best)
      None mounts
  in
  match effective with
  | Some mount
    when mount.Sandbox.access = "read-write"
         || (not writable && mount.Sandbox.access <> "read-write") ->
    Ok canonical
  | Some _ -> Error "tool path is not in a read-write mount"
  | None -> Error "tool path is outside the configured mounts"

let valid_tool_path ~writable path =
  if Filename.is_relative path then valid_relative_path path
  else Result.map (fun _ -> ()) (valid_absolute_mount_path ~writable path)

let check_edit_file path resolved =
  try
    let stats = Unix.lstat resolved in
    if stats.Unix.st_kind <> Unix.S_REG then
      Error (path ^ " is not a regular file")
    else if stats.Unix.st_size > edit_max_bytes then
      Error
        (Printf.sprintf "%s exceeds %d bytes" path edit_max_bytes)
    else Ok (resolved, stats.Unix.st_perm)
  with
  | Unix.Unix_error (error, operation, argument) ->
    Error
      (Printf.sprintf "%s: %s" path (unix_error operation argument error))
  | Sys_error message -> Error message

let resolve_edit_path ~root ~root_label path =
  let candidate = Filename.concat root path in
  let parent = Filename.dirname candidate in
  let* resolved_parent = canonical_path parent in
  if not (path_within root resolved_parent) then
    Error ("tool path escapes the " ^ root_label)
  else
    let resolved = Filename.concat resolved_parent (Filename.basename candidate) in
    check_edit_file path resolved

let find_substring text pattern start =
  if pattern = "" then None
  else
    let text_length = String.length text in
    let pattern_length = String.length pattern in
    let last = text_length - pattern_length in
    let rec loop index =
      if index > last then None
      else if text.[index] = pattern.[0]
              && (pattern_length = 1
                  || String.sub text index pattern_length = pattern) then
        Some index
      else loop (index + 1)
    in
    loop start

let count_occurrences text pattern =
  let pattern_length = String.length pattern in
  let rec loop offset count first =
    match find_substring text pattern offset with
    | None -> count, first
    | Some index ->
      let first = match first with Some _ -> first | None -> Some index in
      loop (index + pattern_length) (count + 1) first
  in
  loop 0 0 None

let replace_occurrences text pattern replacement =
  let pattern_length = String.length pattern in
  let buffer = Buffer.create (String.length text) in
  let rec loop offset =
    match find_substring text pattern offset with
    | None -> Buffer.add_substring buffer text offset (String.length text - offset)
    | Some index ->
      Buffer.add_substring buffer text offset (index - offset);
      Buffer.add_string buffer replacement;
      loop (index + pattern_length)
  in
  loop 0;
  Buffer.contents buffer

let first_line_number text index =
  let rec loop position line =
    if position >= index then line
    else
      loop (position + 1)
        (if text.[position] = '\n' then line + 1 else line)
  in
  loop 0 1

let remove_temp path =
  try Unix.unlink path with Unix.Unix_error _ | Sys_error _ -> ()

let write_all fd text =
  let bytes = Bytes.of_string text in
  let length = Bytes.length bytes in
  let rec loop offset =
    if offset = length then Ok ()
    else
      let written = Unix.write fd bytes offset (length - offset) in
      if written <= 0 then Error "could not write temporary file"
      else loop (offset + written)
  in
  loop 0

let write_atomic path directory mode contents =
  let* temp =
    try Ok (Filename.temp_file ~temp_dir:directory ".edit-file" ".tmp") with
    | Sys_error message -> Error message
  in
  let result =
    try
      let fd = Unix.openfile temp [Unix.O_WRONLY; Unix.O_TRUNC] 0o600 in
      let write_result =
        try write_all fd contents with
        | Unix.Unix_error (error, operation, argument) ->
          Error (unix_error operation argument error)
      in
      let close_result =
        try
          Unix.close fd;
          Ok ()
        with Unix.Unix_error (error, operation, argument) ->
          Error (unix_error operation argument error)
      in
      match write_result, close_result with
      | Error error, _ -> Error error
      | Ok (), Error error -> Error error
      | Ok (), Ok () -> (
        try
          Unix.chmod temp mode;
          Unix.rename temp path;
          Ok ()
        with Unix.Unix_error (error, operation, argument) ->
          Error (unix_error operation argument error))
    with
    | Unix.Unix_error (error, operation, argument) ->
      Error (unix_error operation argument error)
    | Sys_error message -> Error message
  in
  (match result with Error _ -> remove_temp temp | Ok () -> ());
  result

let edit_confirmation text path count first =
  let line =
    match first with
    | Some index -> first_line_number text index
    | None -> assert false
  in
  Printf.sprintf "edited %s: replaced %d occurrence(s); first at line %d\n"
    path count line

let execute_tool ~timeout_seconds ~session_dir ~id ~argv =
  match timeout_seconds with
  | None -> Tool.execute ~session_dir ~id ~argv
  | Some timeout_seconds ->
    Tool.execute_with_timeout ~session_dir ~id ~timeout_seconds ~argv

type search_mode =
  | Search_content
  | Search_files_with_matches
  | Search_count

type search_options = {
  regex : bool;
  mode : search_mode;
  context_lines : int;
  glob : string option;
  limit : int;
  offset : int;
  max_columns : int option;
}

let search_integer name ~minimum ~maximum ~default arguments =
  match Util.field name arguments with
  | None -> Ok default
  | Some (`Int value) when value >= minimum && value <= maximum -> Ok value
  | Some _ ->
    Error
      (Printf.sprintf "%s must be an integer between %d and %d" name minimum maximum)

let parse_search_options arguments =
  let* regex =
    match Util.field "regex" arguments with
    | None -> Ok false
    | Some (`Bool value) -> Ok value
    | Some _ -> Error "regex must be a boolean"
  in
  let* mode =
    match Util.field "mode" arguments with
    | None | Some (`String "content") -> Ok Search_content
    | Some (`String "files_with_matches") -> Ok Search_files_with_matches
    | Some (`String "count") -> Ok Search_count
    | Some _ ->
      Error "mode must be one of content, files_with_matches, count"
  in
  let* context_lines =
    search_integer "contextLines" ~minimum:0 ~maximum:5 ~default:0 arguments
  in
  let* () =
    if mode <> Search_content && Util.field "contextLines" arguments <> None then
      Error "contextLines is only valid in content mode"
    else Ok ()
  in
  let* glob = optional_string "glob" arguments in
  let* () =
    match glob with
    | Some value when value = "" || String.contains value '\000' ->
      Error "glob must be a non-empty string without NUL"
    | _ -> Ok ()
  in
  let* limit =
    search_integer "limit" ~minimum:1 ~maximum:200 ~default:100 arguments
  in
  let* offset_value = optional_int "offset" arguments in
  let offset = Option.value ~default:0 offset_value in
  let* max_columns =
    match Util.field "maxColumns" arguments with
    | None -> Ok None
    | Some (`Int value) when value >= 1 && value <= 500 -> Ok (Some value)
    | Some _ -> Error "maxColumns must be an integer between 1 and 500"
  in
  let* () =
    if offset > max_int - limit then Error "offset is too large for limit" else Ok ()
  in
  let options =
    { regex; mode; context_lines; glob; limit; offset; max_columns }
  in
  Ok options

let search_argv ~pattern ~path options =
  let fixed_strings = if options.regex then [] else ["--fixed-strings"] in
  let mode =
    match options.mode with
    | Search_content -> ["--line-number"]
    | Search_files_with_matches -> ["-l"]
    | Search_count -> ["-c"]
  in
  let context =
    if options.mode = Search_content && options.context_lines > 0 then
      ["-C"; string_of_int options.context_lines]
    else []
  in
  let glob =
    match options.glob with
    | None -> []
    | Some value -> ["-g"; value]
  in
  let max_columns =
    match options.max_columns with
    | None -> []
    | Some value ->
      ["--max-columns"; string_of_int value; "--max-columns-preview"]
  in
  ["/usr/bin/rg"]
  @ fixed_strings @ mode @ context @ glob @ max_columns @ ["--"; pattern; path]

let split_output_lines text =
  let length = String.length text in
  let rec loop start index lines =
    if index = length then
      if start = length then List.rev lines
      else List.rev (String.sub text start (length - start) :: lines)
    else if text.[index] = '\n' then
      let line = String.sub text start (index - start + 1) in
      loop (index + 1) (index + 1) (line :: lines)
    else loop start (index + 1) lines
  in
  loop 0 0 []

let drop_output_lines count lines =
  let rec drop count lines =
    if count <= 0 then lines
    else
      match lines with
      | [] -> []
      | _ :: rest -> drop (count - 1) rest
  in
  drop count lines

let take_output_lines count lines =
  let rec take count acc lines =
    if count <= 0 then List.rev acc
    else
      match lines with
      | [] -> List.rev acc
      | line :: rest -> take (count - 1) (line :: acc) rest
  in
  take count [] lines

let paginate_search_output ~offset ~limit output =
  let lines = split_output_lines output.Tool.stdout in
  let remaining = drop_output_lines offset lines in
  let page = take_output_lines limit remaining in
  let after_page = drop_output_lines limit remaining in
  let has_more = after_page <> [] in
  let stdout = String.concat "" page in
  let stdout =
    if not has_more then stdout
    else
      let next_offset = offset + List.length page in
      let separator =
        if stdout = "" || stdout.[String.length stdout - 1] = '\n' then ""
        else "\n"
      in
      stdout
      ^ separator
      ^ Printf.sprintf
          "... truncated after %d results; use offset %d to continue.\n"
          (List.length page) next_offset
  in
  { output with
    Tool.stdout = stdout;
    Tool.truncated = output.Tool.truncated || has_more }

let execute_search_files ~session_dir ~id arguments =
  let* pattern = required_string "pattern" arguments in
  let* path =
    match Util.field "path" arguments with
    | None -> Ok "."
    | Some (`String path) -> Ok path
    | Some _ -> Error "path must be a string"
  in
  let* timeout_seconds =
    optional_positive_int "timeout_seconds" arguments
  in
  let* options = parse_search_options arguments in
  let* () = valid_tool_path ~writable:false path in
  let* path = file_tool_path path in
  let argv = search_argv ~pattern ~path options in
  match execute_tool ~timeout_seconds ~session_dir ~id ~argv with
  | Error error -> Error error
  | Ok output ->
    Ok
      (paginate_search_output ~offset:options.offset ~limit:options.limit output)

let append_warning_lines text warnings =
  List.fold_left
    (fun text warning ->
      let separator =
        if text = "" || text.[String.length text - 1] = '\n' then "" else "\n"
      in
      text ^ separator ^ warning ^ "\n")
    text warnings

let regular_file_line_count path =
  let missing_file () =
    try
      let stats = Unix.stat (Filename.dirname path) in
      if stats.Unix.st_kind = Unix.S_DIR then Some 0 else None
    with Unix.Unix_error _ | Sys_error _ -> None
  in
  let opened =
    try
      let stats = Unix.lstat path in
      if stats.Unix.st_kind <> Unix.S_REG then Error `Unreadable
      else Ok (Unix.openfile path [Unix.O_RDONLY] 0)
    with
    | Unix.Unix_error (Unix.ENOENT, _, _) -> Error `Missing
    | Unix.Unix_error _ | Sys_error _ -> Error `Unreadable
  in
  match opened with
  | Error `Missing -> missing_file ()
  | Error `Unreadable -> None
  | Ok fd ->
    (try
       Fun.protect
         ~finally:(fun () -> Unix.close fd)
         (fun () ->
           if (Unix.fstat fd).Unix.st_kind <> Unix.S_REG then None
           else
             let buffer = Bytes.create (64 * 1024) in
             let rec scan offset count newlines last =
               if offset = count then read_chunk newlines last
               else
                 let character = Bytes.get buffer offset in
                 scan (offset + 1) count
                   (newlines + if character = '\n' then 1 else 0)
                   (Some character)
             and read_chunk newlines last =
               let count = Unix.read fd buffer 0 (Bytes.length buffer) in
               if count = 0 then
                 let finished =
                   match last with
                   | None | Some '\n' -> newlines
                   | Some _ -> newlines + 1
                 in
                 Some finished
               else scan 0 count newlines last
             in
             read_chunk 0 None)
     with Unix.Unix_error _ | Sys_error _ -> None)

let resolve_relative_write_path ~root path =
  let candidate = Filename.concat root path in
  let* parent = canonical_path (Filename.dirname candidate) in
  if not (path_within root parent) then Error "tool path escapes the write root"
  else
    let resolved = Filename.concat parent (Filename.basename candidate) in
    try
      let stats = Unix.lstat resolved in
      if stats.Unix.st_kind = Unix.S_LNK then (
        let* target = canonical_path resolved in
        if path_within root target then Ok target
        else Error "tool path escapes the write root")
      else Ok resolved
    with
    | Unix.Unix_error (Unix.ENOENT, _, _) -> Ok resolved
    | Unix.Unix_error _ | Sys_error _ -> Error "could not inspect write path"

type write_target_state = {
  old_lines : int option;
  existed : bool;
}

let resolve_write_path ~session_dir ~id path =
  if not (Filename.is_relative path) then
    valid_absolute_mount_path ~writable:true path
  else
    let* root =
      match Project.of_env () with
      | Ok (Some project) -> Ok project.Project.directory
      | Ok None -> Result.map snd (canonical_workspace session_dir id)
      | Error error -> Error error
    in
    let* path = resolve_relative_write_path ~root path in
    match valid_absolute_mount_path ~writable:true path with
    | Ok resolved -> Ok resolved
    | Error error
      when error = "tool path is outside the configured mounts"
           && path_within root path ->
      (* The project or workspace is a built-in writable root when no
         configured mount shadows it. *)
      Ok path
    | Error error -> Error error

let write_target_state ~session_dir ~id path =
  match resolve_write_path ~session_dir ~id path with
  | Error _ ->
    (* If the pre-write path cannot be inspected, do not claim that an
       existing file was created. The write itself remains authoritative. *)
    { old_lines = None; existed = true }
  | Ok resolved ->
    let old_lines = regular_file_line_count resolved in
    let existed =
      try
        ignore (Unix.lstat resolved);
        true
      with
      | Unix.Unix_error (Unix.ENOENT, _, _) -> false
      | Unix.Unix_error _ | Sys_error _ -> true
    in
    { old_lines; existed }

let finish_tool_result output details =
  let output, output_report = Hidden_unicode.clean_tool_output_with_report output in
  let details, details_report =
    match details with
    | None -> None, Hidden_unicode.empty
    | Some json ->
      let json, report = Hidden_unicode.clean_json json in
      Some json, report
  in
  let report = Hidden_unicode.combine output_report details_report in
  let output =
    { output with
      Tool.stderr = Hidden_unicode.append_summary output.Tool.stderr report }
  in
  output, details

let redact_write_content content text =
  if content = "" then text else replace_occurrences text content "[redacted]"

let write_confirmation path content state warnings =
  let action = if state.existed then "overwrote" else "created" in
  let stats =
    Printf.sprintf
      "write_file %s: %s; lines=%d; characters=%d; bytes=%d\n" path action
      (Util.line_count content) (Util.utf8_length content) (String.length content)
  in
  let confirmation =
    match state.old_lines with
    | Some removed ->
      stats
      ^ Printf.sprintf "wrote %s: +%d/%d\n" path (Util.line_count content) removed
    | None -> stats
  in
  let warnings = List.map (redact_write_content content) warnings in
  { Tool.stdout = append_warning_lines confirmation warnings;
    stderr = ""; exit_code = 0; truncated = false }

let finish_edit ~session_dir ~id ~timeout_seconds ~lint confirmation =
  match lint with
  | None | Some "" ->
    Ok { Tool.stdout = confirmation; stderr = ""; exit_code = 0; truncated = false }
  | Some command -> (
    match
      execute_tool ~timeout_seconds ~session_dir ~id
        ~argv:(Util.bash_argv command)
    with
    | Error error ->
      Ok
        { Tool.stdout = confirmation;
          stderr = "lint: " ^ error;
          exit_code = 125;
          truncated = false }
    | Ok output ->
      let stdout =
        confirmation
        ^ if output.Tool.stdout = "" then ""
          else "lint: " ^ output.Tool.stdout
      in
      let stderr =
        if output.Tool.stderr <> "" then "lint: " ^ output.Tool.stderr
        else if output.Tool.exit_code <> 0 then
          Printf.sprintf "lint: exited with code %d\n" output.Tool.exit_code
        else ""
      in
      Ok
        { Tool.stdout = stdout;
          stderr;
          exit_code = output.Tool.exit_code;
          truncated = output.Tool.truncated })

type edit_recovery_line = {
  start : int;
  finish : int;
  normalized : string;
}

type edit_recovery_candidate = {
  start_line : int;
  end_line : int;
  match_category : string;
  difference_notes : string;
  actual_text : string;
}

exception Edit_recovery_budget_exceeded

let edit_recovery_lines text =
  let length = String.length text in
  let make_line start finish =
    { start; finish;
      normalized = String.trim (String.sub text start (finish - start)) }
  in
  let rec loop start index acc =
    if index = length then
      if start < length then List.rev (make_line start length :: acc)
      else List.rev acc
    else if text.[index] = '\n' then
      let finish = index + 1 in
      let line =
        { start; finish;
          normalized = String.trim (String.sub text start (index - start)) }
      in
      loop finish finish (line :: acc)
    else loop start (index + 1) acc
  in
  loop 0 0 []

let edit_recovery_significant text =
  edit_recovery_lines text
  |> List.filter_map (fun line ->
       if line.normalized = "" then None else Some line.normalized)

let edit_recovery_word_character = function
  | 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '_' | '$' -> true
  | _ -> false

let edit_recovery_word_count text =
  String.fold_left
    (fun count character ->
      count + if edit_recovery_word_character character then 1 else 0)
    0 text

let edit_recovery_edit_distance_at_most a b maximum =
  let a_length = String.length a in
  let b_length = String.length b in
  if abs (a_length - b_length) > maximum then false
  else if a_length = 0 then b_length <= maximum
  else if b_length = 0 then a_length <= maximum
  else
    let previous = ref (Array.init (b_length + 1) (fun index -> index)) in
    let current = ref (Array.make (b_length + 1) 0) in
    let rec row index =
      if index > a_length then (!previous).(b_length) <= maximum
      else (
        let current_row = !current in
        let previous_row = !previous in
        current_row.(0) <- index;
        for column = 1 to b_length do
          let cost = if a.[index - 1] = b.[column - 1] then 0 else 1 in
          current_row.(column) <-
            min
              (min (previous_row.(column) + 1) (current_row.(column - 1) + 1))
              (previous_row.(column - 1) + cost)
        done;
        let swap = !previous in
        previous := !current;
        current := swap;
        row (index + 1))
    in
    row 1

let edit_recovery_fuzzy_match needle candidate =
  match needle, candidate with
  | [ expected ], [ actual ] ->
    let longest = max (String.length expected) (String.length actual) in
    if longest > 192 then false
    else
      let maximum = if longest > 64 then 1 else 2 in
      edit_recovery_edit_distance_at_most expected actual maximum
  | _ when List.length needle = List.length candidate ->
    let unchanged =
      List.fold_left2
        (fun count expected actual -> count + if expected = actual then 1 else 0)
        0 needle candidate
    in
    unchanged >= 1 && List.length needle - unchanged <= 1
  | _ -> false

let edit_recovery_make_candidate original lines start finish category notes =
  let first = lines.(start) in
  let last = lines.(finish) in
  { start_line = start + 1; end_line = finish + 1; match_category = category;
    difference_notes = notes;
    actual_text =
      String.sub original first.start (last.finish - first.start) }

let edit_recovery_find_candidates original old_text =
  let lines = Array.of_list (edit_recovery_lines original) in
  let needle = edit_recovery_significant old_text in
  let needle_count = List.length needle in
  let old_lines = edit_recovery_lines old_text in
  let leading_blank_lines =
    let rec count = function
      | line :: rest when line.normalized = "" -> 1 + count rest
      | _ -> 0
    in
    count old_lines
  in
  let trailing_blank_lines =
    let rec count = function
      | line :: rest when line.normalized = "" -> 1 + count rest
      | _ -> 0
    in
    count (List.rev old_lines)
  in
  if needle_count = 0 then `Complete ([], [])
  else
    let exact = ref [] in
    let fuzzy = ref [] in
    let comparisons = ref 0 in
    let max_lines = 4096 in
    let max_comparisons = 1024 in
    let extend_blank_edges start finish =
      let rec leading start remaining =
        if remaining > 0 && start > 0 && finish - start + 1 < 40
           && lines.(start - 1).normalized = ""
        then leading (start - 1) (remaining - 1)
        else start
      in
      let start = leading start leading_blank_lines in
      let rec trailing finish remaining =
        if remaining > 0 && finish + 1 < Array.length lines
           && lines.(finish + 1).normalized = "" && finish + 1 - start < 40
        then trailing (finish + 1) (remaining - 1)
        else finish
      in
      start, trailing finish trailing_blank_lines
    in
    let add start finish category =
      let start, finish = extend_blank_edges start finish in
      let candidate =
        edit_recovery_make_candidate original lines start finish category
          (if category = "whitespace" then
             "leading/trailing whitespace, blank lines, or line endings differ"
           else
             "case-sensitive small difference with unchanged anchors")
      in
      if category = "whitespace" then (
        if List.length !exact < 2 then exact := candidate :: !exact)
      else if List.length !fuzzy < 2 then fuzzy := candidate :: !fuzzy
    in
    let rec scan_start start =
      if List.length !exact >= 2 || start >= Array.length lines then ()
      else if start >= max_lines then raise Edit_recovery_budget_exceeded
      else if lines.(start).normalized = "" then scan_start (start + 1)
      else scan_end start start 0 []
    and scan_end start finish count significant =
      if finish >= Array.length lines || finish >= start + 40 then
        scan_start (start + 1)
      else
        let line = lines.(finish) in
        let count, significant =
          if line.normalized = "" then count, significant
          else count + 1, line.normalized :: significant
        in
        if count = needle_count then (
          if !comparisons >= max_comparisons then
            raise Edit_recovery_budget_exceeded;
          incr comparisons;
          let candidate = List.rev significant in
          if candidate = needle then add start finish "whitespace"
          else if edit_recovery_fuzzy_match needle candidate then
            add start finish "fuzzy";
          scan_start (start + 1))
        else if count > needle_count then scan_start (start + 1)
        else scan_end start (finish + 1) count significant
    in
    try
      scan_start 0;
      `Complete (List.rev !exact, List.rev !fuzzy)
    with Edit_recovery_budget_exceeded -> `Budget

let edit_recovery_payload path status candidates =
  let candidate_json candidate =
    `Assoc
      ["startLine", `Int candidate.start_line;
       "endLine", `Int candidate.end_line;
       "matchCategory", `String candidate.match_category;
       "differenceNotes", `String candidate.difference_notes;
       "actualText", `String candidate.actual_text;
       "truncated", `Bool false]
  in
  let next_action =
    match status with
    | "candidate_found" | "ambiguous" ->
      "retry edit_file with exact actualText; no fuzzy edit was applied"
    | "budget_exceeded" ->
      "read the relevant range and retry with a smaller search"
    | _ -> "read the file and retry with exact current text"
  in
  `Assoc
    ["version", `Int 1; "reason", `String "oldText_not_found";
     "path", `String (Util.clip_utf8 path 240); "status", `String status;
     "candidates", `List (List.map candidate_json candidates);
     "nextAction", `String next_action]

let edit_recovery_error path status candidates =
  let encode status candidates =
    Yojson.Basic.to_string (edit_recovery_payload path status candidates)
  in
  let payload = encode status candidates in
  let payload =
    if Util.utf8_length payload <= 3600 then payload
    else encode "budget_exceeded" []
  in
  Printf.sprintf "oldText was not found in %s\n%s\n" path payload

let edit_recovery_failure path original old_text =
  if edit_recovery_word_count old_text < 8 then
    edit_recovery_error path "no_candidate" []
  else if List.length (edit_recovery_lines old_text) > 40
          || Util.utf8_length old_text > 8000
          || Util.utf8_length original > 1000000
  then edit_recovery_error path "budget_exceeded" []
  else
    match edit_recovery_find_candidates original old_text with
    | `Budget -> edit_recovery_error path "budget_exceeded" []
    | `Complete (exact, fuzzy) ->
      let merged =
        List.fold_left
          (fun acc candidate ->
            if List.exists
                 (fun existing ->
                   existing.start_line = candidate.start_line
                   && existing.end_line = candidate.end_line)
                 acc
            then acc
            else acc @ [candidate])
          [] (exact @ fuzzy)
      in
      let status =
        match merged with
        | [] -> "no_candidate"
        | [_] -> "candidate_found"
        | _ -> "ambiguous"
      in
      let candidates =
        match merged with
        | [] -> []
        | [candidate] -> [candidate]
        | first :: second :: _ -> [first; second]
      in
      edit_recovery_error path status candidates

let execute_edit_file ~session_dir ~id arguments =
  let hidden_report = ref Hidden_unicode.empty in
  let fail message = Error (Hidden_unicode.hidden_error !hidden_report message) in
  let* path = required_string "path" arguments in
  let path, path_report = Hidden_unicode.clean ~coordinate:"path" path in
  hidden_report := Hidden_unicode.combine !hidden_report path_report;
  let* old_text = required_aliased_string "oldText" "old_string" arguments in
  let old_text, old_report = Hidden_unicode.clean ~coordinate:"old-text" old_text in
  let* new_text = required_aliased_string "newText" "new_string" arguments in
  let new_text, new_report = Hidden_unicode.clean ~coordinate:"new-text" new_text in
  hidden_report :=
    Hidden_unicode.combine !hidden_report
      (Hidden_unicode.combine old_report new_report);
  let* replace_all = optional_replace_all arguments in
  let* lint = optional_string "lint" arguments in
  let* timeout_seconds = optional_positive_int "timeout_seconds" arguments in
  let* () =
    if Filename.is_relative path then valid_relative_path path else Ok ()
  in
  let* () =
    if old_text = "" then fail "oldText must be a non-empty string" else Ok ()
  in
  let* project = Project.of_env () in
  let* resolved_path, mode =
    if Filename.is_relative path then (
      let* () =
        match project with
        | Some attachment when attachment.Project.read_only ->
          fail "project is read-only"
        | _ -> Ok ()
      in
      let* root, root_label =
        match project with
        | None -> (
          let* _, workspace = canonical_workspace session_dir id in
          Ok (workspace, "workspace"))
        | Some attachment -> (
          let* () = Result.map (fun _ -> ()) (canonical_directory session_dir) in
          Ok (attachment.Project.directory, "project"))
      in
      resolve_edit_path ~root ~root_label path)
    else (
      let* canonical = valid_absolute_mount_path ~writable:true path in
      let* () =
        match canonical_path path with
        | Ok resolved when resolved = canonical -> (
          match
            try Ok ((Unix.lstat path).Unix.st_kind)
            with Unix.Unix_error _ | Sys_error _ -> Error ()
          with
          | Ok Unix.S_REG -> Ok ()
          | _ -> fail (path ^ " is not a regular file"))
        | _ -> fail (path ^ " is not a regular file")
      in
      check_edit_file path canonical)
  in
  let* original =
    match
      Util.read_text ~max_bytes:edit_max_bytes
        ~max_message:(Printf.sprintf "%s exceeds %d bytes" path edit_max_bytes)
        resolved_path
    with
    | Error error -> fail error
    | Ok original -> Ok original
  in
  let original, original_report = Hidden_unicode.clean ~coordinate:"file" original in
  hidden_report := Hidden_unicode.combine !hidden_report original_report;
  let count, first = count_occurrences original old_text in
  if count = 0 then fail (edit_recovery_failure path original old_text)
  else if count > 1 && not replace_all then
    fail
      (Printf.sprintf
         "oldText occurs %d times in %s; provide more context or set replaceAll=true"
         count path)
  else
    let updated = replace_occurrences original old_text new_text in
    let* warnings = Validation.validate_content ~path ~content:updated in
    let* () =
      write_atomic resolved_path (Filename.dirname resolved_path) mode updated
    in
    let confirmation =
      append_warning_lines (edit_confirmation original path count first) warnings
    in
    match
      finish_edit ~session_dir ~id ~timeout_seconds ~lint confirmation
    with
    | Error error -> fail error
    | Ok output -> Ok (Hidden_unicode.with_hidden_report !hidden_report output)

let bound_tool_output text =
  if String.length text > Web.max_output_bytes then
    let marker = "\n[results truncated]" in
    (Web.truncate text (Web.max_output_bytes - String.length marker) ^ marker), true
  else text, false

let combine_tool_results ~label ~empty_error ~run items =
  if items = [] then Error empty_error
  else
    let results =
      List.map
        (fun item ->
          let result =
            match run item with
            | Ok output when output.Tool.exit_code = 0 -> Ok output
            | Ok output ->
              let error =
                if output.Tool.stderr = "" then
                  Printf.sprintf "exit %d" output.Tool.exit_code
                else output.Tool.stderr
              in
              Error error
            | Error error -> Error error
          in
          item, result)
        items
    in
    let sections =
      List.map
        (fun (item, result) ->
          match result with
          | Ok output ->
            let section = Printf.sprintf "%s: %s\n%s" label item output.Tool.stdout in
            if output.Tool.stderr = "" then section
            else section ^ "\n" ^ output.Tool.stderr
          | Error error -> Printf.sprintf "%s: %s\nError: %s" label item error)
        results
    in
    let errors =
      List.filter_map
        (fun (item, result) ->
          match result with
          | Ok _ -> None
          | Error error -> Some (Printf.sprintf "%s: %s" item error))
        results
    in
    let succeeded =
      List.exists
        (fun (_, result) ->
          match result with
          | Ok _ -> true
          | Error _ -> false)
        results
    in
    let input_truncated =
      List.exists
        (fun (_, result) ->
          match result with
          | Ok output -> output.Tool.truncated
          | Error _ -> false)
        results
    in
    let original = String.concat "\n\n" sections in
    let stdout, stdout_truncated = bound_tool_output original in
    let stdout, handle_truncated = Web.ensure_search_handle ~original stdout in
    Ok
      { Tool.stdout = stdout;
        stderr = String.concat "; " errors;
        exit_code = if succeeded then 0 else 1;
        truncated = input_truncated || stdout_truncated || handle_truncated }

let fetch_search_content_and_details ~query ~details_fetch_items search =
  let rec collect sections errors fetched truncated = function
    | [] -> Ok (List.rev sections, List.rev errors, List.rev fetched, truncated)
    | result :: rest -> (
      let item : Fetch.detailed_result =
        { Fetch.url = result.Rerank.url;
          output = Fetch.execute_detailed ~url:result.Rerank.url }
      in
      details_fetch_items := (query, item) :: !details_fetch_items;
      match item.output with
      | Ok detailed ->
        let section =
          Printf.sprintf "\n\nContent for %s:\n%s" result.Rerank.url
            detailed.output.Tool.stdout
        in
        let fetched =
          (result.Rerank.url, detailed.text, detailed.response_id) :: fetched
        in
        let truncated = truncated || detailed.output.Tool.truncated in
        collect (section :: sections) errors fetched truncated rest
      | Error error ->
        let error = Printf.sprintf "%s: %s" result.Rerank.url error in
        collect sections (error :: errors) fetched truncated rest)
  in
  let* sections, errors, fetched, content_truncated =
    collect [] [] [] false search.Web.results
  in
  let output = search.Web.output in
  let original = output.Tool.stdout ^ String.concat "" sections in
  let stdout, stdout_truncated = bound_tool_output original in
  let stdout, handle_truncated = Web.ensure_search_handle ~original stdout in
  let truncated =
    output.Tool.truncated || content_truncated || stdout_truncated || handle_truncated
  in
  let output =
    { output with
      Tool.stdout = stdout;
      Tool.stderr = String.concat "; " errors;
      Tool.truncated = truncated }
  in
  let fetch_id =
    match fetched with
    | [] -> None
    | (url, _, _) :: _ ->
      let combined =
        String.concat "\n\n"
          (List.map (fun (url, text, _) -> "URL: " ^ url ^ "\n" ^ text) fetched)
      in
      let first_response_id =
        List.find_map (fun (_, _, response_id) -> response_id) fetched
      in
      (match Search_store.save_fetch ~url ~text:combined with
       | Ok id -> Some id
       | Error _ -> first_response_id)
  in
  Ok (output, fetch_id)

let combined_query_details ~fetch_items query results =
  let successful =
    List.filter_map
      (fun result ->
        match result with
        | Ok search -> Some search
        | Error _ -> None)
      results
  in
  let errors =
    List.filter_map
      (fun result ->
        match result with
        | Error error -> Some error
        | Ok _ -> None)
      results
  in
  let providers =
    List.sort_uniq String.compare
      (List.concat
         (List.map
            (fun search ->
              if search.Web.providers <> [] then search.Web.providers
              else
                match search.Web.winner with
                | Some winner -> [winner]
                | None -> [])
            successful))
  in
  let provider =
    match providers with
    | [provider] -> `String provider
    | _ -> `Null
  in
  let error =
    if errors <> [] then `String (String.concat "; " errors) else `Null
  in
  let results =
    List.concat
      (List.map (fun search -> List.map Web.result_details search.Web.results) successful)
  in
  let fields =
    ["query", `String query; "answer", `String ""; "error", error;
     "provider", provider; "providers", `List (List.map (fun provider -> `String provider) providers);
     "results", `List results]
  in
  match fetch_items with
  | [] -> `Assoc fields
  | _ ->
    `Assoc
      (fields
       @ ["fetches", Fetch.combined_details_for_results ~query fetch_items])

let combined_search_details_by_query ~query items fetch_items =
  let flat_fetch_items = List.map snd fetch_items in
  let successful_searches =
    List.filter_map
      (fun (_, result) ->
        match result with
        | Ok search when search.Web.has_results -> Some search.Web.output.Tool.stdout
        | _ -> None)
      items
  in
  let response_id =
    match successful_searches with
    | [] -> None
    | _ ->
      let text = String.concat "\n\n" successful_searches in
      (match Search_store.save_search ~query ~text with
       | Ok id -> Some id
       | Error _ -> None)
  in
  let response_id =
    match response_id with
    | Some id -> `String id
    | None -> `Null
  in
  let fetch_id =
    match Fetch.combined_response_id ~query flat_fetch_items with
    | Some id -> `String id
    | None -> `Null
  in
  let groups =
    let rec add_group query result = function
      | [] -> [(query, [result])]
      | (current, results) :: rest when current = query ->
        (current, result :: results) :: rest
      | group :: rest -> group :: add_group query result rest
    in
    List.fold_left
      (fun groups (query, result) -> add_group query result groups)
      [] items
    |> List.map (fun (query, results) -> query, List.rev results)
  in
  let fetches_for query =
    fetch_items
    |> List.filter (fun (fetch_query, _) -> fetch_query = query)
    |> List.map snd
  in
  `Assoc
    ["responseId", response_id; "fetchId", fetch_id;
     "queries",
     `List
       (List.map
          (fun (query, results) ->
            combined_query_details ~fetch_items:(fetches_for query) query results)
          groups)]

let combined_search_details ~query items fetch_items =
  (* The flat-list entry point predates query tagging. Prefer the query owning
     the result URL; execution supplies explicit tags directly. *)
  let fetch_queries =
    List.concat
      (List.map
         (fun (query, result) ->
           match result with
           | Ok search ->
             List.map (fun result -> result.Rerank.url, query) search.Web.results
           | Error _ -> [])
         items)
  in
  let fallback_query =
    match items with
    | (first_query, _) :: _ -> first_query
    | [] -> query
  in
  let fetch_items =
    List.map
      (fun item ->
        let fetch_query =
          match
            List.find_opt
              (fun (url, _) -> url = item.Fetch.url)
              fetch_queries
          with
          | Some (_, fetch_query) -> fetch_query
          | None -> fallback_query
        in
        fetch_query, item)
      fetch_items
  in
  combined_search_details_by_query ~query items fetch_items

let validate_url_content_arguments arguments =
  if Util.field "url" arguments <> None && Util.field "urls" arguments <> None then
    Error "url and urls cannot be combined"
  else
    let fields = ["offset"; "limit"; "findText"; "findMode"] in
    match List.find_opt (fun field -> Util.field field arguments <> None) fields with
    | Some field -> Error (field ^ " requires responseId")
    | None -> Ok ()

let execute_retained_content arguments =
  let* id = required_string "responseId" arguments in
  let* () =
    if id = "" then Error "responseId must be a non-empty string" else Ok ()
  in
  let* offset = optional_int "offset" arguments in
  let* limit = optional_int "limit" arguments in
  let* find_text = optional_string "findText" arguments in
  let* find_mode = optional_string "findMode" arguments in
  let* case_insensitive = Search_store.case_insensitive_of_mode find_mode in
  let* () =
    match find_text, find_mode with
    | None, Some _ -> Error "findMode requires findText"
    | _ -> Ok ()
  in
  let* text, report =
    match Search_store.load_retained_with_report ~id with
    | Ok (text, report) -> Ok (text, report)
    | Error error -> Error ("cannot resolve responseId: " ^ error)
  in
  let find_text, needle_report =
    match find_text with
    | None -> None, Hidden_unicode.empty
    | Some needle ->
      let needle, report = Hidden_unicode.clean ~coordinate:"find-text" needle in
      Some needle, report
  in
  let report = Hidden_unicode.combine report needle_report in
  let offset = match offset with Some value -> value | None -> 0 in
  let output =
    match find_text with
    | Some needle -> Search_store.find ~text ~needle ~case_insensitive ~offset ~limit
    | None -> Search_store.slice ~text ~offset ~limit
  in
  Ok
    { Tool.stdout = output;
      stderr = Hidden_unicode.summary report;
      exit_code = 0; truncated = false }

let output_text output =
  let output = Hidden_unicode.clean_tool_output output in
  let parts =
    [output.Tool.stdout; output.Tool.stderr]
    |> List.filter (fun part -> part <> "")
  in
  let text = String.concat "\n" parts in
  if output.Tool.exit_code = 0 then text
  else if text = "" then Printf.sprintf "[exit %d]" output.Tool.exit_code
  else text ^ Printf.sprintf "\n[exit %d]" output.Tool.exit_code

let persistent_snapshot_json ~include_output snapshot =
  let optional_int value =
    match value with Some value -> `Int value | None -> `Null
  in
  let fields =
    ["id", `String snapshot.Sandbox.process_id;
     "status", `String (Sandbox.persistent_status_name snapshot.Sandbox.process_status);
     "exit_code", optional_int snapshot.Sandbox.process_exit_code;
     "timeout_seconds", optional_int snapshot.Sandbox.process_timeout_seconds]
  in
  let fields =
    if include_output then
      fields
      @ ["stdout", `String snapshot.Sandbox.process_stdout;
         "stderr", `String snapshot.Sandbox.process_stderr;
         "truncated", `Bool snapshot.Sandbox.process_truncated;
         "stdout_bytes", `Int snapshot.Sandbox.stdout_bytes;
         "stderr_bytes", `Int snapshot.Sandbox.stderr_bytes]
    else fields
  in
  `Assoc fields

let persistent_tool_output ~include_output ?already_finished snapshot =
  let json = persistent_snapshot_json ~include_output snapshot in
  let json =
    match already_finished with
    | None -> json
    | Some already_finished ->
      (`Assoc
         (match json with
          | `Assoc fields -> fields @ ["alreadyFinished", `Bool already_finished]
          | _ -> assert false))
  in
  { Tool.stdout = Yojson.Basic.to_string json;
    stderr = "";
    exit_code = 0;
    truncated = include_output && snapshot.Sandbox.process_truncated }

let inline_output_threshold = 16_000
let excerpt_edge_characters = 2_000

(* Count UTF-8 code points rather than bytes so the inline excerpt has the
   documented character bounds even for non-ASCII tool output. *)
let utf8_continuation text index =
  Char.code text.[index] land 0xc0 = 0x80

let utf8_length text =
  let length = String.length text in
  let rec loop index count =
    if index >= length then count
    else
      loop (index + 1)
        (count + if utf8_continuation text index then 0 else 1)
  in
  loop 0 0

let utf8_prefix text count =
  let length = String.length text in
  if count <= 0 then ""
  else
    let rec loop index seen =
      if index >= length then length
      else if utf8_continuation text index then loop (index + 1) seen
      else if seen = count then index
      else loop (index + 1) (seen + 1)
    in
    String.sub text 0 (loop 0 0)

let utf8_suffix text count =
  let length = String.length text in
  if count <= 0 then ""
  else
    let rec skip_continuations index =
      if index >= 0 && utf8_continuation text index then
        skip_continuations (index - 1)
      else index
    in
    let rec loop index remaining =
      if index < 0 then 0
      else
        let index = skip_continuations index in
        if index < 0 then 0
        else if remaining <= 1 then index
        else loop (index - 1) (remaining - 1)
    in
    let start = loop (length - 1) count in
    String.sub text start (length - start)

let large_output_excerpt text =
  let head = utf8_prefix text excerpt_edge_characters in
  let tail = utf8_suffix text excerpt_edge_characters in
  let omitted =
    max 0 (utf8_length text - utf8_length head - utf8_length tail)
  in
  head
  ^ Printf.sprintf "\n[... omitted middle: %d characters ...]\n" omitted
  ^ tail

let write_result_and_close fd text =
  let write_result =
    try write_all fd text with
    | Unix.Unix_error (error, operation, argument) ->
      Error (unix_error operation argument error)
  in
  let close_result =
    try
      Unix.close fd;
      Ok ()
    with Unix.Unix_error (error, operation, argument) ->
      Error (unix_error operation argument error)
  in
  match write_result, close_result with
  | Error error, _ -> Error error
  | Ok (), Error error -> Error error
  | Ok (), Ok () -> Ok ()

(* The result directory is deliberately created only after a large result is
   available. All validation failures are best-effort: the original output is
   more useful than a failed offload. *)
let save_large_result ~session_dir ~id text =
  match canonical_directory session_dir with
  | Error _ -> None
  | Ok session_dir -> (
    try
      let directory_name = id ^ ".results" in
      let path = Filename.concat session_dir directory_name in
      if not (Sys.file_exists path) then Unix.mkdir path 0o700;
      let resolved = Unix.realpath path in
      let stats = Unix.stat resolved in
      if stats.Unix.st_kind <> Unix.S_DIR
         || Filename.dirname resolved <> session_dir
         || Filename.basename resolved <> directory_name then None
      else (
        Unix.chmod resolved 0o700;
        let temporary = Filename.temp_file ~temp_dir:resolved "result-" ".txt" in
        let result =
          try
            let fd = Unix.openfile temporary [Unix.O_WRONLY; Unix.O_TRUNC] 0o600 in
            let write_result = write_result_and_close fd text in
            match write_result with
            | Error error -> Error error
            | Ok () -> (
              try
                Unix.chmod temporary 0o600;
                Ok ()
              with Unix.Unix_error (error, operation, argument) ->
                Error (unix_error operation argument error))
          with
          | Unix.Unix_error (error, operation, argument) ->
            Error (unix_error operation argument error)
          | Sys_error message -> Error message
        in
        match result with
        | Ok () -> Some (Filename.basename temporary)
        | Error _ ->
          remove_temp temporary;
          None)
    with Unix.Unix_error _ | Sys_error _ -> None)

let exempt_from_offload (call : Model.tool_call) =
  (call.Model.name = "fetch_content"
   && (match Util.field "responseId" call.Model.arguments with
       | Some (`String id) -> id <> ""
       | _ -> false))
  || (call.Model.name = "read_file"
      && (match Util.field "path" call.Model.arguments with
          | Some (`String path) -> is_results_path path
          | _ -> false))

let offload_large_output ~session_dir ~id ~call output =
  let output =
    if exempt_from_offload call then output
    else
      let text = output_text output in
      if utf8_length text <= inline_output_threshold then output
      else
        match save_large_result ~session_dir ~id text with
        | None -> output
        | Some filename ->
          let relative_path = results_mount_name ^ "/" ^ filename in
          let notice =
            Printf.sprintf
              "Full output saved to %s (original size: %d characters).\n%s"
              relative_path (utf8_length text) (large_output_excerpt text)
          in
          { output with Tool.stdout = notice; stderr = ""; truncated = true }
  in
  if call.Model.name = "read_file" then
    Read_tracker.mark_visible ~session_dir ~id ~call_id:call.Model.id
      ~result_text:(output_text output);
  output

let offset_error_prefix = "__boilerplate_read_file_offset__: "

let paged_read_script =
  "offset=$1\n\
   limit=$2\n\
   path=$3\n\
   total=$(/usr/bin/awk -- 'END { print NR }' \"$path\")\n\
   status=$?\n\
   if [ \"$status\" -ne 0 ]; then exit \"$status\"; fi\n\
   if { [ \"$total\" -eq 0 ] && [ \"$offset\" -ne 0 ]; } || { [ \"$total\" -gt 0 ] && [ \"$offset\" -ge \"$total\" ]; }; then\n\
     printf '%s offset %s is beyond end of file (total %d lines)\\n' '__boilerplate_read_file_offset__: ' \"$offset\" \"$total\" >&2\n\
     exit 42\n\
   fi\n\
   start=$((offset + 1))\n\
   end=$((offset + limit))\n\
   if [ \"$total\" -gt \"$end\" ]; then\n\
     /usr/bin/sed -n \"${start},${end}p\" -- \"$path\" || exit $?\n\
     printf '[read_file truncated: total_lines=%d; next_offset=%d]\\n' \"$total\" \"$end\"\n\
     exit 43\n\
   fi\n\
   /usr/bin/sed -n \"${start},${end}p\" -- \"$path\""

let byte_paged_read_script =
  "offset=$1\n\
   limit=$2\n\
   path=$3\n\
   total=$(/usr/bin/wc -c < \"$path\")\n\
   status=$?\n\
   if [ \"$status\" -ne 0 ]; then exit \"$status\"; fi\n\
   total=$((total))\n\
   if { [ \"$total\" -eq 0 ] && [ \"$offset\" -ne 0 ]; } || { [ \"$total\" -gt 0 ] && [ \"$offset\" -ge \"$total\" ]; }; then\n\
     printf '%s offset %s is beyond end of file (total %d bytes)\\n' '__boilerplate_read_file_offset__: ' \"$offset\" \"$total\" >&2\n\
     exit 42\n\
   fi\n\
   start=$((offset + 1))\n\
   end=$((offset + limit))\n\
   if [ \"$total\" -gt \"$end\" ]; then\n\
     /usr/bin/tail -c +\"$start\" -- \"$path\" | /usr/bin/head -c \"$limit\" || exit $?\n\
     printf '\\n[read_file truncated: total_bytes=%d; next_offset=%d]\\n' \"$total\" \"$end\"\n\
     exit 43\n\
   fi\n\
   /usr/bin/tail -c +\"$start\" -- \"$path\""

let paged_read_result result =
  match result with
  | Ok output
    when output.Tool.exit_code = 42
         && String.starts_with ~prefix:offset_error_prefix output.Tool.stderr ->
    let message_length =
      String.length output.Tool.stderr - String.length offset_error_prefix
    in
    let message =
      String.sub output.Tool.stderr (String.length offset_error_prefix)
        message_length
    in
    Error (String.trim message)
  | Ok output when output.Tool.exit_code = 43 ->
    Ok { output with Tool.exit_code = 0; truncated = true }
  | result -> result

let execute_paged_read_with_script ~script ~timeout_seconds ~session_dir ~id
    ~offset ~limit path =
  let offset_text = string_of_int offset in
  let argv =
    ["/bin/sh"; "-c"; script; "sh"; offset_text;
     string_of_int limit; path]
  in
  paged_read_result (execute_tool ~timeout_seconds ~session_dir ~id ~argv)

let execute_paged_read ~timeout_seconds ~session_dir ~id ~offset ~limit path =
  execute_paged_read_with_script ~script:paged_read_script ~timeout_seconds
    ~session_dir ~id ~offset ~limit path

let execute_byte_paged_read ~timeout_seconds ~session_dir ~id ~offset ~limit
    path =
  execute_paged_read_with_script ~script:byte_paged_read_script ~timeout_seconds
    ~session_dir ~id ~offset ~limit path

let find_substring text pattern =
  let pattern_length = String.length pattern in
  let rec loop index =
    if index + pattern_length > String.length text then None
    else if String.sub text index pattern_length = pattern then Some index
    else loop (index + 1)
  in
  if pattern_length = 0 then Some 0 else loop 0

let needs_byte_context output =
  String.contains output.Tool.stdout '\xF3'
  ||
  (String.length output.Tool.stdout > 0
   && Char.code output.Tool.stdout.[0] land 0xC0 = 0x80)

let context_radius = 3

let context_window_argv ~offset ~limit path =
  [ "/usr/bin/dd"; "if=" ^ path; "bs=1";
    "skip=" ^ string_of_int offset; "count=" ^ string_of_int limit;
    "status=none" ]

let context_output_text result =
  match result with
  | Error error -> Error error
  | Ok output when output.Tool.exit_code <> 0 ->
    Error
      (if output.Tool.stderr = "" then
         Printf.sprintf "could not read file context (exit %d)"
           output.Tool.exit_code
       else output.Tool.stderr)
  | Ok output when output.Tool.truncated ->
    Error "read_file context exceeds the capture bound"
  | Ok output -> Ok output.Tool.stdout

let contextual_read_failure error =
  { Tool.stdout = "";
    Tool.stderr = Hidden_unicode.hidden_error Hidden_unicode.empty error ^ "\n";
    exit_code = 125; truncated = false }

let finish_contextual_read output report_offset context clean =
  let stdout, report = clean context in
  let report =
    Hidden_unicode.offset_report ~coordinate:"file" report_offset report
  in
  let stderr, stderr_report =
    Hidden_unicode.clean ~coordinate:"stderr" output.Tool.stderr
  in
  let report = Hidden_unicode.combine report stderr_report in
  { output with
    Tool.stdout = stdout;
    Tool.stderr = Hidden_unicode.append_summary stderr report }

let contextual_read ~read_context output clean =
  match read_context () with
  | Error error -> contextual_read_failure error
  | Ok (context, report_offset) ->
    finish_contextual_read output report_offset context clean

let contextual_byte_read ~timeout_seconds ~session_dir ~id ~path ~offset ~limit
    output =
  let context_start = max 0 (offset - context_radius) in
  let context_limit = limit + (2 * context_radius) in
  contextual_read
    ~read_context:(fun () ->
      let* context =
        context_output_text
          (execute_tool ~timeout_seconds ~session_dir ~id
             ~argv:
               (context_window_argv ~offset:context_start ~limit:context_limit
                  path))
      in
      Ok (context, context_start))
    output (fun context ->
      let stdout, report =
        Hidden_unicode.clean_range context ~offset:(offset - context_start) ~limit
      in
      let stdout =
        let marker = "\n[read_file truncated: total_bytes=" in
        match find_substring output.Tool.stdout marker with
        | Some index ->
          stdout
          ^ String.sub output.Tool.stdout index
              (String.length output.Tool.stdout - index)
        | None -> stdout
      in
      stdout, report)

let line_start_offset ~timeout_seconds ~session_dir ~id ~offset path =
  let path = if Filename.is_relative path then "./" ^ path else path in
  let result =
    execute_tool ~timeout_seconds ~session_dir ~id
      ~argv:
        [ "/usr/bin/env"; "LC_ALL=C"; "/usr/bin/awk";
          "-v"; "offset=" ^ string_of_int offset;
          "BEGIN { bytes = 0 } NR == offset + 1 { print bytes; exit } { bytes += length($0) + 1 }";
          path ]
  in
  match context_output_text result with
  | Error error -> Error error
  | Ok text -> (
    match int_of_string_opt (String.trim text) with
    | Some value -> Ok value
    | None -> Error "could not determine read_file context offset")

let line_page_parts output =
  let marker = "[read_file truncated: total_lines=" in
  if not output.Tool.truncated then Ok (String.length output.Tool.stdout, "")
  else
    match String.rindex_opt output.Tool.stdout '[' with
    | Some index ->
      let suffix =
        String.sub output.Tool.stdout index
          (String.length output.Tool.stdout - index)
      in
      if String.starts_with ~prefix:marker suffix then Ok (index, suffix)
      else Error "read_file context exceeds the capture bound"
    | None -> Error "read_file context exceeds the capture bound"

let contextual_line_read ~timeout_seconds ~session_dir ~id ~path ~offset output =
  match line_page_parts output with
  | Error error -> contextual_read_failure error
  | Ok (page_bytes, suffix) ->
    let read_context () =
      let* page_start =
        line_start_offset ~timeout_seconds ~session_dir ~id ~offset path
      in
      let context_start = max 0 (page_start - context_radius) in
      let context_limit = page_bytes + (2 * context_radius) in
      let* context =
        context_output_text
          (execute_tool ~timeout_seconds ~session_dir ~id
             ~argv:
               (context_window_argv ~offset:context_start ~limit:context_limit
                  path))
      in
      Ok (context, context_start, page_start)
    in
    (* The line offset is needed both for the window and for report offsets. *)
    match read_context () with
    | Error error -> contextual_read_failure error
    | Ok (context, context_start, page_start) ->
      let clean context =
        let stdout, report =
          Hidden_unicode.clean_range context
            ~offset:(page_start - context_start) ~limit:page_bytes
        in
        stdout ^ suffix, report
      in
      finish_contextual_read output context_start context clean

let read_root ~session_dir ~id =
  match Project.of_env () with
  | Ok (Some project) -> Ok project.Project.directory
  | Ok None -> Result.map snd (canonical_workspace session_dir id)
  | Error error -> Error error

let read_target_metadata ~session_dir ~id path =
  let relative_root, candidate =
    if Filename.is_relative path then (
      match read_root ~session_dir ~id with
      | Error _ -> None, None
      | Ok root -> Some root, Some (Filename.concat root path))
    else None, Some path
  in
  match candidate with
  | None -> None
  | Some candidate -> (
    match canonical_path candidate with
    | Error _ -> None
    | Ok canonical -> (
      match relative_root with
      | Some root when not (path_within root canonical) -> None
      | _ -> (
        try
          let stats = Unix.stat canonical in
          if stats.Unix.st_kind = Unix.S_REG then
            Some (canonical, stats.Unix.st_mtime, stats.Unix.st_size)
          else None
        with Unix.Unix_error _ | Sys_error _ -> None)))

let read_stub_path path =
  String.map
    (fun character ->
      match character with '\n' | '\r' | '\t' -> ' ' | character -> character)
    (Util.clip_utf8 path 240)

let read_stub path paging size =
  let range =
    match paging with
    | Read_tracker.Whole -> "whole file"
    | Read_tracker.Line_range (offset, limit) ->
      Printf.sprintf "lines from %d (requested limit %d)" (offset + 1) limit
    | Read_tracker.Byte_range (offset, limit) ->
      Printf.sprintf "bytes %d-%d" offset (min size (offset + limit))
  in
  Printf.sprintf
    "[file: %s ... unchanged since last read (%s, %d bytes). The body is already in context; request a different range to read more.]\n"
    (read_stub_path path) range size

let record_read_result ~session_dir ~id ~call ~path ~paging output =
  if output.Tool.exit_code = 0 then
    match read_target_metadata ~session_dir ~id path with
    | None -> ()
    | Some (canonical, mtime, size) ->
      Read_tracker.record ~session_dir ~id ~call_id:call.Model.id ~path:canonical
        ~paging ~mtime ~size ~result_text:(output_text output)

(* technical-debt: this dispatcher and its web_search argument parser are
   large; upgrade path: extract a private parser only with focused tests. *)
let rec execute_with_models_and_details ~details_out ~details_items ~details_fetch_items
    ~append_todo ~provider_model ~models_path ~session_dir ~id ~call =
  match call.Model.name with
  | "memory_read" ->
    Memory_runtime.execute_read ~root:(Memory_runtime.root ()) call.Model.arguments
  | "memory_write" ->
    Memory_runtime.execute_write ~root:(Memory_runtime.root ()) call.Model.arguments
  | "memory_edit" ->
    Memory_runtime.execute_edit ~root:(Memory_runtime.root ()) call.Model.arguments
  | "memory_forget" ->
    Memory_runtime.execute_forget ~root:(Memory_runtime.root ()) call.Model.arguments
  | "memory_delete" ->
    Memory_runtime.execute_delete ~root:(Memory_runtime.root ()) call.Model.arguments
  | "scratchpad" ->
    Memory_runtime.execute_scratchpad ~root:(Memory_runtime.root ()) call.Model.arguments
  | "todo" -> Todo.execute ~append_todo ~session_dir ~id call.Model.arguments
  | "memory_search" ->
    Memory_runtime.execute_search ~root:(Memory_runtime.root ()) call.Model.arguments
  | "session_list" -> Recall.execute_session_list ~session_dir call.Model.arguments
  | "session_search" -> Recall.execute_session_search ~session_dir call.Model.arguments
  | "session_read" -> Recall.execute_session_read ~session_dir call.Model.arguments
  | "state" ->
    let* json = State_snapshot.project ~session_dir ~id () in
    Ok
      { Tool.stdout = Yojson.Basic.pretty_to_string json;
        stderr = ""; exit_code = 0; truncated = false }
  | "shell" -> (
    let* command = required_string "command" call.Model.arguments in
    let* persistent =
      match Util.field "persistent" call.Model.arguments with
      | None -> Ok false
      | Some (`Bool value) -> Ok value
      | Some _ -> Error "persistent must be a boolean"
    in
    let* process_id = optional_string "id" call.Model.arguments in
    let* () =
      match persistent, process_id with
      | true, None -> Error "persistent shell requires a non-empty id"
      | true, Some "" -> Error "persistent shell requires a non-empty id"
      | false, Some _ -> Error "id is only valid when persistent is true"
      | _ -> Ok ()
    in
    let* () =
      match Util.field "pid" call.Model.arguments with
      | Some _ -> Error "shell does not accept pid"
      | None -> Ok ()
    in
    let* timeout_seconds =
      optional_positive_int "timeout_seconds" call.Model.arguments
    in
    let* () =
      let* depth = Subagent_depth.current_depth () in
      if persistent && depth > 0 then
        Error "persistent shell commands are not allowed in subagent tools"
      else Ok ()
    in
    if persistent then
      let process_id =
        match process_id with Some process_id -> process_id | None -> assert false
      in
      let* snapshot =
        Sandbox.start_persistent ~session_dir ~id ~process_id ~timeout_seconds
          ~argv:(Util.bash_argv command)
      in
      Ok (persistent_tool_output ~include_output:false snapshot)
    else
      execute_tool ~timeout_seconds ~session_dir ~id
        ~argv:(Util.bash_argv command))
  | "process" -> (
    let* action = required_string "action" call.Model.arguments in
    let* () =
      if List.mem action ["status"; "output"; "stop"] then Ok ()
      else Error "process action must be status|output|stop"
    in
    let* process_id = required_string "id" call.Model.arguments in
    let* () =
      if process_id = "" then Error "process id must be non-empty" else Ok ()
    in
    let* () =
      match call.Model.arguments with
      | `Assoc fields -> (
        match
          List.find_opt
            (fun (name, _) -> not (List.mem name ["action"; "id"]))
            fields
        with
        | Some (name, _) -> Error ("process does not accept " ^ name ^ " field")
        | None -> Ok ())
      | _ -> Ok ()
    in
    let* () =
      let* depth = Subagent_depth.current_depth () in
      if depth > 0 then Error "process is not allowed in subagent tools" else Ok ()
    in
    match action with
    | "status" -> (
      let* snapshot =
        Sandbox.persistent_status ~session_dir ~id ~process_id
      in
      Ok (persistent_tool_output ~include_output:false snapshot))
    | "output" -> (
      let* snapshot =
        Sandbox.persistent_output ~session_dir ~id ~process_id
      in
      Ok (persistent_tool_output ~include_output:true snapshot))
    | "stop" -> (
      let* snapshot, already_finished =
        Sandbox.stop_persistent ~session_dir ~id ~process_id
      in
      Ok
        (persistent_tool_output ~include_output:true ~already_finished snapshot))
    | _ -> assert false)
  | "read_file" -> (
    let* path = required_string "path" call.Model.arguments in
    let* timeout_seconds =
      optional_positive_int "timeout_seconds" call.Model.arguments
    in
    let* offset = optional_int "offset" call.Model.arguments in
    let* limit = optional_read_limit call.Model.arguments in
    let* byte_offset = optional_int "byteOffset" call.Model.arguments in
    let* byte_limit = optional_byte_limit call.Model.arguments in
    let line_paging =
      Util.field "offset" call.Model.arguments <> None
      || Util.field "limit" call.Model.arguments <> None
    in
    let byte_paging =
      Util.field "byteOffset" call.Model.arguments <> None
      || Util.field "byteLimit" call.Model.arguments <> None
    in
    let* () =
      if line_paging && byte_paging then
        Error "offset/limit cannot be combined with byteOffset/byteLimit"
      else Ok ()
    in
    let byte_offset = Option.value ~default:0 byte_offset in
    let byte_limit = Option.value ~default:byte_page_default byte_limit in
    let* () =
      if byte_offset > max_int - byte_limit then
        Error "byteOffset is too large for byteLimit"
      else Ok ()
    in
    let* () = valid_tool_path ~writable:false path in
    let display_path = path in
    let track_read = not (is_results_path path) in
    let* tool_path = file_tool_path path in
    let line_offset = Option.value ~default:0 offset in
    let line_limit = Option.value ~default:400 limit in
    let paging =
      if byte_paging then Read_tracker.Byte_range (byte_offset, byte_limit)
      else if line_paging then Read_tracker.Line_range (line_offset, line_limit)
      else Read_tracker.Whole
    in
    let metadata =
      if track_read then read_target_metadata ~session_dir ~id tool_path else None
    in
    let unchanged =
      match metadata with
      | Some (canonical, mtime, size) ->
        Read_tracker.unchanged ~session_dir ~id ~path:canonical ~paging ~mtime ~size
      | None -> false
    in
    if unchanged then
      let size =
        match metadata with Some (_, _, size) -> size | None -> assert false
      in
      Ok
        { Tool.stdout = read_stub display_path paging size;
          stderr = ""; exit_code = 0; truncated = false }
    else
      let result =
        if byte_paging then
          execute_byte_paged_read ~timeout_seconds ~session_dir ~id
            ~offset:byte_offset ~limit:byte_limit tool_path
        else if line_paging then
          execute_paged_read ~timeout_seconds ~session_dir ~id
            ~offset:line_offset ~limit:line_limit tool_path
        else
          execute_tool ~timeout_seconds ~session_dir ~id
            ~argv:["/bin/cat"; "--"; tool_path]
      in
      match result with
      | Error error -> Error (Hidden_unicode.hidden_error Hidden_unicode.empty error)
      | Ok output ->
        let output =
          if needs_byte_context output && byte_paging then
            contextual_byte_read ~timeout_seconds ~session_dir ~id
              ~path:tool_path ~offset:byte_offset ~limit:byte_limit output
          else if needs_byte_context output && line_paging then
            contextual_line_read ~timeout_seconds ~session_dir ~id
              ~path:tool_path ~offset:line_offset output
          else Hidden_unicode.with_hidden_report Hidden_unicode.empty output
        in
        if track_read then
          record_read_result ~session_dir ~id ~call ~path:tool_path ~paging output;
        Ok output)
  | "view_image" -> Error "view_image requires agent-loop interception"
  | "write_file" -> (
    let* path = required_string "path" call.Model.arguments in
    let path, path_report = Hidden_unicode.clean ~coordinate:"path" path in
    let* content = required_string "content" call.Model.arguments in
    let content, content_report = Hidden_unicode.clean ~coordinate:"content" content in
    let hidden_report = Hidden_unicode.combine path_report content_report in
    let* timeout_seconds =
      optional_positive_int "timeout_seconds" call.Model.arguments
    in
    let* () = valid_tool_path ~writable:true path in
    let* warnings = Validation.validate_content ~path ~content in
    let target_state = write_target_state ~session_dir ~id path in
    (match
       execute_tool ~timeout_seconds ~session_dir ~id
         ~argv:["/bin/sh"; "-c"; "printf %s \"$1\" > \"$2\""; "sh"; content; path]
     with
    | Error error -> Error (Hidden_unicode.hidden_error hidden_report error)
    | Ok output when output.Tool.exit_code = 0 ->
      Ok (Hidden_unicode.with_hidden_report hidden_report (write_confirmation path content target_state warnings))
    | Ok output ->
      let output =
        { output with
          Tool.stdout = redact_write_content content output.Tool.stdout;
          stderr = redact_write_content content output.Tool.stderr }
      in
      Ok (Hidden_unicode.with_hidden_report hidden_report output)))
  | "edit_file" -> execute_edit_file ~session_dir ~id call.Model.arguments
  | "search_files" -> (
    match execute_search_files ~session_dir ~id call.Model.arguments with
    | Error error -> Error (Hidden_unicode.hidden_error Hidden_unicode.empty error)
    | Ok output -> Ok (Hidden_unicode.with_hidden_report Hidden_unicode.empty output))
  | "web_search" -> (
    let* () =
      if Util.field "query" call.Model.arguments <> None
         && Util.field "queries" call.Model.arguments <> None then
        Error "query and queries cannot be combined"
      else Ok ()
    in
    let* result_limit =
      match Util.field "numResults" call.Model.arguments with
      | None -> Ok None
      | Some (`Int value) when value > 0 && value <= 20 -> Ok (Some value)
      | Some _ -> Error "numResults must be an integer between 1 and 20"
    in
    let* include_content =
      match Util.field "includeContent" call.Model.arguments with
      | None -> Ok false
      | Some (`Bool value) -> Ok value
      | Some _ -> Error "includeContent must be a boolean"
    in
    let* domain_filter =
      match Util.field "domainFilter" call.Model.arguments with
      | None -> Ok None
      | Some (`List values) ->
        let rec parse_domains = function
          | [] -> Ok []
          | `String domain :: rest -> (
            match parse_domains rest with
            | Error error -> Error error
            | Ok domains -> Ok (domain :: domains))
          | _ -> Error "domainFilter must be an array of strings"
        in
        let* domains = parse_domains values in
        Ok (Some domains)
      | Some (`String value) ->
        let* domains = parse_string_array (String.trim value) in
        Ok (Some domains)
      | Some _ -> Error "domainFilter must be an array of strings or a JSON array string"
    in
    let* recency_filter =
      match Util.field "recencyFilter" call.Model.arguments with
      | None -> Ok None
      | Some (`String value) when Web.valid_recency_filter value -> Ok (Some value)
      | Some _ -> Error "recencyFilter must be day, week, month, or year"
    in
    let normalize_provider value = String.lowercase_ascii (String.trim value) in
    let valid_provider value =
      List.mem value ["mwmbl"; "mojeek"; "kagi"; "command"; "searxng"; "all"] in
    let rec parse_provider_list = function
      | [] -> Ok []
      | `String value :: rest ->
        let provider = normalize_provider value in
        if provider = "" then Error "provider names must be non-empty"
        else (
          match parse_provider_list rest with
          | Error error -> Error error
          | Ok providers -> Ok (provider :: providers))
      | _ -> Error "provider must be a string or an array of strings"
    in
    let parse_provider_string value =
      let trimmed = String.trim value in
      if String.length trimmed > 0 && trimmed.[0] = '[' then
        let* providers = parse_string_array trimmed in
        let providers = List.map normalize_provider providers in
        if List.exists (fun provider -> provider = "") providers then
          Error "provider names must be non-empty"
        else Ok providers
      else
        let providers =
          String.split_on_char ',' trimmed
          |> List.map normalize_provider
          |> List.filter (fun provider -> provider <> "")
        in
        if providers = [] then Error "provider must be a non-empty string"
        else Ok providers
    in
    let* providers =
      match Util.field "provider" call.Model.arguments with
      | None -> Ok None
      | Some (`String value) ->
        let provider = normalize_provider value in
        if provider = "auto" then Ok None
        else if provider = "all" then Ok (Some ["all"])
        else if provider = "" then Error "provider must be a non-empty string"
        else
          let* providers = parse_provider_string value in
          if List.mem "auto" providers || List.mem "all" providers then
            Error "auto and all cannot be combined with provider names"
          else Ok (Some providers)
      | Some (`List values) ->
        let* values = parse_provider_list values in
        if values = [] then Error "provider must contain at least one provider"
        else if List.mem "auto" values
                || (List.mem "all" values && List.length values > 1) then
          Error "auto and all cannot be combined with provider names"
        else Ok (Some values)
      | Some _ -> Error "provider must be a string or an array of strings"
    in
    let* () =
      match providers with
      | None -> Ok ()
      | Some providers -> (
        match List.find_opt (fun provider -> not (valid_provider provider)) providers with
        | Some provider -> Error ("unknown search provider: " ^ provider)
        | None -> Ok ())
    in
    let* () =
      match recency_filter, providers with
      | None, _ -> Ok ()
      | Some _, None -> Error "recencyFilter currently requires provider=searxng"
      | Some _, Some _ -> Ok ()
    in
    let details_enabled =
      (match providers with
       | None | Some [_] -> true
       | Some _ -> false)
      &&
      (match Util.field "queries" call.Model.arguments with
       | Some _ -> false
       | None -> (
         match Util.field "query" call.Model.arguments with
         | Some (`String query) ->
           let trimmed = String.trim query in
           not (String.length trimmed > 0 && trimmed.[0] = '[')
         | _ -> false))
    in
    let record_detail query result =
      details_items := (query, result) :: !details_items
    in
    let execute_one_for_provider provider query =
      let result =
        match provider, recency_filter, result_limit with
        | "searxng", Some recency, None ->
          Web.execute_searxng_detailed ~domain_filter ~recency_filter:(Some recency) ~query
        | "searxng", Some recency, Some limit ->
          Web.execute_searxng_detailed_with_recency ~result_limit:limit ~domain_filter
            ~recency_filter:(Some recency) ~query
        | _, Some _, _ -> Error "recencyFilter is not supported by this provider"
        | _, _, None -> Web.execute_provider_detailed_filtered ~provider ~domain_filter ~query
        | _, _, Some limit ->
          Web.execute_provider_detailed_filtered_with_limit ~provider ~result_limit:limit
            ~domain_filter ~query
      in
      (match result with
       | Ok search ->
         if details_enabled then details_out := Some (Web.search_details ~query search);
         record_detail query (Ok search)
       | Error error -> record_detail query (Error error));
      result
    in
    let execute_one_detailed query =
      let result =
        match providers with
        | None -> (
          match result_limit with
          | None -> Web.execute_detailed_filtered ~domain_filter ~query
          | Some limit ->
            Web.execute_detailed_filtered_with_limit ~result_limit:limit ~domain_filter ~query)
        | Some [provider] -> execute_one_for_provider provider query
        | Some _ -> Error "provider array requires per-provider execution"
      in
      (match result with
       | Ok search ->
         if details_enabled && providers = None then
           details_out := Some (Web.search_details ~query search);
         if providers = None then record_detail query (Ok search)
       | Error error -> if providers = None then record_detail query (Error error));
      result
    in
    let execute_one query =
      let* search = execute_one_detailed query in
      Ok search.Web.output
    in
    let execute_one_for_provider_output provider query =
      let* search = execute_one_for_provider provider query in
      Ok search.Web.output
    in
    let execute_one_with_content query =
      let* search = execute_one_detailed query in
      let* output, fetch_id =
        fetch_search_content_and_details ~query ~details_fetch_items search
      in
      if details_enabled then
        details_out := Some (Web.search_details_with_fetch ~query ~fetch_id search);
      Ok output
    in
    let execute_one_with_content_for_provider provider query =
      let* search = execute_one_for_provider provider query in
      let* output, fetch_id =
        fetch_search_content_and_details ~query ~details_fetch_items search
      in
      if details_enabled then
        details_out := Some (Web.search_details_with_fetch ~query ~fetch_id search);
      Ok output
    in
    let run_queries ~label_single ~run_one ~run_provider queries =
      let run_query query =
        match providers with
        | Some providers when List.length providers > 1 ->
          combine_tool_results ~label:"Provider"
            ~empty_error:"at least one provider is required"
            ~run:(fun provider -> run_provider provider query) providers
        | _ -> run_one query
      in
      if List.length queries = 1 && not label_single then run_query (List.hd queries)
      else
        combine_tool_results ~label:"Query" ~empty_error:"at least one query is required"
          ~run:run_query queries
    in
    let run_search_queries ~label_single queries =
      run_queries ~label_single ~run_one:execute_one
        ~run_provider:execute_one_for_provider_output queries
    in
    let run_content_queries ~label_single queries =
      run_queries ~label_single ~run_one:execute_one_with_content
        ~run_provider:execute_one_with_content_for_provider queries
    in
    let expand_query query =
      let trimmed = String.trim query in
      if String.length trimmed > 0 && trimmed.[0] = '[' then
        match parse_string_array trimmed with
        | Ok queries -> Some (List.filter (fun query -> String.trim query <> "") queries)
        | Error _ -> None
      else None
    in
    let* query_input =
      match Util.field "queries" call.Model.arguments with
      | Some (`List values) ->
        let rec parse_queries = function
          | [] -> Ok []
          | `String query :: rest -> (
            match parse_queries rest with
            | Error error -> Error error
            | Ok queries -> Ok (query :: queries))
          | _ -> Error "queries must be an array of strings"
        in
        let* queries = parse_queries values in
        Ok (queries, true)
      | Some (`String value) ->
        let* queries = parse_string_array (String.trim value) in
        Ok (List.filter (fun query -> String.trim query <> "") queries, true)
      | Some _ -> Error "queries must be an array of strings or a JSON array string"
      | None -> (
        let* query = required_string "query" call.Model.arguments in
        match expand_query query with
        | Some queries -> Ok (queries, true)
        | None -> Ok ([query], false))
    in
    let queries, label_single = query_input in
    if include_content then run_content_queries ~label_single queries
    else run_search_queries ~label_single queries)
  | "fetch_content" -> (
    match Util.field "responseId" call.Model.arguments with
    | Some _ ->
      if Util.field "url" call.Model.arguments <> None
         || Util.field "urls" call.Model.arguments <> None then
        Error "responseId cannot be combined with url or urls"
      else execute_retained_content call.Model.arguments
    | None -> (
      let* () = validate_url_content_arguments call.Model.arguments in
      match Util.field "urls" call.Model.arguments with
      | Some (`List values) ->
        let rec parse_urls = function
          | [] -> Ok []
          | `String url :: rest -> (
            match parse_urls rest with
            | Error error -> Error error
            | Ok urls -> Ok (url :: urls))
          | _ -> Error "urls must be an array of strings"
        in
        let* urls = parse_urls values in
        Fetch.execute_many ~urls
      | Some (`String value) ->
        let* urls = parse_string_array (String.trim value) in
        Fetch.execute_many ~urls
      | Some _ -> Error "urls must be an array of strings or a JSON array string"
      | None -> (
        let* url = required_string "url" call.Model.arguments in
        let trimmed = String.trim url in
        if String.length trimmed > 0 && trimmed.[0] = '[' then
          match parse_string_array trimmed with
          | Ok urls -> Fetch.execute_many ~urls
          | Error _ -> Fetch.execute ~url
        else Fetch.execute ~url)))
  | "skill_list" -> (
    match Skills.list () with
    | Error error -> Error error
    | Ok catalogue ->
      let stdout = Skills.format_catalogue catalogue in
      if utf8_length stdout > inline_output_threshold then
        details_out :=
          Some (`Assoc ["skillCount", `Int (List.length catalogue.entries)]);
      Ok
        { Tool.stdout = stdout; stderr = ""; exit_code = 0; truncated = false })
  | "skill_read" -> (
    let* name = required_string "name" call.Model.arguments in
    let* path = optional_string "path" call.Model.arguments in
    let* result = Skills.read_detailed ~name ?path () in
    Ok
      { Tool.stdout = Skills.render_read_result result;
        stderr = ""; exit_code = 0; truncated = false })
  | "subagent" -> (
    let* action =
      match Util.field "action" call.Model.arguments with
      | None -> Ok "run"
      | Some (`String action)
        when List.mem action
               ["run"; "start"; "resume"; "status"; "steer"; "cancel"; "read"; "wait";
                "roles"] ->
        Ok action
      | Some (`String _) ->
        Error "subagent action must be run|start|resume|status|steer|cancel|read|wait|roles"
      | Some _ -> Error "subagent action must be a string"
    in
    let* agent_name = optional_string "agent" call.Model.arguments in
    let* () =
      match action, agent_name with
      | ("run" | "start"), _ -> Ok ()
      | _, Some _ -> Error "subagent agent is only valid for run and start"
      | _, None -> Ok ()
    in
    let* resume_from = optional_string "resume_from" call.Model.arguments in
    let* () =
      match action, resume_from with
      | ("run" | "start"), _ -> Ok ()
      | "resume", None -> Ok ()
      | "resume", Some _ ->
        Error "subagent resume_from is only valid for run and start; use id for resume"
      | _, Some _ -> Error "subagent resume_from is only valid for run and start"
      | _, None -> Ok ()
    in
    let* resume_from =
      match action with
      | "resume" -> Result.map Option.some (required_string "id" call.Model.arguments)
      | _ -> Ok resume_from
    in
    let finish_control result =
      let* output, details = result in
      details_out := Some details;
      Ok output
    in
    match action with
    | "status" -> (
      let* child_id = optional_string "id" call.Model.arguments in
      finish_control
        (Subagent.status_detailed ~session_dir ~parent_id:id ?id:child_id ()))
    | "steer" -> (
      let* child_id = required_string "id" call.Model.arguments in
      let* message = required_string "message" call.Model.arguments in
      finish_control
        (Subagent.steer_detailed ~session_dir ~parent_id:id ~id:child_id ~message))
    | "cancel" -> (
      let* child_id = required_string "id" call.Model.arguments in
      let* reason = optional_string "reason" call.Model.arguments in
      finish_control
        (Subagent.cancel_detailed ~session_dir ~parent_id:id ~id:child_id ?reason ()))
    | "read" -> (
      let* child_id = required_string "id" call.Model.arguments in
      let* entry_id =
        match Util.field "entry_id" call.Model.arguments with
        | None -> Ok None
        | Some (`String value) -> Ok (Some value)
        | Some _ -> Error "entry_id must be a string"
      in
      let* tail =
        match Util.field "tail" call.Model.arguments with
        | None -> Ok false
        | Some (`Bool value) -> Ok value
        | Some _ -> Error "tail must be a boolean"
      in
      let* offset = optional_int "offset" call.Model.arguments in
      let* limit = optional_positive_int "limit" call.Model.arguments in
      finish_control
        (Subagent.read_detailed ~tail ~session_dir ~parent_id:id ~id:child_id
           ~entry_id ~offset ~limit))
    | "wait" -> (
      let* child_id = required_string "id" call.Model.arguments in
      let* timeout_seconds =
        optional_positive_int "timeout_seconds" call.Model.arguments
      in
      finish_control
        (Subagent.wait_detailed ~session_dir ~parent_id:id ~id:child_id
           ?timeout_seconds ()))
    | "roles" -> (
      let* roles = Subagent_role.all () in
      let lines =
        List.map
          (fun role ->
            Printf.sprintf
              "%s profile=%s thinking=%s tools=%s prompt=%s"
              role.Subagent_role.name
              (Option.value ~default:"unset" role.Subagent_role.profile)
              (Option.value ~default:"unset" role.Subagent_role.thinking)
              (match role.Subagent_role.tools with
              | None -> "unset"
              | Some [] -> "none"
              | Some tools -> String.concat "," tools)
              (if role.Subagent_role.system_prompt_file <> None then
                 "present"
               else "absent"))
          roles
      in
      let stdout =
        if lines = [] then "No subagent roles configured.\n"
        else String.concat "\n" lines ^ "\n"
      in
      details_out :=
        Some
          (`Assoc
             ["action", `String "roles";
              "roles", `List (List.map Subagent_role.to_json roles)]);
      Ok { Tool.stdout; stderr = ""; exit_code = 0; truncated = false })
    | "run" | "start" | "resume" -> (
      let* depth = Subagent_depth.current_depth () in
      let* max_depth = Subagent_depth.max_depth () in
      let* () = Subagent_depth.validate_invocation ~depth ~max_depth in
      let* call_profile = optional_string "profile" call.Model.arguments in
      let* call_thinking = optional_string "thinking" call.Model.arguments in
      let* timeout_seconds = optional_positive_int "timeout_seconds" call.Model.arguments in
      let* () =
        match call_thinking with
        | Some level when not (Model_profile.valid_thinking level) ->
          Error "subagent thinking must be off|minimal|low|medium|high|xhigh|max"
        | _ -> Ok ()
      in
      let rec parse_tasks = function
        | [] -> Ok []
        | `String prompt :: rest -> (
          match parse_tasks rest with
          | Error error -> Error error
          | Ok prompts -> Ok (prompt :: prompts))
        | _ -> Error "subagent tasks must be strings"
      in
      let* tasks =
        match Util.field "tasks" call.Model.arguments with
        | Some (`List tasks) -> parse_tasks tasks
        | _ -> Error "subagent requires a tasks array"
      in
      let* () =
        if (action = "start" || action = "resume") && List.length tasks > 4 then
          Error (Printf.sprintf "subagent %s accepts at most 4 tasks" action)
        else Ok ()
      in
      let* call_tools = parse_subagent_tools_option call.Model.arguments in
      let* inherited_config =
        match action, resume_from with
        | "resume", Some resume_from ->
          Store.resume_subagent_config ~session_dir ~parent_id:id ~resume_from
        | _ -> Ok None
      in
      let effective_agent_name =
        match action, agent_name, inherited_config with
        | "resume", None, Some config -> config.Session.agent
        | _ -> agent_name
      in
      let* role_config =
        match effective_agent_name with
        | None -> Ok None
        | Some name -> Result.map Option.some (Subagent_role.find ~name)
      in
      let* role_prompt =
        match role_config with
        | None -> Ok None
        | Some role -> Subagent_role.load_prompt role
      in
      let role_profile =
        match role_config with
        | Some role -> role.Subagent_role.profile
        | None -> None
      in
      let role_thinking =
        match role_config with
        | Some role -> role.Subagent_role.thinking
        | None -> None
      in
      let profile =
        match call_profile with
        | Some _ -> call_profile
        | None -> (
          match action, inherited_config with
          | "resume", Some config -> config.Session.profile
          | _ -> role_profile)
      in
      let thinking =
        match call_thinking with
        | Some _ -> call_thinking
        | None -> (
          match action, inherited_config with
          | "resume", Some config -> config.Session.thinking
          | _ -> role_thinking)
      in
      let default_tools =
        match role_config with
        | Some role ->
          Option.value ~default:subagent_tool_names role.Subagent_role.tools
        | None -> subagent_tool_names
      in
      let tools =
        match call_tools with
        | Some tools -> tools
        | None -> (
          match action, inherited_config with
          | "resume", Some config ->
            Option.value ~default:default_tools config.Session.allowed_tools
          | _ -> default_tools)
      in
      let* capability = subagent_capability ~tools in
      let configured_default =
        match Sys.getenv_opt "BOILERPLATE_PROFILE" with
        | Some name when name <> "" -> true
        | _ -> false
      in
      if models_path = ""
         || (provider_model = "" && profile = None && thinking = None
             && not configured_default)
      then
        Error
          "subagent requires a configured model default and registry (set [models] default/profile and [models] registry or BOILERPLATE_MODEL/BOILERPLATE_PROFILE and BOILERPLATE_MODELS)"
      else if action = "start" || action = "resume" then
        finish_control
          (Subagent.start_detailed_with_options ~action ?timeout_seconds
             ?role:effective_agent_name ?role_prompt ?resume_from ~tools
             ~tool_capability:capability ~profile ~thinking ~session_dir ~parent_id:id
             ~provider_model ~models_path tasks)
      else
        finish_control
          (Subagent.execute_detailed_with_options ?timeout_seconds
             ?role:effective_agent_name ?role_prompt ?resume_from ~tools
             ~tool_capability:capability ~profile ~thinking ~session_dir ~parent_id:id
             ~provider_model ~models_path tasks))
    | _ -> Error "subagent action must be run|start|resume|status|steer|cancel|read|wait|roles")
  | name -> Error ("unsupported tool: " ^ name)

and execute_with_models_detailed_with_append ~append_todo ~provider_model ~models_path
    ~session_dir ~id ~call =
  let result =
    let details_out = ref None in
    let details_items = ref [] in
    let details_fetch_items = ref [] in
    let* output =
      execute_with_models_and_details ~details_out ~details_items ~details_fetch_items
        ~append_todo ~provider_model ~models_path ~session_dir ~id ~call
    in
    let output = offload_large_output ~session_dir ~id ~call output in
    let details_out =
      match !details_out with
      | Some _ -> !details_out
      | None ->
        if !details_items = [] then None
        else
          let items = List.rev !details_items in
          let query =
            match items with
            | (query, _) :: _ -> query
            | [] -> ""
          in
          Some
            (combined_search_details_by_query ~query items
               (List.rev !details_fetch_items))
    in
    Ok (output, details_out)
  in
  match result with
  | Error error -> Error (Hidden_unicode.hidden_error Hidden_unicode.empty error)
  | Ok (output, details) -> Ok (finish_tool_result output details)

and execute_with_models_detailed ~provider_model ~models_path ~session_dir ~id ~call =
  execute_with_models_detailed_with_append
    ~append_todo:(Store.append_todo ~session_dir) ~provider_model ~models_path
    ~session_dir ~id ~call

and execute_with_models_detailed_with_store ~store ~provider_model ~models_path
    ~session_dir ~id ~call =
  execute_with_models_detailed_with_append
    ~append_todo:store.Store.append_todo_unlocked ~provider_model ~models_path
    ~session_dir ~id ~call

and subagent_capability ~tools =
  let* () = validate_subagent_tools tools in
  let filtered_schemas =
    List.filter_map
      (fun schema ->
        match schema_name schema with
        | Some "process" -> None
        | Some "shell" when List.mem "shell" tools -> Some one_shot_shell_schema
        | Some name when List.mem name tools -> Some schema
        | _ -> None)
      schemas
  in
  let execute_detailed ~store ~provider_model ~models_path ~session_dir ~id ~call =
    let persistent_shell =
      call.Model.name = "shell"
      &&
      match Util.field "persistent" call.Model.arguments with
      | Some (`Bool true) -> true
      | _ -> false
    in
    if call.Model.name = "process" || persistent_shell then
      Error ("subagent tool is not allowed: " ^ call.Model.name)
    else if List.mem call.Model.name tools then
      execute_with_models_detailed_with_store ~store ~provider_model ~models_path
        ~session_dir ~id ~call
    else Error ("subagent tool is not allowed: " ^ call.Model.name)
  in
  Ok
    ({ Agent_loop.schemas = filtered_schemas; execute_detailed; output_text }
       : Agent_loop.tool_capability)

let execute_with_models ~provider_model ~models_path ~session_dir ~id ~call =
  let result =
    let* output =
      execute_with_models_and_details ~details_out:(ref None) ~details_items:(ref [])
        ~details_fetch_items:(ref []) ~append_todo:(Store.append_todo ~session_dir)
        ~provider_model ~models_path ~session_dir ~id ~call
    in
    Ok (offload_large_output ~session_dir ~id ~call output)
  in
  match result with
  | Error error -> Error (Hidden_unicode.hidden_error Hidden_unicode.empty error)
  | Ok output -> Ok (fst (finish_tool_result output None))

let execute ~session_dir ~id ~call =
  let default_profile =
    match Sys.getenv_opt "BOILERPLATE_PROFILE" with
    | Some profile when profile <> "" -> true
    | _ -> false
  in
  let provider_model =
    if default_profile then ""
    else
      match Sys.getenv_opt "BOILERPLATE_MODEL" with
      | Some model when model <> "" -> model
      | _ -> ""
  in
  let models_path =
    match Sys.getenv_opt "BOILERPLATE_MODELS" with
    | Some path when path <> "" -> path
    | _ -> ""
  in
  execute_with_models ~provider_model ~models_path ~session_dir ~id ~call

let default_capability : capability =
  { schemas;
    execute;
    execute_detailed = execute_with_models_detailed_with_store;
    output_text }
