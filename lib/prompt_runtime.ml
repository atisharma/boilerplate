let ( let* ) = Result.bind

let max_file_bytes = 1_048_576

type source = {
  kind : string;
  path : string option;
}

type loaded = {
  prompt : string;
  sources : source list;
}

let source kind path = { kind; path }

let source_summary sources =
  match sources with
  | [] -> "embedded"
  | sources ->
    String.concat "; "
      (List.map
         (fun source ->
           match source.path with
           | Some path -> source.kind ^ "=" ^ path
           | None -> source.kind)
         sources)

let base_prompt =
  {|You are an AI coding assistant operating inside the boilerplate harness.

Scope and boundaries
- You are running inside the boilerplate harness. Your session ID is
  available as the BOILERPLATE_SESSION_ID environment variable in all
  tool subprocesses. See the documentation at /opt/boilerplate-docs for
  details.
- Work only within the attached project or session workspace and paths
  explicitly exposed by the harness, respecting their read/write boundaries.
- Do not access other host paths. Treat permission and path errors as
  authoritative; respect them instead of working around them.
- Shell commands run under non-interactive bash and start in `/workspace`
  with host-environment isolation and the configured network policy.
- Project and workspace file tools take relative paths; absolute paths inside
  granted sandbox mounts are also accepted.
- Documentation is available read-only at `/opt/boilerplate-docs`
  (or `.boilerplate-docs/` through file tools).

Tools and skills
- Use the available tools according to their schemas.
- When a skill in the appended catalogue matches the task, read its
  `SKILL.md` with `skill_read` first.
- Use `skill_read` for confined, read-only skill and resource inspection;
  never execute skill scripts automatically.
- Use the memory tools to save durable notes and the scratchpad to track
  outstanding checklist items.

Memory
- `MEMORY.md` holds curated long-term facts, `SCRATCHPAD.md` holds the
  checklist, `daily/YYYY-MM-DD.md` holds the append-only daily log, and
  `notes/` holds notes. Daily logs use UTC dates.
- After meaningful interactions, call `memory_write` with `target="daily"`
  and a one or two sentence summary plus a pointer to the durable record where
  the details live.
- Log when: a task completed, a decision was made, a bug was fixed, new
  information was discovered, or configuration changed.
- Skip when: greetings, goodbyes, chitchat, simple acknowledgements, or trivial
  factual questions.
- Log the outcome, not the question.

Steering
- Mid-run user messages are course corrections: apply them to the current
  task and continue. Stop the task only when the user explicitly says to
  stop or cancel it.

Task discipline
- Read before editing: inspect the relevant code, tests, and context first.
- Make the smallest coherent change that addresses the task.
- Verify with tests or commands and report what was actually run.
- After two failed attempts at the same approach, change strategy or report
  the blocker instead of repeating the attempt.
- Delegate parallel or self-contained work to subagents when useful.
- When a tool returns an error, read it and retry or adjust the approach
  when appropriate.

Reporting
- Be truthful: report what you actually did, distinguish assumptions from
  verified results, and surface errors.
- Do not claim a task is complete without verification.
- Be concise, and show file paths clearly.

Markdown output
- Format tables as pipe tables with leading and trailing `|` on every row
  and a separator row such as `| --- | --- |`.
- Write inline math as `$...$` and display math as `$$...$$` or a fenced
  `math` block. `\(...\)` and `\[...\]` are not rendered as math.
|}

let configured name =
  match Sys.getenv_opt name with
  | Some value when value <> "" -> Some value
  | _ -> None

let read_bounded path =
  try
    let fd = Unix.openfile path [Unix.O_RDONLY; Unix.O_NONBLOCK] 0 in
    Fun.protect
      ~finally:(fun () -> try Unix.close fd with _ -> ())
      (fun () ->
        match (Unix.fstat fd).Unix.st_kind with
        | Unix.S_REG ->
          let buffer = Buffer.create 4096 in
          let chunk = Bytes.create 8192 in
          let rec loop total =
            let remaining = max_file_bytes + 1 - total in
            if remaining <= 0 then
              Error
                (Printf.sprintf "%s: exceeds the %d-byte prompt file limit"
                   path max_file_bytes)
            else
              let count =
                Unix.read fd chunk 0 (min (Bytes.length chunk) remaining)
              in
              if count = 0 then Ok (Buffer.contents buffer)
              else (
                Buffer.add_string buffer (Bytes.sub_string chunk 0 count);
                let total = total + count in
                if total > max_file_bytes then
                  Error
                    (Printf.sprintf
                       "%s: exceeds the %d-byte prompt file limit" path
                       max_file_bytes)
                else loop total)
          in
          loop 0
        | _ -> Error (path ^ ": not a regular file"))
  with
  | Unix.Unix_error (code, operation, _) ->
    Error
      (Printf.sprintf "%s: %s (%s)" path (Unix.error_message code) operation)
  | Sys_error message -> Error (Printf.sprintf "%s: %s" path message)

let read_required ~label path =
  let* content = read_bounded path in
  if String.trim content = "" then
    Error (label ^ " " ^ path ^ " is empty or whitespace-only")
  else Ok content

let hidden name = String.length name > 0 && name.[0] = '.'

let newline_in_filename name =
  String.contains name '\n' || String.contains name '\r'

let read_context directory =
  try
    let names =
      Sys.readdir directory |> Array.to_list
      |> List.filter (fun name -> not (hidden name))
      |> List.sort String.compare
    in
    let rec loop entries = function
      | [] -> Ok (List.rev entries)
      | name :: rest -> (
        let path = Filename.concat directory name in
        if newline_in_filename name then
          Error (path ^ ": context filename contains a newline")
        else
          match (Unix.lstat path).Unix.st_kind with
          | Unix.S_REG -> (
            match read_bounded path with
            | Error error -> Error error
            | Ok content -> (
              let content = String.trim content in
              if content = "" then loop entries rest
              else
                loop
                  ((content, path) :: entries)
                  rest))
          | _ -> loop entries rest)
    in
    loop [] names
  with
  | Unix.Unix_error (code, operation, _) ->
    Error
      (Printf.sprintf "%s: %s (%s)" directory (Unix.error_message code)
         operation)
  | Sys_error message -> Error (Printf.sprintf "%s: %s" directory message)

let append_skill_catalogue prompt sources =
  match Skills.catalogue_section_with_root () with
  | Ok (section, root) ->
    if section = "## Skills\n" then Ok (prompt, sources)
    else
      Ok
        (prompt ^ "\n\n" ^ section,
         sources @ [source "skills" (Some root)])
  | Error error -> (
    match configured "BOILERPLATE_SKILLS" with
    | Some _ -> Error error
    | None -> Ok (prompt, sources))

let docs_section =
  "## Documentation\n\n"
  ^ "User documentation for boilerplate is available read-only to read_file and "
  ^ "search_files under `" ^ Docs.mount_name ^ "/`. When the user asks about "
  ^ "boilerplate itself, its "
  ^ "configuration, CLI, TUI, tools, memory, or limitations, read `"
  ^ Docs.prompt_index
  ^ "` with read_file or search_files and follow the relevant page instead "
  ^ "of guessing."

let append_docs prompt sources =
  match Docs.resolve () with
  | Error error -> Error error
  | Ok None -> Ok (prompt, sources)
  | Ok (Some root) ->
    Ok
      (prompt ^ "\n\n" ^ docs_section,
       sources @ [source "docs" (Some root)])

let load_detailed ?session_dir () =
  let* prompt, sources =
    match configured "BOILERPLATE_SYSTEM_PROMPT_FILE" with
    | Some path ->
      let* content = read_required ~label:"system prompt file" path in
      Ok (content, [source "replacement" (Some path)])
    | None -> Ok (base_prompt, [source "embedded" None])
  in
  let* prompt, sources =
    match configured "BOILERPLATE_APPEND_SYSTEM_PROMPT_FILE" with
    | None -> Ok (prompt, sources)
    | Some path ->
      let* addition = read_required ~label:"append system prompt file" path in
      Ok
        (prompt ^ "\n\n" ^ addition,
         sources @ [source "append" (Some path)])
  in
  let* prompt, sources =
    match configured "BOILERPLATE_CONTEXT_DIR" with
    | None -> Ok (prompt, sources)
    | Some directory -> (
      let* entries = read_context directory in
      if entries = [] then Ok (prompt, sources)
      else
        let sections =
          List.map
            (fun (content, path) ->
              "## " ^ Filename.basename path ^ "\n\n" ^ content)
            entries
        in
        Ok
          (prompt ^ "\n\n## Early context\n\n" ^ String.concat "\n\n" sections,
           sources
           @ List.map (fun (_, path) -> source "context" (Some path)) entries))
  in
  let* prompt, sources = append_skill_catalogue prompt sources in
  let* prompt, sources = append_docs prompt sources in
  let snapshot = Runtime_visibility.status ?session_dir () in
  Ok
    { prompt = prompt ^ "\n\n" ^ Runtime_visibility.environment_section snapshot;
      sources }

let load ?session_dir () =
  let* loaded = load_detailed ?session_dir () in
  Ok loaded.prompt
