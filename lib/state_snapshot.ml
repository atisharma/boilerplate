let ( let* ) = Result.bind

let last_usage_metadata entries =
  List.fold_left
    (fun last entry ->
      if entry.Session.kind <> "usage" then last
      else
        match Util.field "model" (Session.json entry) with
        | Some json -> (
          match Model_profile.metadata_of_json json with
          | Some metadata -> Some metadata
          | None -> last)
        | None -> last)
    None entries

let project ?metadata ?usage ?model_calls ~session_dir ~id () =
  let* session = Store.read ~session_dir ~id in
  let* session_name = Session.display_name session in
  let* messages = Context.messages session in
  let* context = Session.context_entries session in
  let metadata =
    match metadata with
    | Some metadata -> Some metadata
    | None -> last_usage_metadata session.Session.entries
  in
  let model =
    match metadata with
    | Some metadata -> Model_profile.metadata_to_json metadata
    | None -> `Null
  in
  let profile =
    match metadata with
    | Some metadata -> (
      match metadata.Model_profile.profile with
      | Some name -> `String name
      | None -> `Null)
    | None -> `Null
  in
  let thinking =
    match metadata with
    | Some metadata -> `String metadata.Model_profile.thinking
    | None -> `Null
  in
  let prompt_source =
    match Prompt_runtime.load_detailed ~session_dir () with
    | Ok loaded ->
      String.concat ", "
        (List.map
           (fun source -> source.Prompt_runtime.kind)
           loaded.Prompt_runtime.sources)
    | Error _ -> "unavailable"
  in
  let compacted =
    List.exists (fun entry -> entry.Session.kind = "compaction") context
  in
  let runtime =
    Runtime_visibility.status ~session_dir
      ?session_network:(Session.network session) ()
  in
  Ok
    (`Assoc
       (["sessionId", `String id;
        "sessionName",
        (match session_name with Some name -> `String name | None -> `Null);
        "model", model;
        "profile", profile;
        "thinking", thinking;
        "systemPromptSource", `String prompt_source;
        "contextMessages", `Int (List.length messages);
        "sessionEntries", `Int (List.length session.Session.entries);
        "contextCompacted", `Bool compacted;
        "modelCalls",
        (match model_calls with Some count -> `Int count | None -> `Null);
        "usage",
        (match usage with
         | Some usage -> Model.usage_to_json usage
         | None -> `Null)]
       @ Runtime_visibility.fields runtime))
