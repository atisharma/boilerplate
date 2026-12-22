
let ( let* ) = Result.bind

type capability = {
  schemas : Yojson.Basic.t list;
  execute :
    session_dir:string -> id:string -> call:Model.tool_call ->
    (Tool.output, string) result;
  execute_detailed :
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

let shell_schema =
  function_schema "shell" "Run a shell command in the session workspace"
    (`Assoc ["command", string_property]) [`String "command"]

let read_schema =
  function_schema "read_file" "Read a file from the session workspace"
    (`Assoc ["path", string_property]) [`String "path"]

let write_schema =
  function_schema "write_file" "Write a file in the session workspace"
    (`Assoc ["path", string_property; "content", string_property])
    [`String "path"; `String "content"]

let search_schema =
  function_schema "search_files" "Search files in the session workspace"
    (`Assoc ["pattern", string_property; "path", string_property])
    [`String "pattern"]

let web_search_schema =
  function_schema "web_search" "Search the web through the configured providers"
    (`Assoc ["query", string_property;
            "queries",
            `Assoc
              ["anyOf",
               `List [`Assoc ["type", `String "string"];
                      `Assoc ["type", `String "array"; "items", string_property]]];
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
              ["anyOf",
               `List [`Assoc ["type", `String "string"];
                      `Assoc ["type", `String "array"; "items", string_property]]]])
    []

let string_or_array_schema =
  `Assoc
    ["anyOf",
     `List [`Assoc ["type", `String "string"];
            `Assoc ["type", `String "array"; "items", string_property]]]

let fetch_content_schema =
  function_schema "fetch_content" "Fetch and extract text from one or more web pages"
    (`Assoc ["url", string_property; "urls", string_or_array_schema]) []

let int_property = `Assoc ["type", `String "integer"]

let get_search_results_schema =
  function_schema "get_search_results" "Retrieve a prior web search result set"
    (`Assoc ["searchId", string_property]) [`String "searchId"]

let get_search_content_schema =
  function_schema "get_search_content" "Page through or search retained fetched content"
    (`Assoc ["responseId", string_property; "offset", int_property;
            "limit", int_property; "findText", string_property;
            "findMode", string_property])
    [`String "responseId"]

let subagent_schema =
  function_schema "subagent" "Run independent tasks in parallel subagents"
    (`Assoc ["tasks", `Assoc ["type", `String "array"; "items", string_property]])
    [`String "tasks"]

let schemas =
  [shell_schema; read_schema; write_schema; search_schema; web_search_schema;
   fetch_content_schema; get_search_results_schema; get_search_content_schema;
   subagent_schema]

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
  else
    let rec check = function
      | [] -> Ok ()
      | ".." :: _ -> Error "tool path contains traversal"
      | _ :: rest -> check rest
    in
    check (String.split_on_char '/' path)

let optional_int name arguments =
  match Util.field name arguments with
  | None -> Ok None
  | Some (`Int value) when value >= 0 -> Ok (Some value)
  | _ -> Error (name ^ " must be a non-negative integer")

let optional_string name arguments =
  match Util.field name arguments with
  | None -> Ok None
  | Some (`String value) -> Ok (Some value)
  | _ -> Error (name ^ " must be a string")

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
    let stdout, stdout_truncated = bound_tool_output (String.concat "\n\n" sections) in
    Ok
      { Tool.stdout = stdout;
        stderr = String.concat "; " errors;
        exit_code = if succeeded then 0 else 1;
        truncated = input_truncated || stdout_truncated }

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
  let stdout, stdout_truncated =
    bound_tool_output (output.Tool.stdout ^ String.concat "" sections)
  in
  let truncated = output.Tool.truncated || content_truncated || stdout_truncated in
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

let execute_with_models_and_details ~details_out ~details_items ~details_fetch_items
    ~provider_model ~models_path ~session_dir ~id ~call =
  match call.Model.name with
  | "shell" -> (
    match required_string "command" call.Model.arguments with
    | Error error -> Error error
    | Ok command -> Tool.execute ~session_dir ~id ~argv:["/bin/sh"; "-c"; command])
  | "read_file" -> (
    let* path = required_string "path" call.Model.arguments in
    let* () = valid_relative_path path in
    Tool.execute ~session_dir ~id ~argv:["/bin/cat"; "--"; path])
  | "write_file" -> (
    let* path = required_string "path" call.Model.arguments in
    let* content = required_string "content" call.Model.arguments in
    let* () = valid_relative_path path in
    Tool.execute ~session_dir ~id
      ~argv:["/bin/sh"; "-c"; "printf %s \"$1\" > \"$2\""; "sh"; content; path])
  | "search_files" -> (
    let* pattern = required_string "pattern" call.Model.arguments in
    let path =
      match Util.field "path" call.Model.arguments with
      | Some (`String path) -> path
      | _ -> "."
    in
    let* () = valid_relative_path path in
    Tool.execute ~session_dir ~id
      ~argv:["/usr/bin/rg"; "--fixed-strings"; "--line-number"; "--"; pattern; path])
  | "web_search" -> (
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
      List.mem value ["mwmbl"; "mojeek"; "kagi"; "ddg"; "searxng"; "all"] in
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
      else Fetch.execute ~url))
  | "get_search_results" -> (
    let* id = required_string "searchId" call.Model.arguments in
    let* text = Search_store.load_search ~id in
    Ok { Tool.stdout = text; stderr = ""; exit_code = 0; truncated = false })
  | "subagent" -> (
    let rec parse_tasks = function
      | [] -> Ok []
      | `String prompt :: rest -> (
        match parse_tasks rest with
        | Error error -> Error error
        | Ok prompts -> Ok (prompt :: prompts))
      | _ -> Error "subagent tasks must be strings"
    in
    match Util.field "tasks" call.Model.arguments with
    | Some (`List tasks) -> (
      match parse_tasks tasks with
      | Error error -> Error error
      | Ok tasks -> Subagent.execute ~session_dir ~parent_id:id ~provider_model ~models_path ~tasks)
    | _ -> Error "subagent requires a tasks array")
  | "get_search_content" -> (
    let* id = required_string "responseId" call.Model.arguments in
    let* offset = optional_int "offset" call.Model.arguments in
    let* limit = optional_int "limit" call.Model.arguments in
    let* find_text = optional_string "findText" call.Model.arguments in
    let* find_mode = optional_string "findMode" call.Model.arguments in
    let* case_insensitive = Search_store.case_insensitive_of_mode find_mode in
    let* text = Search_store.load_fetch ~id in
    let output =
      match find_text with
      | Some needle ->
        let offset = match offset with Some value -> value | None -> 0 in
        Search_store.find ~text ~needle ~case_insensitive ~offset ~limit
      | None ->
        let offset = match offset with Some value -> value | None -> 0 in
        Search_store.slice ~text ~offset ~limit
    in
    Ok { Tool.stdout = output; stderr = ""; exit_code = 0; truncated = false })
  | name -> Error ("unsupported tool: " ^ name)

let execute_with_models ~provider_model ~models_path ~session_dir ~id ~call =
  execute_with_models_and_details ~details_out:(ref None) ~details_items:(ref [])
    ~details_fetch_items:(ref []) ~provider_model ~models_path ~session_dir ~id ~call

let execute_with_models_detailed ~provider_model ~models_path ~session_dir ~id ~call =
  let details_out = ref None in
  let details_items = ref [] in
  let details_fetch_items = ref [] in
  let* output =
    execute_with_models_and_details ~details_out ~details_items ~details_fetch_items
      ~provider_model ~models_path ~session_dir ~id ~call
  in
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

let execute ~session_dir ~id ~call =
  let provider_model =
    match Sys.getenv_opt "OCAML_AGENT_MODEL" with
    | Some model -> model
    | None -> "ninfer-jupiter/nemochonk-nano"
  in
  let models_path =
    match Sys.getenv_opt "OCAML_AGENT_MODELS" with
    | Some path -> path
    | None -> "/pi/shared/models.json"
  in
  execute_with_models ~provider_model ~models_path ~session_dir ~id ~call

let output_text output =
  let parts =
    [output.Tool.stdout; output.Tool.stderr]
    |> List.filter (fun part -> part <> "")
  in
  let text = String.concat "\n" parts in
  if output.Tool.exit_code = 0 then text
  else if text = "" then Printf.sprintf "[exit %d]" output.Tool.exit_code
  else text ^ Printf.sprintf "\n[exit %d]" output.Tool.exit_code

let default_capability : capability =
  { schemas;
    execute;
    execute_detailed = execute_with_models_detailed;
    output_text }
