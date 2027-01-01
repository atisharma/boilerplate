let ( let* ) = Result.bind

type metrics = {
  model_calls : int;
  usage : Model.usage;
  usage_records : int;
  total_tokens : int;
}

type model_total = {
  key : string;
  metadata : Model_profile.metadata option;
  metrics : metrics;
}

type aggregate = {
  session : Session.t;
  own : metrics;
  subagents : metrics;
  inclusive : metrics;
  subagent_usage_unknown : bool;
  models : model_total list;
}

let empty_metrics =
  { model_calls = 0; usage = Model.empty_usage; usage_records = 0;
    total_tokens = 0 }

let add_metrics a b =
  { model_calls = a.model_calls + b.model_calls;
    usage = Model.add_usage a.usage b.usage;
    usage_records = a.usage_records + b.usage_records;
    total_tokens = a.total_tokens + b.total_tokens }

let usage_parser_json json =
  match json with
  | `Assoc fields ->
    let aliases =
      List.filter_map
        (fun (durable_name, provider_name) ->
          match List.assoc_opt durable_name fields with
          | Some value -> Some (provider_name, value)
          | None -> None)
        ["promptTokens", "prompt_tokens";
         "completionTokens", "completion_tokens";
         "totalTokens", "total_tokens";
         "cachedPromptTokens", "prompt_cache_hit_tokens";
         "cacheCreationTokens", "cache_creation_input_tokens"]
    in
    `Assoc (fields @ aliases)
  | _ -> json

let reconcile_cost_summary calls (summary : Model.cost_summary) =
  if calls <= 0 || List.length summary.Model.calls <> calls then
    Model.unknown_cost_summary
  else summary

let derive_total_tokens usage =
  match usage.Model.total_tokens, usage.Model.prompt_tokens,
        usage.Model.completion_tokens with
  | Some total, _, _ -> total
  | None, Some prompt, Some completion -> prompt + completion
  | None, _, _ -> 0

let metrics_of_entries entries =
  let model_calls, usage, cost, usage_records =
    List.fold_left
      (fun (model_calls, usage, cost, usage_records) entry ->
        if entry.Session.kind <> "usage" then
          model_calls, usage, cost, usage_records
        else
          let json = Session.json entry in
          let calls =
            match Util.field "modelCalls" json with
            | Some (`Int calls) -> calls
            | _ -> 0
          in
          let entry_usage =
            match Util.field "usage" json with
            | Some usage -> Model.usage_of_json (usage_parser_json usage)
            | None -> Model.empty_usage
          in
          let token_usage = { entry_usage with Model.cost = None } in
          let entry_cost =
            match entry_usage.Model.cost with
            | Some summary -> reconcile_cost_summary calls summary
            | None -> Model.unknown_cost_summary
          in
          let cost = Model.add_cost_summary cost (Some entry_cost) in
          model_calls + calls, Model.add_usage usage token_usage, cost,
          usage_records + 1)
      (0, Model.empty_usage, Some Model.empty_cost_summary, 0) entries
  in
  let usage = { usage with Model.cost = cost } in
  { model_calls; usage; usage_records; total_tokens = derive_total_tokens usage }

let model_key = function
  | None -> "unknown"
  | Some metadata -> "model:" ^ metadata.Model_profile.provider ^ "/" ^ metadata.model_id

let add_model_total totals total =
  let rec update = function
    | [] -> [total]
    | current :: rest when current.key = total.key ->
      { current with metrics = add_metrics current.metrics total.metrics } :: rest
    | current :: rest -> current :: update rest
  in
  List.sort (fun left right -> String.compare left.key right.key) (update totals)

let add_model_totals left right =
  List.fold_left (fun totals total -> add_model_total totals total) left right

let model_totals_of_entries entries =
  let groups = Hashtbl.create 8 in
  List.iter
    (fun entry ->
      if entry.Session.kind = "usage" then (
        let metadata =
          match Util.field "model" (Session.json entry) with
          | Some json -> Model_profile.metadata_of_json json
          | None -> None
        in
        let key = model_key metadata in
        match Hashtbl.find_opt groups key with
        | Some (existing_metadata, grouped) ->
          Hashtbl.replace groups key (existing_metadata, entry :: grouped)
        | None -> Hashtbl.add groups key (metadata, [entry])))
    entries;
  Hashtbl.fold
    (fun key (metadata, grouped) totals ->
      let total =
        { key; metadata; metrics = metrics_of_entries (List.rev grouped) }
      in
      add_model_total totals total)
    groups []

let metrics_and_models_of_entries entries =
  metrics_of_entries entries, model_totals_of_entries entries

let cache_hit_rate metrics =
  match metrics.usage.Model.cached_prompt_tokens,
        metrics.usage.Model.prompt_tokens with
  | Some cached, Some prompt when prompt > 0 ->
    Some (float cached /. float prompt)
  | _ -> None

let cost_totals metrics = Model.cost_totals metrics.usage.Model.cost

let child_session_id json =
  match Util.string_field "sessionId" json with
  | Some id when id <> "" -> Some id
  | _ -> (
    match Util.string_field "id" json with
    | Some id when id <> "" -> Some id
    | _ -> None)

(* Agent_loop persists subagent details under message.details.children. Run
   records use child id; start/status handles also carry sessionId. *)
let subagent_child_ids entries =
  List.fold_left
    (fun ids entry ->
      match Util.field "message" (Session.json entry) with
      | Some (`Assoc message)
        when List.assoc_opt "role" message = Some (`String "toolResult")
             && List.assoc_opt "toolName" message = Some (`String "subagent") -> (
        match List.assoc_opt "details" message with
        | Some (`Assoc details) -> (
          match List.assoc_opt "children" details with
          | Some (`List children) ->
            List.fold_left
              (fun ids child ->
                match child_session_id child with
                | Some id -> id :: ids
                | None -> ids)
              ids children
          | _ -> ids)
        | _ -> ids)
      | _ -> ids)
    [] entries
  |> List.rev

type cached_session = {
  modified : float;
  size : int;
  metrics : metrics;
  models : model_total list;
  child_ids : string list;
}

let cache = Hashtbl.create 32
let cache_mutex = Mutex.create ()
(* technical-debt: reset-all at 64 entries; upgrade path: per-entry eviction if
   large session graphs make the reset visible. *)
let max_cached_sessions = 64

(* technical-debt: path/mtime/size assumes append-only settled children;
   upgrade path: include a content hash or ctime if rewrites must be supported. *)
let cache_lookup path modified size =
  Mutex.lock cache_mutex;
  Fun.protect
    ~finally:(fun () -> Mutex.unlock cache_mutex)
    (fun () ->
      match Hashtbl.find_opt cache path with
      | Some cached when cached.modified = modified && cached.size = size ->
        Some cached
      | _ -> None)

let cache_store path modified size metrics models child_ids =
  let cached = { modified; size; metrics; models; child_ids } in
  Mutex.lock cache_mutex;
  Fun.protect
    ~finally:(fun () -> Mutex.unlock cache_mutex)
    (fun () ->
      if not (Hashtbl.mem cache path)
         && Hashtbl.length cache >= max_cached_sessions
      then Hashtbl.reset cache;
      Hashtbl.replace cache path cached);
  cached

let stat path =
  try Ok (Unix.stat path)
  with
  | Unix.Unix_error (error, _, _) -> Error (Unix.error_message error)
  | Sys_error message -> Error message

let read_cached ~session_dir id =
  if not (Store.valid_id id) then Error "invalid subagent session id"
  else
    let path = Store.session_path session_dir id in
    match stat path with
    | Error _ -> Error "unreadable subagent session"
    | Ok details -> (
      match cache_lookup path details.Unix.st_mtime details.Unix.st_size with
      | Some cached -> Ok cached
      | None ->
        let* session = Store.read ~session_dir ~id in
        let metrics, models = metrics_and_models_of_entries session.Session.entries in
        let child_ids = subagent_child_ids session.Session.entries in
        Ok
          (cache_store path details.Unix.st_mtime details.Unix.st_size metrics models
             child_ids))

let unknown_metrics =
  { empty_metrics with
    usage =
      { Model.empty_usage with Model.cost = Some Model.unknown_cost_summary } }

type fragment = {
  metrics : metrics;
  models : model_total list;
  unknown : bool;
}

let empty_fragment = { metrics = empty_metrics; models = []; unknown = false }

let add_fragment a b =
  { metrics = add_metrics a.metrics b.metrics;
    models = add_model_totals a.models b.models;
    unknown = a.unknown || b.unknown }

let rec collect_descendant ~session_dir ~visited id =
  if Hashtbl.mem visited id then empty_fragment
  else (
    Hashtbl.add visited id ();
    match read_cached ~session_dir id with
    | Error _ -> { metrics = unknown_metrics; models = []; unknown = true }
    | Ok cached ->
      let descendants =
        collect_many ~session_dir ~visited empty_fragment cached.child_ids
      in
      { metrics = add_metrics cached.metrics descendants.metrics;
        models = add_model_totals cached.models descendants.models;
        unknown = descendants.unknown })

and collect_many ~session_dir ~visited acc = function
  | [] -> acc
  | id :: rest ->
    let next = collect_descendant ~session_dir ~visited id in
    collect_many ~session_dir ~visited (add_fragment acc next) rest

let aggregate_session ~session_dir ~id =
  let* session = Store.read ~session_dir ~id in
  let own, own_models = metrics_and_models_of_entries session.Session.entries in
  let visited = Hashtbl.create 16 in
  Hashtbl.add visited id ();
  let subagents =
    collect_many ~session_dir ~visited empty_fragment
      (subagent_child_ids session.Session.entries)
  in
  Ok
    { session;
      own;
      subagents = subagents.metrics;
      inclusive = add_metrics own subagents.metrics;
      subagent_usage_unknown = subagents.unknown;
      models = add_model_totals own_models subagents.models }

let session aggregate = aggregate.session
let own aggregate = aggregate.own
let subagents aggregate = aggregate.subagents
let inclusive aggregate = aggregate.inclusive
let subagent_usage_unknown aggregate = aggregate.subagent_usage_unknown
let model_breakdown (aggregate : aggregate) = aggregate.models
let model_metadata (total : model_total) = total.metadata
let model_metrics (total : model_total) = total.metrics

let model_calls metrics = metrics.model_calls
let prompt_tokens metrics = metrics.usage.Model.prompt_tokens
let completion_tokens metrics = metrics.usage.Model.completion_tokens
let cached_prompt_tokens metrics = metrics.usage.Model.cached_prompt_tokens
let cache_creation_tokens metrics = metrics.usage.Model.cache_creation_tokens
let usage_records metrics = metrics.usage_records
let total_tokens metrics = metrics.total_tokens
