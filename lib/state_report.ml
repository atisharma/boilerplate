let value_text = function
  | `String value -> value
  | `Bool value -> string_of_bool value
  | `Int value -> string_of_int value
  | `Float value -> string_of_float value
  | `Null -> "null"
  | json -> Yojson.Basic.to_string json

let cost_labels =
  ["cost", "cost (USD)"; "costSubtotal", "cost subtotal (USD)"]

let breakdown_labels =
  (["modelCalls", "model calls";
    "promptTokens", "prompt tokens";
    "completionTokens", "completion tokens";
    "totalTokens", "total tokens";
    "cachedPromptTokens", "cached prompt tokens";
    "cacheCreationTokens", "cache creation tokens"]
   @ cost_labels
   @ ["usageRecords", "usage records"])

let breakdown_label key =
  List.find_map
    (fun (prefix, label) ->
      if key = prefix ^ "Own" then Some ("own " ^ label)
      else if key = prefix ^ "Subagents" then Some ("subagent " ^ label)
      else None)
    breakdown_labels

let label key =
  match key with
  | "sessionId" -> "session"
  | "sessionName" -> "session name"
  | "projectDir" -> "project"
  | "sessionFile" -> "file"
  | "systemPromptSource" -> "system prompt source"
  | "systemPromptDetails" -> "system prompt details"
  | "network" -> "sandbox network"
  | "sessionNetwork" -> "session network"
  | "mounts" -> "sandbox mounts"
  | "rerank" -> "reranker"
  | "valid" -> "runtime valid"
  | "error" -> "runtime error"
  | "credentialsGranted" -> "credentials granted"
  | "isStreaming" -> "prompt active"
  | "tokenStreaming" -> "token streaming"
  | "promptTokens" -> "prompt tokens"
  | "completionTokens" -> "completion tokens"
  | "totalTokens" -> "total tokens"
  | "cachedPromptTokens" -> "cached prompt tokens"
  | "cacheCreationTokens" -> "cache creation tokens"
  | "cacheHitRate" -> "cache hit rate"
  | "cost" -> "cost (USD)"
  | "costSubtotal" -> "cost subtotal (USD)"
  | "modelCalls" -> "model calls"
  | "contextMessages" -> "context messages"
  | "contextTokens" -> "context tokens"
  | "contextWindow" -> "context window"
  | "sessionEntries" -> "session entries"
  | "usageRecords" -> "usage records"
  | "lastModel" -> "last model"
  | "profile" -> "profile"
  | "thinking" -> "thinking"
  | "subagentUsageUnknown" -> "subagent usage unknown"
  | "todoCount" -> "open todo items"
  | "todoItems" -> "todo items"
  | _ -> (
    match breakdown_label key with
    | Some label -> label
    | None -> key)

let model_text json =
  match json with
  | `Assoc fields -> (
    match List.assoc_opt "provider" fields, List.assoc_opt "modelId" fields with
    | Some (`String provider), Some (`String model_id) ->
      let profile =
        match List.assoc_opt "profile" fields with
        | Some (`String profile) -> " profile=" ^ profile
        | _ -> ""
      in
      let thinking =
        match List.assoc_opt "thinking" fields with
        | Some (`String thinking) -> " thinking=" ^ thinking
        | _ -> ""
      in
      provider ^ "/" ^ model_id ^ profile ^ thinking
    | _ -> Yojson.Basic.to_string json)
  | _ -> value_text json

let usd_number = function
  | `Float value when value >= 0. && value <= max_float -> Some value
  | `Int value when value >= 0 -> Some (float_of_int value)
  | _ -> None

let is_cost_field key =
  List.exists
    (fun (prefix, _) ->
      key = prefix || key = prefix ^ "Own" || key = prefix ^ "Subagents")
    cost_labels

let value key json =
  match key, json with
  | ("model" | "lastModel"), _ -> model_text json
  | "network", `Assoc fields -> (
    match List.assoc_opt "mode" fields, List.assoc_opt "description" fields with
    | Some (`String mode), Some (`String description) -> mode ^ ": " ^ description
    | _ -> value_text json)
  | "rerank", `Assoc fields -> (
    match List.assoc_opt "validity" fields with
    | Some (`String validity) -> validity
    | _ -> value_text json)
  | "mounts", `List mounts -> string_of_int (List.length mounts) ^ " mount(s)"
  | "error", `Null -> "none"
  | "tokenStreaming", `Bool enabled -> if enabled then "enabled" else "disabled"
  | "cacheHitRate", `Float rate -> Printf.sprintf "%.1f%%" (rate *. 100.0)
  | "cacheHitRate", `Null -> "n/a"
  | "todoItems", `List items ->
    string_of_int (List.length items) ^ " item(s)"
  | key, json when is_cost_field key -> (
    match usd_number json with
    | Some amount -> Printf.sprintf "$%.6f" amount
    | None -> "unknown")
  | _ -> value_text json

let entries data =
  match data with
  | `Assoc fields when fields <> [] ->
    Some (List.map (fun (key, json) -> label key, value key json) fields)
  | _ -> None

let text data =
  match entries data with
  | Some entries ->
    String.concat "\n"
      (List.map (fun (label, value) -> label ^ ": " ^ value) entries)
  | None -> Yojson.Basic.pretty_to_string data

let indented_entries ?(indent = "  ") data =
  match data with
  | `Assoc fields ->
    List.map
      (fun (key, json) -> indent ^ label key ^ ": " ^ value key json)
      fields
  | _ -> [indent ^ value_text data]

let cost_section title data =
  title ^ ":\n" ^ String.concat "\n" (indented_entries data)

let cost_model_text total =
  match total with
  | `Assoc fields ->
    let model =
      match List.assoc_opt "model" fields with
      | Some (`Assoc _ as metadata) -> model_text metadata
      | Some `Null | None -> "unknown"
      | Some json -> value_text json
    in
    let metrics = `Assoc (List.remove_assoc "model" fields) in
    "  " ^ model ^ ":\n"
    ^ String.concat "\n" (indented_entries ~indent:"    " metrics)
  | _ -> "  " ^ value_text total

let cost_text data =
  match data with
  | `Assoc fields ->
    let sections =
      List.filter_map
        (fun (title, key) ->
          match List.assoc_opt key fields with
          | Some value -> Some (cost_section title value)
          | None -> None)
        ["own", "own"; "inclusive", "inclusive"]
    in
    let models =
      match List.assoc_opt "models" fields with
      | Some (`List []) -> "models: none"
      | Some (`List totals) ->
        "models:\n" ^ String.concat "\n" (List.map cost_model_text totals)
      | _ -> ""
    in
    let other =
      fields
      |> List.filter (fun (key, _) ->
             not (List.mem key ["own"; "inclusive"; "models"]))
      |> List.map (fun (key, json) -> label key ^ ": " ^ value key json)
    in
    String.concat "\n"
      (List.filter (fun section -> section <> "") (sections @ [models] @ other))
  | _ -> text data

let one_line text =
  String.map
    (fun character ->
      if character = '\n' || character = '\r' || character = '\t' then ' '
      else character)
    text

let subagent_line child =
  let id =
    Option.value (Util.string_field "id" child) ~default:"unknown"
  in
  let phase =
    Option.value (Util.string_field "phase" child) ~default:"running"
  in
  let action =
    match Util.string_field "lastTool" child with
    | Some tool when tool <> "" -> "tool " ^ tool
    | _ -> (
      match Util.string_field "lastText" child with
      | Some text when text <> "" -> text
      | _ -> phase)
  in
  one_line id ^ ": " ^ one_line phase ^ " (" ^ one_line action ^ ")"

let subagents_text data =
  match Util.field "children" data with
  | Some (`List []) -> "No running subagents."
  | Some (`List children) ->
    String.concat "\n" (List.map subagent_line children)
  | _ -> Yojson.Basic.pretty_to_string data

let rec todo_lines acc = function
  | [] -> Some (List.rev acc)
  | item :: rest -> (
    match
      Util.string_field "todoId" item,
      Util.string_field "status" item,
      Util.string_field "text" item
    with
    | Some _, Some "cancelled", Some _ -> todo_lines acc rest
    | Some id, Some status, Some text ->
      let line = Printf.sprintf "- [%s] %s: %s" status id text in
      todo_lines (line :: acc) rest
    | _ -> None)

let todo_text data =
  match Util.field "todoItems" data with
  | Some (`List items) -> (
    match todo_lines [] items with
    | Some [] -> "Todo list is empty."
    | Some lines -> String.concat "\n" lines
    | None -> Yojson.Basic.pretty_to_string data)
  | _ -> Yojson.Basic.pretty_to_string data
