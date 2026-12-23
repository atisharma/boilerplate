let value_text = function
  | `String value -> value
  | `Bool value -> string_of_bool value
  | `Int value -> string_of_int value
  | `Float value -> string_of_float value
  | `Null -> "null"
  | json -> Yojson.Basic.to_string json

let label key =
  match key with
  | "sessionId" -> "session"
  | "sessionFile" -> "file"
  | "systemPromptSource" -> "system prompt source"
  | "systemPromptDetails" -> "system prompt details"
  | "isStreaming" -> "prompt active"
  | "tokenStreaming" -> "token streaming"
  | "promptTokens" -> "prompt tokens"
  | "completionTokens" -> "completion tokens"
  | "totalTokens" -> "total tokens"
  | "cachedPromptTokens" -> "cached prompt tokens"
  | "cacheCreationTokens" -> "cache creation tokens"
  | "cacheHitRate" -> "cache hit rate"
  | "modelCalls" -> "model calls"
  | "contextMessages" -> "context messages"
  | "sessionEntries" -> "session entries"
  | "usageRecords" -> "usage records"
  | "lastModel" -> "last model"
  | "profile" -> "profile"
  | "thinking" -> "thinking"
  | _ -> key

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

let value key json =
  match key, json with
  | ("model" | "lastModel"), _ -> model_text json
  | "tokenStreaming", `Bool enabled -> if enabled then "enabled" else "disabled"
  | "cacheHitRate", `Float rate -> Printf.sprintf "%.1f%%" (rate *. 100.0)
  | "cacheHitRate", `Null -> "n/a"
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
