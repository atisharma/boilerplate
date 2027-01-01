type cost_rates = {
  input : float;
  output : float;
  cache_read : float;
  cache_write : float;
}

type cost = {
  input : float;
  output : float;
  cache_read : float;
  cache_write : float;
  total : float;
}

type cost_summary = { calls : cost option list }

let ( let* ) = Result.bind

type config = {
  provider : string;
  model_id : string;
  base_url : string;
  host : string;
  port : int;
  addresses : string list;
  api_key : string option;
  context_window : int option;
  supports_images : bool;
  cost : cost_rates option;
}

type effective = {
  metadata : Model_profile.metadata;
  request_fields : (string * Yojson.Basic.t) list;
  replay_thinking : bool;
  empty_reasoning_content : bool;
  developer_role : bool;
  stream_usage : bool;
}

type tool_call = {
  id : string;
  name : string;
  arguments : Yojson.Basic.t;
  argument_error : string option;
}

type usage = {
  prompt_tokens : int option;
  completion_tokens : int option;
  total_tokens : int option;
  cached_prompt_tokens : int option;
  cache_creation_tokens : int option;
  cost : cost_summary option;
}

let empty_cost_summary = { calls = [] }

let empty_usage =
  { prompt_tokens = None; completion_tokens = None; total_tokens = None;
    cached_prompt_tokens = None; cache_creation_tokens = None;
    cost = Some empty_cost_summary }

let unknown_cost_summary = { calls = [None] }

let add_cost_summary a b =
  let calls = function Some summary -> summary.calls | None -> [None] in
  Some { calls = calls a @ calls b }

let add_optional_int a b =
  match a, b with
  | Some a, Some b -> Some (a + b)
  | Some _, None -> a
  | None, Some _ -> b
  | None, None -> None

let add_usage a b =
  { prompt_tokens = add_optional_int a.prompt_tokens b.prompt_tokens;
    completion_tokens = add_optional_int a.completion_tokens b.completion_tokens;
    total_tokens = add_optional_int a.total_tokens b.total_tokens;
    cached_prompt_tokens =
      add_optional_int a.cached_prompt_tokens b.cached_prompt_tokens;
    cache_creation_tokens =
      add_optional_int a.cache_creation_tokens b.cache_creation_tokens;
    cost = add_cost_summary a.cost b.cost }

(* Stream usage is cumulative: the newest present field replaces the old
   value, while an absent field retains the previous value. *)
let merge_usage current next =
  let choose current next =
    match next with Some _ -> next | None -> current
  in
  { prompt_tokens = choose current.prompt_tokens next.prompt_tokens;
    completion_tokens = choose current.completion_tokens next.completion_tokens;
    total_tokens = choose current.total_tokens next.total_tokens;
    cached_prompt_tokens =
      choose current.cached_prompt_tokens next.cached_prompt_tokens;
    cache_creation_tokens =
      choose current.cache_creation_tokens next.cache_creation_tokens;
    cost = None }

let has_usage usage =
  List.exists (fun value -> value <> None)
    [usage.prompt_tokens; usage.completion_tokens; usage.total_tokens;
     usage.cached_prompt_tokens; usage.cache_creation_tokens]

let zero_cost =
  { input = 0.; output = 0.; cache_read = 0.; cache_write = 0.; total = 0. }

let add_cost a b =
  { input = a.input +. b.input;
    output = a.output +. b.output;
    cache_read = a.cache_read +. b.cache_read;
    cache_write = a.cache_write +. b.cache_write;
    total = a.total +. b.total }

let finite_cost cost =
  List.for_all
    (fun value -> value >= 0. && value <= max_float)
    [cost.input; cost.output; cost.cache_read; cost.cache_write; cost.total]

let valid_cost cost =
  if not (finite_cost cost) then false
  else
    let calculated = cost.input +. cost.output +. cost.cache_read +. cost.cache_write in
    let tolerance = 0.000001 *. abs_float cost.total in
    abs_float (calculated -. cost.total) <= tolerance

let cost_summary_parts summary =
  let known =
    List.filter_map
      (function Some cost when valid_cost cost -> Some cost | _ -> None)
      summary.calls
  in
  let subtotal =
    match known with
    | [] -> None
    | _ :: _ -> (
      let subtotal = List.fold_left add_cost zero_cost known in
      if valid_cost subtotal then Some subtotal else None)
  in
  let complete =
    summary.calls <> [] && subtotal <> None
    && List.for_all
         (function Some cost -> valid_cost cost | None -> false)
         summary.calls
  in
  subtotal, complete

let cost_totals summary =
  match summary with
  | None -> None, None
  | Some summary ->
    let subtotal, complete = cost_summary_parts summary in
    let total =
      if complete then Option.map (fun cost -> cost.total) subtotal else None
    in
    total, Option.map (fun cost -> cost.total) subtotal

let nullable_float_json = function
  | Some value when value >= 0. && value <= max_float -> `Float value
  | _ -> `Null

let cost_to_json cost =
  if not (valid_cost cost) then `Null
  else
    `Assoc
      ["input", nullable_float_json (Some cost.input);
       "output", nullable_float_json (Some cost.output);
       "cacheRead", nullable_float_json (Some cost.cache_read);
       "cacheWrite", nullable_float_json (Some cost.cache_write);
       "total", nullable_float_json (Some cost.total)]

let cost_summary_to_json summary =
  let subtotal, complete = cost_summary_parts summary in
  let category select = nullable_float_json (Option.map select subtotal) in
  let total =
    if complete then Option.map (fun cost -> cost.total) subtotal else None
  in
  `Assoc
    ["input", category (fun cost -> cost.input);
     "output", category (fun cost -> cost.output);
     "cacheRead", category (fun cost -> cost.cache_read);
     "cacheWrite", category (fun cost -> cost.cache_write);
     "total", nullable_float_json total;
     "subtotal", nullable_float_json (Option.map (fun cost -> cost.total) subtotal);
     "complete", `Bool complete;
     "calls",
     `List
       (List.map
          (function Some cost -> cost_to_json cost | None -> `Null)
          summary.calls)]

let finite_nonnegative_json = function
  | `Int value when value >= 0 -> Some (float_of_int value)
  | `Float value when value >= 0. && value <= max_float -> Some value
  | _ -> None

let cost_of_json json =
  match json with
  | `Assoc fields ->
    let number name =
      match List.assoc_opt name fields with
      | Some value -> finite_nonnegative_json value
      | None -> None
    in
    (match
       number "input", number "output", number "cacheRead",
       number "cacheWrite", number "total"
     with
     | Some input, Some output, Some cache_read, Some cache_write, Some total ->
       let cost = { input; output; cache_read; cache_write; total } in
       if valid_cost cost then Some cost else None
     | _ -> None)
  | _ -> None

let cost_summary_of_json json =
  match json with
  | `Assoc fields when List.mem_assoc "calls" fields -> (
    match List.assoc_opt "calls" fields with
    | Some (`List calls) ->
      Some
        { calls =
            List.map
              (function `Null -> None | value -> cost_of_json value)
              calls }
    | _ -> Some unknown_cost_summary)
  | `Assoc _ -> (
    match cost_of_json json with
    | Some cost -> Some { calls = [Some cost] }
    | None -> Some unknown_cost_summary)
  | `Null -> Some unknown_cost_summary
  | _ -> Some unknown_cost_summary

let validate_usage_counts (usage : usage) =
  let validate name = function
    | Some value when value < 0 -> Error (name ^ " must be non-negative")
    | _ -> Ok ()
  in
  let* () = validate "prompt_tokens" usage.prompt_tokens in
  let* () = validate "completion_tokens" usage.completion_tokens in
  let* () = validate "total_tokens" usage.total_tokens in
  let* () = validate "cached_prompt_tokens" usage.cached_prompt_tokens in
  validate "cache_creation_tokens" usage.cache_creation_tokens

let calculate_cost ?(missing_cache_is_zero = false) ~(rates : cost_rates)
    (usage : usage) =
  let validate_rate name value =
    if value >= 0. && value <= max_float then Ok ()
    else Error ("cost rate " ^ name ^ " must be finite and non-negative")
  in
  let* () = validate_rate "input" rates.input in
  let* () = validate_rate "output" rates.output in
  let* () = validate_rate "cacheRead" rates.cache_read in
  let* () = validate_rate "cacheWrite" rates.cache_write in
  let* () = validate_usage_counts usage in
  let* () =
    match usage.total_tokens, usage.prompt_tokens, usage.completion_tokens with
    | Some total, Some prompt, _ when total < prompt ->
      Error "total_tokens is inconsistent with prompt and completion tokens"
    | Some total, _, Some completion when total < completion ->
      Error "total_tokens is inconsistent with prompt and completion tokens"
    | _ -> Ok ()
  in
  match usage.prompt_tokens, usage.completion_tokens with
  | Some prompt, Some output ->
    let check_total () =
      match usage.total_tokens with
      | None -> Ok ()
      | Some total ->
        let expected = Int64.add (Int64.of_int prompt) (Int64.of_int output) in
        if Int64.of_int total <> expected then
          Error "total_tokens is inconsistent with prompt and completion tokens"
        else Ok ()
    in
    let* () = check_total () in
    let check_cache_bound value =
      match value with
      | Some value when value > prompt ->
        Error "cached token counts exceed prompt_tokens"
      | _ -> Ok ()
    in
    let* () = check_cache_bound usage.cached_prompt_tokens in
    let* () = check_cache_bound usage.cache_creation_tokens in
    let cache_count = function
      | Some value -> Ok (Some value)
      | None when missing_cache_is_zero -> Ok (Some 0)
      | None -> Ok None
    in
    let* cached_read = cache_count usage.cached_prompt_tokens in
    let* cache_write = cache_count usage.cache_creation_tokens in
    (match cached_read, cache_write with
     | Some cached_read, Some cache_write ->
       let cache_total =
         Int64.add (Int64.of_int cached_read) (Int64.of_int cache_write)
       in
       let uncached =
         Int64.sub (Int64.of_int prompt) cache_total
       in
       if Int64.compare uncached Int64.zero < 0 then
         Error "cached token counts exceed prompt_tokens"
       else if Int64.compare uncached (Int64.of_int max_int) > 0 then
         Error "uncached input token count is too large"
       else
         let uncached = Int64.to_int uncached in
         let amount tokens rate =
           (float_of_int tokens /. 1_000_000.) *. rate
         in
         let input_cost = amount uncached rates.input in
         let output_cost = amount output rates.output in
         let cache_read_cost = amount cached_read rates.cache_read in
         let cache_write_cost = amount cache_write rates.cache_write in
         let total =
           input_cost +. output_cost +. cache_read_cost +. cache_write_cost
         in
         let cost =
           { input = input_cost; output = output_cost;
             cache_read = cache_read_cost; cache_write = cache_write_cost;
             total }
         in
         (if valid_cost cost then Ok (Some cost)
          else Error "calculated cost is not finite")
     | _ -> Ok None)
  | _ -> Ok None

let validate_nonnegative_field name json =
  match Util.field name json with
  | None | Some `Null -> Ok ()
  | Some (`Int value) when value >= 0 -> Ok ()
  | Some _ -> Error (name ^ " must be a non-negative integer")

let validate_details_field name json =
  match Util.field name json with
  | None | Some `Null -> Ok ()
  | Some (`Assoc _ as details) ->
    let* () = validate_nonnegative_field "cached_tokens" details in
    validate_nonnegative_field "cache_write_tokens" details
  | Some _ -> Error (name ^ " must be an object")

let alias_value name json =
  match Util.field name json with
  | Some (`Int value) when value >= 0 -> Some value
  | _ -> None

let nested_alias_value container name json =
  match Util.field container json with
  | Some (`Assoc _ as details) -> alias_value name details
  | _ -> None

let validate_values_agree label values =
  match values with
  | [] | [_] -> Ok ()
  | first :: rest ->
    if List.exists (fun value -> value <> first) rest then
      Error (label ^ " contain conflicting token counts")
    else Ok ()

let validate_alias_group names json =
  let values =
    List.filter_map
      (fun name ->
        match alias_value name json with
        | Some value -> Some (name, value)
        | None -> None)
      names
  in
  match values with
  | [] | [_] -> Ok ()
  | (_, first) :: rest ->
    if List.exists (fun (_, value) -> value <> first) rest then
      Error (String.concat ", " names ^ " contain conflicting token counts")
    else Ok ()

let cache_read_values json =
  [alias_value "prompt_cache_hit_tokens" json;
   alias_value "cache_read_input_tokens" json;
   alias_value "cached_tokens" json;
   nested_alias_value "prompt_tokens_details" "cached_tokens" json;
   nested_alias_value "input_tokens_details" "cached_tokens" json]
  |> List.filter_map (fun value -> value)

let cache_write_values json =
  [alias_value "cache_creation_input_tokens" json;
   alias_value "cache_write_input_tokens" json;
   nested_alias_value "prompt_tokens_details" "cache_write_tokens" json;
   nested_alias_value "input_tokens_details" "cache_write_tokens" json]
  |> List.filter_map (fun value -> value)

let first_value values =
  match values with [] -> None | value :: _ -> Some value

let has_anthropic_cache json =
  List.exists
    (fun name ->
      match Util.field name json with
      | Some (`Int _) -> true
      | _ -> false)
    ["cache_read_input_tokens"; "cache_creation_input_tokens"]

let validate_cache_aliases json =
  let* () =
    validate_values_agree "cache-read fields" (cache_read_values json)
  in
  validate_values_agree "cache-write fields" (cache_write_values json)

let validate_cache_miss json =
  let direct_prompt =
    match alias_value "prompt_tokens" json with
    | Some value -> Some value
    | None when not (has_anthropic_cache json) -> alias_value "input_tokens" json
    | None -> None
  in
  let miss = alias_value "prompt_cache_miss_tokens" json in
  let cached = first_value (cache_read_values json) in
  let write = first_value (cache_write_values json) in
  match direct_prompt, miss with
  | Some prompt, Some miss ->
    let write = Option.value write ~default:0 in
    let expected_cached =
      Int64.sub
        (Int64.sub (Int64.of_int prompt) (Int64.of_int miss))
        (Int64.of_int write)
    in
    if Int64.compare expected_cached Int64.zero < 0 then
      Error "cache miss exceeds prompt_tokens"
    else (
      match cached with
      | Some cached when Int64.of_int cached <> expected_cached ->
        Error "cache miss is inconsistent with prompt and cache counts"
      | _ -> Ok ())
  | _ -> Ok ()

let validate_anthropic_prompt json =
  if not (has_anthropic_cache json) then Ok ()
  else
    match alias_value "prompt_tokens" json, alias_value "input_tokens" json with
    | Some prompt, Some input ->
      let cached = Option.value (first_value (cache_read_values json)) ~default:0 in
      let write = Option.value (first_value (cache_write_values json)) ~default:0 in
      let expected =
        Int64.add (Int64.of_int input)
          (Int64.add (Int64.of_int cached) (Int64.of_int write))
      in
      if Int64.of_int prompt <> expected then
        Error "prompt_tokens is inconsistent with input_tokens and cache counts"
      else Ok ()
    | _ -> Ok ()

let validate_usage_json json =
  match json with
  | `Null -> Ok ()
  | `Assoc _ ->
    let fields =
      ["prompt_tokens"; "input_tokens"; "completion_tokens"; "output_tokens";
       "total_tokens"; "prompt_cache_hit_tokens"; "prompt_cache_miss_tokens";
       "cache_read_input_tokens"; "cache_creation_input_tokens";
       "cache_write_input_tokens"; "cached_tokens"]
    in
    let rec validate_fields = function
      | [] -> Ok ()
      | name :: rest ->
        let* () = validate_nonnegative_field name json in
        validate_fields rest
    in
    let* () = validate_fields fields in
    let* () = validate_details_field "prompt_tokens_details" json in
    let* () = validate_details_field "input_tokens_details" json in
    let* () =
      if has_anthropic_cache json then validate_anthropic_prompt json
      else validate_alias_group ["prompt_tokens"; "input_tokens"] json
    in
    let* () = validate_alias_group ["completion_tokens"; "output_tokens"] json in
    let* () = validate_cache_aliases json in
    validate_cache_miss json
  | _ -> Error "usage must be an object"

let non_negative_int_field name json =
  match Util.field name json with
  | Some (`Int value) when value >= 0 -> Some value
  | _ -> None

let rec first_valid_int names json =
  match names with
  | [] -> None
  | name :: rest -> (
    match non_negative_int_field name json with
    | Some _ as value -> value
    | None -> first_valid_int rest json)

let rec first_some = function
  | [] -> None
  | Some value :: _ -> Some value
  | None :: rest -> first_some rest

let cached_tokens_field container json =
  match Util.field container json with
  | Some details -> non_negative_int_field "cached_tokens" details
  | None -> None

let cache_write_tokens_field container json =
  match Util.field container json with
  | Some details -> non_negative_int_field "cache_write_tokens" details
  | None -> None

let usage_of_json json =
  let prompt_cache_hit_tokens =
    non_negative_int_field "prompt_cache_hit_tokens" json
  in
  let prompt_cache_miss_tokens =
    non_negative_int_field "prompt_cache_miss_tokens" json
  in
  let cached_prompt_tokens =
    first_some
      [cached_tokens_field "prompt_tokens_details" json;
       cached_tokens_field "input_tokens_details" json;
       prompt_cache_hit_tokens;
       non_negative_int_field "cache_read_input_tokens" json;
       non_negative_int_field "cached_tokens" json]
  in
  let cache_creation_tokens =
    first_some
      [non_negative_int_field "cache_creation_input_tokens" json;
       cache_write_tokens_field "prompt_tokens_details" json;
       cache_write_tokens_field "input_tokens_details" json;
       non_negative_int_field "cache_write_input_tokens" json]
  in
  let direct_prompt_tokens =
    match non_negative_int_field "prompt_tokens" json with
    | Some _ as value -> value
    | None -> (
      match non_negative_int_field "input_tokens" json with
      | Some input when not (has_anthropic_cache json) -> Some input
      | Some input ->
        let cached = Option.value cached_prompt_tokens ~default:0 in
        let write = Option.value cache_creation_tokens ~default:0 in
        let total =
          Int64.add (Int64.of_int input)
            (Int64.add (Int64.of_int cached) (Int64.of_int write))
        in
        if Int64.compare total (Int64.of_int max_int) > 0 then None
        else Some (Int64.to_int total)
      | None -> None)
  in
  let derive_prompt miss =
    let write = Option.value cache_creation_tokens ~default:0 in
    match prompt_cache_hit_tokens with
    | Some hit -> Some (hit + miss + write)
    | None -> (
      match cached_prompt_tokens with
      | Some cached -> Some (cached + miss + write)
      | None -> None)
  in
  let prompt_tokens =
    match direct_prompt_tokens with
    | Some _ as value -> value
    | None -> (
      match prompt_cache_miss_tokens with
      | None -> None
      | Some miss -> derive_prompt miss)
  in
  let derive_cached prompt miss write =
    let remaining =
      Int64.sub
        (Int64.sub (Int64.of_int prompt) (Int64.of_int miss))
        (Int64.of_int write)
    in
    if Int64.compare remaining Int64.zero >= 0 then
      Some (Int64.to_int remaining)
    else None
  in
  let cached_prompt_tokens =
    match cached_prompt_tokens, direct_prompt_tokens, prompt_cache_miss_tokens,
          cache_creation_tokens with
    | None, Some prompt, Some miss, write ->
      let write = Option.value write ~default:0 in
      derive_cached prompt miss write
    | cached, _, _, _ -> cached
  in
  let cost =
    match Util.field "cost" json with
    | Some cost -> cost_summary_of_json cost
    | None -> None
  in
  { prompt_tokens;
    completion_tokens = first_valid_int ["completion_tokens"; "output_tokens"] json;
    total_tokens = non_negative_int_field "total_tokens" json;
    cached_prompt_tokens; cache_creation_tokens; cost }

let validate_usage_consistency (usage : usage) =
  let* () = validate_usage_counts usage in
  let check_cache () =
    match usage.prompt_tokens with
    | None -> Ok ()
    | Some prompt ->
      let check_bound = function
        | Some value when value > prompt ->
          Error "cached token counts exceed prompt_tokens"
        | _ -> Ok ()
      in
      let* () = check_bound usage.cached_prompt_tokens in
      let* () = check_bound usage.cache_creation_tokens in
      (match usage.cached_prompt_tokens, usage.cache_creation_tokens with
       | Some cached, Some write ->
         let cache_total =
           Int64.add (Int64.of_int cached) (Int64.of_int write)
         in
         if Int64.compare cache_total (Int64.of_int prompt) > 0 then
           Error "cached token counts exceed prompt_tokens"
         else Ok ()
       | _ -> Ok ())
  in
  match usage.total_tokens, usage.prompt_tokens, usage.completion_tokens with
  | Some total, Some prompt, _ when total < prompt ->
    Error "total_tokens is inconsistent with prompt and completion tokens"
  | Some total, _, Some completion when total < completion ->
    Error "total_tokens is inconsistent with prompt and completion tokens"
  | Some total, Some prompt, Some completion ->
    let* () = check_cache () in
    let expected = Int64.add (Int64.of_int prompt) (Int64.of_int completion) in
    if Int64.of_int total <> expected then
      Error "total_tokens is inconsistent with prompt and completion tokens"
    else Ok ()
  | _ -> check_cache ()

let usage_to_json usage =
  let fields =
    ["promptTokens", usage.prompt_tokens;
     "completionTokens", usage.completion_tokens;
     "totalTokens", usage.total_tokens;
     "cachedPromptTokens", usage.cached_prompt_tokens;
     "cacheCreationTokens", usage.cache_creation_tokens]
  in
  let rec encode = function
    | [] -> []
    | (_, None) :: rest -> encode rest
    | (name, Some value) :: rest -> (name, `Int value) :: encode rest
  in
  match `Assoc (encode fields), usage.cost with
  | `Assoc fields, Some summary when summary.calls <> [] ->
    `Assoc (fields @ ["cost", cost_summary_to_json summary])
  | json, _ -> json

type response = {
  text : string;
  thinking : string option;
  tool_calls : tool_call list;
  usage : usage;
  finish_reason : string option;
}

type capability = {
  config : config;
  complete : messages:Context.message list -> (string, string) result;
  complete_detailed :
    on_text_delta:(string -> unit) ->
    messages:Context.message list -> tools:Yojson.Basic.t list ->
    (response, string) result;
  complete_detailed_with_thinking :
    on_thinking_delta:(string -> unit) -> on_text_delta:(string -> unit) ->
    messages:Context.message list -> tools:Yojson.Basic.t list ->
    (response, string) result;
}

type loaded = {
  capability : capability;
  effective : effective;
}

type registry_info = {
  reasoning : bool;
  thinking_level_map : Yojson.Basic.t option;
  compat : Yojson.Basic.t option;
  sampling_params : (string * Yojson.Basic.t) list;
  sampling_params_by_thinking_level : (string * (string * Yojson.Basic.t) list) list;
  max_tokens : int option;
}

let parse_document text =
  try Ok (Yojson.Basic.from_string text)
  with Yojson.Json_error message -> Error message

let split_provider_model value =
  match String.index_opt value '/' with
  | Some index when index > 0 && index < String.length value - 1 ->
    Ok
      ( String.sub value 0 index,
        String.sub value (index + 1) (String.length value - index - 1) )
  | _ -> Error "model must be written as provider/model"

let find_model_config models model_id =
  match models with
  | `List entries ->
    List.find_opt (fun entry -> Util.string_field "id" entry = Some model_id) entries
  | _ -> None

let contains_substring needle value =
  let length = String.length needle in
  let rec loop index =
    index + length <= String.length value
    && (String.sub value index length = needle || loop (index + 1))
  in
  length = 0 || loop 0

(* Resolve every address before returning; request-time curl --resolve uses
   this pinned set rather than performing a second host lookup. *)
(* models.json is trusted operator configuration, so entries in it may target
   public HTTPS endpoints; HTTP remains restricted to loopback/private hosts. *)
let resolve_base_url url =
  match Url.parse_http_url url with
  | None -> Error "model baseUrl must use http or https"
  | Some parts ->
    let* authority =
      Url.parse_authority ~empty_host_first:false ~uri:parts.Url.uri
        parts.Url.authority
      |> Result.map_error (Url.authority_error_message ~label:"model baseUrl")
    in
    let host = String.lowercase_ascii authority.Url.host in
    let port =
      match authority.Url.port with
      | Some port -> port
      | None -> if parts.Url.scheme = "http" then 80 else 443
    in
    let* addresses = Net.resolve_addresses ~kind:"model" host in
    let private_ok = List.for_all Net.is_loopback_or_private addresses in
    let public_ok =
      parts.Url.scheme = "https" && List.for_all Net.is_public_ipv4 addresses
    in
    if private_ok || public_ok then Ok (host, port, addresses)
    else
      Error
        "model baseUrl must resolve only to loopback or private-network addresses, or public IPv4 over HTTPS"
let validate_base_url url =
  let* _ = resolve_base_url url in
  Ok ()

let required_string name json =
  match Util.string_field name json with
  | Some value -> Ok value
  | None -> Error (Printf.sprintf "missing string field %s" name)

let parse_supports_images model =
  match Util.field "input" model with
  | None -> Ok false
  | Some (`List entries) ->
    let rec loop supports = function
      | [] -> Ok supports
      | `String "image" :: rest -> loop true rest
      | `String "text" :: rest -> loop supports rest
      | `String value :: _ ->
        Error (Printf.sprintf "model input has unknown capability %s" value)
      | _ :: _ -> Error "model input must be an array of strings"
    in
    loop false entries
  | Some _ -> Error "model input must be an array of strings"

let parse_cost_rates model =
  match Util.field "cost" model with
  | None | Some `Null -> Ok None
  | Some (`Assoc fields) ->
    let allowed = ["input"; "output"; "cacheRead"; "cacheWrite"] in
    let rec check_keys seen = function
      | [] -> Ok ()
      | (name, _) :: rest ->
        if List.mem name seen then
          Error ("model cost has duplicate field " ^ name)
        else if not (List.mem name allowed) then
          Error ("model cost has unsupported field " ^ name)
        else check_keys (name :: seen) rest
    in
    let* () = check_keys [] fields in
    let rate name =
      match List.assoc_opt name fields with
      | None -> Error ("model cost is missing field " ^ name)
      | Some value -> (
        match finite_nonnegative_json value with
        | Some value -> Ok value
        | None ->
          Error ("model cost." ^ name ^ " must be a finite non-negative number"))
    in
    let* input = rate "input" in
    let* output = rate "output" in
    let* cache_read = rate "cacheRead" in
    let* cache_write = rate "cacheWrite" in
    Ok (Some { input; output; cache_read; cache_write })
  | Some _ -> Error "model cost must be an object"

let merge_compat provider_compat model_compat =
  let rec merge base override =
    match base, override with
    | `Assoc base_fields, `Assoc override_fields ->
      let fields =
        List.fold_left
          (fun fields (name, value) ->
            let previous = List.assoc_opt name base_fields in
            let value =
              match previous, value with
              | Some base, (`Assoc _ as override) when
                  List.mem name ["chatTemplateKwargs"] ->
                merge base override
              | _ -> value
            in
            (name, value) :: List.remove_assoc name fields)
          base_fields override_fields
      in
      `Assoc fields
    | _, override -> override
  in
  let present = function Some `Null -> None | value -> value in
  match present provider_compat, present model_compat with
  | Some base, Some override -> Some (merge base override)
  | Some base, None -> Some base
  | None, Some override -> Some override
  | None, None -> None

let load_registry_parts ~path ~provider_model =
  let* provider, model_id = split_provider_model provider_model in
  let* text = Util.read_text path in
  let* document = parse_document text in
  let* providers =
      match Util.field "providers" document with
      | Some (`Assoc providers) -> Ok providers
      | _ -> Error "models.json has no providers object"
  in
  let* provider_config =
      match List.assoc_opt provider providers with
      | Some config -> Ok config
      | None -> Error "model provider is not present in models.json"
  in
  let* model =
      match Util.field "models" provider_config with
      | Some models -> (
        match find_model_config models model_id with
        | Some model -> Ok model
        | None -> Error "model is not present in the provider configuration")
      | _ -> Error "model provider has no models array"
  in
  Ok (provider, model_id, provider_config, model)

let parse_api label json =
  match Util.field "api" json with
  | None | Some `Null -> Ok None
  | Some (`String value) -> Ok (Some value)
  | Some _ -> Error (label ^ " api must be a string")

let validate_effective_api ~provider_config ~model =
  let* provider_api = parse_api "provider" provider_config in
  let* model_api = parse_api "model" model in
  let api =
    match model_api with
    | Some value -> value
    | None -> Option.value provider_api ~default:"openai-completions"
  in
  if api = "openai-completions" then Ok ()
  else
    Error
      ("model api " ^ api
     ^ " is unsupported; only openai-completions is supported")

let parse_object_field name model =
  match Util.field name model with
  | None | Some `Null -> Ok []
  | Some (`Assoc fields) -> Ok fields
  | Some _ -> Error ("model " ^ name ^ " must be an object")

let parse_sampling_params_by_level model =
  match Util.field "samplingParamsByThinkingLevel" model with
  | None | Some `Null -> Ok []
  | Some (`Assoc entries) ->
    let rec loop acc = function
      | [] -> Ok (List.rev acc)
      | (level, value) :: rest ->
        if not (Model_profile.valid_thinking level) then
          Error (Printf.sprintf "model samplingParamsByThinkingLevel has unknown level %s" level)
        else (
          match value with
          | `Null -> loop ((level, []) :: acc) rest
          | `Assoc fields -> loop ((level, fields) :: acc) rest
          | _ ->
            Error
              (Printf.sprintf "model samplingParamsByThinkingLevel.%s must be an object" level))
    in
    loop [] entries
  | Some _ -> Error "model samplingParamsByThinkingLevel must be an object"

let load_registry ~path ~provider_model =
  let* provider, model_id, provider_config, model =
    load_registry_parts ~path ~provider_model
  in
  let* () = validate_effective_api ~provider_config ~model in
  let* base_url =
      match Util.string_field "baseUrl" model with
      | Some url -> Ok url
      | None -> required_string "baseUrl" provider_config
  in
  let* host, port, addresses = resolve_base_url base_url in
  let api_key = Util.string_field "apiKey" provider_config in
  let* reasoning =
    match Util.field "reasoning" model with
    | None | Some `Null -> Ok false
    | Some (`Bool reasoning) -> Ok reasoning
    | Some _ -> Error "model reasoning must be a boolean"
  in
  let* supports_images = parse_supports_images model in
  let* cost = parse_cost_rates model in
  let* context_window =
    match Util.field "contextWindow" model with
    | None | Some `Null -> Ok None
    | Some (`Int value) when value > 0 -> Ok (Some value)
    | Some _ -> Error "model contextWindow must be a positive integer"
  in
  let* max_tokens =
    match Util.field "maxTokens" model with
    | None | Some `Null -> Ok None
    | Some (`Int value) when value > 0 -> Ok (Some value)
    | Some _ -> Error "model maxTokens must be a positive integer"
  in
  let* sampling_params = parse_object_field "samplingParams" model in
  let* sampling_params_by_thinking_level = parse_sampling_params_by_level model in
  let* () =
    let valid_compat = function
      | None | Some `Null | Some (`Assoc _) -> Ok ()
      | Some _ -> Error "model compat must be an object"
    in
    let* () = valid_compat (Util.field "compat" provider_config) in
    valid_compat (Util.field "compat" model)
  in
  let compat = merge_compat (Util.field "compat" provider_config) (Util.field "compat" model) in
  let info =
    { reasoning; thinking_level_map = Util.field "thinkingLevelMap" model; compat;
      sampling_params; sampling_params_by_thinking_level; max_tokens }
  in
  Ok
    ( { provider; model_id; base_url; host; port; addresses; api_key;
        context_window; supports_images; cost },
      info )

let load ~path ~provider_model =
  let* config, _info = load_registry ~path ~provider_model in
  Ok config

let registry_context_window ~path ~provider_model =
  let* _provider, _model_id, _provider_config, model =
    load_registry_parts ~path ~provider_model
  in
  match Util.field "contextWindow" model with
  | None | Some `Null -> Ok None
  | Some (`Int value) when value > 0 -> Ok (Some value)
  | Some _ -> Error "model contextWindow must be a positive integer"

let parse_thinking_map info =
  match info.thinking_level_map with
  | None | Some `Null -> Ok None
  | Some (`Assoc entries) ->
    let rec loop acc = function
      | [] -> Ok (Some (List.rev acc))
      | (level, value) :: rest ->
        if not (Model_profile.valid_thinking level) then
          Error (Printf.sprintf "model thinkingLevelMap has unknown level %s" level)
        else
          match value with
          | `String mapped -> loop ((level, Some mapped) :: acc) rest
          | `Null -> loop ((level, None) :: acc) rest
          | _ -> Error (Printf.sprintf "model thinkingLevelMap.%s must be a string or null" level)
    in
    loop [] entries
  | Some _ -> Error "model thinkingLevelMap must be an object"

let mapped_thinking_level config info requested =
  let* map = parse_thinking_map info in
  match map with
  | None -> if requested = "off" then Ok None else Ok (Some requested)
  | Some entries -> (
    match List.assoc_opt requested entries with
    | Some (Some mapped) -> Ok (Some mapped)
    | Some None ->
      if requested = "off" then Ok None
      else
        Error
          (Printf.sprintf "thinking level %s is unsupported by model %s/%s"
             requested config.provider config.model_id)
    | None ->
      if requested = "off" then Ok None
      else
        Error
          (Printf.sprintf "thinking level %s is unsupported by model %s/%s"
             requested config.provider config.model_id))

let compat_fields info =
  match info.compat with
  | None | Some `Null -> Ok []
  | Some (`Assoc fields) -> Ok fields
  | Some _ -> Error "model compat must be an object"

let compat_bool fields name =
  match List.assoc_opt name fields with
  | None | Some `Null -> Ok false
  | Some (`Bool value) -> Ok value
  | Some _ -> Error (Printf.sprintf "model compat.%s must be a boolean" name)

let compat_bool_default fields name default =
  match List.assoc_opt name fields with
  | None | Some `Null -> Ok default
  | Some (`Bool value) -> Ok value
  | Some _ -> Error (Printf.sprintf "model compat.%s must be a boolean" name)

let merge_fields base extras =
  List.fold_left
    (fun fields (name, value) ->
      if List.mem_assoc name fields then
        List.map
          (fun (key, current) -> if key = name then key, value else key, current)
          fields
      else fields @ [name, value])
    base extras

let max_tokens_field_default ~provider ~base_url =
  let has = contains_substring in
  let use_max_tokens =
    has "chutes.ai" base_url
    || provider = "deepseek" || has "deepseek.com" (String.lowercase_ascii base_url)
    || provider = "moonshotai" || provider = "moonshotai-cn"
    || has "api.moonshot." base_url
    || provider = "cloudflare-ai-gateway"
    || has "gateway.ai.cloudflare.com" base_url
    || provider = "together" || has "api.together.ai" base_url
    || has "api.together.xyz" base_url
    || provider = "nvidia" || has "integrate.api.nvidia.com" base_url
    || provider = "ant-ling" || has "api.ant-ling.com" base_url
    || provider = "zai" || provider = "zai-coding-cn"
    || has "api.z.ai" base_url || has "open.bigmodel.cn" base_url
  in
  if use_max_tokens then "max_tokens" else "max_completion_tokens"

let max_tokens_field info ~provider ~base_url =
  let* fields = compat_fields info in
  let default = max_tokens_field_default ~provider ~base_url in
  match List.assoc_opt "maxTokensField" fields with
  | None | Some `Null -> Ok default
  | Some (`String ("max_tokens" | "max_completion_tokens" as name)) -> Ok name
  | Some (`String _) ->
    Error "model compat.maxTokensField must be max_tokens or max_completion_tokens"
  | Some _ -> Error "model compat.maxTokensField must be a string"

let sampling_request_fields info thinking =
  let by_level =
    match List.assoc_opt thinking info.sampling_params_by_thinking_level with
    | Some fields -> fields
    | None -> []
  in
  merge_fields info.sampling_params by_level

let compat_string fields name =
  match List.assoc_opt name fields with
  | None | Some `Null -> Ok None
  | Some (`String value) -> Ok (Some value)
  | Some _ -> Error (Printf.sprintf "model compat.%s must be a string" name)

let chat_template_kwargs info =
  match info.compat with
  | None | Some `Null -> Ok None
  | Some (`Assoc fields) -> (
    match List.assoc_opt "chatTemplateKwargs" fields with
    | None | Some `Null -> Ok None
    | Some (`Assoc kwargs) -> Ok (Some kwargs)
    | Some _ -> Error "model compat.chatTemplateKwargs must be an object")
  | Some _ -> Error "model compat must be an object"

let has_effort_variable kwargs =
  List.exists
    (fun (_, value) ->
      match value with
      | `Assoc _ -> Util.string_field "$var" value = Some "thinking.effort"
      | _ -> false)
    kwargs

let resolve_chat_template_kwarg requested mapped name value =
  match value with
  | `Assoc properties ->
    let omit_when_off =
      match List.assoc_opt "omitWhenOff" properties with
      | Some (`Bool value) -> value
      | None | Some `Null -> false
      | Some _ -> raise (Invalid_argument "chat template omitWhenOff must be a boolean")
    in
    if requested = "off" && omit_when_off then None
    else
      (match Util.string_field "$var" value with
       | Some "thinking.enabled" -> Some (name, `Bool (requested <> "off"))
       | Some "thinking.effort" -> (
         match mapped with
         | Some effort -> Some (name, `String effort)
         | None -> None)
       | Some "thinking.budget" ->
         raise (Invalid_argument "thinking budget chat template variables are unsupported")
       | Some _ ->
         raise (Invalid_argument "unsupported chat template variable")
       | None -> raise (Invalid_argument "chat template variable object has no $var"))
  | _ -> Some (name, value)

let chat_template_fields info requested mapped =
  let* kwargs = chat_template_kwargs info in
  match kwargs with
  | None -> Ok []
  | Some kwargs ->
    if requested <> "off" && not (has_effort_variable kwargs) then
      Error "model chat template cannot represent the requested thinking level"
    else
      let rec loop acc = function
        | [] -> Ok (if acc = [] then [] else ["chat_template_kwargs", `Assoc (List.rev acc)])
        | (name, value) :: rest -> (
          try
            match resolve_chat_template_kwarg requested mapped name value with
            | None -> loop acc rest
            | Some field -> loop (field :: acc) rest
          with Invalid_argument message -> Error message)
      in
      loop [] kwargs

let thinking_request_fields info requested mapped =
  let* fields = compat_fields info in
  let* supports_reasoning_effort = compat_bool fields "supportsReasoningEffort" in
  let* thinking_format = compat_string fields "thinkingFormat" in
  if not info.reasoning then Ok []
  else
    match thinking_format with
    | Some "chat-template" -> chat_template_fields info requested mapped
    | Some _ when requested <> "off" ->
      Error "model thinking format does not support the requested thinking level"
    | Some _ -> Ok []
    | None when requested <> "off" && not supports_reasoning_effort ->
      Error "model does not support the requested thinking level"
    | None ->
      if supports_reasoning_effort then (
        match mapped with
        | Some effort -> Ok ["reasoning_effort", `String effort]
        | None -> Ok [])
      else Ok []

let make_effective config info ~profile ~thinking =
  if not (Model_profile.valid_thinking thinking) then
    Error
      (Printf.sprintf "unsupported thinking level %s; expected off|minimal|low|medium|high|xhigh|max"
         thinking)
  else if not info.reasoning && thinking <> "off" then
    Error
      (Printf.sprintf "model %s/%s does not support reasoning; thinking must be off"
         config.provider config.model_id)
  else
    let* mapped = mapped_thinking_level config info thinking in
    let* thinking_fields = thinking_request_fields info thinking mapped in
    let* fields = compat_fields info in
    let* requires_reasoning_content =
      compat_bool_default fields "requiresReasoningContentOnAssistantMessages"
        (config.provider = "deepseek"
        || contains_substring "deepseek.com"
             (String.lowercase_ascii config.base_url))
    in
    let* supports_developer_role =
      compat_bool_default fields "supportsDeveloperRole"
        (config.provider = "openai"
        || contains_substring "api.openai.com" config.base_url)
    in
    let* stream_usage =
      compat_bool_default fields "supportsUsageInStreaming" true
    in
    let* max_tokens_field =
      max_tokens_field info ~provider:config.provider ~base_url:config.base_url
    in
    let max_tokens_fields =
      match info.max_tokens with
      | Some tokens -> [max_tokens_field, `Int tokens]
      | None -> []
    in
    let sampling_fields = sampling_request_fields info thinking in
    let request_fields =
      merge_fields
        (merge_fields (merge_fields [] max_tokens_fields) thinking_fields)
        sampling_fields
    in
    Ok
      { metadata =
          { Model_profile.provider = config.provider; model_id = config.model_id;
            profile; thinking };
        request_fields;
        replay_thinking = info.reasoning;
        empty_reasoning_content = info.reasoning && requires_reasoning_content;
        developer_role = info.reasoning && supports_developer_role;
        stream_usage }

let rec map_result f = function
  | [] -> Ok []
  | value :: rest -> (
    match f value with
    | Error error -> Error error
    | Ok mapped -> (
      match map_result f rest with
      | Error error -> Error error
      | Ok mapped_rest -> Ok (mapped :: mapped_rest)))

let is_tool_call_block block =
  match Util.field "type" block with
  | Some (`String "toolCall") -> true
  | _ -> false

let api_tool_call block =
  let* id = required_string "id" block in
  let* name = required_string "name" block in
  if id = "" || name = "" then Error "tool call id and name must be non-empty"
  else
    let* arguments =
      match Util.field "arguments" block with
      | Some (`String text) -> parse_document text
      | Some arguments -> Ok arguments
      | None -> Error "tool call block has no arguments"
    in
  Ok
    (`Assoc
      ["id", `String id; "type", `String "function";
       "function", `Assoc ["name", `String name;
                           "arguments", `String (Yojson.Basic.to_string arguments)]])

let api_content (message : Context.message) =
  let content = Content.answer_content message.Context.content in
  if message.Context.tool_calls = [] then content
  else
    match content with
    | `List blocks ->
      `List
        (List.filter
           (fun block -> not (is_tool_call_block block || Content.is_thinking_block block))
           blocks)
    | content -> content

let message_thinking (message : Context.message) =
  match message.Context.thinking with
  | Some _ as thinking -> thinking
  | None ->
    Content.thinking_of_message
      (`Assoc ["content", message.Context.content])

let reasoning_fields ~replay_thinking ~empty_reasoning_content
    (message : Context.message) =
  if not replay_thinking || message.Context.role <> "assistant" then []
  else
    match message_thinking message with
    | Some thinking when String.trim thinking <> "" ->
      ["reasoning_content", `String thinking]
    | _ ->
      if empty_reasoning_content then ["reasoning_content", `String ""] else []

let validate_tool_call_blocks blocks =
  let rec loop seen = function
    | [] -> Ok ()
    | block :: rest -> (
      let* id = required_string "id" block in
      let* name = required_string "name" block in
      if id = "" || name = "" then Error "tool call id and name must be non-empty"
      else if List.mem id seen then Error (Printf.sprintf "duplicate tool call id %s" id)
      else loop (id :: seen) rest)
  in
  loop [] blocks

let validate_request_images config messages =
  let rec loop total = function
    | [] -> Ok total
    | message :: rest -> (
      match
        Image.validate_message_content ~role:message.Context.role
          message.Context.content
      with
      | Error error -> Error error
      | Ok count ->
        let total = total + count in
        if total > Image.max_images_per_request then
          Error (Printf.sprintf "a request exceeds %d images" Image.max_images_per_request)
        else loop total rest)
  in
  let* total = loop 0 messages in
  if total > 0 && not config.supports_images then
    Error
      (Printf.sprintf "model %s/%s does not support image input"
         config.provider config.model_id)
  else Ok ()

let api_message ?(developer_role = false) ~replay_thinking
    ~empty_reasoning_content (message : Context.message) =
  if message.Context.tool_call_id <> None && message.Context.tool_calls <> [] then
    Error "message has both a tool result id and tool calls"
  else
    match message.Context.tool_call_id with
    | Some id -> (
      let* content = Content.text (`Assoc ["content", api_content message]) in
      let fields =
        ["role", `String "tool"; "content", `String content;
         "tool_call_id", `String id]
      in
      let fields =
        match message.Context.tool_name with
        | Some name -> fields @ ["name", `String name]
        | None -> fields
      in
      Ok (`Assoc fields))
    | None when message.Context.tool_calls <> [] ->
      let* () = validate_tool_call_blocks message.Context.tool_calls in
      let* calls = map_result api_tool_call message.Context.tool_calls in
      let content =
        match api_content message with
        | `List [] -> `String ""
        | content -> content
      in
      Ok
        (`Assoc
          (["role", `String "assistant"; "content", content;
            "tool_calls", `List calls]
           @ reasoning_fields ~replay_thinking ~empty_reasoning_content message))
    | None -> (
      let content =
        if message.Context.role = "user" then
          Result.map fst (Image.api_user_content (api_content message))
        else Ok (api_content message)
      in
      let* content = content in
      let role =
        if developer_role && message.Context.role = "system" then "developer"
        else message.Context.role
      in
      Ok
        (`Assoc
          (["role", `String role;
            "content", content]
           @ reasoning_fields ~replay_thinking ~empty_reasoning_content message)))

let request_json ?(request_fields = []) ?(replay_thinking = true)
    ?(empty_reasoning_content = false) ?(developer_role = false)
    ?(stream_usage = true) config messages tools =
  let* () = validate_request_images config messages in
  let* messages =
    map_result
      (api_message ~developer_role ~replay_thinking ~empty_reasoning_content)
      messages
  in
  let fields =
    ["model", `String config.model_id; "messages", `List messages; "stream", `Bool true]
  in
  let fields =
    if stream_usage then
      merge_fields fields ["stream_options", `Assoc ["include_usage", `Bool true]]
    else fields
  in
  let fields = merge_fields fields request_fields in
  let fields = if tools = [] then fields else merge_fields fields ["tools", `List tools] in
  Ok (`Assoc fields)

let parse_tool_call value =
  let* id = required_string "id" value in
  let* function_ =
    match Util.field "function" value with
    | Some function_ -> Ok function_
    | None -> Error "tool call has no function object"
  in
  let* name = required_string "name" function_ in
  let* (arguments, argument_error) =
    match Util.field "arguments" function_ with
    | Some (`String text) -> (
      match parse_document text with
      | Ok arguments -> Ok (arguments, None)
      | Error error -> Ok (`Assoc [], Some error))
    | Some arguments -> Ok (arguments, None)
    | None -> Error "tool call has no arguments"
  in
  Ok { id; name; arguments; argument_error }

let validate_tool_calls calls =
  let rec loop seen = function
    | [] -> Ok ()
    | call :: rest ->
      if call.id = "" || call.name = "" then
        Error "tool call id and name must be non-empty"
      else if List.mem call.id seen then
        Error (Printf.sprintf "duplicate tool call id %s" call.id)
      else loop (call.id :: seen) rest
  in
  loop [] calls

let parse_finish_reason choice =
  match Util.field "finish_reason" choice with
  | None | Some `Null -> Ok None
  | Some (`String value) -> Ok (if value = "" then None else Some value)
  | Some _ -> Error "model response finish_reason must be a string or null"

let parse_response ~validate_usage response =
  let* document = parse_document response in
  let* () =
    match Util.field "usage" document with
    | Some usage when validate_usage -> validate_usage_json usage
    | _ -> Ok ()
  in
  let usage =
    match Util.field "usage" document with
    | Some usage -> usage_of_json usage
    | None -> empty_usage
  in
  let* () =
    if validate_usage then validate_usage_consistency usage else Ok ()
  in
  match Util.field "choices" document with
  | Some (`List (choice :: _)) -> (
    let* finish_reason = parse_finish_reason choice in
    match Util.field "message" choice with
    | Some message -> (
      let* text =
        match Util.field "content" message with
        | None | Some `Null -> Ok ""
        | Some _ -> Content.answer_text message
      in
      let* tool_calls =
        match Util.field "tool_calls" message with
        | None | Some `Null -> Ok []
        | Some (`List calls) -> map_result parse_tool_call calls
        | _ -> Error "model response tool_calls must be an array"
      in
      let* () = validate_tool_calls tool_calls in
      Ok
        { text; thinking = Content.thinking_of_message message; tool_calls; usage;
          finish_reason })
    | None -> Error "model response choice has no message")
  | _ -> Error "model response has no choices"

type tool_call_fragment = {
  index : int;
  id : string;
  name : string;
  arguments : string;
  arguments_present : bool;
}

let merge_tool_call_fragment fragments fragment =
  if List.exists (fun existing -> existing.index = fragment.index) fragments then
    List.map
      (fun existing ->
        if existing.index <> fragment.index then existing
        else
          { existing with
            id =
              if existing.id <> "" then existing.id else fragment.id;
            name =
              if existing.name <> "" then existing.name else fragment.name;
            arguments = existing.arguments ^ fragment.arguments;
            arguments_present =
              existing.arguments_present || fragment.arguments_present })
      fragments
  else fragments @ [fragment]

let is_stream_body body =
  let rec loop = function
    | [] -> false
    | line :: rest ->
      let line = String.trim line in
      if String.starts_with ~prefix:"data:" line then true
      else loop rest
  in
  loop (String.split_on_char '\n' body)

type stream_parser = {
  feed_chunk : string -> (unit, string) result;
  finish : unit -> (response, string) result;
}

let make_stream_parser ~validate_usage ~on_thinking_delta ~on_text_delta =
  let text = Buffer.create 256 in
  let thinking = Buffer.create 256 in
  let emit_thinking chunks =
    List.iter
      (fun chunk ->
        if chunk <> "" then (
          Buffer.add_string thinking chunk;
          on_thinking_delta chunk))
      chunks
  in
  let fragments_ref = ref [] in
  let usage_ref = ref empty_usage in
  let finish_reason_ref = ref None in
  let done_seen = ref false in
  let data_lines = ref [] in
  let pending_line = Buffer.create 256 in
  let process_event () =
    match List.rev !data_lines with
    | [] -> Ok ()
    | lines ->
      data_lines := [];
      let payload = String.concat "\n" lines in
      if String.trim payload = "[DONE]" then (done_seen := true; Ok ())
      else
        let* document = parse_document payload in
        let event_usage_json = Util.field "usage" document in
        let* () =
          if validate_usage then
            match event_usage_json with
            | Some usage -> validate_usage_json usage
            | None -> Ok ()
          else Ok ()
        in
        let event_usage =
          match event_usage_json with
          | Some usage -> usage_of_json usage
          | None -> empty_usage
        in
        let* () =
          if validate_usage then validate_usage_consistency event_usage
          else Ok ()
        in
        let event_usage_present =
          match event_usage_json with Some _ -> true | None -> false
        in
        if has_usage event_usage then usage_ref := merge_usage !usage_ref event_usage;
        match Util.field "choices" document with
        | Some (`List (choice :: _)) -> (
          let* () =
            match Util.field "finish_reason" choice with
            | None | Some `Null -> Ok ()
            | Some (`String value) ->
              if value <> "" then finish_reason_ref := Some value;
              Ok ()
            | Some _ ->
              Error "streaming chunk finish_reason must be a string or null"
          in
          match Util.field "delta" choice with
          | Some delta -> (
            let thinking_chunks =
              match
                Content.first_nonempty_string_field
                  ["reasoning_content"; "reasoning"] delta
              with
              | Some chunk -> [chunk]
              | None -> (
                match Util.field "content" delta with
                | Some (`List blocks) ->
                  List.filter_map Content.thinking_block_text blocks
                  |> List.filter (fun text -> text <> "")
                | _ -> [])
            in
            emit_thinking thinking_chunks;
            let* () =
              match Util.field "content" delta with
              | None | Some `Null -> Ok ()
              | Some (`String chunk) ->
                Buffer.add_string text chunk;
                if chunk <> "" then on_text_delta chunk;
                Ok ()
              | Some (`List blocks) ->
                let answer_blocks =
                  List.filter
                    (fun block -> not (Content.is_thinking_block block)) blocks
                in
                let* chunk =
                  Content.text (`Assoc ["content", `List answer_blocks])
                in
                if chunk <> "" then (
                  Buffer.add_string text chunk;
                  on_text_delta chunk);
                Ok ()
              | Some _ -> Error "streaming chunk delta content must be a string"
            in
            let* () =
              match Util.field "tool_calls" delta with
              | None | Some `Null -> Ok ()
              | Some (`List calls) ->
                List.fold_left
                  (fun acc call ->
                    match Util.field "index" call with
                    | Some (`Int index) ->
                      let function_ = Util.field "function" call in
                      let id = match Util.string_field "id" call with Some id -> id | None -> "" in
                      let name =
                        match function_ with
                        | Some function_ ->
                          (match Util.string_field "name" function_ with
                           | Some name -> name
                           | None -> "")
                        | None -> ""
                      in
                      let arguments, arguments_present =
                        match function_ with
                        | Some function_ ->
                          (match Util.field "arguments" function_ with
                           | Some (`String arguments) -> arguments, true
                           | _ -> "", false)
                        | None -> "", false
                      in
                      (match acc with
                       | Ok fragments ->
                         Ok
                           (merge_tool_call_fragment fragments
                              { index; id; name; arguments; arguments_present })
                       | Error _ as acc -> acc)
                    | _ -> Error "streaming tool call fragment has no index")
                  (Ok !fragments_ref) calls
                |> (fun result ->
                      match result with
                      | Ok fragments -> fragments_ref := fragments; Ok ()
                      | Error _ as error -> error)
              | Some _ -> Error "streaming chunk delta tool_calls must be an array"
            in
            Ok ())
          | None -> Error "streaming chunk choice has no delta")
        | Some (`List []) when event_usage_present -> Ok ()
        | None when event_usage_present -> Ok ()
        | _ -> Error "streaming chunk has no choices"
  in
  let process_line line =
    let line =
      if String.length line > 0 && line.[String.length line - 1] = '\r' then
        String.sub line 0 (String.length line - 1)
      else line
    in
    if line = "" then process_event ()
    else if line.[0] = ':' then Ok ()
    else if String.starts_with ~prefix:"data:" line then (
      let payload = String.sub line 5 (String.length line - 5) in
      let payload =
        if String.length payload > 0 && payload.[0] = ' ' then
          String.sub payload 1 (String.length payload - 1)
        else payload
      in
      data_lines := payload :: !data_lines;
      Ok ())
    else Ok ()
  in
  let feed_chunk chunk =
    if !done_seen then Ok ()
    else
      let rec loop offset =
        if !done_seen || offset >= String.length chunk then Ok ()
        else
          match String.index_from_opt chunk offset '\n' with
          | None ->
            Buffer.add_substring pending_line chunk offset
              (String.length chunk - offset);
            Ok ()
          | Some newline ->
            Buffer.add_substring pending_line chunk offset (newline - offset);
            let line = Buffer.contents pending_line in
            Buffer.clear pending_line;
            let* () = process_line line in
            loop (newline + 1)
      in
      loop 0
  in
  let finish () =
    let* () =
      if !done_seen then Ok ()
      else if Buffer.length pending_line > 0 then (
        let line = Buffer.contents pending_line in
        Buffer.clear pending_line;
        process_line line)
      else Ok ()
    in
    let* () = if !done_seen then Ok () else process_event () in
    let* () =
      if !done_seen then Ok () else Error "streaming response ended without [DONE]"
    in
    let fragments =
      List.sort (fun a b -> compare a.index b.index) !fragments_ref
    in
    let* calls =
      List.fold_left
        (fun acc fragment ->
          match acc with
          | Error _ as acc -> acc
          | Ok calls ->
            if fragment.id = "" || fragment.name = "" then
              Error "streamed tool call id and name must be non-empty"
            else
              let* (arguments, argument_error) =
                if fragment.arguments_present then
                  match parse_document fragment.arguments with
                  | Ok arguments -> Ok (arguments, None)
                  | Error error -> Ok (`Assoc [], Some error)
                else
                  let* arguments = parse_document fragment.arguments in
                  Ok (arguments, None)
              in
              Ok
                ({ id = fragment.id; name = fragment.name; arguments;
                   argument_error }
                 :: calls))
        (Ok []) fragments
      |> Result.map List.rev
    in
    let* () = validate_tool_calls calls in
    let thinking =
      let value = Buffer.contents thinking in
      if value = "" then None else Some value
    in
    let* () =
      if validate_usage then validate_usage_consistency !usage_ref else Ok ()
    in
    Ok
      { text = Buffer.contents text; thinking; tool_calls = calls;
        usage = !usage_ref; finish_reason = !finish_reason_ref }
  in
  { feed_chunk; finish }

let parse_stream_response ~validate_usage ?on_thinking_delta ~on_text_delta body =
  let on_thinking_delta =
    Option.value ~default:(fun _ -> ()) on_thinking_delta
  in
  let parser =
    make_stream_parser ~validate_usage ~on_thinking_delta ~on_text_delta
  in
  let* () = parser.feed_chunk body in
  parser.finish ()

let remove path = try Sys.remove path with Sys_error _ -> ()

let forbidden_command_character c =
  List.mem c
    [';'; '&'; '|'; '<'; '>'; '`'; '$'; '('; ')'; '{'; '}'; '['; ']'; '*'; '?'; '~'; '#';
     '\\'; '\''; '"'; '\n'; '\r']

let contains_forbidden_character word =
  let rec loop index =
    index < String.length word
    && (forbidden_command_character word.[index] || loop (index + 1))
  in
  loop 0

let credential_words raw =
  let words = String.split_on_char ' ' raw |> List.filter (fun word -> word <> "") in
  if words = [] then Error "credential command is empty"
  else if List.exists contains_forbidden_character words then
    Error "credential command contains unsupported shell syntax"
  else Ok words

(* Credential commands are trusted configuration, executed without a shell.
   Their stderr is included only when the command fails. *)
let resolve_api_key = function
  | None -> Ok None
  | Some raw when String.length raw > 0 && raw.[0] = '!' ->
    let output_path = Filename.temp_file "boilerplate-key" ".txt" in
    let error_path = Filename.temp_file "boilerplate-key-error" ".txt" in
    Fun.protect
      ~finally:(fun () -> remove output_path; remove error_path)
      (fun () ->
        let* words = credential_words (String.sub raw 1 (String.length raw - 1)) in
        let* status =
          Process.run ~stdout:output_path ~stderr:error_path
            (["timeout"; "--kill-after=5"; "30"] @ words)
        in
        if status <> 0 then
          let* error = Util.read_text error_path in
          Error
            (Printf.sprintf "credential command failed with status %d: %s" status
               (String.trim error))
        else
          let* key = Util.read_text output_path in
          let key = String.trim key in
          if key = "" then Error "credential command returned an empty key"
          else Ok (Some key))
  | Some raw -> Ok (Some raw)


let is_transient_model_failure status error =
  List.mem status [7; 18; 28; 35; 52; 55; 56]
  || (status = 22
      && List.exists
           (fun fragment -> contains_substring fragment error)
           ["returned error: 429"; "returned error: 500";
            "returned error: 502"; "returned error: 503";
            "returned error: 504"])

let sleep_cancellable seconds =
  let deadline = Unix.gettimeofday () +. seconds in
  let rec wait () =
    if Cancel.cancel_requested () then Error Cancel.cancellation_message
    else
      let remaining = deadline -. Unix.gettimeofday () in
      if remaining <= 0. then
        if Cancel.cancel_requested () then Error Cancel.cancellation_message else Ok ()
      else
        let slice = min remaining 0.05 in
        (try ignore (Unix.select [] [] [] slice)
         with Unix.Unix_error (Unix.EINTR, _, _) -> ());
        wait ()
  in
  wait ()

let attempt_error_listener = ref (fun _ -> ())

let set_attempt_error_listener listener = attempt_error_listener := listener

let attach_cost (config : config) (response : response) =
  let usage = response.usage in
  match config.cost with
  | None ->
    Ok
      { response with
        usage = { usage with cost = Some unknown_cost_summary } }
  | Some rates -> (
    match calculate_cost ~missing_cache_is_zero:true ~rates usage with
    | Error error -> Error error
    | Ok None ->
      Ok
        { response with
          usage = { usage with cost = Some unknown_cost_summary } }
    | Ok (Some cost) ->
      Ok
        { response with
          usage = { usage with cost = Some { calls = [Some cost] } } })

let complete_detailed_with_config ?on_thinking_delta ?(request_fields = [])
    ?(replay_thinking = true) ?(empty_reasoning_content = false)
    ?(developer_role = false) ?(stream_usage = true)
    ~on_text_delta (config : config) ~messages ~tools =
  let on_thinking_delta = Option.value ~default:(fun _ -> ()) on_thinking_delta in
  let validate_usage = true in
  let request_path = Filename.temp_file "boilerplate-request" ".json" in
  let headers_path = Filename.temp_file "boilerplate-headers" ".txt" in
  let error_path = Filename.temp_file "boilerplate-error" ".txt" in
  let paths = [request_path; headers_path; error_path] in
  Fun.protect
    ~finally:(fun () -> List.iter remove paths)
    (fun () ->
      let response = Buffer.create 256 in
      let stream_parser = ref None in
      let parse_error = ref None in
      let feed_parser parser chunk =
        match !parse_error with
        | Some _ -> ()
        | None -> (
          match parser.feed_chunk chunk with
          | Ok () -> ()
          | Error error -> parse_error := Some error)
      in
      let on_stdout chunk =
        Buffer.add_string response chunk;
        match !stream_parser with
        | Some parser -> feed_parser parser chunk
        | None ->
          let body = Buffer.contents response in
          if is_stream_body body then (
            let parser =
              make_stream_parser ~validate_usage ~on_thinking_delta ~on_text_delta
            in
            stream_parser := Some parser;
            feed_parser parser body)
      in
      let* request =
        request_json ~request_fields ~replay_thinking ~empty_reasoning_content
          ~developer_role ~stream_usage config messages tools
      in
      let request, _ = Hidden_unicode.clean_json request in
      let* () = Util.write_text ~chmod:0o600 request_path (Yojson.Basic.to_string request) in
      let* api_key = resolve_api_key config.api_key in
      let escape value =
        let buffer = Buffer.create (String.length value) in
        String.iter
          (fun c ->
            match c with
            | '\\' -> Buffer.add_string buffer "\\\\"
            | '"' -> Buffer.add_string buffer "\\\""
            | '\n' -> Buffer.add_string buffer "\\n"
            | '\r' -> Buffer.add_string buffer "\\r"
            | c -> Buffer.add_char buffer c)
          value;
        Buffer.contents buffer
      in
      let header name value = "header = \"" ^ escape (name ^ ": " ^ value) ^ "\"\n" in
      let authorization =
        match api_key with
        | Some key -> header "Authorization" ("Bearer " ^ key)
        | None -> ""
      in
      let* () =
        Util.write_text ~chmod:0o600 headers_path (header "Content-Type" "application/json" ^ authorization)
      in
      let curl =
        match Sys.getenv_opt "CURL" with
        | Some curl -> curl
        | None -> "curl"
      in
      let* connect_timeout =
        Util.timeout_seconds ~env:"BOILERPLATE_MODEL_CONNECT_TIMEOUT" ~default:10
      in
      let* total_timeout =
        Util.timeout_seconds ~env:"BOILERPLATE_MODEL_TIMEOUT" ~default:300
      in
      let resolve_args =
        List.flatten
          (List.map
             (fun address ->
               let host =
                 if String.contains config.host ':' then "[" ^ config.host ^ "]"
                 else config.host
               in
               let address =
                 if String.contains address ':' then "[" ^ address ^ "]" else address
               in
               ["--resolve"; Printf.sprintf "%s:%d:%s" host config.port address])
             config.addresses)
      in
      let arguments =
        [curl; "--silent"; "--show-error"; "--fail"; "--no-buffer"; "--request"; "POST";
         "--connect-timeout"; string_of_int connect_timeout;
         "--max-time"; string_of_int total_timeout;
         "--config"; headers_path;
         "--data-binary"; "@" ^ request_path;
         "--output"; "/dev/stdout"]
        @ resolve_args
        @ [config.base_url ^ "/chat/completions"]
      in
      let parse_attempt () =
        match !parse_error with
        | Some error -> Error error
        | None -> (
          match !stream_parser with
          | Some parser -> parser.finish ()
          | None ->
            let body = Buffer.contents response in
            if is_stream_body body then
              parse_stream_response ~validate_usage ~on_thinking_delta
                ~on_text_delta body
            else
              let* response = parse_response ~validate_usage body in
              (match response.thinking with
               | Some thinking when thinking <> "" -> on_thinking_delta thinking
               | _ -> ());
              Ok response)
      in
      let rec run_attempt backoff =
        if Cancel.cancel_requested () then Error Cancel.cancellation_message
        else (
          Buffer.clear response;
          stream_parser := None;
          parse_error := None;
          match Process.run ~stderr:error_path ~on_stdout arguments with
          | Error error -> Error error
          | Ok 0 -> parse_attempt ()
          | Ok status ->
            let* error = Util.read_text error_path in
            let message =
              Printf.sprintf "model request failed with status %d: %s" status error
            in
            if not (is_transient_model_failure status error) then Error message
            else
              match backoff with
              | [] -> Error message
              | delay :: rest -> (
                match sleep_cancellable delay with
                | Error error -> Error error
                | Ok () ->
                  !attempt_error_listener message;
                  run_attempt rest))
      in
      let* response = run_attempt [0.25; 0.5; 1.0] in
      attach_cost config response)

let complete_with_config ?(request_fields = []) ?(replay_thinking = true)
    ?(empty_reasoning_content = false) ?(developer_role = false)
    ?(stream_usage = true) config ~messages =
  let* response =
    complete_detailed_with_config ~request_fields ~replay_thinking
      ~empty_reasoning_content ~developer_role ~stream_usage
      ~on_text_delta:(fun _ -> ()) config ~messages ~tools:[]
  in
  Ok response.text

let complete_detailed_with_options ?on_thinking_delta ?(request_fields = [])
    ?(replay_thinking = true) ?(empty_reasoning_content = false)
    ?(developer_role = false) ?(stream_usage = true)
    ~on_text_delta config ~messages ~tools =
  complete_detailed_with_config ?on_thinking_delta ~request_fields ~replay_thinking
    ~empty_reasoning_content ~developer_role ~stream_usage ~on_text_delta config
    ~messages ~tools

let complete_detailed ?on_thinking_delta ~on_text_delta config ~messages ~tools =
  complete_detailed_with_options ?on_thinking_delta ~on_text_delta config ~messages ~tools

let make_openai_compatible config =
  { config;
    complete = (fun ~messages -> complete_with_config config ~messages);
    complete_detailed =
      (fun ~on_text_delta ~messages ~tools ->
        complete_detailed_with_config ~on_thinking_delta:(fun _ -> ())
          ~on_text_delta config ~messages ~tools);
    complete_detailed_with_thinking =
      (fun ~on_thinking_delta ~on_text_delta ~messages ~tools ->
        complete_detailed_with_config ~on_thinking_delta
          ~on_text_delta config ~messages ~tools) }

let make_loaded_capability config effective =
  let request_fields = effective.request_fields in
  let replay_thinking = effective.replay_thinking in
  let empty_reasoning_content = effective.empty_reasoning_content in
  let developer_role = effective.developer_role in
  let stream_usage = effective.stream_usage in
  { config;
    complete =
      (fun ~messages ->
        complete_with_config ~request_fields ~replay_thinking
          ~empty_reasoning_content ~developer_role ~stream_usage config
          ~messages);
    complete_detailed =
      (fun ~on_text_delta ~messages ~tools ->
        complete_detailed_with_config ~on_thinking_delta:(fun _ -> ())
          ~request_fields ~replay_thinking ~empty_reasoning_content
          ~developer_role ~stream_usage ~on_text_delta config ~messages ~tools);
    complete_detailed_with_thinking =
      (fun ~on_thinking_delta ~on_text_delta ~messages ~tools ->
        complete_detailed_with_config ~on_thinking_delta ~request_fields
          ~replay_thinking ~empty_reasoning_content ~developer_role
          ~stream_usage ~on_text_delta config ~messages ~tools) }

let complete config ~messages = complete_with_config config ~messages

let load_capability ~path ~provider_model =
  let* config = load ~path ~provider_model in
  Ok (make_openai_compatible config)

let find_profile name profiles =
  if not (Model_profile.valid_name name) then
    Error (Printf.sprintf "invalid profile name %s" name)
  else
    match List.find_opt (fun profile -> profile.Model_profile.name = name) profiles with
    | Some profile -> Ok profile
    | None -> Error (Printf.sprintf "unknown model profile %s" name)

let load_selected ?profile ?thinking ~path ~provider_model () =
  let* profiles = Model_profile.env () in
  let* selected_profile =
    match profile with
    | Some "" -> Error "--profile must not be empty"
    | Some name ->
      let* selected = find_profile name profiles in
      Ok (Some selected)
    | None -> (
      match Sys.getenv_opt "BOILERPLATE_PROFILE" with
      | Some name when name <> "" ->
        let* selected = find_profile name profiles in
        Ok (Some selected)
      | _ -> Ok None)
  in
  let* provider_model, profile_name, profile_thinking =
    if provider_model <> "" then Ok (provider_model, None, None)
    else
      match selected_profile with
      | None ->
        Error
          "no default model configured: use --provider-model, --profile, or set [models] default/profile"
      | Some selected ->
        Ok
          ( Model_profile.provider_model selected,
            Some selected.Model_profile.name,
            Some selected.Model_profile.thinking )
  in
  let* thinking =
    match thinking with
    | Some level -> Ok level
    | None -> (
      match profile_thinking with Some level -> Ok level | None -> Ok "off")
  in
  let* config, info = load_registry ~path ~provider_model in
  let* effective = make_effective config info ~profile:profile_name ~thinking in
  Ok { capability = make_loaded_capability config effective; effective }

let load_selected_capability ?profile ?thinking ~path ~provider_model () =
  load_selected ?profile ?thinking ~path ~provider_model ()
