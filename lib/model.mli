(** Model registry loading, provider request construction, streaming response
    parsing, and curl-based completion. Registry and request validation fail
    closed. Addresses are resolved and checked before use, and curl is pinned
    to those addresses with [--resolve]. An [apiKey] beginning with [!] is a
    trusted direct-argv credential command with a 30-second timeout; trimmed
    stdout becomes the key and nonzero-command stderr is returned. [CURL]
    names one executable, not shell command text. *)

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

(** Validate an HTTP(S) base URL and resolve its host. HTTP is limited to
    loopback/private addresses; HTTPS may target public IPv4 addresses from
    the trusted model registry as well. Link-local and other special-purpose
    addresses are rejected, and the resolved addresses are retained in
    [config.addresses] for request-time pinning. *)
val validate_base_url : string -> (unit, string) result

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

val empty_usage : usage
val empty_cost_summary : cost_summary
val unknown_cost_summary : cost_summary

(** Add corresponding fields across separate model calls. A missing field in
    either value is retained from the other; this is not the streaming merge.
    Cost summaries concatenate per-call entries. [empty_cost_summary] is neutral;
    [None] contributes an unknown call. *)
val add_usage : usage -> usage -> usage
val add_cost_summary :
  cost_summary option -> cost_summary option -> cost_summary option

(** Return the cumulative total and the known subtotal. The total is [None]
    when any call is unknown or when no cost information exists. *)
val cost_totals : cost_summary option -> float option * float option

(** Calculate one call's cost from normalized usage. Missing required prompt
    or output counts return [Ok None]. Invalid or inconsistent counts return
    [Error]. Cache counts are unknown when absent unless
    [missing_cache_is_zero] is true for the provider contract. *)
val calculate_cost :
  ?missing_cache_is_zero:bool -> rates:cost_rates -> usage ->
  (cost option, string) result

val usage_of_json : Yojson.Basic.t -> usage
val usage_to_json : usage -> Yojson.Basic.t
val has_usage : usage -> bool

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

(** Load a registry entry from [provider/model], splitting at the first slash;
    the provider must be non-empty and the model id may contain further
    slashes. The selected model's [input] array is
    validated fail-closed: only [text] and [image] are known, and a missing
    input means text-only. Provider/model compatibility objects are merged
    with model values taking precedence; only [chatTemplateKwargs] is merged
    recursively. *)
val load : path:string -> provider_model:string -> (config, string) result

(** Read only the selected model's [contextWindow] from the registry without
    resolving its base URL or loading credentials. Missing or null returns
    [Ok None]; invalid values fail closed. *)
val registry_context_window :
  path:string -> provider_model:string -> (int option, string) result

(** Legacy direct loader. It does not consult profile environment variables;
    use [load_selected] for profile-aware selection. *)
val load_capability : path:string -> provider_model:string -> (capability, string) result

(** Select a profile and thinking level. An explicit non-empty [provider_model]
    supersedes the selected profile's provider/model and profile thinking, but
    profile environment data and an explicitly named profile are still
    validated. An explicit [thinking] overrides profile thinking. *)
val load_selected :
  ?profile:string -> ?thinking:string -> path:string -> provider_model:string ->
  unit -> (loaded, string) result

(** Alias for [load_selected], with the same [loaded] result and options. *)
val load_selected_capability :
  ?profile:string -> ?thinking:string -> path:string -> provider_model:string ->
  unit -> (loaded, string) result

val make_openai_compatible : config -> capability
val make_loaded_capability : config -> effective -> capability
val complete : config -> messages:Context.message list -> (string, string) result

(** Process-wide listener invoked with the error message whenever a transient
    model request failure is about to be retried, whether or not response deltas
    were already emitted. The RPC server and command-line frontends set it to
    surface retry errors; the default is a no-op. *)
val set_attempt_error_listener : (string -> unit) -> unit

(** Both detailed completion variants return the latest cumulative usage value
    per field; absent fields retain the previous value. Streaming usage chunks
    are not added together. [finish_reason] is the last non-empty streaming
    choice finish reason, or the non-streaming choice finish reason. *)
val complete_detailed :
  ?on_thinking_delta:(string -> unit) ->
  on_text_delta:(string -> unit) ->
  config -> messages:Context.message list -> tools:Yojson.Basic.t list ->
  (response, string) result

(** Build a request and validate message content and image limits before any
    provider process is started. *)
val request_json :
  ?request_fields:(string * Yojson.Basic.t) list ->
  ?replay_thinking:bool -> ?empty_reasoning_content:bool ->
  ?developer_role:bool -> ?stream_usage:bool ->
  config -> Context.message list -> Yojson.Basic.t list ->
  (Yojson.Basic.t, string) result
