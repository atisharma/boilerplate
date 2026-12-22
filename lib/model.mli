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
}

val validate_base_url : string -> (unit, string) result
type effective = {
  metadata : Model_profile.metadata;
  request_fields : (string * Yojson.Basic.t) list;
  replay_thinking : bool;
}

type tool_call = {
  id : string;
  name : string;
  arguments : Yojson.Basic.t;
}

type usage = {
  prompt_tokens : int option;
  completion_tokens : int option;
  total_tokens : int option;
  cached_prompt_tokens : int option;
  cache_creation_tokens : int option;
}

val empty_usage : usage
val add_usage : usage -> usage -> usage
val usage_of_json : Yojson.Basic.t -> usage
val usage_to_json : usage -> Yojson.Basic.t
val has_usage : usage -> bool

type response = {
  text : string;
  thinking : string option;
  tool_calls : tool_call list;
  usage : usage;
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

val load : path:string -> provider_model:string -> (config, string) result
(* Legacy direct provider/model loader. It does not consult profile environment
   variables; use load_selected_capability for profile-aware selection. *)
val load_capability : path:string -> provider_model:string -> (capability, string) result
val load_selected :
  ?profile:string -> ?thinking:string -> path:string -> provider_model:string ->
  unit -> (loaded, string) result
val load_selected_capability :
  ?profile:string -> ?thinking:string -> path:string -> provider_model:string ->
  unit -> (loaded, string) result
val make_openai_compatible : config -> capability
val make_loaded_capability : config -> effective -> capability
val complete : config -> messages:Context.message list -> (string, string) result
val complete_detailed :
  ?on_thinking_delta:(string -> unit) ->
  on_text_delta:(string -> unit) ->
  config -> messages:Context.message list -> tools:Yojson.Basic.t list ->
  (response, string) result
val request_json :
  ?request_fields:(string * Yojson.Basic.t) list ->
  ?replay_thinking:bool -> config -> Context.message list -> Yojson.Basic.t list ->
  (Yojson.Basic.t, string) result
