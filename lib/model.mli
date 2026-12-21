type config = {
  provider : string;
  model_id : string;
  base_url : string;
  host : string;
  port : int;
  addresses : string list;
  api_key : string option;
}

val validate_base_url : string -> (unit, string) result
type tool_call = {
  id : string;
  name : string;
  arguments : Yojson.Basic.t;
}

type response = {
  text : string;
  tool_calls : tool_call list;
}

val load : path:string -> provider_model:string -> (config, string) result
val complete : config -> messages:Context.message list -> (string, string) result
val complete_detailed :
  on_text_delta:(string -> unit) ->
  config -> messages:Context.message list -> tools:Yojson.Basic.t list ->
  (response, string) result
