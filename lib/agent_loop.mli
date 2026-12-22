type tool_capability = {
  schemas : Yojson.Basic.t list;
  execute_detailed :
    provider_model:string -> models_path:string -> session_dir:string -> id:string ->
    call:Model.tool_call ->
    (Tool.output * Yojson.Basic.t option, string) result;
  output_text : Tool.output -> string;
}

type detailed_run = {
  reply : string option;
  tool_results : (string * string * Yojson.Basic.t option) list;
  error : string option;
}

val run_chat :
  model:Model.capability -> store:Store.capability -> id:string -> prompt:string ->
  (string, string) result

val run_tools :
  model:Model.capability -> store:Store.capability -> tools:tool_capability ->
  provider_model:string -> models_path:string ->
  on_text_delta:(string -> unit) ->
  on_tool_result:(string * string * Yojson.Basic.t option -> unit) ->
  id:string -> prompt:string -> max_turns:int ->
  (detailed_run, string) result
