val shell_schema : Yojson.Basic.t
val web_search_schema : Yojson.Basic.t
val fetch_content_schema : Yojson.Basic.t
val get_search_results_schema : Yojson.Basic.t
val get_search_content_schema : Yojson.Basic.t
val subagent_schema : Yojson.Basic.t
val schemas : Yojson.Basic.t list
val execute_with_models :
  provider_model:string -> models_path:string -> session_dir:string -> id:string ->
  call:Model.tool_call -> (Tool.output, string) result
val combined_search_details :
  query:string -> (string * (Web.search_output, string) result) list ->
  Fetch.detailed_result list -> Yojson.Basic.t
val execute_with_models_detailed :
  provider_model:string -> models_path:string -> session_dir:string -> id:string ->
  call:Model.tool_call -> (Tool.output * Yojson.Basic.t option, string) result
val execute :
  session_dir:string -> id:string -> call:Model.tool_call -> (Tool.output, string) result
val output_text : Tool.output -> string
