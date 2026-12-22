val shell_schema : Yojson.Basic.t
val view_image_schema : Yojson.Basic.t
val web_search_schema : Yojson.Basic.t
val fetch_content_schema : Yojson.Basic.t
val subagent_schema : Yojson.Basic.t
val skill_list_schema : Yojson.Basic.t
val skill_read_schema : Yojson.Basic.t
val memory_read_schema : Yojson.Basic.t
val memory_write_schema : Yojson.Basic.t
val memory_edit_schema : Yojson.Basic.t
val memory_forget_schema : Yojson.Basic.t
val memory_delete_schema : Yojson.Basic.t
val scratchpad_schema : Yojson.Basic.t
val memory_search_schema : Yojson.Basic.t
val session_list_schema : Yojson.Basic.t
val session_search_schema : Yojson.Basic.t
val session_read_schema : Yojson.Basic.t
val compact_context_schema : Yojson.Basic.t
val schemas : Yojson.Basic.t list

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

val default_capability : capability

val subagent_capability :
  tools:string list -> (Agent_loop.tool_capability, string) result

val execute_with_models :
  provider_model:string -> models_path:string -> session_dir:string -> id:string ->
  call:Model.tool_call -> (Tool.output, string) result
(* Combined query entries retain first-seen order and carry a `fetches` object
   when at least one fetch was attempted for that query. The flat fetch-list
   entry point attributes a duplicate URL to the first query in execution
   order and an unattributed URL to the first item's query, or to the query
   argument when the item list is empty; execution paths use explicit query
   tags. *)
val combined_search_details :
  query:string -> (string * (Web.search_output, string) result) list ->
  Fetch.detailed_result list -> Yojson.Basic.t
val execute_with_models_detailed :
  provider_model:string -> models_path:string -> session_dir:string -> id:string ->
  call:Model.tool_call -> (Tool.output * Yojson.Basic.t option, string) result
val execute :
  session_dir:string -> id:string -> call:Model.tool_call -> (Tool.output, string) result
val output_text : Tool.output -> string
