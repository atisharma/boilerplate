(** Model-facing tool schemas and dispatch.

    Shell and file tools are confined by Sandbox. Relative-path checks are
    input validation, not the confinement boundary. *)

(** JSON schemas exposed to models. web_search numResults is bounded to
    1..20; recencyFilter is supported only for SearXNG. *)
val shell_schema : Yojson.Basic.t
val process_schema : Yojson.Basic.t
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
val todo_schema : Yojson.Basic.t
val memory_search_schema : Yojson.Basic.t
val session_list_schema : Yojson.Basic.t
val session_search_schema : Yojson.Basic.t
val session_read_schema : Yojson.Basic.t
val state_schema : Yojson.Basic.t
val compact_context_schema : Yojson.Basic.t

(** The default schema list. *)
val schemas : Yojson.Basic.t list

(** A replaceable tool schema and execution capability. The detailed executor
    receives the agent loop's store capability, whose run lock is already held. *)
type capability = {
  schemas : Yojson.Basic.t list;
  execute :
    session_dir:string -> id:string -> call:Model.tool_call ->
    (Tool.output, string) result;
  execute_detailed :
    store:Store.capability ->
    provider_model:string -> models_path:string -> session_dir:string -> id:string ->
    call:Model.tool_call ->
    (Tool.output * Yojson.Basic.t option, string) result;
  output_text : Tool.output -> string;
}

(** The default schemas and environment-configured dispatcher. *)
val default_capability : capability

(** Build a subagent capability restricted to the named tools. The child run
    lock is held when its executor receives [store]. *)
val subagent_capability :
  tools:string list -> (Agent_loop.tool_capability, string) result

(** Execute with an explicit model profile and registry. *)
val execute_with_models :
  provider_model:string -> models_path:string -> session_dir:string -> id:string ->
  call:Model.tool_call -> (Tool.output, string) result

(** Combined query entries retain first-seen order and carry a [fetches]
    object when at least one fetch was attempted for that query. The flat
    fetch-list entry point attributes a duplicate URL to the first query in
    execution order and an unattributed URL to the first item's query, or to
    the query argument when the item list is empty; execution paths use
    explicit query tags. *)
val combined_search_details :
  query:string -> (string * (Web.search_output, string) result) list ->
  Fetch.detailed_result list -> Yojson.Basic.t

(** Execute with explicit model configuration and optional detail metadata.
    Combined output over 16000 characters is offloaded to the session's results
    directory (read-only inside the sandbox) and replaced by a bounded excerpt
    notice. *)
val execute_with_models_detailed :
  provider_model:string -> models_path:string -> session_dir:string -> id:string ->
  call:Model.tool_call -> (Tool.output * Yojson.Basic.t option, string) result

(** Agent-loop variant using the supplied store's unlocked todo append. The
    caller must hold that store's session run lock. *)
val execute_with_models_detailed_with_store :
  store:Store.capability ->
  provider_model:string -> models_path:string -> session_dir:string -> id:string ->
  call:Model.tool_call -> (Tool.output * Yojson.Basic.t option, string) result

(** Execute using BOILERPLATE_MODEL and BOILERPLATE_MODELS defaults, with the
    same large-output offload contract as [execute_with_models_detailed]. *)
val execute :
  session_dir:string -> id:string -> call:Model.tool_call -> (Tool.output, string) result

(** Combine stdout and stderr and append a nonzero exit marker. This pure
    formatter does not perform large-output offload. *)
val output_text : Tool.output -> string
