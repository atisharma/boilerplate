(** High-level model and tool runners. Expected configuration, model, and store
    failures use [Error]. Tool-run wrappers also convert raised exceptions to
    [Error]; chat variants may propagate exceptions. A [detailed_run] can carry
    a run-level [error] with no reply after model calls, including a failed
    usage append. *)

val run :
  session_dir:string -> id:string -> provider_model:string -> models_path:string -> prompt:string ->
  (string, string) result

val run_selected :
  profile:string option -> thinking:string option -> session_dir:string -> id:string ->
  provider_model:string -> models_path:string -> prompt:string -> (string, string) result

val run_selected_with_system_prompt :
  system_prompt:string -> profile:string option -> thinking:string option ->
  session_dir:string -> id:string -> provider_model:string -> models_path:string ->
  prompt:string -> (string, string) result

val run_with_system_prompt :
  system_prompt:string ->
  session_dir:string -> id:string -> provider_model:string -> models_path:string -> prompt:string ->
  (string, string) result

val run_with_capability :
  capability:Model.capability -> session_dir:string -> id:string -> prompt:string ->
  (string, string) result

(** Capability-based variants receive an already constructed [Model.capability],
    which has no effective profile/thinking metadata. Capability chat writes no
    usage record; capability tool variants write usage without a [model]
    metadata field. Provider-model, RPC, CLI, and subagent paths remain
    metadata-aware. *)
val run_with_capability_with_system_prompt :
  system_prompt:string ->
  capability:Model.capability -> session_dir:string -> id:string -> prompt:string ->
  (string, string) result

val run_tools :
  session_dir:string -> id:string -> provider_model:string -> models_path:string -> prompt:string ->
  (string, string) result

val run_tools_with_system_prompt :
  system_prompt:string ->
  session_dir:string -> id:string -> provider_model:string -> models_path:string -> prompt:string ->
  (string, string) result

type detailed_run = Agent_loop.detailed_run = {
  reply : string option;
  tool_results : (string * string * Yojson.Basic.t option) list;
  error : string option;
  usage : Model.usage;
  model_calls : int;
}

val run_tools_with_options :
  profile:string option -> thinking:string option ->
  on_text_delta:(string -> unit) ->
  on_tool_result:(string * string * Yojson.Basic.t option * string option -> unit) ->
  session_dir:string -> id:string -> provider_model:string -> models_path:string -> prompt:string ->
  (detailed_run, string) result

val run_tools_with_options_and_system_prompt :
  system_prompt:string -> profile:string option -> thinking:string option ->
  on_text_delta:(string -> unit) ->
  on_tool_result:(string * string * Yojson.Basic.t option * string option -> unit) ->
  session_dir:string -> id:string -> provider_model:string -> models_path:string -> prompt:string ->
  (detailed_run, string) result

val run_tools_with_thinking_and_compaction_callbacks_and_system_prompt :
  on_thinking_delta:(string -> unit) ->
  on_context_compacted:(Agent_loop.context_compacted -> unit) ->
  system_prompt:string -> profile:string option -> thinking:string option ->
  on_text_delta:(string -> unit) ->
  on_tool_result:(string * string * Yojson.Basic.t option * string option -> unit) ->
  session_dir:string -> id:string -> provider_model:string -> models_path:string ->
  prompt:string -> (detailed_run, string) result

val run_tools_with_thinking_and_compaction_callbacks_and_system_prompt_content :
  on_thinking_delta:(string -> unit) ->
  on_context_compacted:(Agent_loop.context_compacted -> unit) ->
  system_prompt:string -> profile:string option -> thinking:string option ->
  on_text_delta:(string -> unit) ->
  on_tool_result:(string * string * Yojson.Basic.t option * string option -> unit) ->
  session_dir:string -> id:string -> provider_model:string -> models_path:string ->
  prompt_content:Yojson.Basic.t -> (detailed_run, string) result

val run_tools_with_thinking_and_compaction_callbacks_and_system_prompt_content_and_queue_drain :
  drain_queues:Agent_loop.queue_drain ->
  on_thinking_delta:(string -> unit) ->
  on_context_compacted:(Agent_loop.context_compacted -> unit) ->
  system_prompt:string -> profile:string option -> thinking:string option ->
  on_text_delta:(string -> unit) ->
  on_tool_result:(string * string * Yojson.Basic.t option * string option -> unit) ->
  on_tool_call:(string * string * string * float option -> unit) ->
  session_dir:string -> id:string -> provider_model:string -> models_path:string ->
  prompt_content:Yojson.Basic.t -> (detailed_run, string) result

val run_tools_with_thinking_callback_and_system_prompt :
  on_thinking_delta:(string -> unit) -> system_prompt:string ->
  profile:string option -> thinking:string option -> on_text_delta:(string -> unit) ->
  on_tool_result:(string * string * Yojson.Basic.t option * string option -> unit) ->
  session_dir:string -> id:string -> provider_model:string -> models_path:string ->
  prompt:string -> (detailed_run, string) result
val run_tools_with_options_and_system_prompt_and_compaction_callback :
  system_prompt:string -> profile:string option -> thinking:string option ->
  on_context_compacted:(Agent_loop.context_compacted -> unit) ->
  on_text_delta:(string -> unit) ->
  on_tool_result:(string * string * Yojson.Basic.t option * string option -> unit) ->
  session_dir:string -> id:string -> provider_model:string -> models_path:string -> prompt:string ->
  (detailed_run, string) result

val run_tools_detailed_with_options :
  profile:string option -> thinking:string option -> session_dir:string -> id:string ->
  provider_model:string -> models_path:string -> prompt:string ->
  (detailed_run, string) result

val run_tools_detailed_with_options_and_system_prompt :
  system_prompt:string -> profile:string option -> thinking:string option ->
  session_dir:string -> id:string -> provider_model:string -> models_path:string ->
  prompt:string -> (detailed_run, string) result

val run_tools_with_callback :
  on_text_delta:(string -> unit) ->
  on_tool_result:(string * string * Yojson.Basic.t option * string option -> unit) ->
  session_dir:string -> id:string -> provider_model:string -> models_path:string -> prompt:string ->
  (detailed_run, string) result

val run_tools_with_callback_with_system_prompt :
  system_prompt:string ->
  on_text_delta:(string -> unit) ->
  on_tool_result:(string * string * Yojson.Basic.t option * string option -> unit) ->
  session_dir:string -> id:string -> provider_model:string -> models_path:string -> prompt:string ->
  (detailed_run, string) result

val run_tools_with_capability_and_callback :
  capability:Model.capability ->
  on_text_delta:(string -> unit) ->
  on_tool_result:(string * string * Yojson.Basic.t option * string option -> unit) ->
  session_dir:string -> id:string -> provider_model:string -> models_path:string -> prompt:string ->
  (detailed_run, string) result

(** Capability tool variants write usage without effective model metadata. *)
val run_tools_with_capability_and_callback_with_system_prompt :
  system_prompt:string ->
  capability:Model.capability ->
  on_text_delta:(string -> unit) ->
  on_tool_result:(string * string * Yojson.Basic.t option * string option -> unit) ->
  session_dir:string -> id:string -> provider_model:string -> models_path:string -> prompt:string ->
  (detailed_run, string) result

val run_tools_with_capabilities_and_callback :
  model_capability:Model.capability ->
  tools:Tools.capability ->
  on_text_delta:(string -> unit) ->
  on_tool_result:(string * string * Yojson.Basic.t option * string option -> unit) ->
  session_dir:string -> id:string -> provider_model:string -> models_path:string -> prompt:string ->
  (detailed_run, string) result

(** Capability tool variants write usage without effective model metadata. *)
val run_tools_with_capabilities_and_callback_with_system_prompt :
  system_prompt:string ->
  model_capability:Model.capability ->
  tools:Tools.capability ->
  on_text_delta:(string -> unit) ->
  on_tool_result:(string * string * Yojson.Basic.t option * string option -> unit) ->
  session_dir:string -> id:string -> provider_model:string -> models_path:string -> prompt:string ->
  (detailed_run, string) result

val run_tools_detailed :
  session_dir:string -> id:string -> provider_model:string -> models_path:string -> prompt:string ->
  (detailed_run, string) result

val run_tools_detailed_with_system_prompt :
  system_prompt:string ->
  session_dir:string -> id:string -> provider_model:string -> models_path:string -> prompt:string ->
  (detailed_run, string) result
