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
  usage : Model.usage;
  model_calls : int;
}

type context_compacted = {
  entry_id : string;
  keep_user_turns : int;
  before_messages : int;
  after_messages : int;
}

val tool_result_summary : Model.tool_call -> Tool.output -> string option

val run_chat :
  model:Model.capability -> store:Store.capability -> id:string -> prompt:string ->
  (string, string) result

(** Capability-only chat variant: [Model.capability] has no effective metadata,
    so this path does not append a usage record. *)
val run_chat_with_system_prompt :
  system_prompt:string ->
  model:Model.capability -> store:Store.capability -> id:string -> prompt:string ->
  (string, string) result

val run_chat_with_metadata :
  metadata:Model_profile.metadata -> model:Model.capability -> store:Store.capability ->
  id:string -> prompt:string -> (string, string) result

val run_chat_with_system_prompt_and_metadata :
  system_prompt:string -> metadata:Model_profile.metadata ->
  model:Model.capability -> store:Store.capability -> id:string -> prompt:string ->
  (string, string) result

val run_tools_with_system_prompt_and_metadata :
  system_prompt:string -> metadata:Model_profile.metadata option ->
  model:Model.capability -> store:Store.capability -> tools:tool_capability ->
  provider_model:string -> models_path:string -> on_text_delta:(string -> unit) ->
  on_tool_result:(string * string * Yojson.Basic.t option * string option -> unit) ->
  id:string -> prompt:string -> max_turns:int -> (detailed_run, string) result

val run_tools_with_thinking_and_compaction_callbacks :
  on_thinking_delta:(string -> unit) -> on_context_compacted:(context_compacted -> unit) ->
  system_prompt:string -> metadata:Model_profile.metadata option ->
  model:Model.capability -> store:Store.capability -> tools:tool_capability ->
  provider_model:string -> models_path:string -> on_text_delta:(string -> unit) ->
  on_tool_result:(string * string * Yojson.Basic.t option * string option -> unit) ->
  id:string -> prompt:string -> max_turns:int -> (detailed_run, string) result

val run_tools_with_thinking_callback :
  on_thinking_delta:(string -> unit) -> system_prompt:string ->
  metadata:Model_profile.metadata option -> model:Model.capability ->
  store:Store.capability -> tools:tool_capability -> provider_model:string ->
  models_path:string -> on_text_delta:(string -> unit) ->
  on_tool_result:(string * string * Yojson.Basic.t option * string option -> unit) ->
  id:string -> prompt:string -> max_turns:int -> (detailed_run, string) result

val run_tools_with_system_prompt_and_metadata_and_compaction_callback :
  system_prompt:string -> metadata:Model_profile.metadata option ->
  model:Model.capability -> store:Store.capability -> tools:tool_capability ->
  provider_model:string -> models_path:string -> on_text_delta:(string -> unit) ->
  on_tool_result:(string * string * Yojson.Basic.t option * string option -> unit) ->
  on_context_compacted:(context_compacted -> unit) ->
  id:string -> prompt:string -> max_turns:int -> (detailed_run, string) result

val run_tools_with_metadata :
  metadata:Model_profile.metadata option -> model:Model.capability ->
  store:Store.capability -> tools:tool_capability -> provider_model:string ->
  models_path:string -> on_text_delta:(string -> unit) ->
  on_tool_result:(string * string * Yojson.Basic.t option * string option -> unit) ->
  id:string -> prompt:string -> max_turns:int -> (detailed_run, string) result

(** Capability-only tool variant: usage is appended without [model] metadata. *)
val run_tools_with_system_prompt :
  system_prompt:string ->
  model:Model.capability -> store:Store.capability -> tools:tool_capability ->
  provider_model:string -> models_path:string -> on_text_delta:(string -> unit) ->
  on_tool_result:(string * string * Yojson.Basic.t option * string option -> unit) ->
  id:string -> prompt:string -> max_turns:int -> (detailed_run, string) result

val run_tools :
  model:Model.capability -> store:Store.capability -> tools:tool_capability ->
  provider_model:string -> models_path:string ->
  on_text_delta:(string -> unit) ->
  on_tool_result:(string * string * Yojson.Basic.t option * string option -> unit) ->
  id:string -> prompt:string -> max_turns:int ->
  (detailed_run, string) result
