(** Agent-loop orchestration for durable turns, tool execution, compaction,
    usage records, and queued user content. The store run lock covers model
    calls, tool execution, queue delivery, and unlocked appends. *)

type tool_capability = {
  schemas : Yojson.Basic.t list;
  execute_detailed :
    store:Store.capability ->
    provider_model:string -> models_path:string -> session_dir:string -> id:string ->
    call:Model.tool_call ->
    (Tool.output * Yojson.Basic.t option, string) result;
  output_text : Tool.output -> string;
}

(** A completed or failed tool run. [reply] is [None] when [error] is set;
    usage-append failure is returned in this record rather than as an outer
    [Error], and suppresses the reply even if a turn was already durable. *)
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

(** Drain queued user content and persist each item through [append]. The
    callback returns whether it delivered anything. [include_follow_up] is
    false after tool calls and true after an assistant response without tool
    calls. When [final_turn] is true, the callback checks for queued work without
    delivering it and closes acceptance; [true] means another model turn is
    required and the caller must report the max-turn error. The RPC implementation
    closes acceptance when a final empty drain occurs, preventing a message from
    being accepted after the last drain. *)
type queue_drain =
  include_follow_up:bool ->
  final_turn:bool ->
  append:(Yojson.Basic.t -> (unit, string) result) ->
  unit -> (bool, string) result

val tool_call_summary : Model.tool_call -> string option

(** [details] supplies original tool metadata, including the full skill count
    when a large catalogue exceeds the inline output threshold. *)
val tool_result_summary :
  ?details:Yojson.Basic.t -> ?elapsed_seconds:float -> Model.tool_call ->
  Tool.output -> string option

val estimate_tokens : Context.message list -> int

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

(** Append the turn before its usage record. If usage append fails, return
    [Error] and do not surface the reply; the already-appended turn remains. *)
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

val run_tools_with_thinking_and_compaction_callbacks_content :
  on_thinking_delta:(string -> unit) -> on_context_compacted:(context_compacted -> unit) ->
  system_prompt:string -> metadata:Model_profile.metadata option ->
  model:Model.capability -> store:Store.capability -> tools:tool_capability ->
  provider_model:string -> models_path:string -> on_text_delta:(string -> unit) ->
  on_tool_result:(string * string * Yojson.Basic.t option * string option -> unit) ->
  id:string -> prompt_content:Yojson.Basic.t -> max_turns:int ->
  (detailed_run, string) result

(** On the last allowed turn, [drain_queues] probes without delivery. Pending
    work produces the max-turn error before the response is persisted; an empty
    probe closes acceptance and preserves the successful response. *)
val run_tools_with_thinking_and_compaction_callbacks_content_and_queue_drain :
  drain_queues:queue_drain ->
  on_thinking_delta:(string -> unit) -> on_context_compacted:(context_compacted -> unit) ->
  system_prompt:string -> metadata:Model_profile.metadata option ->
  model:Model.capability -> store:Store.capability -> tools:tool_capability ->
  provider_model:string -> models_path:string -> on_text_delta:(string -> unit) ->
  on_tool_result:(string * string * Yojson.Basic.t option * string option -> unit) ->
  on_tool_call:(string * string * string * float option -> unit) ->
  id:string -> prompt_content:Yojson.Basic.t -> max_turns:int ->
  (detailed_run, string) result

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
