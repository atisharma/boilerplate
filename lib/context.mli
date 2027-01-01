(** Projection of durable session entries into model-visible messages.
    Regular message entries require string or array content; a missing content
    field defaults to an empty string for system roles and an empty array
    otherwise. A missing or non-string role is an error, and unknown entry
    kinds are ignored. Custom messages retain arbitrary non-image JSON for
    durable projection; model request validation separately requires string
    or array content. Compaction and branch summaries become user messages. *)

type message = {
  role : string;
  content : Yojson.Basic.t;
  tool_call_id : string option;
  tool_name : string option;
  tool_calls : Yojson.Basic.t list;
  details : Yojson.Basic.t option;
  thinking : string option;
}

(** Return messages from [Session.context_entries]. Thinking is extracted only
    for assistant messages; image and content validation is performed during
    projection. *)
val messages : Session.t -> (message list, string) result

(** As [messages], but also return the session's hidden-Unicode report. When
    no source report was supplied, include findings from projected fields. *)
val messages_with_report :
  Session.t -> (message list * Hidden_unicode.report, string) result

(** Reduce tool-result content before the retained recent user turns while
    leaving all other messages and every metadata field unchanged. The boundary
    is the first of the last [keep_recent_turns] user messages; those turns and
    everything after them stay verbatim. If fewer user messages exist, the first
    user message is the boundary; with no user messages, all tool results are
    eligible. Zero or a negative count compacts all tool results. Summaries use
    [details.summary] when it is a non-empty string,
    otherwise the tool name and first content line, and are at most 300
    UTF-8-safe characters. This projection does not change [messages] or durable
    session entries. *)
val compact_old_tool_results :
  keep_recent_turns:int -> message list -> message list
