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
