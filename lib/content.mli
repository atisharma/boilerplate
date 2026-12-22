val role : Yojson.Basic.t -> string option
val text : Yojson.Basic.t -> (string, string) result

(** Reasoning is kept separate from answer content. Malformed and empty
    reasoning fields are ignored. Redacted/opaque blocks are excluded from
    string reasoning and replay rather than flattened into plain text. *)
val is_thinking_block : Yojson.Basic.t -> bool
val first_nonempty_string_field : string list -> Yojson.Basic.t -> string option
val thinking_block_text : Yojson.Basic.t -> string option
val thinking_of_message : Yojson.Basic.t -> string option
val answer_content : Yojson.Basic.t -> Yojson.Basic.t
val answer_text : Yojson.Basic.t -> (string, string) result
val display_content : Yojson.Basic.t -> Yojson.Basic.t
val estimation_content : Yojson.Basic.t -> Yojson.Basic.t
