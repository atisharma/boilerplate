(** Content-block extraction, reasoning precedence, and safe display
    projections. Answer text excludes thinking blocks; display and estimate
    projections replace image payloads with bounded placeholders. *)

val role : Yojson.Basic.t -> string option

(** Extract text from a message object. Strings are returned directly; arrays
    are joined with blank lines. Malformed text, thinking, or image blocks are
    errors. *)
val text : Yojson.Basic.t -> (string, string) result

(** Return true for thinking, reasoning, and redacted-thinking block types. *)
val is_thinking_block : Yojson.Basic.t -> bool

(** Return the first non-empty string field in the supplied field order. *)
val first_nonempty_string_field : string list -> Yojson.Basic.t -> string option

(** Extract readable text from one thinking or reasoning block; redacted
    blocks return [None]. *)
val thinking_block_text : Yojson.Basic.t -> string option

(** Top-level [reasoning_content] or [reasoning] takes precedence over content
    blocks. Block text is concatenated in order; empty and malformed reasoning
    is ignored. Redacted/opaque blocks are excluded from string reasoning and
    replay rather than flattened into plain text. *)
val thinking_of_message : Yojson.Basic.t -> string option

(** Remove thinking, reasoning, and redacted blocks from array content;
    scalar content is returned unchanged. *)
val answer_content : Yojson.Basic.t -> Yojson.Basic.t

(** Extract answer text after [answer_content], excluding reasoning blocks. *)
val answer_text : Yojson.Basic.t -> (string, string) result
val display_content : Yojson.Basic.t -> Yojson.Basic.t
val estimation_content : Yojson.Basic.t -> Yojson.Basic.t
