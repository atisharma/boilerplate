(** All-or-nothing Markdown projections of session entries. *)

(** Render the active path with a [# Session] header. Hidden
    [custom_message] entries with [display:false] are omitted without leaving
    extra separators. If any selected entry is malformed, return [Error] and no
    partial Markdown. *)
val render_markdown : Session.t -> (string, string) result

(** Render the selected context path with a [# Context] header. Hidden entries
    and malformed-entry behavior are the same as [render_markdown]. *)
val render_context : Session.t -> (string, string) result
