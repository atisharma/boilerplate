(** Offline LaTeX-to-Unicode fallback for the full-screen client.

    The module performs no I/O and does not invoke a TeX engine. It supports
    plain groups and scripts, common symbols, fractions, square roots,
    text-style groups, spacing commands, and display row separators.
    Environments, delimiter pairs, accents, optional root arguments, and unknown
    commands are outside the subset; their math source is preserved verbatim.

    Callers MUST sanitise terminal control characters and malformed UTF-8
    before calling any function in this module. Input bytes are otherwise
    preserved; this module does not perform terminal sanitisation. Nested
    group parsing is capped at 64 levels, and deeper input falls back to
    source text. *)

type math_segment = {
  source : string;
  rendered : string;
  display : bool;
}

type segment =
  | Text of string
  | Math of math_segment

(** [segment_at text index] recognises one math delimiter at [index].  It
    returns the segment and its byte length.  Invalid or unclosed delimiters
    are returned as [Text] so callers can preserve the source verbatim. *)
val segment_at : string -> int -> (segment * int) option

(** [segments text] splits text into source text and rendered math segments.
    Inline code spans and fenced code blocks remain source text. *)
val segments : string -> segment list

(** [render_inline_opt body] translates a math body without its delimiters,
    or returns [None] when the input is malformed, has unbalanced groups, or
    uses a construct outside the supported subset. *)
val render_inline_opt : string -> string option

(** [render_inline body] translates a math body without its delimiters.
    Malformed or unsupported input is returned unchanged. *)
val render_inline : string -> string

(** [render_display_opt body] translates a display-math body, returning [None]
    when the input is malformed, has unbalanced groups, or uses a construct
    outside the supported subset. *)
val render_display_opt : string -> string option

(** [render_display body] translates a display-math body without its
    delimiters. Row separators may produce newlines. Malformed or unsupported
    input is returned unchanged. *)
val render_display : string -> string

(** [render text] replaces recognised math delimiters in [text] and leaves
    code and malformed source unchanged. *)
val render : string -> string
