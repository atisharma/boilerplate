(** Detection and removal of invisible Unicode prompt-injection characters.

    Only the Unicode tag block U+E0000-U+E007F is removed. Other invisible
    classes are reported and preserved. Reports contain code points, classes,
    counts, and byte offsets, never the decoded source text. Each finding has
    a coordinate label so combined reports do not mix unrelated offset systems.
    At most [max_findings] findings are retained; class counts remain total. *)

type finding_class =
  | Tag_block
  | Zero_width
  | Bidi
  | Soft_hyphen
  | Bom
  | Control

type finding = {
  class_ : finding_class;
  code_point : int;
  offset : int;
  coordinate : string;
}

type report = {
  findings : finding list;
  reversed_findings : finding list;
  class_counts : (finding_class * int) list;
  coordinate_counts : (string * finding_class * int) list;
}

val max_findings : int
val empty : report

(** Clean text, replacing invalid UTF-8 bytes with U+FFFD. *)
val clean : ?coordinate:string -> string -> string * report

(** Clean a byte range while retaining original-file offsets. Invalid bytes and
    partial UTF-8 sequences at range edges are replaced with U+FFFD. Tag-block
    sequences overlapping either range edge are removed as a whole. *)
val clean_range :
  ?coordinate:string -> string -> offset:int -> limit:int -> string * report
val strip : string -> string
val clean_json : Yojson.Basic.t -> Yojson.Basic.t * report

(** Clean tool output streams and return their combined report. *)
val clean_tool_output_with_report : Tool.output -> Tool.output * report

(** Clean tool output streams and append the report to [stderr]. *)
val clean_tool_output : Tool.output -> Tool.output

(** Clean tool output and append both its report and [report] to [stderr]. *)
val with_hidden_report : report -> Tool.output -> Tool.output

(** Clean an error and append its report and [report] to the diagnostic. *)
val hidden_error : report -> string -> string

val combine : report -> report -> report

(** Combine the raw-line and decoded-field reports for one valid JSONL source.
    Decoded fields supply warn-only findings, including escaped characters;
    raw tag-block findings are retained because raw cleaning removes them
    before JSON decoding. *)
val combine_json : report -> report -> report
val offset_report : ?coordinate:string -> int -> report -> report
val summary : report -> string
val append_summary : string -> report -> string
