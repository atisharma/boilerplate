(** Bounded JSONL reading, parsing, source locations, and encoding. *)

(** A raw line and its source position. [line] is 1-based and [offset] is
    the zero-based byte offset of the line in the file. [text] excludes the
    line-feed but retains any other bytes other than stripped tag-block
    characters. *)
type record = {
  text : string;
  line : int;
  offset : int;
}

(** A parsed JSON value with its original line text and source position. *)
type value = {
  json : Yojson.Basic.t;
  raw : string;
  line : int;
  offset : int;
}

(** Maximum accepted line length in bytes: 16 MiB. *)
val max_line_bytes : int

(** Read newline-terminated lines without parsing their contents. An
    unterminated final line or an overlong line is an error. *)
val read_file : string -> (record list, string) result

(** Read records, strip tag-block characters, and return their bounded report.
    Offsets in the report refer to the original file. *)
val read_file_with_report :
  string -> (record list * Hidden_unicode.report, string) result

(** Read and parse each non-blank line as JSON. Blank lines are skipped;
    parse errors include the source line and byte offset. *)
val parse_file : string -> (value list, string) result

(** Parse cleaned records and return the report for the original JSONL file. *)
val parse_file_with_report :
  string -> (value list * Hidden_unicode.report, string) result

(** Read and parse only the first non-blank JSONL value. Returns [None] for an
    empty file or a file containing only blank lines. *)
val parse_first : string -> (value option, string) result

(** Encode [json] as one cleaned JSONL line, including the trailing newline. *)
val encode : Yojson.Basic.t -> string
