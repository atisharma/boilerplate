(** Small JSON, bounded-file, process-setting, and executable helpers.
    Expected file I/O and validation failures are returned as [Error]. The
    exception cases are called out on the affected operations. *)

val field : string -> Yojson.Basic.t -> Yojson.Basic.t option
val string_field : string -> Yojson.Basic.t -> string option

(** Count lines in a string: empty input has zero lines; otherwise count
    newline characters and add one for a final unterminated line. *)
val line_count : string -> int

(** UTF-8 code-point helpers with boundary-safe clipping. [clip_utf8 text limit]
    appends an ellipsis when [text] exceeds [limit] code points. *)
val utf8_length : string -> int
val utf8_prefix : string -> int -> string
val utf8_suffix : string -> int -> string
val clip_utf8 : string -> int -> string

(** Read a whole file, optionally rejecting it above [max_bytes] before
    reading. [max_message] overrides the default size diagnostic. *)
val read_text :
  ?max_bytes:int -> ?max_message:string -> string -> (string, string) result

(** Write and close a text file, then optionally apply [chmod]. Writes are
    not atomic: an error can leave partial or complete contents. File I/O
    [Sys_error] is returned as [Error]; [Unix.chmod] failures propagate as
    [Unix.Unix_error] after the contents were written. *)
val write_text : ?chmod:int -> string -> string -> (unit, string) result
val temp_file : string -> string -> (string, string) result

(** Read a positive integer timeout in seconds from [env], or return
    [default] when the variable is absent. *)
val timeout_seconds : env:string -> default:int -> (int, string) result

(** Build a non-interactive bash command with profiles, rc files, and
    [BASH_ENV] disabled. *)
val bash_argv : string -> string list

(** Require an absolute existing regular executable and check execute
    permission. The original path is returned, not its canonical target.
    Resolution and access errors are returned as [Error]; an [lstat] failure
    during the regular-file check can propagate as [Unix.Unix_error]. *)
val validate_executable : label:string -> string -> (string, string) result
