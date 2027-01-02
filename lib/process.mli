(** Run a command without a shell. Stdout and stderr are redirected to files
    when requested and inherited otherwise. Stdin defaults to /dev/null; pass
    [stdin] to provide input explicitly. With
    [on_stdout], stdout is connected to a pipe and each chunk is passed to
    the callback while the command runs; a stdout file and [on_stdout]
    cannot be combined. The result is the child exit code, or 255 when it
    is signaled, matching [Sys.command]. Callers that need a timeout pass
    GNU timeout as the first argv entries. A requested cancellation reaps
    the active child tree and returns [Error Cancel.cancellation_message].

    Descriptors are not forced close-on-exec. Descendants can therefore
    keep inherited streams or the stdout pipe open, delaying EOF and the
    callback drain until every writer exits. Expected launch, I/O, and
    wait failures are returned as [Error]; callback exceptions are also
    converted to [Error]. Other exceptions propagate. *)

(** [env] overrides named environment entries for the child. When it overrides
    [PATH], a bare executable name in [argv] is resolved against that [PATH]
    before exec. [exclude_env] removes named entries from the inherited
    environment before [env] overrides are applied. *)
val run :
  ?stdin:string -> ?stdout:string -> ?stderr:string ->
  ?on_stdout:(string -> unit) -> ?env:(string * string) list ->
  ?exclude_env:string list -> string list -> (int, string) result

(** A detached child with nonblocking captured output descriptors. Stdin
    defaults to /dev/null. The child leads an isolated process group and is not
    registered with prompt-wide cancellation. The caller must close both
    streams and reap it. *)
type child

val start_captured :
  ?stdin:string -> ?env:(string * string) list -> ?exclude_env:string list ->
  string list -> (child, string) result

val child_pid : child -> int
val stdout_fd : child -> Unix.file_descr option
val stderr_fd : child -> Unix.file_descr option
val close_stdout : child -> unit
val close_stderr : child -> unit

(** Reap a detached child. [wait_nonblocking] returns [None] while it is
    running and [Some exit_code] after it exits. *)
val wait_nonblocking : child -> (int option, string) result
val wait : child -> (int, string) result
