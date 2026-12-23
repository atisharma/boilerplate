(** Run a command without a shell. Stdout, stderr, and stdin are
    redirected to files when requested and inherited otherwise. With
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
    before exec. *)
val run :
  ?stdin:string -> ?stdout:string -> ?stderr:string ->
  ?on_stdout:(string -> unit) -> ?env:(string * string) list ->
  string list -> (int, string) result
