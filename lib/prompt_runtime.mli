(** Ephemeral system-prompt assembly from post-configuration environment values.

    [load] reads the three optional prompt settings and the skill catalogue at
    call time, producing four prompt sources. An explicitly
    configured replacement or append file that is missing, unreadable,
    non-regular, empty, or oversized is an error; a missing or unreadable context
    directory is also an error. Context directories contain all non-hidden
    regular files. Filenames containing a newline or carriage return are
    rejected. Filenames are sorted with [String.compare], and empty or
    whitespace-only files are skipped. Each prompt input has an independent 1 MiB
    read bound; there is no aggregate assembled-prompt size limit. Valid skills
    are appended as a stable name/description catalogue; an absent implicit
    [./skills] root is ignored, while an explicitly configured unreadable root
    is an error. Invalid-skill diagnostics are not included. The returned string
    is deterministic while the configured inputs are unchanged and is never
    written to session storage. *)

val base_prompt : string
val max_file_bytes : int
val load : unit -> (string, string) result
