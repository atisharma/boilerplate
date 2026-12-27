(** Resolution of read-only boilerplate documentation directories. *)

(** Relative name used for the documentation mount. *)
val mount_name : string

(** Absolute documentation directory made available by the sandbox. *)
val sandbox_mount : string

(** Relative path of the documentation index used in prompts. *)
val prompt_index : string

(** Resolve the documentation directory.

    A non-empty [BOILERPLATE_DOCS_DIR] selects an explicit directory and
    returns validation errors. Otherwise, [resolve] looks for a [docs]
    directory next to the executable. It returns [None] when no usable
    directory is available. A selected directory must be readable and contain
    a regular [index.md] file. *)
val resolve : unit -> (string option, string) result
