(** Derive deterministic default session ids from working directories. *)

val of_canonical_path : string -> string
(** [of_canonical_path path] returns an ASCII session id containing a readable
    lowercase slug of [path] (at most 80 characters) and an 8-character hex
    digest of the exact path. *)

val of_directory : string -> (string, string) result
(** Canonicalize an existing directory with [Project.canonical_directory] and
    derive its session id. Fails for missing directories, non-directories, and
    canonicalization errors. *)
