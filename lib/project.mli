(** Canonical project attachment selected through the process environment. *)

type attachment = {
  directory : string;
  read_only : bool;
  default : bool;
}

(** Resolve an existing project directory and reject the filesystem root. *)
val canonical_directory : string -> (string, string) result

(** Parse the read-only environment spelling. Empty, false, and 0 select
    read-write; true and 1 select read-only. Matching ignores case and surrounding
    whitespace. *)
val parse_read_only : string -> (bool, string) result

(** Read and canonicalize the project environment. An absent or empty directory
    means no attachment. Read-only defaults to false. Invalid read-only values
    are errors even when no project directory is present. The internal
    [OCAML_AGENT_PROJECT_DEFAULT] marker sets [attachment.default] for child
    processes; CLI explicit/config attachments reset it to false. *)
val of_env : unit -> (attachment option, string) result

(** [path_within root path] is true when canonical [path] equals [root] or is a
    descendant of it. *)
val path_within : string -> string -> bool

(** Canonicalize the attachment and require the session directory to be outside
    it. Equal paths are always rejected; a project ancestor of the session
    directory is rejected unless [attachment.default] marks the CLI's
    invocation-directory default, in which case the session directory is
    masked from sandbox and host-side project reads/writes. Project descendants
    of the session directory are allowed. The session canonicalization permits
    filesystem root, unlike project canonicalization. *)
val validate_session_dir :
  attachment -> session_dir:string -> (unit, string) result

(** Store [attachment.directory], the normalized read-only mode, and the default
    marker in the process environment for child processes. The supplied
    directory is expected to have been canonicalized by [canonical_directory] or
    [of_env]. *)
val set_env : attachment -> unit
