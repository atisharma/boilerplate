(** Read-only discovery of skills and bounded memory files below a canonical root. *)

(** List immediate child directories of [root], including symlinks to
    directories, containing a regular [SKILL.md] file. The file must resolve
    within the resolved skill directory. Names are returned in sorted order. *)
val list_skills : root:string -> (string list, string) result

(** Read the [SKILL.md] file for [name] below [root]. Invalid names, missing
    files, files outside the resolved skill directory, and files larger than
    16 MiB are reported as errors. Skill-directory symlinks are followed. *)
val read_skill : root:string -> name:string -> (string, string) result

(** Read a regular file at [relative_path] below [root]. The path must be
    relative and contain no [..] components; resolved paths must remain
    below the root. Files larger than 16 MiB are rejected. *)
val read_memory : root:string -> relative_path:string -> (string, string) result
