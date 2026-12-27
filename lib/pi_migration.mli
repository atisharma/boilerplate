(** Conversion of Pi JSONL session histories into boilerplate version-3 histories. *)

(** Convert parsed source entries into a JSONL document without writing files.

    [new_id] is the destination session id, [parent_session] is written as
    its parent, and [timestamp] is the destination header timestamp.
    [fallback_cwd] is used when the source header has no working directory.
    The optional [project] supplies project metadata; otherwise the project
    attachment and network policy are read from the environment.

    Version 1 input receives deterministic ids for entries without ids and
    has parent and reference fields rewritten. Versions 2 and 3 require
    existing entry ids and preserve entry bodies while replacing the header.
    Invalid source graphs, id collisions, and unsupported versions return
    errors. *)
val convert :
  ?project:Project.attachment ->
  new_id:string ->
  parent_session:string ->
  timestamp:string ->
  fallback_cwd:string ->
  Jsonl.value list ->
  (string, string) result
