(** File-backed search and fetch retention with retained-text views. *)

(** Cache root from OCAML_AGENT_SEARCH_CACHE, defaulting to ./search-cache. *)
val directory : unit -> (string, string) result

(** Create a cache directory and missing parents, rejecting non-directories. *)
val ensure_directory : string -> (unit, string) result

(** Retain search text and return its cache ID. *)
val save_search : query:string -> text:string -> (string, string) result

(** Retain at most 500000 bytes of fetch text. After each save, the internal
    prune_fetch_cache pass is best-effort and keeps the newest 64 fetch
    entries; search entries are not pruned. It uses lstat, skips symlinks and
    unreadable or malformed entries, and ignores removal failures. *)
val save_fetch : url:string -> text:string -> (string, string) result

(** Load a retained search by ID. *)
val load_search : id:string -> (string, string) result

(** Load a retained fetch by ID. *)
val load_fetch : id:string -> (string, string) result

(** Load either cache kind. Both kinds share one ID namespace; the stored
    kind selects the entry. *)
val load_retained : id:string -> (string, string) result

(** Return a UTF-8-safe slice. Negative offsets clamp to zero. [limit] of
    None or Some 0 means all text remaining after the offset. *)
val slice : text:string -> offset:int -> limit:int option -> string

(** Parse the retained find mode; the default is case-insensitive. *)
val case_insensitive_of_mode : string option -> (bool, string) result

(** Find a needle in the selected window. None and Some 0 select all text
    remaining after the offset; an empty needle returns [Content not found.].
    A match returns a window of at most 700 bytes around the hit. *)
val find :
  text:string -> needle:string -> case_insensitive:bool -> offset:int -> limit:int option ->
  string
