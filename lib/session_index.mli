(** Persistent SQLite FTS5 session search index.

    The index is a rebuildable cache of one session directory, stored at
    [<session_dir>/.session-index/index.sqlite3]; the session directory must be
    writable. It covers rendered session entries and bounded text workspace
    artifacts. Queries use FTS5 BM25, optional UTC date bounds, the configured
    reranker, and a bounded recency boost. SQLite WAL permits concurrent
    readers during a refresh. *)

type refresh_status = Refreshed | Busy

type refresh_outcome = {
  status : refresh_status;
  diagnostics : string list;
  bounded : bool;
  unicode_diagnostics : string list;
}

val index_dir : session_dir:string -> (string, string) result
val db_path : session_dir:string -> (string, string) result

(** Tokenise a query into whitespace-separated lower-case terms. *)
val query_terms : string -> string list

(** Build an FTS5 MATCH expression for [or], [and], or [phrase] mode. OR and
    AND modes double-quote each term and join them with the corresponding
    operator; phrase mode double-quotes the complete term sequence. Embedded
    double quotes are doubled. Raises [Invalid_argument] on an invalid mode. *)
val fts_match_expr : string -> string list -> string

(** Parse an ISO 8601 UTC timestamp (date, optional time, fractional seconds,
    and optional [Z] or numeric offset) into Unix seconds. *)
val parse_utc_timestamp : string -> (float, string) result

(** Format Unix seconds as canonical ISO 8601 UTC with microsecond precision. *)
val format_utc_timestamp : float -> string

(** Bounded additive recency boost: [weight * 0.5^(age_days / half_life)].
    Future timestamps are clamped to age zero. *)
val recency_boost :
  now:float -> weight:float -> half_life_days:float -> ts:string -> float

(** Normalise raw FTS5 BM25 scores (negative, lower is better) to [0,1] by
    dividing [max 0 (-score)] by the top value. A non-positive top value maps
    every candidate to zero. *)
val normalize_bm25 : float list -> float list

(** Normalise reranker scores to [0,1]. Scores already in [0,1] are preserved;
    other finite scores are min-max normalised. All-equal scores map to zero. *)
val normalize_scores : float list -> float list

(** Build the reranker snippet: a header of at most 200 bytes containing the
    timestamp and label, plus an 800-byte window around the best query term. *)
val snippet_for :
  text:string -> terms:string list -> ts:string -> label:string -> string

(** Refresh changed sources incrementally. A fresh index is checked read-only
    and takes no write lock. [Busy] means a needed write lock could not be
    acquired within the configured busy timeout; the current database is left
    untouched. *)
val refresh : session_dir:string -> (refresh_outcome, string) result

(** Delete and rebuild the whole index from the current eligible sources. *)
val rebuild : session_dir:string -> (string, string) result

(** Search the session index. Supports [query], [mode] ([or] by default,
    [and], or [phrase]), [limit], [page], and optional UTC [since]/[until]
    bounds. Optional [session_id] accepts one id or a non-empty array of ids and
    restricts session entries and their workspace artifacts before counting and
    paging. Invalid modes and selector values return an error. Returns the normal
    tool output. *)
val search :
  session_dir:string -> Yojson.Basic.t -> (Tool.output, string) result
