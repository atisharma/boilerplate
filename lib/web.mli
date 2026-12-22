(** Web search providers, result formatting, retention, and routing.

    Result limits are 1..20 and default to 5. Recency filters apply only to
    SearXNG. Invalid domain-filter entries are dropped; if no valid include
    or exclude remains, filtering is disabled. Automatic routing is
    first-provider-with-results-wins and returns provider errors. Each provider
    applies the result limit first; [all] then deduplicates URLs and applies
    the same limit globally.
    Provider credentials are kept in mode-0600 curl config files rather than
    argv; Mojeek API keys are percent-encoded in the request URL.

    Attempt statistics use process-local, non-reentrant state. Callers must
    serialize nested or concurrent searches. *)

(** True for HTTP(S) URLs with a host, valid port, and no userinfo. Newline,
    carriage return, NUL, and space are rejected explicitly; Uri parsing
    determines the handling of other characters. *)
val valid_http_scheme : string -> bool

(** Validate a URL path and its optional authority port. *)
val valid_port : string -> bool

(** Maximum rendered search output size in bytes. *)
val max_output_bytes : int

(** Truncate to a byte limit without splitting a UTF-8 sequence. *)
val truncate : string -> int -> string

(** Restore every missing original handle within max_output_bytes. Raises
    Invalid_argument when the handles alone cannot fit in that budget. *)
val ensure_search_handle : original:string -> string -> string * bool

(** Resolve OCAML_AGENT_SEARCH_URL, then SEARXNG_URL, to an HTTP(S) search
    endpoint. Query strings, fragments, userinfo, and invalid ports are
    rejected; a missing /search suffix is appended. *)
val endpoint : unit -> (string, string) result

(** SearXNG recency values: day, week, month, or year. *)
val valid_recency_filter : string -> bool

(** A formatted search and its retained-result metadata. [has_results] is
    true exactly when [result_count] is positive and [results] is nonempty. *)
type search_output = {
  output : Tool.output;
  has_results : bool;
  result_count : int;
  results : Rerank.result list;
  notes : string list;
  search_id : string option;
  winner : string option;
  providers : string list;
}

(** Apply include and exclude domain filters to a URL. Invalid filter entries
    are ignored; an empty effective filter allows every URL. *)
val domain_filter_allows : string list -> string -> bool

(** Add site include and exclude terms to a SearXNG query. Invalid entries
    are dropped; None leaves the query unchanged. *)
val domain_filter_query : query:string -> string list option -> string

(** JSON metadata for a search. [responseId] reflects [search_id] and may be
    null; no Search ID is guaranteed. *)
val search_details : query:string -> search_output -> Yojson.Basic.t

(** JSON for one query item. *)
val search_item_details : query:string -> search_output -> Yojson.Basic.t

(** JSON for one ranked result. *)
val result_details : Rerank.result -> Yojson.Basic.t

(** Search metadata with an optional retained fetch ID. *)
val search_details_with_fetch :
  query:string -> fetch_id:string option -> search_output -> Yojson.Basic.t

(** Execute the automatic provider chain. *)
val execute : query:string -> (Tool.output, string) result
val execute_detailed : query:string -> (search_output, string) result

(** Execute with an explicit result limit in 1..20. *)
val execute_detailed_with_limit :
  result_limit:int -> query:string -> (search_output, string) result

(** Execute with domain filtering. *)
val execute_detailed_filtered :
  domain_filter:string list option -> query:string -> (search_output, string) result
val execute_detailed_filtered_with_limit :
  result_limit:int -> domain_filter:string list option -> query:string ->
  (search_output, string) result
val execute_with_limit :
  result_limit:int -> query:string -> (Tool.output, string) result

(** Execute one named provider, or [auto] and [all] as described above. *)
val execute_provider :
  provider:string -> query:string -> (Tool.output, string) result
val execute_provider_with_limit :
  provider:string -> result_limit:int -> query:string -> (Tool.output, string) result
val execute_provider_detailed :
  provider:string -> query:string -> (search_output, string) result
val execute_provider_detailed_with_limit :
  provider:string -> result_limit:int -> query:string -> (search_output, string) result
val execute_provider_detailed_filtered :
  provider:string -> domain_filter:string list option -> query:string ->
  (search_output, string) result
val execute_provider_detailed_filtered_with_limit :
  provider:string -> result_limit:int -> domain_filter:string list option -> query:string ->
  (search_output, string) result

(** Execute SearXNG with optional recency filtering. *)
val execute_searxng_detailed :
  domain_filter:string list option -> recency_filter:string option -> query:string ->
  (search_output, string) result
val execute_searxng_detailed_with_recency :
  result_limit:int -> domain_filter:string list option -> recency_filter:string option ->
  query:string -> (search_output, string) result

(** Execute multiple queries or providers. Combined outputs have exit code 0
    when any item succeeds and 1 when none succeeds. *)
val execute_queries : queries:string list -> (Tool.output, string) result
val execute_queries_with_limit :
  result_limit:int -> queries:string list -> (Tool.output, string) result
val execute_provider_queries :
  provider:string -> queries:string list -> (Tool.output, string) result
val execute_provider_queries_with_limit :
  provider:string -> result_limit:int -> queries:string list ->
  (Tool.output, string) result
val execute_providers :
  providers:string list -> query:string -> (Tool.output, string) result
val execute_providers_with_limit :
  providers:string list -> result_limit:int -> query:string ->
  (Tool.output, string) result
val execute_providers_queries :
  providers:string list -> queries:string list -> (Tool.output, string) result
val execute_providers_queries_with_limit :
  providers:string list -> result_limit:int -> queries:string list ->
  (Tool.output, string) result
