val valid_http_scheme : string -> bool
val valid_port : string -> bool
val max_output_bytes : int
val truncate : string -> int -> string
(* Restore every missing original handle within max_output_bytes. Raises
   Invalid_argument when the handles alone cannot fit in that budget. *)
val ensure_search_handle : original:string -> string -> string * bool
val endpoint : unit -> (string, string) result
val valid_recency_filter : string -> bool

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

val domain_filter_allows : string list -> string -> bool
val domain_filter_query : query:string -> string list option -> string
val search_details : query:string -> search_output -> Yojson.Basic.t
val search_item_details : query:string -> search_output -> Yojson.Basic.t
val result_details : Rerank.result -> Yojson.Basic.t
val search_details_with_fetch :
  query:string -> fetch_id:string option -> search_output -> Yojson.Basic.t

val execute : query:string -> (Tool.output, string) result
val execute_detailed : query:string -> (search_output, string) result
val execute_detailed_with_limit :
  result_limit:int -> query:string -> (search_output, string) result
val execute_detailed_filtered :
  domain_filter:string list option -> query:string -> (search_output, string) result
val execute_detailed_filtered_with_limit :
  result_limit:int -> domain_filter:string list option -> query:string ->
  (search_output, string) result
val execute_with_limit :
  result_limit:int -> query:string -> (Tool.output, string) result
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
val execute_searxng_detailed :
  domain_filter:string list option -> recency_filter:string option -> query:string ->
  (search_output, string) result
val execute_searxng_detailed_with_recency :
  result_limit:int -> domain_filter:string list option -> recency_filter:string option ->
  query:string -> (search_output, string) result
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
