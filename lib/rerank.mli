(** Rank search results through a configured HTTP endpoint. *)

(** A search result and its original zero-based input position. *)
type result = {
  title : string;
  url : string;
  content : string;
  score : float;
  position : int;
}

(** Remove results with duplicate URLs, preserving the first occurrence and
    input order. *)
val dedup : result list -> result list

(** Ranking result for plain document strings. [Disabled] means no endpoint is
    configured; [Ranked] contains one finite score per input document, in input
    order. Scores are raw endpoint values and may fall outside [0,1]. *)
type rank_result = Disabled | Ranked of float list

(** Rank plain documents in one endpoint request. An unset or empty
    [BOILERPLATE_RERANK_URL] returns [Ok Disabled] without an HTTP request.
    Missing, duplicate, out-of-range, or non-finite scores are errors; partial
    score responses are never returned. *)
val rank_documents :
  query:string -> string list -> (rank_result, string) Stdlib.result

(** Rank deduplicated results. A non-empty [BOILERPLATE_RERANK_URL] selects
    the HTTP endpoint; an unset or empty endpoint preserves input order without
    reranking. Cohere/vLLM and DeepInfra request/response shapes are selected by
    [BOILERPLATE_RERANK_FORMAT] ([auto], [cohere], or [deepinfra]); [auto]
    uses DeepInfra for [deepinfra.com] hosts or [/v1/inference/] paths and
    Cohere otherwise. Endpoint failures are returned explicitly.

    [BOILERPLATE_RERANK_MODEL] / [rerank] endpoint_model supplies the optional
    requested Cohere/vLLM model. CURL is trusted operator configuration,
    validated as an absolute existing executable, and is not sandboxed by this
    module. *)
val rank : query:string -> result list -> (result list, string) Stdlib.result

(** Report reranker configuration without making an HTTP request or exposing
    the API key. [enabled] means a non-empty endpoint is configured.
    [validity] is [disabled] when the endpoint is unset or empty, [valid]
    when endpoint/format/model/timeout configuration passes the same local
    checks used by [rank], and [invalid] otherwise. Endpoint is omitted when no
    endpoint is configured or when validation fails, so invalid URLs cannot
    expose userinfo or credential-bearing components. [configuredFormat] and
    [effectiveFormat] distinguish the requested format from the selected wire
    format; [apiKeyConfigured] is a Boolean and [error] is null unless
    diagnostics are available, including disabled-endpoint timeout/model/key
    validation errors. *)
val status_json : unit -> Yojson.Basic.t
