(** Rank search results through a configured HTTP endpoint. *)

(** A search result and its original zero-based input position. *)
type result = {
  title : string;
  url : string;
  content : string;
  score : float;
  position : int;
}

(** Rank deduplicated results. A non-empty [OCAML_AGENT_RERANK_URL] selects
    the HTTP endpoint; an unset or empty endpoint preserves input order without
    reranking. Cohere/vLLM and DeepInfra request/response shapes are selected by
    [OCAML_AGENT_RERANK_FORMAT] ([auto], [cohere], or [deepinfra]); [auto]
    uses DeepInfra for [deepinfra.com] hosts or [/v1/inference/] paths and
    Cohere otherwise. Endpoint failures are returned explicitly.

    [OCAML_AGENT_RERANK_MODEL] / [rerank] endpoint_model supplies the optional
    requested Cohere/vLLM model. CURL is trusted operator configuration,
    validated as an absolute existing executable, and is not sandboxed by this
    module. *)
val rank : query:string -> result list -> (result list, string) Stdlib.result
