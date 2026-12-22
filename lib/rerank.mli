(** Rank search results through an HTTP endpoint or the local Python cross-encoder. *)

(** A search result and its original zero-based input position. *)
type result = {
  title : string;
  url : string;
  content : string;
  score : float;
  position : int;
}

(** Format a command failure with bounded error output when available. *)
val status_error : int -> string -> string

(** Rank deduplicated results. A non-empty [OCAML_AGENT_RERANK_URL] selects
    the HTTP endpoint; otherwise the Python cross-encoder is used. Endpoint
    failures are returned and do not fall back to Python.

    [OCAML_AGENT_RERANKER_MODEL] / [rerank] model_dir names the local weights
    directory used only by Python ranking; it defaults to
    [./models/cross-encoder/ms-marco-MiniLM-L6-v2].
    [OCAML_AGENT_RERANK_MODEL] / [rerank] endpoint_model supplies the optional
    requested model in an endpoint request and is separate from local weights.

    CURL is trusted operator configuration, validated as an absolute existing
    executable, and is not sandboxed by this module. *)
val rank : query:string -> result list -> (result list, string) Stdlib.result

(** Python-only ranking entry point, retained for fallback compatibility. *)
val rank_with_python : query:string -> result list -> (result list, string) Stdlib.result
