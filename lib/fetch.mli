(** Bounded HTTP fetching with public-IPv4 pinning and retained content. *)

(** A successful fetch. [text] is plain text, truncated with a marker when
    necessary; [output.stdout] also carries a Response ID when retention
    succeeds. *)
type detailed_output = {
  output : Tool.output;
  response_id : string option;
  text : string;
  url : string;
}

(** The result for one URL in a multi-fetch operation. *)
type detailed_result = {
  url : string;
  output : (detailed_output, string) result;
}

(** Fetch one HTTP(S) URL. Userinfo and IPv6 URL hosts are rejected; every
    resolved address used for pinning must be public IPv4. Curl is pinned to
    those addresses with --resolve, preventing DNS changes from bypassing
    validation. Redirects are not followed: --location with --max-redirs 0
    makes a redirect fail instead of bypassing the address checks.
    Empty-host, userinfo, IPv6, and invalid-port errors are distinct. *)
val execute_detailed : url:string -> (detailed_output, string) result

(** Fetch one URL and return its Tool output. *)
val execute : url:string -> (Tool.output, string) result

(** Fetch every URL. The combined output has exit code 0 when at least one
    URL succeeds and 1 when none succeeds; per-URL errors are in stderr.
    An empty URL list is an error. *)
val execute_many : urls:string list -> (Tool.output, string) result

(** Fetch every URL without combining their outputs or exit statuses. *)
val execute_many_detailed : urls:string list -> detailed_result list

(** Per-URL JSON details. responseId is non-null only for exactly one
    successful item; otherwise it is null. *)
val details_for_results : detailed_result list -> Yojson.Basic.t

(** Combine successful fetch text and retain it under the first successful
    URL in input order. Return no ID when every fetch fails. *)
val combined_response_id : query:string -> detailed_result list -> string option

(** Per-URL details with a combined responseId when at least one fetch
    succeeds. *)
val combined_details_for_results :
  query:string -> detailed_result list -> Yojson.Basic.t

(** JSON details for one successful fetch. *)
val details : detailed_output -> Yojson.Basic.t
