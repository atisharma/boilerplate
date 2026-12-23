(** Strict configuration and execution for pre-write content validators.

    Rules are keyed by valid model-profile-style names. Parsing rejects unknown
    or duplicate fields, invalid names and values, and missing required fields
    without including command values in diagnostics. *)

type t = {
  name : string;
  stdin : bool;
  block : bool;
  timeout_seconds : int;
  extensions : string list;
  command : string list;
}

(** Decode a JSON object of validation rules, applying [stdin=false],
    [block=true], and [timeout_seconds=30] when those fields are absent.
    A leading [~/] in the first command executable expands using [HOME]. *)
val parse_json : Yojson.Basic.t -> (t list, string) result

(** Validate and encode rules with all optional fields materialised. *)
val encode : t list -> (Yojson.Basic.t, string) result

(** Parse a [BOILERPLATE_VALIDATION] JSON value, including strict validation
    and executable tilde expansion. *)
val parse_env : string -> (t list, string) result

(** Read [BOILERPLATE_VALIDATION]. An absent or empty variable means no rules;
    malformed JSON and invalid rule data are errors. *)
val env : unit -> (t list, string) result

(** Validate proposed content against every rule whose extension matches
    [path]. Rules run in name order. A blocking failure returns [Error]; a
    non-blocking validator failure returns its warning in the successful list.
    Configuration, timeout, and command-launch failures always return [Error],
    including for non-blocking rules. *)
val validate_content : path:string -> content:string -> (string list, string) result
