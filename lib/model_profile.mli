(** Named model profiles and their durable usage metadata. Profile parsing is
    strict: unknown fields, duplicate names or keys, invalid names, empty
    values, and unsupported thinking levels are errors. *)

type t = {
  name : string;
  provider : string;
  model : string;
  thinking : string;
}

type metadata = {
  provider : string;
  model_id : string;
  profile : string option;
  thinking : string;
}

(** Thinking vocabulary, from [off] through [max]. *)
val levels : string list

(** Profile names are 1-64 lowercase ASCII letters, digits, or single
    interior hyphens. *)
val valid_name : string -> bool
val valid_thinking : string -> bool
val parse_json : Yojson.Basic.t -> (t list, string) result
val encode : t list -> (Yojson.Basic.t, string) result

(** Read [OCAML_AGENT_PROFILES]. An absent or empty variable means no
    profiles; malformed JSON or profile data is an error. *)
val env : unit -> (t list, string) result
val provider_model : t -> string
val metadata_to_json : metadata -> Yojson.Basic.t

(** Decode metadata only when provider, model, profile, and thinking fields
    have the expected valid shapes; otherwise return [None]. *)
val metadata_of_json : Yojson.Basic.t -> metadata option
