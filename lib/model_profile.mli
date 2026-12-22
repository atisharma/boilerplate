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

val levels : string list
val valid_name : string -> bool
val valid_thinking : string -> bool
val parse_json : Yojson.Basic.t -> (t list, string) result
val encode : t list -> (Yojson.Basic.t, string) result
val env : unit -> (t list, string) result
val provider_model : t -> string
val metadata_to_json : metadata -> Yojson.Basic.t
val metadata_of_json : Yojson.Basic.t -> metadata option
