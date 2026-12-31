(** Named subagent roles combine optional model selection, tool allowlists, and
    raw Markdown prompt files. Parsing is strict and diagnostics do not echo
    invalid field values. *)

type t = {
  name : string;
  profile : string option;
  thinking : string option;
  tools : string list option;
  system_prompt_file : string option;
}

(** Decode a JSON object of named roles. Optional fields may be absent or null;
    at least one non-null field is required per role. A leading [~/] in
    [system_prompt_file] expands using [HOME]. *)
val parse_json : Yojson.Basic.t -> (t list, string) result

(** Validate roles and encode every normalized field, using null for an absent
    optional field. Encoding expands prompt paths and round-trips through
    [parse_json]. *)
val encode : t list -> (Yojson.Basic.t, string) result

(** Parse a [BOILERPLATE_SUBAGENTS] JSON value with strict role validation and
    prompt-path expansion. *)
val parse_env : string -> (t list, string) result

(** Read [BOILERPLATE_SUBAGENTS]. Absent and empty values mean no roles;
    malformed JSON and invalid role data are errors. *)
val env : unit -> (t list, string) result

(** Return all configured roles. Same errors as [env]. *)
val all : unit -> (t list, string) result

(** Project a role to JSON with [name], [profile], [thinking], [tools]
    (null for unset, empty list for an explicit empty allowlist), and
    [system_prompt_file] as a presence boolean. The prompt path is not
    exposed. *)
val to_json : t -> Yojson.Basic.t

(** Find a named role in [BOILERPLATE_SUBAGENTS]. Invalid names, malformed
    environment data, and unknown roles are errors. *)
val find : name:string -> (t, string) result

(** Load the optional raw Markdown prompt for a role. The file is opened
    non-blocking, must be a regular file of at most 1 MiB, and must contain
    non-whitespace text. No files are created, removed, or modified. *)
val load_prompt : t -> (string option, string) result
