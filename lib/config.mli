(** TOML configuration loading and process-environment wiring.

    The configuration file is optional unless selected explicitly by
    [~path] or [BOILERPLATE_CONFIG]. Values from the file become process
    environment variables only when the same variable is absent or empty, so
    explicit non-empty environment overrides retain precedence. Empty mapped
    values are treated as unset and are not written, except that an explicitly
    empty [agent] project_dir is rejected. Configuration is read once at
    startup; hot reload and reconciliation are out of scope. *)

type value =
  | String of string
  | Integer of int
  | Boolean of bool
  | Array of value list

type assignment = string * value
type document = assignment list

(** Parse a restricted, line-based TOML subset: tables, dotted keys,
    single-line strings, integers, booleans, single-line arrays, comments,
    and blank lines. Supported string escapes are backslash, double quote,
    newline, carriage return, and tab. Arrays permit a trailing comma. A
    UTF-8 BOM is ignored at the start of each input line, and a carriage
    return immediately before LF is removed. Quoted keys and multiline
    strings are not supported. Duplicate keys and duplicate table headers are rejected.
    Errors include the line number and never echo credential values. *)
val parse : string -> (document, string) result

(** Read and parse a TOML file, adding the path to parse errors. *)
val parse_file : string -> (document, string) result

(** Convert a parsed document to environment assignments, validating known
    keys and value types. Boolean values map to true/false environment strings,
    and string arrays map to JSON array strings; [search] command requires a
    non-empty array with a non-empty executable. [agent] project_dir and
    project_read_only select an optional project
    attachment. In addition to the flat keys, [profiles.NAME.FIELD]
    entries are collected into the JSON object in [BOILERPLATE_PROFILES].
    Profile names, fields, string types, and thinking vocabulary are validated;
    unknown keys are rejected and validation errors do not echo credential
    values. [models.profile] maps to [BOILERPLATE_PROFILE]. The first
    [search.command] executable must contain a non-whitespace character;
    command strings are validated but not trimmed or otherwise rewritten.
    [sandbox.network] is normalized through [Network_policy.parse];
    [sandbox.secrets_mounts] uses the same string-array and path expansion rules
    as the other mount arrays. *)
val mappings : document -> ((string * string) list, string) result

(** Standard user configuration path, preferring non-empty
    [XDG_CONFIG_HOME] over [HOME]. *)
val default_path : unit -> string option

(** Load and apply the selected configuration.

    Selection order is [path], then [BOILERPLATE_CONFIG], then the existing
    standard user configuration path. An empty BOILERPLATE_CONFIG value
    disables auto-discovery; a whitespace-only path is an error. An explicitly
    selected missing file is an error; an absent default path means no
    configuration file. Sets [BOILERPLATE_CONFIG] to the selected file and
    applies each non-empty mapping only when its environment variable is
    absent or empty. Empty mapped values are skipped except for an explicitly
    empty [agent] project_dir, which is an error. The effective network value is
    validated and normalized to [BOILERPLATE_SANDBOX_NETWORK], defaulting to
    [off] when unset. *)
val apply : ?path:string -> unit -> (string option, string) result
