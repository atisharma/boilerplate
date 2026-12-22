(** Read-only agentskills.io-style skill discovery and confined resources.

    Frontmatter uses a restricted YAML subset: plain, quoted, and block
    scalars, nested mappings, and scalar sequences are supported. Flow
    collections, anchors, tags, Unicode escapes, and multiline quoted scalars
    are rejected with line-numbered diagnostics. Full YAML and unqualified
    agentskills.io compliance are not claimed. *)

type entry = {
  name : string;
  description : string;
  directory : string;
}

type diagnostic = {
  skill : string;
  message : string;
}

type catalogue = {
  entries : entry list;
  diagnostics : diagnostic list;
}

(** Maximum bytes read for one skill or resource file: 4,194,304 bytes. *)
val max_file_bytes : int

(** Maximum frontmatter bytes, including delimiters and line endings: 65,536. *)
val max_frontmatter_bytes : int

(** The configured root is [OCAML_AGENT_SKILLS], or [./skills] when that
    variable is absent or empty. *)
val configured_root : unit -> string

(** Discover valid skills sorted by name. Direct child directories and skill
    symlink directories are considered when they contain [SKILL.md]. Invalid
    candidates are skipped and reported in [diagnostics]; ordinary root entries
    without [SKILL.md] are ignored. A missing or unreadable root is an error. *)
val list : unit -> (catalogue, string) result

(** Detailed read result. [warnings] contains sorted skill-relative paths for
    missing resources referenced by Markdown. *)
type read_result = {
  content : string;
  warnings : string list;
}

(** Read [SKILL.md], or a relative regular resource inside the resolved skill
    directory. Every read, including a resource read, first resolves and
    validates [SKILL.md] and its frontmatter. Absolute paths, [..] components,
    non-regular files, files over 4,194,304 bytes, and symlink escapes are
    rejected. Reads with a lowercase [.md] suffix perform at most 128 qualified
    companion-reference checks and return missing paths as sorted warnings. *)
val read_detailed : name:string -> ?path:string -> unit -> (read_result, string) result

(** Return the requested content, appending an [Incomplete skill resources:]
    warning when detailed Markdown validation finds missing companions. *)
val render_read_result : read_result -> string

(** Compatibility wrapper returning only the requested content and discarding
    companion warnings. *)
val read : name:string -> ?path:string -> unit -> (string, string) result

(** Render the stable [## Skills] catalogue section containing only valid skill
    names and descriptions. [Prompt_runtime] appends this section to system
    prompts; diagnostics are not included. *)
val catalogue_section : unit -> (string, string) result

(** Return the stable catalogue section and its resolved root for source
    metadata. *)
val catalogue_section_with_root : unit -> (string * string, string) result

(** Render catalogue entries followed by optional invalid-skill diagnostics. *)
val format_catalogue : catalogue -> string
