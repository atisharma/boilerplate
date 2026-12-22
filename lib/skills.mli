(** Read-only agentskills.io skill discovery and confined resource access. *)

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

(** Maximum bytes read for one skill or resource file. *)
val max_file_bytes : int

(** Maximum frontmatter bytes, including delimiters and line endings. *)
val max_frontmatter_bytes : int

(** The configured root is [OCAML_AGENT_SKILLS], or [./skills] when that
    variable is absent or empty. *)
val configured_root : unit -> string

(** Discover valid skills sorted by name. Invalid skill directories are skipped
    and reported in [diagnostics]. A missing or unreadable root is an error. *)
val list : unit -> (catalogue, string) result

(** Detailed read result. [warnings] contains sorted skill-relative paths for
    missing resources referenced by Markdown. *)
type read_result = {
  content : string;
  warnings : string list;
}

(** Read [SKILL.md], or a relative regular resource inside the resolved skill
    directory. Absolute paths, [..] components, non-regular files, oversized
    files, and symlink escapes are rejected. Markdown reads also perform a
    bounded check of explicit local companion references. *)
val read_detailed : name:string -> ?path:string -> unit -> (read_result, string) result

(** Return the requested content, appending an [Incomplete skill resources:]
    warning when detailed Markdown validation finds missing companions. *)
val render_read_result : read_result -> string

(** Compatibility wrapper returning only the requested content. *)
val read : name:string -> ?path:string -> unit -> (string, string) result

(** Render a stable Markdown catalogue containing only valid skill names and
    descriptions. [Prompt_runtime] appends this section to system prompts. *)
val catalogue_section : unit -> (string, string) result

(** Return the stable catalogue section and its resolved root for source
    metadata. *)
val catalogue_section_with_root : unit -> (string * string, string) result

(** Render catalogue entries followed by optional invalid-skill diagnostics. *)
val format_catalogue : catalogue -> string
