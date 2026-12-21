type assignment = string * string
type patch = assignment list

type definition =
  | Profile of {
      name : string;
      patch : patch;
    }
  | Bundle of {
      name : string;
      members : string list;
    }

type source =
  | Base
  | Definition of string

type entry = {
  key : string;
  value : string;
  source : source;
}

type resolved = entry list

type t = {
  definitions : definition list;
}

let create () = { definitions = [] }

let definition_name = function
  | Profile { name; _ } -> name
  | Bundle { name; _ } -> name

let rec find_definition definitions name =
  match definitions with
  | [] -> None
  | definition :: rest ->
      if definition_name definition = name then Some definition
      else find_definition rest name

let has t name =
  match find_definition t.definitions name with
  | None -> false
  | Some _ -> true

let lookup t name = find_definition t.definitions name

let names t =
  List.sort_uniq String.compare (List.map definition_name t.definitions)

let is_whitespace character =
  match character with
  | ' ' | '\t' | '\n' | '\r' | '\011' | '\012' -> true
  | _ -> false

let rec whitespace_only name index =
  index = String.length name
  || (is_whitespace name.[index] && whitespace_only name (index + 1))

let valid_name name = name <> "" && not (whitespace_only name 0)

let valid_key key =
  if key = "" then false
  else
    let rec loop index =
      if index = String.length key then true
      else
        let character = key.[index] in
        let code = Char.code character in
        if code < 32 || code = 127 || character = ' ' || character = '=' then
          false
        else loop (index + 1)
    in
    loop 0

let validate_patch name patch =
  let rec loop seen = function
    | [] -> Ok ()
    | (key, value) :: rest ->
        if not (valid_key key) then
          Error "profile patch contains an invalid key"
        else
          match List.assoc_opt key seen with
          | Some existing when existing <> value ->
              Error
                (Printf.sprintf
                   "conflicting values for key %S in profile %S" key name)
          | Some _ -> loop seen rest
          | None -> loop ((key, value) :: seen) rest
  in
  loop [] patch

let define t definition =
  let name = definition_name definition in
  if not (valid_name name) then
    Error "profile name must not be empty or whitespace"
  else if has t name then
    Error (Printf.sprintf "duplicate profile name %S" name)
  else
    match definition with
    | Profile { patch; _ } ->
        (match validate_patch name patch with
        | Error error -> Error error
        | Ok () -> Ok { definitions = t.definitions @ [ definition ] })
    | Bundle _ -> Ok { definitions = t.definitions @ [ definition ] }

let rec find_entry key entries =
  match entries with
  | [] -> None
  | entry :: rest ->
      if entry.key = key then Some entry else find_entry key rest

let rec replace_entry key replacement entries =
  match entries with
  | [] -> [ replacement ]
  | entry :: rest ->
      if entry.key = key then replacement :: rest
      else entry :: replace_entry key replacement rest

let base_entries base =
  let rec loop entries = function
    | [] -> Ok entries
    | (key, value) :: rest ->
        if not (valid_key key) then Error "base contains an invalid key"
        else
          match find_entry key entries with
          | None -> loop ({ key; value; source = Base } :: entries) rest
          | Some existing when existing.value = value -> loop entries rest
          | Some _ ->
              Error
                (Printf.sprintf "conflicting base values for key %S" key)
  in
  loop [] base

let apply_patch name patch entries =
  let rec loop entries = function
    | [] -> Ok entries
    | (key, value) :: rest ->
        (match find_entry key entries with
        | None ->
            loop ({ key; value; source = Definition name } :: entries) rest
        | Some existing when existing.value = value -> loop entries rest
        | Some existing ->
            (match existing.source with
            | Base ->
                loop
                  (replace_entry key
                     { key; value; source = Definition name }
                     entries)
                  rest
            | Definition existing_name ->
                Error
                  (Printf.sprintf
                     "conflicting values for key %S from definitions %S and %S"
                     key existing_name name)))
  in
  loop entries patch

let rec expand t ancestors name entries =
  if List.mem name ancestors then
    Error (Printf.sprintf "profile cycle involving %S" name)
  else
    match lookup t name with
    | None -> Error (Printf.sprintf "unknown profile %S" name)
    | Some (Profile { patch; _ }) -> apply_patch name patch entries
    | Some (Bundle { members; _ }) ->
        visit_members t (name :: ancestors) members entries

and visit_members t ancestors members entries =
  match members with
  | [] -> Ok entries
  | member :: rest ->
      (match expand t ancestors member entries with
      | Error error -> Error error
      | Ok entries -> visit_members t ancestors rest entries)

let resolve t ~base ~select =
  match base_entries base with
  | Error error -> Error error
  | Ok entries ->
      let rec visit_selection entries = function
        | [] -> Ok entries
        | name :: rest ->
            (match expand t [] name entries with
            | Error error -> Error error
            | Ok entries -> visit_selection entries rest)
      in
      (match visit_selection entries select with
      | Error error -> Error error
      | Ok entries ->
          Ok
            (List.sort
               (fun left right -> String.compare left.key right.key)
               entries))

let get entries key =
  let rec loop = function
    | [] -> None
    | entry :: rest ->
        if entry.key = key then Some entry.value else loop rest
  in
  loop entries

let to_environment entries =
  let rec loop seen environment = function
    | [] ->
        List.sort
          (fun (left, _) (right, _) -> String.compare left right)
          environment
    | entry :: rest ->
        if List.mem entry.key seen then loop seen environment rest
        else
          loop (entry.key :: seen)
            ((entry.key, entry.value) :: environment)
            rest
  in
  loop [] [] entries
