let read_file path =
  try
    if (Unix.stat path).Unix.st_kind <> Unix.S_REG then None
    else
      let channel = open_in_bin path in
      Fun.protect ~finally:(fun () -> close_in_noerr channel) (fun () ->
          let length = in_channel_length channel in
          if length > 4096 then None
          else Some (String.trim (really_input_string channel length)))
  with Sys_error _ | End_of_file | Unix.Unix_error _ -> None

let head_prefix = "ref: refs/heads/"

let branch_of_head head =
  match String.trim head with
  | text when String.starts_with ~prefix:head_prefix text ->
    let branch =
      String.sub text (String.length head_prefix)
        (String.length text - String.length head_prefix)
    in
    if branch = ""
       || String.exists
            (fun character ->
              let code = Char.code character in
              code < 32 || code = 127)
            branch
    then None
    else Some branch
  | _ -> None

let git_dir directory =
  let dot_git = Filename.concat directory ".git" in
  let kind =
    try Some (Unix.stat dot_git).Unix.st_kind
    with Unix.Unix_error _ | Sys_error _ -> None
  in
  match kind with
  | Some Unix.S_DIR -> Some dot_git
  | Some Unix.S_REG -> (
      match read_file dot_git with
      | Some line when String.starts_with ~prefix:"gitdir: " line ->
        let target =
          String.trim
            (String.sub line (String.length "gitdir: ")
               (String.length line - String.length "gitdir: "))
        in
        Some
          (if Filename.is_relative target then
             Filename.concat directory target
           else target)
      | _ -> None)
  | _ -> None

let of_directory directory =
  match git_dir directory with
  | None -> None
  | Some dir ->
    branch_of_head (Option.value ~default:"" (read_file (Filename.concat dir "HEAD")))
