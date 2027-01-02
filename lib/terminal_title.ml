let max_bytes = 256

let valid_sequence text index width =
  let len = String.length text in
  if index + width > len then false
  else
    let first = Char.code text.[index] in
    let second = Char.code text.[index + 1] in
    let valid_second =
      if second < 0x80 || second > 0xbf then false
      else
      match first with
      | 0xc0 | 0xc1 -> false
      | 0xe0 -> second >= 0xa0
      | 0xed -> second <= 0x9f
      | 0xf0 -> second >= 0x90
      | 0xf4 -> second <= 0x8f
      | _ -> true
    in
    if not valid_second then false
    else
      let rec check offset =
        if offset = width then true
        else
          let code = Char.code text.[index + offset] in
          code >= 0x80 && code <= 0xbf && check (offset + 1)
      in
      check 2

let utf8_width code =
  if code < 0x80 then 1
  else if code >= 0xc2 && code <= 0xdf then 2
  else if code >= 0xe0 && code <= 0xef then 3
  else if code >= 0xf0 && code <= 0xf4 then 4
  else 0

let sanitize text =
  let len = String.length text in
  let buffer = Buffer.create (min len max_bytes) in
  let rec loop i =
    if i < len then
      let code = Char.code text.[i] in
      let width = utf8_width code in
      let c1 =
        width = 2 && code = 0xc2 && i + 1 < len
        && Char.code text.[i + 1] >= 0x80
        && Char.code text.[i + 1] <= 0x9f
      in
      if width = 1 then (
        if code >= 0x20 && code <> 0x7f && Buffer.length buffer < max_bytes then (
          Buffer.add_char buffer text.[i];
          loop (i + 1))
        else loop (i + 1))
      else if width > 1 && not c1 && valid_sequence text i width then (
        if Buffer.length buffer + width <= max_bytes then (
          Buffer.add_substring buffer text i width;
          loop (i + width)))
      else loop (i + 1)
  in
  loop 0;
  Buffer.contents buffer

let last_title = ref None

let title_prefix () =
  match Sys.getenv_opt "BOILERPLATE_TITLE_PREFIX" with
  | Some value when String.trim value <> "" -> String.trim value ^ " "
  | _ -> ""

let compose ~prefix title =
  if sanitize title = "" then "" else sanitize (prefix ^ title)

let set title =
  let clean = compose ~prefix:(title_prefix ()) title in
  if clean <> "" && !last_title <> Some clean then (
    last_title := Some clean;
    try
      if Unix.isatty Unix.stdout && Sys.getenv_opt "TERM" <> Some "dumb" then (
        output_string stdout ("\027]2;" ^ clean ^ "\007");
        flush stdout)
    with _ -> ())

let reset () =
  match !last_title with
  | None -> ()
  | Some _ ->
    last_title := None;
    try
      if Unix.isatty Unix.stdout && Sys.getenv_opt "TERM" <> Some "dumb" then (
        output_string stdout "\027]2;\007";
        flush stdout)
    with _ -> ()
