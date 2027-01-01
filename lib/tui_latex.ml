type math_segment = {
  source : string;
  rendered : string;
  display : bool;
}

type segment =
  | Text of string
  | Math of math_segment

let unicode code =
  Zed_char.to_utf8 (Zed_char.unsafe_of_uChar (Uchar.of_int code))

let starts_at text index needle =
  let needle_length = String.length needle in
  index >= 0 && index + needle_length <= String.length text
  && String.sub text index needle_length = needle

let is_space = function
  | ' ' | '\t' | '\r' | '\n' -> true
  | _ -> false

let is_letter = function
  | 'a' .. 'z' | 'A' .. 'Z' -> true
  | _ -> false

let escaped text index =
  let rec count position total =
    if position >= 0 && text.[position] = '\\' then
      count (position - 1) (total + 1)
    else total
  in
  count (index - 1) 0 mod 2 = 1

let symbols =
  [ "alpha", 0x03B1; "beta", 0x03B2; "gamma", 0x03B3; "delta", 0x03B4;
    "epsilon", 0x03F5; "varepsilon", 0x03B5; "zeta", 0x03B6; "eta", 0x03B7;
    "theta", 0x03B8; "vartheta", 0x03D1; "iota", 0x03B9; "kappa", 0x03BA;
    "lambda", 0x03BB; "mu", 0x03BC; "nu", 0x03BD; "xi", 0x03BE;
    "omicron", 0x03BF; "pi", 0x03C0; "rho", 0x03C1; "varrho", 0x03F1;
    "sigma", 0x03C3; "varsigma", 0x03C2; "tau", 0x03C4; "upsilon", 0x03C5;
    "phi", 0x03D5; "varphi", 0x03C6; "chi", 0x03C7; "psi", 0x03C8;
    "omega", 0x03C9; "Gamma", 0x0393; "Delta", 0x0394; "Theta", 0x0398;
    "Lambda", 0x039B; "Xi", 0x039E; "Pi", 0x03A0; "Sigma", 0x03A3;
    "Upsilon", 0x03A5; "Phi", 0x03A6; "Psi", 0x03A8; "Omega", 0x03A9;
    "pm", 0x00B1; "mp", 0x2213; "times", 0x00D7; "cdot", 0x22C5;
    "cdotp", 0x22C5; "div", 0x00F7; "le", 0x2264; "leq", 0x2264;
    "ge", 0x2265; "geq", 0x2265; "neq", 0x2260; "approx", 0x2248;
    "equiv", 0x2261; "sim", 0x223C; "propto", 0x221D; "to", 0x2192;
    "rightarrow", 0x2192; "leftarrow", 0x2190; "Rightarrow", 0x21D2;
    "Leftarrow", 0x21D0; "leftrightarrow", 0x2194; "Leftrightarrow", 0x21D4;
    "mapsto", 0x21A6; "in", 0x2208; "notin", 0x2209; "subset", 0x2282;
    "subseteq", 0x2286; "cup", 0x222A; "cap", 0x2229; "forall", 0x2200;
    "exists", 0x2203; "nexists", 0x2204; "infty", 0x221E; "partial", 0x2202;
    "nabla", 0x2207; "sum", 0x2211; "prod", 0x220F; "int", 0x222B;
    "oint", 0x222E; "emptyset", 0x2205; "varnothing", 0x2205;
    "land", 0x2227; "lor", 0x2228; "neg", 0x00AC; "implies", 0x2192;
    "langle", 0x27E8; "rangle", 0x27E9; "ldots", 0x2026; "cdots", 0x22EF;
    "dots", 0x2026; "degree", 0x00B0; "circ", 0x2218; "ast", 0x2217;
    "star", 0x22C6; "oplus", 0x2295; "otimes", 0x2297; "odot", 0x2299 ]

let superscript =
  [ '0', 0x2070; '1', 0x00B9; '2', 0x00B2; '3', 0x00B3; '4', 0x2074;
    '5', 0x2075; '6', 0x2076; '7', 0x2077; '8', 0x2078; '9', 0x2079;
    '+', 0x207A; '-', 0x207B; '=', 0x207C; '(', 0x207D; ')', 0x207E;
    'n', 0x207F; 'i', 0x2071 ]

let subscript =
  [ '0', 0x2080; '1', 0x2081; '2', 0x2082; '3', 0x2083; '4', 0x2084;
    '5', 0x2085; '6', 0x2086; '7', 0x2087; '8', 0x2088; '9', 0x2089;
    '+', 0x208A; '-', 0x208B; '=', 0x208C; '(', 0x208D; ')', 0x208E;
    'a', 0x2090; 'e', 0x2091; 'h', 0x2095; 'i', 0x1D62; 'j', 0x2C7C;
    'k', 0x2096; 'l', 0x2097; 'm', 0x2098; 'n', 0x2099; 'o', 0x2092;
    'p', 0x209A; 'r', 0x209B; 's', 0x209C; 't', 0x209D; 'u', 0x209E;
    'v', 0x2094; 'x', 0x2093 ]

let convert_script table text =
  let buffer = Buffer.create (String.length text) in
  let rec loop index =
    if index >= String.length text then Some (Buffer.contents buffer)
    else
      let code = Char.code text.[index] in
      if code >= 128 then None
      else
        match List.assoc_opt text.[index] table with
        | Some converted ->
          Buffer.add_string buffer (unicode converted);
          loop (index + 1)
        | None -> None
  in
  loop 0

let apply_script marker base argument =
  let table = if marker = '^' then superscript else subscript in
  match convert_script table argument with
  | Some converted -> base ^ converted
  | None ->
    base ^ (if marker = '^' then "^{" else "_{") ^ argument ^ "}"

type termination =
  | End_of_input
  | Closing_brace

type parser = {
  text : string;
  mutable pos : int;
  display : bool;
  mutable depth : int;
}

let max_group_depth = 64

let with_group_depth parser f =
  if parser.depth >= max_group_depth then None
  else (
    parser.depth <- parser.depth + 1;
    Fun.protect
      ~finally:(fun () -> parser.depth <- parser.depth - 1)
      f)

let skip_spaces parser =
  while parser.pos < String.length parser.text
        && is_space parser.text.[parser.pos] do
    parser.pos <- parser.pos + 1
  done

let rec parse_sequence parser termination =
  let buffer = Buffer.create 64 in
  let rec loop () =
    if parser.pos >= String.length parser.text then
      match termination with
      | End_of_input -> Some (Buffer.contents buffer)
      | Closing_brace -> None
    else
      let character = parser.text.[parser.pos] in
      match termination, character with
      | Closing_brace, '}' ->
        parser.pos <- parser.pos + 1;
        Some (Buffer.contents buffer)
      | _, '}' -> None
      | _ when is_space character ->
        skip_spaces parser;
        if Buffer.length buffer > 0
           && Buffer.nth buffer (Buffer.length buffer - 1) <> ' '
        then Buffer.add_char buffer ' ';
        loop ()
      | _ -> (
        match parse_atom parser with
        | None -> None
        | Some atom -> (
          match parse_scripts parser atom with
          | None -> None
          | Some atom ->
            Buffer.add_string buffer atom;
            loop ()))
  in
  loop ()

and parse_group parser =
  if parser.pos < String.length parser.text && parser.text.[parser.pos] = '{'
  then (
    parser.pos <- parser.pos + 1;
    with_group_depth parser (fun () -> parse_sequence parser Closing_brace))
  else None

and parse_required_group parser =
  skip_spaces parser;
  parse_group parser

and parse_argument parser =
  skip_spaces parser;
  if parser.pos >= String.length parser.text then None
  else if parser.text.[parser.pos] = '{' then parse_group parser
  else parse_atom parser

and parse_scripts parser base =
  let rec loop base =
    if parser.pos < String.length parser.text
       && (parser.text.[parser.pos] = '^' || parser.text.[parser.pos] = '_')
    then (
      let marker = parser.text.[parser.pos] in
      parser.pos <- parser.pos + 1;
      match parse_argument parser with
      | None -> None
      | Some argument -> loop (apply_script marker base argument))
    else Some base
  in
  loop base

and parse_atom parser =
  if parser.pos >= String.length parser.text then None
  else
    match parser.text.[parser.pos] with
    | '{' -> parse_group parser
    | '}' | '^' | '_' -> None
    | '\\' -> parse_command parser
    | character ->
      parser.pos <- parser.pos + 1;
      Some (String.make 1 character)

and parse_fraction parser =
  match parse_required_group parser with
  | None -> None
  | Some numerator -> (
    match parse_required_group parser with
    | None -> None
    | Some denominator -> Some ("(" ^ numerator ^ ")/(" ^ denominator ^ ")"))

and parse_root parser =
  match parse_required_group parser with
  | None -> None
  | Some body -> Some ("sqrt(" ^ body ^ ")")

and parse_command parser =
  parser.pos <- parser.pos + 1;
  if parser.pos >= String.length parser.text then None
  else
    let name =
      if is_letter parser.text.[parser.pos] then (
        let start = parser.pos in
        while parser.pos < String.length parser.text
              && is_letter parser.text.[parser.pos] do
          parser.pos <- parser.pos + 1
        done;
        String.sub parser.text start (parser.pos - start))
      else (
        let character = parser.text.[parser.pos] in
        parser.pos <- parser.pos + 1;
        String.make 1 character)
    in
    match name with
    | "frac" -> parse_fraction parser
    | "sqrt" -> parse_root parser
    | "text" | "mathrm" | "mathbf" | "mathbb" | "operatorname" ->
      parse_required_group parser
    | "quad" -> Some "  "
    | "qquad" -> Some "    "
    | " " | "," | ";" | ":" -> Some " "
    | "!" -> Some ""
    | "\\" -> Some (if parser.display then "\n" else "; ")
    | _ -> (
      match List.assoc_opt name symbols with
      | Some code -> Some (unicode code)
      | None -> (
        match name with
        | "{" -> Some "{"
        | "}" -> Some "}"
        | "%" -> Some "%"
        | "$" -> Some "$"
        | "#" -> Some "#"
        | "&" -> Some "&"
        | "_" -> Some "_"
        | _ -> None))

and parse_expression ~display text =
  let parser = { text; pos = 0; display; depth = 0 } in
  match parse_sequence parser End_of_input with
  | Some rendered when parser.pos = String.length text ->
    Some rendered
  | _ -> None

let render_inline_opt text = parse_expression ~display:false text
let render_display_opt text = parse_expression ~display:true text

let render_inline text =
  Option.value (render_inline_opt text) ~default:text

let render_display text =
  Option.value (render_display_opt text) ~default:text

let find_dollar text start display =
  let rec loop index =
    if index >= String.length text then None
    else if escaped text index then loop (index + 1)
    else if display && starts_at text index "$$" then Some index
    else if not display && text.[index] = '$'
            && (index + 1 >= String.length text || text.[index + 1] <> '$')
            && (index = 0 || text.[index - 1] <> '$')
    then Some index
    else loop (index + 1)
  in
  loop start

let find_delimiter text start closing =
  let rec loop index =
    if index + 1 >= String.length text then None
    else if text.[index] = '\\' && text.[index + 1] = closing
            && not (escaped text index)
    then Some index
    else loop (index + 1)
  in
  loop start

let math_marker text =
  let rec loop index =
    if index >= String.length text then false
    else
      let code = Char.code text.[index] in
      if code >= 128 || is_letter text.[index] || text.[index] = '\\'
         || String.contains "+^<>=-/\\*()[]{}_|" text.[index]
      then true
      else loop (index + 1)
  in
  loop 0

let valid_inline_dollar text opening closing =
  let body_start = opening + 1 in
  let body_length = closing - body_start in
  if body_length <= 0 then false
  else
    let body = String.sub text body_start body_length in
    if String.contains body '\n' || is_space body.[0]
       || is_space body.[String.length body - 1] || not (math_marker body)
    then false
    else
      let opening_ok =
        opening = 0
        || is_space text.[opening - 1]
        || String.contains "([{ '\"=,;:!?)" text.[opening - 1]
      in
      let closing_ok =
        closing + 1 = String.length text
        || is_space text.[closing + 1]
        || String.contains ".,;:!?)]}" text.[closing + 1]
      in
      opening_ok && closing_ok

let make_math text index after display =
  let source = String.sub text index (after - index) in
  let single_dollar =
    text.[index] = '$' && not (starts_at text index "$$")
  in
  let body_start = if single_dollar then index + 1 else index + 2 in
  let body_end = if single_dollar then after - 1 else after - 2 in
  let body = String.sub text body_start (body_end - body_start) in
  match parse_expression ~display body with
  | Some rendered ->
    Some (Math { source; rendered; display }, after - index)
  | None -> Some (Text source, after - index)

let segment_at text index =
  let length = String.length text in
  if index < 0 || index >= length then None
  else if starts_at text index "$$" && not (escaped text index) then (
    match find_dollar text (index + 2) true with
    | Some closing -> make_math text index (closing + 2) true
    | None ->
      Some (Text (String.sub text index (length - index)), length - index))
  else if text.[index] = '$' && not (escaped text index) then (
    match find_dollar text (index + 1) false with
    | Some closing when valid_inline_dollar text index closing ->
      make_math text index (closing + 1) false
    | Some _ | None -> Some (Text "$", 1))
  else if starts_at text index "\\(" && not (escaped text index) then (
    match find_delimiter text (index + 2) ')' with
    | Some closing -> make_math text index (closing + 2) false
    | None ->
      Some (Text (String.sub text index (length - index)), length - index))
  else if starts_at text index "\\[" && not (escaped text index) then (
    match find_delimiter text (index + 2) ']' with
    | Some closing -> make_math text index (closing + 2) true
    | None ->
      Some (Text (String.sub text index (length - index)), length - index))
  else None

let line_end text start =
  let rec loop index =
    if index >= String.length text then String.length text
    else if text.[index] = '\n' then index
    else loop (index + 1)
  in
  loop start

let fence_at text index =
  let rec spaces position =
    if position < String.length text
       && (text.[position] = ' ' || text.[position] = '\t')
    then spaces (position + 1)
    else position
  in
  let start = spaces index in
  if start >= String.length text
     || (text.[start] <> '`' && text.[start] <> '~')
  then None
  else
    let marker = text.[start] in
    let rec count position =
      if position < String.length text && text.[position] = marker then
        count (position + 1)
      else position
    in
    let ending = count start in
    if ending - start < 3 then None
    else Some (marker, ending - start, line_end text index)

let closing_fence text start marker minimum =
  let rec loop line_start =
    if line_start >= String.length text then None
    else
      let ending = line_end text line_start in
      let rec spaces position =
        if position < ending && (text.[position] = ' ' || text.[position] = '\t')
        then spaces (position + 1)
        else position
      in
      let first = spaces line_start in
      let rec count position =
        if position < ending && text.[position] = marker then count (position + 1)
        else position
      in
      let last = count first in
      let only_marker =
        last = ending
        || (last < ending && String.for_all (fun c -> c = ' ' || c = '\t')
              (String.sub text last (ending - last)))
      in
      if last - first >= minimum && only_marker then
        Some (if ending < String.length text then ending + 1 else ending)
      else if ending = String.length text then None
      else loop (ending + 1)
  in
  loop start

let fenced_block_end text index =
  if index <> 0 && text.[index - 1] <> '\n' then None
  else
    match fence_at text index with
    | None -> None
    | Some (marker, minimum, ending) ->
      let next = if ending < String.length text then ending + 1 else ending in
      Some (match closing_fence text next marker minimum with
            | Some close -> close
            | None -> String.length text)

let inline_code_end text index =
  if index >= String.length text || text.[index] <> '`'
     || escaped text index
  then None
  else
    let rec count position =
      if position < String.length text && text.[position] = '`' then
        count (position + 1)
      else position
    in
    let ending = count index in
    let run = ending - index in
    let rec search position =
      if position >= String.length text || text.[position] = '\n' then None
      else if text.[position] <> '`' then search (position + 1)
      else
        let actual = count position - position in
        if actual = run then Some (position + run)
        else search (position + actual)
    in
    search ending

let segments text =
  let plain = Buffer.create (String.length text) in
  let acc = ref [] in
  let flush () =
    if Buffer.length plain > 0 then (
      acc := Text (Buffer.contents plain) :: !acc;
      Buffer.clear plain)
  in
  let rec loop index =
    if index >= String.length text then (
      flush ();
      List.rev !acc)
    else
      match fenced_block_end text index with
      | Some ending ->
        flush ();
        acc := Text (String.sub text index (ending - index)) :: !acc;
        loop ending
      | None -> (
        match inline_code_end text index with
        | Some ending ->
          flush ();
          acc := Text (String.sub text index (ending - index)) :: !acc;
          loop ending
        | None -> (
          match segment_at text index with
          | Some (Math math, consumed) ->
            flush ();
            acc := Math math :: !acc;
            loop (index + consumed)
          | Some (Text source, consumed) ->
            flush ();
            acc := Text source :: !acc;
            loop (index + consumed)
          | None ->
            Buffer.add_char plain text.[index];
            loop (index + 1)))
  in
  loop 0

let render text =
  segments text
  |> List.map (function
       | Text source -> source
       | Math math -> math.rendered)
  |> String.concat ""
