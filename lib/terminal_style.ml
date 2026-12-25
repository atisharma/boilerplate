type mode = Auto | Always | Never

type theme = Light | Dark

let default_theme = Dark

let opposite_theme = function
  | Light -> Dark
  | Dark -> Light

let theme_name = function
  | Light -> "light"
  | Dark -> "dark"

let parse_theme = function
  | "light" -> Some Light
  | "dark" -> Some Dark
  | _ -> None

let color_enabled ~mode ~stdout_isatty ~term ~no_color =
  match mode with
  | Always -> true
  | Never -> false
  | Auto ->
    stdout_isatty
    && term <> Some "dumb"
    && (match no_color with Some value -> value = "" | None -> true)
