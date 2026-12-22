type mode = Auto | Always | Never

let color_enabled ~mode ~stdout_isatty ~term ~no_color =
  match mode with
  | Always -> true
  | Never -> false
  | Auto ->
    stdout_isatty
    && term <> Some "dumb"
    && (match no_color with Some value -> value = "" | None -> true)
