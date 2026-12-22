type action =
  | Submit
  | Follow_up
  | Newline
  | Backspace
  | Delete
  | Delete_word_left
  | Delete_word_right
  | Left
  | Right
  | Word_left
  | Word_right
  | Up
  | Down
  | Home
  | End
  | Bot
  | Eot
  | Kill_next_line
  | Kill_prev_line
  | Undo
  | Scroll_up
  | Scroll_down
  | Page_up
  | Page_down
  | Toggle_thinking
  | Help
  | Quit
  | Cancel
  | Redraw
  | Paste_start
  | Paste_end
  | Insert of Uchar.t
  | Insert_text of string
  | Ignore

let mem modifier modifiers = List.mem modifier modifiers

let of_event event =
  match event with
  | `Paste `Start -> Paste_start
  | `Paste `End -> Paste_end
  | `Mouse _ -> Ignore
  | `Key (key, modifiers) -> (
    let ctrl = mem `Ctrl modifiers in
    let meta = mem `Meta modifiers in
    match key, modifiers with
    | `Enter, [] -> Submit
    | `Enter, _ -> Newline
    | `Escape, _ -> Cancel
    | `ASCII 'F', [ `Ctrl ] -> Follow_up
    | `ASCII 'C', [ `Ctrl ] -> Cancel
    | `ASCII 'Q', [ `Ctrl ] -> Quit
    | `ASCII 'T', [ `Ctrl ] -> Toggle_thinking
    | `ASCII 'L', [ `Ctrl ] -> Redraw
    | `ASCII 'Z', [ `Ctrl ] -> Undo
    | `ASCII 'A', [ `Ctrl ] -> Home
    | `ASCII 'E', [ `Ctrl ] -> End
    | `ASCII 'B', [ `Ctrl ] -> Left
    | `ASCII 'K', [ `Ctrl ] -> Kill_next_line
    | `ASCII 'U', [ `Ctrl ] -> Kill_prev_line
    | `ASCII 'W', [ `Ctrl ] -> Delete_word_left
    | `Function 1, _ -> Help
    | `Backspace, _ when ctrl -> Delete_word_left
    | `Backspace, _ -> Backspace
    | `Delete, _ when ctrl -> Delete_word_right
    | `Delete, _ -> Delete
    | `Tab, _ -> Insert_text "  "
    | `Home, _ when ctrl -> Bot
    | `End, _ when ctrl -> Eot
    | `Home, _ -> Home
    | `End, _ -> End
    | `Arrow `Up, _ when ctrl -> Scroll_up
    | `Arrow `Down, _ when ctrl -> Scroll_down
    | `Arrow `Left, _ when meta -> Word_left
    | `Arrow `Right, _ when meta -> Word_right
    | `Arrow `Up, _ -> Up
    | `Arrow `Down, _ -> Down
    | `Arrow `Left, _ -> Left
    | `Arrow `Right, _ -> Right
    | `Page `Up, _ -> Page_up
    | `Page `Down, _ -> Page_down
    | `ASCII character, _ when not ctrl && not meta ->
      Insert (Uchar.of_char character)
    | `Uchar uchar, _ when not ctrl && not meta -> Insert uchar
    | _ -> Ignore)
