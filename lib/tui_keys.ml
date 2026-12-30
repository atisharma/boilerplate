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
  | History_previous
  | History_next
  | Home
  | End
  | Bot
  | Eot
  | Kill_next_line
  | Kill_prev_line
  | Yank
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
    let ctrl_only = ctrl && not meta in
    let meta_only = meta && not ctrl in
    let unmodified = not ctrl && not meta in
    match key, modifiers with
    | `Enter, [] -> Submit
    | `Enter, _ when meta_only -> Newline
    | `Escape, _ -> Cancel
    | `ASCII 'F', _ when ctrl_only -> Follow_up
    | `ASCII 'P', _ when ctrl_only -> History_previous
    | `ASCII 'N', _ when ctrl_only -> History_next
    | `ASCII 'C', _ when ctrl_only -> Cancel
    | `ASCII 'D', _ when ctrl_only -> Quit
    | `ASCII 'T', _ when ctrl_only -> Toggle_thinking
    | `ASCII 'L', _ when ctrl_only -> Redraw
    | `ASCII 'Z', _ when ctrl_only -> Undo
    | `ASCII 'A', _ when ctrl_only -> Home
    | `ASCII 'E', _ when ctrl_only -> End
    | `ASCII 'B', _ when ctrl_only -> Left
    | `ASCII 'K', _ when ctrl_only -> Kill_next_line
    | `ASCII 'U', _ when ctrl_only -> Kill_prev_line
    | `ASCII 'Y', _ when ctrl_only -> Yank
    | `ASCII 'W', _ when ctrl_only -> Delete_word_left
    | `Function 1, _ -> Help
    | `Backspace, _ when ctrl_only -> Delete_word_left
    | `Backspace, _ when not ctrl -> Backspace
    | `Delete, _ when ctrl_only -> Delete_word_right
    | `Delete, _ when not ctrl -> Delete
    | `Tab, _ when unmodified -> Insert_text "  "
    | `Home, _ when ctrl_only -> Bot
    | `End, _ when ctrl_only -> Eot
    | `Home, _ when not ctrl -> Home
    | `End, _ when not ctrl -> End
    | `Arrow `Up, _ when ctrl_only -> Scroll_up
    | `Arrow `Down, _ when ctrl_only -> Scroll_down
    | `Arrow `Left, _ when meta_only -> Word_left
    | `Arrow `Right, _ when meta_only -> Word_right
    | `Arrow `Up, _ when not ctrl -> Up
    | `Arrow `Down, _ when not ctrl -> Down
    | `Arrow `Left, _ when not ctrl -> Left
    | `Arrow `Right, _ when not ctrl -> Right
    | `Page `Up, _ -> Page_up
    | `Page `Down, _ -> Page_down
    | `ASCII character, _ when unmodified -> Insert (Uchar.of_char character)
    | `Uchar uchar, _ when unmodified -> Insert uchar
    | _ -> Ignore)
