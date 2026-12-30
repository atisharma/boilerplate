(** Terminal input events translated into editor and client actions. *)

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

(** [of_event] does not treat Ctrl+Meta as a Ctrl binding and inserts Tab only
    without Ctrl or Meta. *)
val of_event : Notty.Unescape.event -> action
