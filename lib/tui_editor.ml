type t = {
  edit : unit Zed_edit.t;
  cursor : Zed_cursor.t;
}

let create () =
  let edit = Zed_edit.create () in
  let cursor = Zed_edit.new_cursor edit in
  { edit; cursor }

let context t = Zed_edit.context t.edit t.cursor

let text t =
  Zed_edit.text t.edit |> Zed_rope.to_string |> Zed_string.to_utf8

let lines t = String.split_on_char '\n' (text t)

let decode_utf8 text = Zed_string.of_utf8 text

let safe_utf8 text =
  let text = Tui_markdown.sanitize text in
  try ignore (decode_utf8 text); text
  with _ ->
    let buffer = Buffer.create (String.length text) in
    String.iter
      (fun character ->
        let code = Char.code character in
        if code >= 32 && code <> 127 && code < 128 then
          Buffer.add_char buffer character
        else if code = 10 then Buffer.add_char buffer character
        else Buffer.add_string buffer (Printf.sprintf "\\x%02X" code))
      text;
    Buffer.contents buffer

let utf8_rope text =
  let decoded = try decode_utf8 text with _ -> decode_utf8 "" in
  Zed_rope.of_string decoded

let set_text t value =
  let rope = utf8_rope (safe_utf8 value) in
  let ctx = context t in
  Zed_edit.goto ctx 0;
  Zed_edit.remove_next ctx (Zed_rope.length (Zed_edit.text t.edit));
  Zed_edit.insert ctx rope;
  Zed_edit.goto_eot ctx

let insert t uchar = Zed_edit.insert_char (context t) uchar

let insert_text t value =
  Zed_edit.insert (context t) (utf8_rope (safe_utf8 value))

let newline t = Zed_edit.newline (context t)
let backspace t = Zed_edit.delete_prev_char (context t)
let delete t = Zed_edit.delete_next_char (context t)
let left t = Zed_edit.prev_char (context t)
let right t = Zed_edit.next_char (context t)

let word_left t =
  let ctx = context t in
  Zed_edit.prev_word ctx

let word_right t =
  let ctx = context t in
  Zed_edit.next_word ctx

let up t = Zed_edit.prev_line (context t)
let down t = Zed_edit.next_line (context t)
let home t = Zed_edit.goto_bol (context t)
let end_ t = Zed_edit.goto_eol (context t)
let bot t = Zed_edit.goto_bot (context t)
let eot t = Zed_edit.goto_eot (context t)
let kill_next_line t = Zed_edit.kill_next_line (context t)
let kill_prev_line t = Zed_edit.kill_prev_line (context t)
let yank t = Zed_edit.yank (context t)
let delete_word_left t = Zed_edit.delete_prev_word (context t)
let delete_word_right t = Zed_edit.delete_next_word (context t)
let undo t = Zed_edit.undo (context t)

let cursor_coordinates t = Zed_cursor.get_coordinates_display t.cursor
let cursor_character_column t = Zed_cursor.get_column t.cursor
