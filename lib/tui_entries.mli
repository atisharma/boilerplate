type item = { id : string; role : string; preview : string }
type row = { entry : item; depth : int; child_count : int; expanded : bool }
type selector = {
  items : item array;
  rows : row array;
  expanded : string list;
  selected : int;
  top : int;
  height : int;
}

val load : session_dir:string -> id:string -> (item list, string) result
val selector : height:int -> item list -> selector
val move : height:int -> int -> selector -> selector
val expand : selector -> selector
val collapse : selector -> selector
val toggle : selector -> selector
val selected : selector -> item option
val selector_lines : ?title:string -> selector -> width:int -> Tui_markdown.span list list
