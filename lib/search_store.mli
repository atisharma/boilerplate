val directory : unit -> (string, string) result
val ensure_directory : string -> (unit, string) result
val save_search : query:string -> text:string -> (string, string) result
val save_fetch : url:string -> text:string -> (string, string) result
val load_search : id:string -> (string, string) result
val load_fetch : id:string -> (string, string) result
(* Both cache kinds share one ID namespace; the stored kind selects the entry. *)
val load_retained : id:string -> (string, string) result
val slice : text:string -> offset:int -> limit:int option -> string
val case_insensitive_of_mode : string option -> (bool, string) result
val find :
  text:string -> needle:string -> case_insensitive:bool -> offset:int -> limit:int option ->
  string
