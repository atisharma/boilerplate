type plan = {
  first_kept_entry_id : string;
  summary : string;
}

val plan : Session.t -> keep_user_turns:int -> (plan, string) result
