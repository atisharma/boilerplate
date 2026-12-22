val convert :
  new_id:string ->
  parent_session:string ->
  timestamp:string ->
  fallback_cwd:string ->
  Jsonl.value list ->
  (string, string) result
