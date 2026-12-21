val execute :
  session_dir:string -> parent_id:string -> provider_model:string -> models_path:string ->
  tasks:string list -> (Tool.output, string) result
