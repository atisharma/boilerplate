type 'a definition = {
  name : string;
  depends_on : string list;
  create : unit -> 'a;
}

type any_definition = Definition : 'a definition -> any_definition
type active = Active : 'a definition * 'a -> active

type t = {
  definitions : any_definition list;
  active : active list;
  order : string list;
}

let create () = { definitions = []; active = []; order = [] }

let rec find_definition name = function
  | [] -> None
  | Definition definition :: rest ->
      if definition.name = name then Some (Definition definition)
      else find_definition name rest

let has_definition ctx name = find_definition name ctx.definitions <> None

let active_name active name =
  List.exists
    (fun (Active (definition, _)) -> definition.name = name)
    active

let is_active ctx name = active_name ctx.active name
let activated ctx = ctx.order

let define ctx definition =
  if definition.name = "" then Error "service name must not be empty"
  else if has_definition ctx definition.name then
    Error (Printf.sprintf "duplicate service name %S" definition.name)
  else
    Ok { ctx with definitions = ctx.definitions @ [Definition definition] }

let get ctx (definition : 'a definition) : 'a option =
  let rec find = function
    | [] -> None
    | Active (registered, value) :: rest ->
        (* The definition is immutable, so physical identity also guarantees
           that the stored value has the requested result type. *)
        if Obj.repr registered == Obj.repr definition then
          Some (Obj.magic value)
        else find rest
  in
  find ctx.active

let activation_plan ctx =
  let rec visit name visiting done_names order_rev =
    if List.mem name done_names then Ok (done_names, order_rev)
    else if List.mem name visiting then
      Error (Printf.sprintf "dependency cycle involving service %S" name)
    else
      match find_definition name ctx.definitions with
      | None -> Error (Printf.sprintf "missing dependency %S" name)
      | Some (Definition definition) ->
          let visiting = name :: visiting in
          let rec visit_dependencies dependencies done_names order_rev =
            match dependencies with
            | [] -> Ok (done_names, order_rev)
            | dependency :: rest ->
                (match visit dependency visiting done_names order_rev with
                 | Error error -> Error error
                 | Ok (done_names, order_rev) ->
                     visit_dependencies rest done_names order_rev)
          in
          (match visit_dependencies definition.depends_on done_names order_rev with
           | Error error -> Error error
           | Ok (done_names, order_rev) ->
               if List.mem name done_names then Ok (done_names, order_rev)
               else Ok (name :: done_names, name :: order_rev))
  in
  let rec visit_definitions definitions done_names order_rev =
    match definitions with
    | [] -> Ok (List.rev order_rev)
    | Definition definition :: rest ->
        (match visit definition.name [] done_names order_rev with
         | Error error -> Error error
         | Ok (done_names, order_rev) ->
             visit_definitions rest done_names order_rev)
  in
  visit_definitions ctx.definitions [] []

let activate ctx =
  match activation_plan ctx with
  | Error error -> Error error
  | Ok plan ->
      let active = ref ctx.active in
      let order = ref ctx.order in
      let rec run = function
        | [] -> Ok ()
        | name :: rest ->
            if active_name !active name then run rest
            else
              (match find_definition name ctx.definitions with
               | None -> Error (Printf.sprintf "missing dependency %S" name)
               | Some (Definition definition) ->
                   (match
                      (try Ok (definition.create ())
                       with exn ->
                         Error
                           (Printf.sprintf "service %S factory failed: %s" name
                              (Printexc.to_string exn)))
                    with
                    | Error error -> Error error
                    | Ok value ->
                        active := Active (definition, value) :: !active;
                        order := !order @ [name];
                        run rest))
      in
      (match run plan with
       | Error error -> Error error
       | Ok () ->
           if !active == ctx.active && !order == ctx.order then Ok ctx
           else Ok { ctx with active = !active; order = !order })
