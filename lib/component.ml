type state =
  | Unmounted
  | Mounting
  | Mounted
  | Active
  | Deactivating
  | Unmounting
  | Failed

type dependency = {
  name : string;
  dependency_state : state option;
}

type disposer = unit -> (unit, string) result

type registration = {
  name : string;
  dispose : disposer;
  mutable disposed : bool;
}

type t = {
  mutable state : state;
  mutable registrations : registration list;
  mutable activating : bool;
}

exception Invalid_transition of state * state
exception Invalid_registration of string

let state_to_string = function
  | Unmounted -> "unmounted"
  | Mounting -> "mounting"
  | Mounted -> "mounted"
  | Active -> "active"
  | Deactivating -> "deactivating"
  | Unmounting -> "unmounting"
  | Failed -> "failed"

let create () =
  { state = Unmounted; registrations = []; activating = false }

let state t = t.state

let legal_transition from to_ =
  match (from, to_) with
  | Unmounted, Mounting
  | Mounting, Mounted
  | Mounting, Failed
  | Mounted, Active
  | Mounted, Failed
  | Mounted, Unmounting
  | Active, Deactivating
  | Deactivating, Mounted
  | Failed, Unmounting
  | Unmounting, Unmounted
  | Unmounting, Failed ->
    true
  | _ -> false

let validate_transition t target =
  let source = t.state in
  if not (legal_transition source target) then
    raise (Invalid_transition (source, target))

let transition t target =
  validate_transition t target;
  t.state <- target

let register t name dispose =
  let registration_allowed =
    t.state = Mounting
    || t.state = Active
    || (t.state = Mounted && t.activating)
  in
  if not registration_allowed then
    raise
      (Invalid_registration
         (Printf.sprintf "cannot register %s in state %s" name
            (state_to_string t.state)));
  t.registrations <- { name; dispose; disposed = false } :: t.registrations

let check_dependencies dependencies =
  let rec check = function
    | [] -> Ok ()
    | { name = _; dependency_state = Some Active } :: rest -> check rest
    | { name; dependency_state = None } :: _ ->
      Error (Printf.sprintf "dependency %s is missing" name)
    | { name; dependency_state = Some current } :: _ ->
      Error
        (Printf.sprintf "dependency %s is %s" name (state_to_string current))
  in
  check dependencies

let dispose_all t =
  let first_error = ref None in
  List.iter
    (fun registration ->
      if not registration.disposed then (
        registration.disposed <- true;
        match registration.dispose () with
        | Ok () -> ()
        | Error error ->
          let message =
            Printf.sprintf "disposer %S: %s" registration.name error
          in
          if !first_error = None then first_error := Some message))
    t.registrations;
  !first_error

let primary_error primary disposer_error =
  match disposer_error with
  | None -> primary
  | Some error -> primary ^ "; " ^ error

let mount ~dependencies work t =
  validate_transition t Mounting;
  match check_dependencies dependencies with
  | Error error -> Error error
  | Ok () ->
    transition t Mounting;
    (match work ~register:(register t) with
    | Ok () ->
      transition t Mounted;
      Ok ()
    | Error error ->
      let disposer_error = dispose_all t in
      transition t Failed;
      Error (primary_error error disposer_error))

let activate ~dependencies work t =
  validate_transition t Active;
  match check_dependencies dependencies with
  | Error error -> Error error
  | Ok () ->
    t.activating <- true;
    let result =
      Fun.protect
        ~finally:(fun () -> t.activating <- false)
        (fun () -> work ~register:(register t))
    in
    (match result with
    | Ok () ->
      transition t Active;
      Ok ()
    | Error error ->
      let disposer_error = dispose_all t in
      transition t Failed;
      Error (primary_error error disposer_error))

let deactivate t =
  transition t Deactivating;
  transition t Mounted

let unmount t =
  validate_transition t Unmounting;
  transition t Unmounting;
  match dispose_all t with
  | None ->
    transition t Unmounted;
    Ok ()
  | Some error ->
    transition t Failed;
    Error error
