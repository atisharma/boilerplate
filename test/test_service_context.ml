module Service_context = Ocaml_agent.Service_context

let ok = function
  | Ok value -> value
  | Error error -> failwith error

let contains text fragment =
  let fragment_length = String.length fragment in
  let rec loop index =
    index + fragment_length <= String.length text
    && (String.sub text index fragment_length = fragment || loop (index + 1))
  in
  loop 0

let expect_error fragment result =
  match result with
  | Error error ->
      assert (contains error fragment);
      error
  | Ok _ -> failwith ("expected Error containing: " ^ fragment)

let definition name depends_on create =
  { Service_context.name = name; depends_on; create }

let define ctx definition = ok (Service_context.define ctx definition)
let activate ctx = ok (Service_context.activate ctx)

let test_dependency_order_precedes_definition_order () =
  let log = ref [] in
  let factory name value () =
    log := !log @ [name];
    value
  in
  let dependent =
    definition "dependent" ["left"; "right"] (factory "dependent" "dependent")
  in
  let left = definition "left" [] (factory "left" "left") in
  let right = definition "right" [] (factory "right" "right") in
  let ctx = Service_context.create () in
  let ctx = define ctx dependent in
  let ctx = define ctx left in
  let ctx = define ctx right in
  let ctx = activate ctx in
  assert (!log = ["left"; "right"; "dependent"]);
  assert (Service_context.activated ctx = ["left"; "right"; "dependent"])

let test_define_rejects_empty_name () =
  let ctx = Service_context.create () in
  let empty = definition "" [] (fun () -> ()) in
  let _ = expect_error "empty" (Service_context.define ctx empty) in
  assert (not (Service_context.has_definition ctx ""))

let test_define_rejects_duplicate_name () =
  let first = definition "same" [] (fun () -> 1) in
  let duplicate = definition "same" [] (fun () -> 2) in
  let ctx = define (Service_context.create ()) first in
  let _ = expect_error "duplicate" (Service_context.define ctx duplicate) in
  assert (Service_context.has_definition ctx "same");
  let ctx = activate ctx in
  assert (Service_context.get ctx first = Some 1)

let test_missing_dependency_fails_before_any_factory () =
  let log = ref [] in
  let factory name () =
    log := !log @ [name]
  in
  let independent = definition "independent" [] (factory "independent") in
  let broken = definition "broken" ["absent"] (factory "broken") in
  let ctx = define (Service_context.create ()) independent in
  let ctx = define ctx broken in
  let error = expect_error "missing" (Service_context.activate ctx) in
  assert (contains error "absent");
  assert (!log = []);
  assert (Service_context.activated ctx = []);
  assert (not (Service_context.is_active ctx "independent"))

let test_cycle_fails_before_any_factory () =
  let log = ref [] in
  let factory name () =
    log := !log @ [name]
  in
  let independent = definition "independent" [] (factory "independent") in
  let a = definition "a" ["b"] (factory "a") in
  let b = definition "b" ["a"] (factory "b") in
  let ctx = define (Service_context.create ()) independent in
  let ctx = define ctx a in
  let ctx = define ctx b in
  let _ = expect_error "cycle" (Service_context.activate ctx) in
  assert (!log = []);
  assert (Service_context.activated ctx = [])

let test_self_cycle_is_rejected () =
  let log = ref [] in
  let self =
    definition "self" ["self"]
      (fun () ->
        log := !log @ ["self"])
  in
  let ctx = define (Service_context.create ()) self in
  let _ = expect_error "cycle" (Service_context.activate ctx) in
  assert (!log = [])

let test_diamond_dependency_creates_once () =
  let log = ref [] in
  let factory name value () =
    log := !log @ [name];
    value
  in
  let top =
    definition "top" ["left"; "right"] (factory "top" "top")
  in
  let left = definition "left" ["base"] (factory "left" "left") in
  let right = definition "right" ["base"] (factory "right" "right") in
  let base = definition "base" [] (factory "base" "base") in
  let ctx = Service_context.create () in
  let ctx = define ctx top in
  let ctx = define ctx left in
  let ctx = define ctx right in
  let ctx = define ctx base in
  let ctx = activate ctx in
  assert (!log = ["base"; "left"; "right"; "top"]);
  assert (Service_context.activated ctx = ["base"; "left"; "right"; "top"])

let test_factory_failure_commits_nothing () =
  let log = ref [] in
  let factory name value () =
    log := !log @ [name];
    value
  in
  let existing =
    definition "existing" [] (factory "existing" "existing")
  in
  let first = definition "first" [] (factory "first" "first") in
  let failing =
    definition "failing" []
      (fun () ->
        log := !log @ ["failing"];
        failwith "boom")
  in
  let ctx = define (Service_context.create ()) existing in
  let ctx = activate ctx in
  let ctx = define ctx first in
  let ctx = define ctx failing in
  let error = expect_error "failing" (Service_context.activate ctx) in
  assert (contains error "boom");
  assert (!log = ["existing"; "first"; "failing"]);
  assert (Service_context.activated ctx = ["existing"]);
  assert (Service_context.is_active ctx "existing");
  assert (not (Service_context.is_active ctx "first"));
  assert (Service_context.get ctx existing = Some "existing");
  assert (Service_context.get ctx first = None)

let test_retry_after_failure_and_later_definition () =
  let existing_count = ref 0 in
  let first_count = ref 0 in
  let failing_count = ref 0 in
  let later_count = ref 0 in
  let fail_next = ref true in
  let existing =
    definition "existing" []
      (fun () ->
        incr existing_count;
        "existing")
  in
  let first =
    definition "first" []
      (fun () ->
        incr first_count;
        "first")
  in
  let failing =
    definition "failing" []
      (fun () ->
        incr failing_count;
        if !fail_next then (
          fail_next := false;
          failwith "boom")
        else "recovered")
  in
  let ctx = define (Service_context.create ()) existing in
  let ctx = activate ctx in
  let ctx = define ctx first in
  let ctx = define ctx failing in
  let _ = expect_error "failing" (Service_context.activate ctx) in
  let later =
    definition "later" ["first"]
      (fun () ->
        incr later_count;
        "later")
  in
  let ctx = define ctx later in
  let ctx = activate ctx in
  assert (!existing_count = 1);
  assert (!first_count = 2);
  assert (!failing_count = 2);
  assert (!later_count = 1);
  assert (Service_context.activated ctx =
            ["existing"; "first"; "failing"; "later"]);
  assert (Service_context.get ctx existing = Some "existing");
  assert (Service_context.get ctx first = Some "first");
  assert (Service_context.get ctx failing = Some "recovered");
  assert (Service_context.get ctx later = Some "later")

let test_activate_is_idempotent () =
  let count = ref 0 in
  let service =
    definition "once" []
      (fun () ->
        incr count;
        "value")
  in
  let ctx = define (Service_context.create ()) service in
  assert (Service_context.has_definition ctx "once");
  assert (not (Service_context.is_active ctx "once"));
  let ctx = activate ctx in
  let ctx = activate ctx in
  assert (!count = 1);
  assert (Service_context.is_active ctx "once");
  assert (Service_context.activated ctx = ["once"])

let test_get_requires_exact_registered_active_definition () =
  let number = definition "number" [] (fun () -> 42) in
  let text = definition "text" [] (fun () -> "hello") in
  let same_name = { number with Service_context.create = (fun () -> 99) } in
  let ctx = define (Service_context.create ()) number in
  let ctx = define ctx text in
  assert (Service_context.get ctx number = None);
  let ctx = activate ctx in
  assert (Service_context.get ctx number = Some 42);
  assert (Service_context.get ctx text = Some "hello");
  assert (Service_context.get ctx same_name = None);
  let other_context = define (Service_context.create ()) number in
  assert (Service_context.get other_context number = None)

let () =
  test_dependency_order_precedes_definition_order ();
  test_define_rejects_empty_name ();
  test_define_rejects_duplicate_name ();
  test_missing_dependency_fails_before_any_factory ();
  test_cycle_fails_before_any_factory ();
  test_self_cycle_is_rejected ();
  test_diamond_dependency_creates_once ();
  test_factory_failure_commits_nothing ();
  test_retry_after_failure_and_later_definition ();
  test_activate_is_idempotent ();
  test_get_requires_exact_registered_active_definition ();
  print_endline "test_service_context: ok"
