module Component = Ocaml_agent.Component
open Component

let all_states =
  [ Unmounted; Mounting; Mounted; Active; Deactivating; Unmounting; Failed ]

let legal_pairs =
  [
    (Unmounted, Mounting);
    (Mounting, Mounted);
    (Mounting, Failed);
    (Mounted, Active);
    (Mounted, Failed);
    (Mounted, Unmounting);
    (Active, Deactivating);
    (Deactivating, Mounted);
    (Failed, Unmounting);
    (Unmounting, Unmounted);
    (Unmounting, Failed);
  ]

let dep name dependency_state = { name; dependency_state }

let expect_ok = function
  | Ok () -> ()
  | Error error -> failwith error

let expect_error expected = function
  | Error error -> assert (error = expected)
  | Ok () -> failwith ("expected error: " ^ expected)

let expect_invalid_transition source target f =
  match f () with
  | _ -> failwith "invalid transition was accepted"
  | exception Invalid_transition (actual_source, actual_target) ->
    assert (actual_source = source);
    assert (actual_target = target)

let expect_invalid_registration f =
  match f () with
  | _ -> failwith "invalid registration was accepted"
  | exception Invalid_registration _ -> ()

let component_in target =
  let component = create () in
  (match target with
  | Unmounted -> ()
  | Mounting -> transition component Mounting
  | Mounted ->
    transition component Mounting;
    transition component Mounted
  | Active ->
    transition component Mounting;
    transition component Mounted;
    transition component Active
  | Deactivating ->
    transition component Mounting;
    transition component Mounted;
    transition component Active;
    transition component Deactivating
  | Unmounting ->
    transition component Mounting;
    transition component Mounted;
    transition component Unmounting
  | Failed ->
    transition component Mounting;
    transition component Failed);
  component

let mount_empty () =
  let component = create () in
  expect_ok
    (mount ~dependencies:[]
       (fun ~register -> ignore register; Ok ())
       component);
  component

let activate_empty component =
  expect_ok
    (activate ~dependencies:[]
       (fun ~register -> ignore register; Ok ())
       component)

let record_disposer events name result () =
  events := !events @ [ name ];
  result

let test_state_names () =
  assert (
    List.map state_to_string all_states
    = [ "unmounted"; "mounting"; "mounted"; "active"; "deactivating";
        "unmounting"; "failed" ])

let test_exhaustive_transition_table () =
  List.iter
    (fun source ->
      List.iter
        (fun target ->
          let component = component_in source in
          if List.mem (source, target) legal_pairs then (
            transition component target;
            assert (state component = target))
          else (
            expect_invalid_transition source target (fun () ->
                transition component target);
            assert (state component = source)))
        all_states)
    all_states

let test_active_unmount_is_rejected () =
  let component = component_in Active in
  expect_invalid_transition Active Unmounting (fun () -> unmount component);
  assert (state component = Active)

let test_failed_remount_is_rejected () =
  let component = component_in Failed in
  let work_called = ref false in
  expect_invalid_transition Failed Mounting (fun () ->
      mount ~dependencies:[]
        (fun ~register ->
          ignore register;
          work_called := true;
          Ok ())
        component);
  assert (not !work_called);
  assert (state component = Failed)

let test_mounted_remount_is_rejected () =
  let component = component_in Mounted in
  expect_invalid_transition Mounted Mounting (fun () ->
      mount ~dependencies:[]
        (fun ~register -> ignore register; Ok ())
        component);
  assert (state component = Mounted)

let test_second_unmount_is_rejected () =
  let component = component_in Mounted in
  expect_ok (unmount component);
  assert (state component = Unmounted);
  expect_invalid_transition Unmounted Unmounting (fun () ->
      unmount component)

let dependency_cases =
  [
    ("missing", None, "dependency second is missing");
    ("failed", Some Failed, "dependency second is failed");
    ("not active", Some Mounted, "dependency second is mounted");
  ]

let test_dependency_checks_use_declared_order () =
  let mounting = create () in
  expect_error "dependency first is failed"
    (mount
       ~dependencies:[ dep "first" (Some Failed); dep "second" None ]
       (fun ~register -> ignore register; Ok ())
       mounting);
  assert (state mounting = Unmounted);
  let activating = mount_empty () in
  expect_error "dependency first is missing"
    (activate
       ~dependencies:[ dep "first" None; dep "second" (Some Failed) ]
       (fun ~register -> ignore register; Ok ())
       activating);
  assert (state activating = Mounted)

let test_mount_dependency_precheck () =
  List.iter
    (fun (_label, dependency_state, expected) ->
      let component = create () in
      let events = ref [] in
      let work_called = ref false in
      let result =
        mount
          ~dependencies:
            [ dep "first" (Some Active); dep "second" dependency_state;
              dep "third" None ]
          (fun ~register ->
            work_called := true;
            register "own" (record_disposer events "own" (Ok ()));
            Ok ())
          component
      in
      expect_error expected result;
      assert (not !work_called);
      assert (state component = Unmounted);
      assert (!events = []))
    dependency_cases

let test_activation_dependency_precheck () =
  List.iter
    (fun (_label, dependency_state, expected) ->
      let component = create () in
      let events = ref [] in
      let work_called = ref false in
      expect_ok
        (mount ~dependencies:[]
           (fun ~register ->
             register "mount" (record_disposer events "mount" (Ok ()));
             Ok ())
           component);
      let result =
        activate
          ~dependencies:
            [ dep "first" (Some Active); dep "second" dependency_state;
              dep "third" None ]
          (fun ~register ->
            work_called := true;
            register "activation" (record_disposer events "activation" (Ok ()));
            Ok ())
          component
      in
      expect_error expected result;
      assert (not !work_called);
      assert (state component = Mounted);
      assert (!events = []))
    dependency_cases

let test_active_dependencies_allow_lifecycle_work () =
  let component = create () in
  let dependencies = [ dep "service" (Some Active) ] in
  expect_ok
    (mount ~dependencies
       (fun ~register ->
         register "mount" (fun () -> Ok ());
         Ok ())
       component);
  assert (state component = Mounted);
  expect_ok
    (activate ~dependencies
       (fun ~register ->
         register "activation" (fun () -> Ok ());
         Ok ())
       component);
  assert (state component = Active)

let test_registration_rejected_outside_ownership_window () =
  List.iter
    (fun source ->
      let component = component_in source in
      expect_invalid_registration (fun () ->
          register component "owned" (fun () -> Ok ()));
      assert (state component = source))
    [ Unmounted; Mounted; Deactivating; Unmounting; Failed ]

let test_registration_during_activation_attempt () =
  let component = mount_empty () in
  let events = ref [] in
  let state_during_work = ref Unmounted in
  expect_ok
    (activate ~dependencies:[]
       (fun ~register ->
         state_during_work := state component;
         register "activation" (record_disposer events "activation" (Ok ()));
         Ok ())
       component);
  assert (!state_during_work = Mounted);
  assert (state component = Active);
  register component "active" (record_disposer events "active" (Ok ()));
  deactivate component;
  expect_ok (unmount component);
  assert (!events = [ "active"; "activation" ])

let test_failed_mount_disposes_reverse_once () =
  let component = create () in
  let events = ref [] in
  let result =
    mount ~dependencies:[]
      (fun ~register ->
        register "first" (record_disposer events "first" (Ok ()));
        register "second" (record_disposer events "second" (Ok ()));
        register "third" (record_disposer events "third" (Ok ()));
        Error "mount work")
      component
  in
  expect_error "mount work" result;
  assert (state component = Failed);
  assert (!events = [ "third"; "second"; "first" ]);
  expect_ok (unmount component);
  assert (state component = Unmounted);
  assert (!events = [ "third"; "second"; "first" ])

let test_failed_mount_error_precedence () =
  let component = create () in
  let events = ref [] in
  let result =
    mount ~dependencies:[]
      (fun ~register ->
        register "first" (record_disposer events "first" (Ok ()));
        register "second"
          (record_disposer events "second" (Error "second dispose"));
        register "third"
          (record_disposer events "third" (Error "third dispose"));
        Error "mount work")
      component
  in
  expect_error "mount work; disposer \"third\": third dispose" result;
  assert (state component = Failed);
  assert (!events = [ "third"; "second"; "first" ]);
  expect_ok (unmount component);
  assert (state component = Unmounted);
  assert (!events = [ "third"; "second"; "first" ])

let test_failed_activation_rolls_back_all_owned_registrations () =
  let component = create () in
  let events = ref [] in
  expect_ok
    (mount ~dependencies:[]
       (fun ~register ->
         register "mount" (record_disposer events "mount" (Ok ()));
         Ok ())
       component);
  let result =
    activate ~dependencies:[]
      (fun ~register ->
        register "activation-first"
          (record_disposer events "activation-first" (Ok ()));
        register "activation-second"
          (record_disposer events "activation-second" (Ok ()));
        Error "activation work")
      component
  in
  expect_error "activation work" result;
  assert (state component = Failed);
  assert (!events = [ "activation-second"; "activation-first"; "mount" ]);
  expect_ok (unmount component);
  assert (state component = Unmounted);
  assert (!events = [ "activation-second"; "activation-first"; "mount" ])

let test_failed_activation_error_precedence () =
  let component = mount_empty () in
  let events = ref [] in
  let result =
    activate ~dependencies:[]
      (fun ~register ->
        register "first" (record_disposer events "first" (Ok ()));
        register "second"
          (record_disposer events "second" (Error "activation disposer"));
        Error "activation work")
      component
  in
  expect_error "activation work; disposer \"second\": activation disposer"
    result;
  assert (state component = Failed);
  assert (!events = [ "second"; "first" ])

let test_unmount_failure_then_retry_does_not_redispose () =
  let component = create () in
  let events = ref [] in
  expect_ok
    (mount ~dependencies:[]
       (fun ~register ->
         register "first" (record_disposer events "first" (Ok ()));
         register "second"
           (record_disposer events "second" (Error "second unmount"));
         register "third"
           (record_disposer events "third" (Error "third unmount"));
         Ok ())
       component);
  expect_error "disposer \"third\": third unmount" (unmount component);
  assert (state component = Failed);
  assert (!events = [ "third"; "second"; "first" ]);
  expect_ok (unmount component);
  assert (state component = Unmounted);
  assert (!events = [ "third"; "second"; "first" ])

let test_deactivation_retains_registrations () =
  let component = create () in
  let events = ref [] in
  expect_ok
    (mount ~dependencies:[]
       (fun ~register ->
         register "owned" (record_disposer events "owned" (Ok ()));
         Ok ())
       component);
  activate_empty component;
  deactivate component;
  assert (state component = Mounted);
  assert (!events = []);
  expect_ok (unmount component);
  assert (!events = [ "owned" ])

let test_successful_unmount_disposes_in_reverse_order () =
  let component = create () in
  let events = ref [] in
  expect_ok
    (mount ~dependencies:[]
       (fun ~register ->
         register "mount" (record_disposer events "mount" (Ok ()));
         Ok ())
       component);
  expect_ok
    (activate ~dependencies:[]
       (fun ~register ->
         register "activation"
           (record_disposer events "activation" (Ok ()));
         Ok ())
       component);
  register component "active" (record_disposer events "active" (Ok ()));
  deactivate component;
  expect_ok (unmount component);
  assert (state component = Unmounted);
  assert (!events = [ "active"; "activation"; "mount" ])

let test_ownership_isolation_between_components () =
  let first = create () in
  let second = create () in
  let first_events = ref [] in
  let second_events = ref [] in
  expect_ok
    (mount ~dependencies:[]
       (fun ~register ->
         register "first-mount"
           (record_disposer first_events "first-mount" (Ok ()));
         Ok ())
       first);
  expect_ok
    (mount ~dependencies:[]
       (fun ~register ->
         register "second-mount"
           (record_disposer second_events "second-mount" (Ok ()));
         Ok ())
       second);
  activate_empty second;
  let result =
    activate ~dependencies:[]
      (fun ~register ->
        register "first-activation"
          (record_disposer first_events "first-activation" (Ok ()));
        Error "first activation")
      first
  in
  expect_error "first activation" result;
  assert (state first = Failed);
  assert (state second = Active);
  assert (!first_events = [ "first-activation"; "first-mount" ]);
  assert (!second_events = []);
  expect_ok (unmount first);
  assert (!first_events = [ "first-activation"; "first-mount" ]);
  deactivate second;
  expect_ok (unmount second);
  assert (!second_events = [ "second-mount" ])

let () =
  test_state_names ();
  test_exhaustive_transition_table ();
  test_active_unmount_is_rejected ();
  test_failed_remount_is_rejected ();
  test_mounted_remount_is_rejected ();
  test_second_unmount_is_rejected ();
  test_dependency_checks_use_declared_order ();
  test_mount_dependency_precheck ();
  test_activation_dependency_precheck ();
  test_active_dependencies_allow_lifecycle_work ();
  test_registration_rejected_outside_ownership_window ();
  test_registration_during_activation_attempt ();
  test_failed_mount_disposes_reverse_once ();
  test_failed_mount_error_precedence ();
  test_failed_activation_rolls_back_all_owned_registrations ();
  test_failed_activation_error_precedence ();
  test_unmount_failure_then_retry_does_not_redispose ();
  test_deactivation_retains_registrations ();
  test_successful_unmount_disposes_in_reverse_order ();
  test_ownership_isolation_between_components ();
  print_endline "test_component: ok"
