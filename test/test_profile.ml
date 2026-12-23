module Profile = Boilerplate.Profile
open Profile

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

let profile name patch = Profile { name; patch }
let bundle name members = Bundle { name; members }
let entry key value source = { key; value; source }
let define registry definition = ok (Profile.define registry definition)
let resolve registry ~base ~select = ok (Profile.resolve registry ~base ~select)

let test_shared_namespace_and_sorted_names () =
  let empty = Profile.create () in
  assert (Profile.names empty = []);
  let zeta = profile "zeta" [] in
  let alpha = bundle "alpha" [ "zeta" ] in
  let middle = profile "middle" [] in
  let registry = define (define (define empty zeta) alpha) middle in
  assert (Profile.has registry "alpha");
  assert (Profile.has registry "zeta");
  assert (not (Profile.has registry "missing"));
  assert (Profile.lookup registry "alpha" = Some alpha);
  assert (Profile.lookup registry "missing" = None);
  assert (Profile.names registry = [ "alpha"; "middle"; "zeta" ]);
  let error =
    expect_error "duplicate" (Profile.define registry (bundle "zeta" []))
  in
  assert (contains error "zeta");
  assert (Profile.lookup registry "zeta" = Some zeta)

let test_empty_and_whitespace_names_are_rejected () =
  List.iter
    (fun name ->
      List.iter
        (fun definition ->
          let registry = Profile.create () in
          let _ = expect_error "name" (Profile.define registry definition) in
          assert (Profile.names registry = []))
        [ profile name []; bundle name [] ])
    [ ""; " "; "\t\n" ]

let test_invalid_keys_are_rejected () =
  let invalid_keys =
    [ ""; " "; "two words"; "a=b"; "a\tb"; "a\nb"; "a\001b"; "\127" ]
  in
  List.iter
    (fun key ->
      let registry = Profile.create () in
      let result = Profile.define registry (profile "bad" [ (key, "value") ]) in
      let _ = expect_error "invalid key" result in
      assert (Profile.names registry = []))
    invalid_keys

let test_conflicting_duplicate_patch_key_is_rejected () =
  let first_value = "sk-first-secret-looking-value" in
  let second_value = "sk-second-secret-looking-value" in
  let registry = define (Profile.create ()) (profile "existing" []) in
  let error =
    expect_error "token"
      (Profile.define registry
         (profile "bad"
            [ ("token", first_value); ("token", second_value) ]))
  in
  assert (contains error "bad");
  assert (contains error "token");
  assert (not (contains error first_value));
  assert (not (contains error second_value));
  assert (Profile.names registry = [ "existing" ]);
  assert (not (Profile.has registry "bad"))

let test_identical_duplicate_patch_values_are_idempotent () =
  let registry =
    define (Profile.create ())
      (profile "same" [ ("key", "value"); ("key", "value") ])
  in
  let once =
    resolve registry ~base:[] ~select:[ "same" ]
  in
  assert (once = [ entry "key" "value" (Definition "same") ]);
  assert (resolve registry ~base:[] ~select:[ "same"; "same" ] = once)

let test_duplicate_define_leaves_registry_unchanged () =
  let original = profile "same" [ ("key", "original") ] in
  let registry = define (Profile.create ()) original in
  let duplicate = profile "same" [ ("key", "replacement") ] in
  let _ = expect_error "duplicate" (Profile.define registry duplicate) in
  assert (Profile.lookup registry "same" = Some original);
  assert (
    resolve registry ~base:[] ~select:[ "same" ]
    = [ entry "key" "original" (Definition "same") ]);
  let extended = define registry (profile "other" []) in
  assert (not (Profile.has registry "other"));
  assert (Profile.has extended "other")

let test_base_deduplication_sorting_and_empty_selection () =
  let base = [ ("z", "last"); ("a", "first"); ("a", "first") ] in
  let entries = resolve (Profile.create ()) ~base ~select:[] in
  assert (entries = [ entry "a" "first" Base; entry "z" "last" Base ]);
  assert (Profile.get entries "a" = Some "first");
  assert (Profile.get entries "missing" = None);
  assert (Profile.to_environment entries = [ ("a", "first"); ("z", "last") ])

let test_base_conflict_names_only_the_key () =
  let first_value = "base-secret-looking-one" in
  let second_value = "base-secret-looking-two" in
  let error =
    expect_error "\"token\""
      (Profile.resolve (Profile.create ())
         ~base:[ ("token", first_value); ("token", second_value) ]
         ~select:[])
  in
  assert (contains error "base");
  assert (not (contains error first_value));
  assert (not (contains error second_value))

let test_invalid_base_key_is_rejected () =
  let _ =
    expect_error "invalid key"
      (Profile.resolve (Profile.create ()) ~base:[ ("bad key", "value") ]
         ~select:[])
  in
  ()

let test_profile_override_and_provenance () =
  let definition =
    profile "p"
      [ ("new", "n"); ("override", "p-value"); ("same", "base") ]
  in
  let registry = define (Profile.create ()) definition in
  let entries =
    resolve registry
      ~base:[ ("base_only", "b"); ("override", "base"); ("same", "base") ]
      ~select:[ "p" ]
  in
  assert (
    entries
    = [ entry "base_only" "b" Base;
        entry "new" "n" (Definition "p");
        entry "override" "p-value" (Definition "p");
        entry "same" "base" Base ]);
  assert (Profile.get entries "override" = Some "p-value");
  assert (
    Profile.to_environment entries
    = [ ("base_only", "b"); ("new", "n"); ("override", "p-value");
        ("same", "base") ])

let test_identical_repeats_keep_first_source_and_are_idempotent () =
  let first = profile "first" [ ("shared", "same"); ("first_only", "yes") ] in
  let second = profile "second" [ ("shared", "same") ] in
  let registry =
    define (define (Profile.create ()) first) second
  in
  let once = resolve registry ~base:[] ~select:[ "first" ] in
  let twice = resolve registry ~base:[] ~select:[ "first"; "first" ] in
  assert (twice = once);
  let both = resolve registry ~base:[] ~select:[ "first"; "second" ] in
  assert (
    List.filter (fun entry -> entry.key = "shared") both
    = [ entry "shared" "same" (Definition "first") ]);
  assert (resolve registry ~base:[] ~select:[ "first"; "second" ] = both)

let test_definition_conflict_does_not_expose_values () =
  let first_value = "sk-first-secret-looking-value" in
  let second_value = "sk-second-secret-looking-value" in
  let registry =
    define (define (Profile.create ()) (profile "first" [ ("token", first_value) ]))
      (profile "second" [ ("token", second_value) ])
  in
  let error =
    expect_error "token"
      (Profile.resolve registry ~base:[] ~select:[ "first"; "second" ])
  in
  assert (contains error "first");
  assert (contains error "second");
  assert (not (contains error first_value));
  assert (not (contains error second_value))

let test_unknown_selection_and_bundle_member () =
  let known = profile "known" [] in
  let bad = bundle "bad" [ "known"; "missing_member" ] in
  let registry = define (define (Profile.create ()) known) bad in
  let selection_error =
    expect_error "unknown"
      (Profile.resolve registry ~base:[] ~select:[ "missing_selection" ])
  in
  assert (contains selection_error "missing_selection");
  let member_error =
    expect_error "unknown" (Profile.resolve registry ~base:[] ~select:[ "bad" ])
  in
  assert (contains member_error "missing_member")

let test_direct_bundle_cycle () =
  let registry = define (Profile.create ()) (bundle "self" [ "self" ]) in
  let error =
    expect_error "cycle" (Profile.resolve registry ~base:[] ~select:[ "self" ])
  in
  assert (contains error "self")

let test_indirect_bundle_cycle () =
  let registry =
    define
      (define
         (define (Profile.create ()) (bundle "a" [ "b" ]))
         (bundle "b" [ "c" ]))
      (bundle "c" [ "a" ])
  in
  let _ =
    expect_error "cycle" (Profile.resolve registry ~base:[] ~select:[ "a" ])
  in
  ()

let test_diamond_is_allowed () =
  let shared = profile "shared" [ ("shared", "yes") ] in
  let left = profile "left" [ ("left", "yes") ] in
  let right = profile "right" [ ("right", "yes") ] in
  let left_bundle = bundle "left_bundle" [ "shared"; "left" ] in
  let right_bundle = bundle "right_bundle" [ "shared"; "right" ] in
  let top = bundle "top" [ "left_bundle"; "right_bundle" ] in
  let registry = define (Profile.create ()) shared in
  let registry = define registry left in
  let registry = define registry right in
  let registry = define registry left_bundle in
  let registry = define registry right_bundle in
  let registry = define registry top in
  let entries = resolve registry ~base:[] ~select:[ "top" ] in
  assert (
    entries
    = [ entry "left" "yes" (Definition "left");
        entry "right" "yes" (Definition "right");
        entry "shared" "yes" (Definition "shared") ]);
  assert (entries = resolve registry ~base:[] ~select:[ "shared"; "left"; "right" ])

let test_diamond_reexpands_shared_definition () =
  let shared = profile "shared" [ ("key", "base") ] in
  let left = profile "left" [ ("key", "left") ] in
  let left_bundle = bundle "left_bundle" [ "shared"; "left" ] in
  let right_bundle = bundle "right_bundle" [ "shared" ] in
  let top = bundle "top" [ "left_bundle"; "right_bundle" ] in
  let registry = define (Profile.create ()) shared in
  let registry = define registry left in
  let registry = define registry left_bundle in
  let registry = define registry right_bundle in
  let registry = define registry top in
  let error =
    expect_error "key"
      (Profile.resolve registry ~base:[ ("key", "base") ] ~select:[ "top" ])
  in
  assert (contains error "left");
  assert (contains error "shared")

let test_declared_order_controls_first_source () =
  let first = profile "first" [ ("key", "same") ] in
  let second = profile "second" [ ("key", "same") ] in
  let top = bundle "top" [ "first"; "second" ] in
  let registry =
    define
      (define (define (Profile.create ()) first) second)
      top
  in
  let entries = resolve registry ~base:[] ~select:[ "top" ] in
  assert (entries = [ entry "key" "same" (Definition "first") ]);
  let reversed = resolve registry ~base:[] ~select:[ "second"; "first" ] in
  assert (reversed = [ entry "key" "same" (Definition "second") ])

let test_empty_patch_and_bundle_return_deduped_base () =
  let empty_profile = profile "empty_profile" [] in
  let empty_bundle = bundle "empty_bundle" [] in
  let registry =
    define (define (Profile.create ()) empty_profile) empty_bundle
  in
  let base = [ ("b", "2"); ("a", "1"); ("a", "1") ] in
  let expected = resolve registry ~base ~select:[] in
  assert (resolve registry ~base ~select:[ "empty_profile" ] = expected);
  assert (resolve registry ~base ~select:[ "empty_bundle" ] = expected);
  assert (
    resolve registry ~base ~select:[ "empty_profile"; "empty_bundle" ]
    = expected)

let test_environment_is_sorted_and_unique_without_provenance () =
  let entries =
    [ entry "z" "last" Base; entry "a" "first" (Definition "p");
      entry "a" "first" (Definition "p") ]
  in
  assert (Profile.to_environment entries = [ ("a", "first"); ("z", "last") ])

let () =
  test_shared_namespace_and_sorted_names ();
  test_empty_and_whitespace_names_are_rejected ();
  test_invalid_keys_are_rejected ();
  test_conflicting_duplicate_patch_key_is_rejected ();
  test_identical_duplicate_patch_values_are_idempotent ();
  test_duplicate_define_leaves_registry_unchanged ();
  test_base_deduplication_sorting_and_empty_selection ();
  test_base_conflict_names_only_the_key ();
  test_invalid_base_key_is_rejected ();
  test_profile_override_and_provenance ();
  test_identical_repeats_keep_first_source_and_are_idempotent ();
  test_definition_conflict_does_not_expose_values ();
  test_unknown_selection_and_bundle_member ();
  test_direct_bundle_cycle ();
  test_indirect_bundle_cycle ();
  test_diamond_is_allowed ();
  test_diamond_reexpands_shared_definition ();
  test_declared_order_controls_first_source ();
  test_empty_patch_and_bundle_return_deduped_base ();
  test_environment_is_sorted_and_unique_without_provenance ();
  print_endline "test_profile: ok"
