module Content = Ocaml_agent.Content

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

let expect_error result fragment =
  match result with
  | Error error -> assert (contains error fragment)
  | Ok _ -> failwith ("expected Error containing: " ^ fragment)

let test_role () =
  assert (Content.role (`Assoc ["role", `String "user"]) = Some "user");
  assert (Content.role (`Assoc ["role", `Int 1]) = None);
  assert (Content.role (`Assoc []) = None);
  assert (Content.role (`String "x") = None)

let test_text_string_content () =
  assert (ok (Content.text (`Assoc ["content", `String "hello"])) = "hello");
  assert (ok (Content.text (`Assoc ["content", `List []])) = "");
  expect_error (Content.text (`Assoc [])) "message has no content";
  expect_error (Content.text (`Assoc ["content", `Int 1]))
    "message content must be a string or an array"

let test_text_blocks () =
  let text blocks = ok (Content.text (`Assoc ["content", `List blocks])) in
  assert
    (text [`Assoc ["type", `String "text"; "text", `String "one"];
           `Assoc ["type", `String "text"; "text", `String "two"]]
     = "one\n\ntwo");
  assert
    (text [`Assoc ["type", `String "thinking"; "thinking", `String "hmm"]]
     = "> Thinking\n> hmm");
  expect_error
    (Content.text (`Assoc ["content", `List [`Assoc ["type", `String "text"]]]))
    "text content block has no text";
  expect_error
    (Content.text (`Assoc ["content", `List [`Assoc ["type", `String "thinking"]]]))
    "thinking content block has no thinking text"

let test_tool_call_and_other_blocks () =
  let text blocks = ok (Content.text (`Assoc ["content", `List blocks])) in
  assert
    (text
       [`Assoc
          ["type", `String "toolCall"; "name", `String "shell";
           "arguments", `Assoc ["command", `String "ls"]]]
     = "> [toolCall: shell {\"command\":\"ls\"}]");
  assert
    (text [`Assoc ["type", `String "toolCall"]]
     = "> [toolCall: unknown {}]");
  expect_error
    (Content.text
       (`Assoc ["content", `List [`Assoc ["type", `String "image"; "src", `String "x"]]]))
    "image content";
  assert
    (text [`Assoc ["text", `String "orphan"]]
     = "> [content block without type {\"text\":\"orphan\"}]")

let test_text_error_propagates () =
  expect_error
    (Content.text
       (`Assoc
          ["content",
           `List
             [`Assoc ["type", `String "text"; "text", `String "fine"];
              `Assoc ["type", `String "text"]]]))
    "text content block has no text"

let () =
  test_role ();
  test_text_string_content ();
  test_text_blocks ();
  test_tool_call_and_other_blocks ();
  test_text_error_propagates ();
  print_endline "test_content: ok"
