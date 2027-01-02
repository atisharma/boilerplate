module Markdown = Boilerplate.Tui_markdown
module State = Boilerplate.Tui_state
module Images = Boilerplate.Tui_images
module Editor = Boilerplate.Tui_editor
module Keys = Boilerplate.Tui_keys
module Sessions = Boilerplate.Tui_sessions
module Session = Boilerplate.Session
module Jsonl = Boilerplate.Jsonl
module View = Boilerplate.Tui_view
module Rpc = Boilerplate.Rpc
module Tui = Boilerplate.Tui
module Store = Boilerplate.Store
module Latex = Boilerplate.Tui_latex
module Style = Boilerplate.Terminal_style
module Terminal_title = Boilerplate.Terminal_title
module State_report = Boilerplate.State_report

let ok = function Ok value -> value | Error error -> failwith error
let contains text fragment =
  let length = String.length fragment in
  let rec loop index =
    index + length <= String.length text
    && (String.sub text index length = fragment || loop (index + 1))
  in
  loop 0

let index_of text fragment =
  let length = String.length fragment in
  let rec loop index =
    if index + length > String.length text then -1
    else if String.sub text index length = fragment then index
    else loop (index + 1)
  in
  loop 0

let write path text =
  let channel = open_out_bin path in
  Fun.protect ~finally:(fun () -> close_out channel) (fun () -> output_string channel text)

let read_all channel =
  let buffer = Buffer.create 4096 in
  (try
     while true do
       Buffer.add_string buffer (input_line channel);
       Buffer.add_char buffer '\n'
     done
   with End_of_file -> ());
  Buffer.contents buffer

let rec remove_tree path =
  if (Unix.lstat path).Unix.st_kind = Unix.S_DIR then (
    Array.iter (fun name -> remove_tree (Filename.concat path name)) (Sys.readdir path);
    Unix.rmdir path)
  else Sys.remove path

let with_temp_dir f =
  let path = Filename.temp_file "boilerplate-tui-test" "" in
  Sys.remove path;
  Unix.mkdir path 0o755;
  Fun.protect ~finally:(fun () -> remove_tree path) (fun () -> f path)

let plain lines = Markdown.lines_text lines |> String.concat "\n"
let span text = [ { Markdown.text; style = Markdown.default_style } ]

let render_ansi image =
  let buffer = Buffer.create 256 in
  Notty.Render.to_buffer buffer Notty.Cap.ansi (0, 0)
    (Notty.I.width image, Notty.I.height image) image;
  Buffer.contents buffer

let test_markdown_blocks_and_inlines () =
  let rendered =
    Markdown.render
      "# Head\n**bold** and *em* and `code`\n- item\n> quote\n[site](https://example.com)\n```ocaml\nlet x = 1\n```"
  in
  let text = plain rendered in
  assert (contains text "Head");
  assert (contains text "bold");
  assert (contains text "em");
  assert (contains text "code");
  assert (contains text "- item");
  assert (contains text "> quote");
  assert (contains text "site <https://example.com>");
  assert (contains text "let x = 1");
  assert (not (contains text "```"));
  let spans = List.concat rendered in
  assert (List.exists (fun item -> item.Markdown.style.bold) spans);
  assert (List.exists (fun item -> item.Markdown.style.italic) spans);
  assert (List.exists (fun item -> item.Markdown.style.code) spans)

let test_markdown_tables () =
  let rendered =
    Markdown.render
      "| Name | Value |\n|------|-------|\n| Alpha | 1 |\n| Beta | 2 |"
  in
  let text = plain rendered in
  assert (contains text "Name");
  assert (contains text "Value");
  assert (contains text "Alpha");
  assert (contains text "Beta");
  assert (contains text "|");
  assert (contains text "-");
  let lines = Markdown.lines_text rendered in
  assert (List.length lines >= 4)

let test_markdown_cmarkit_tables () =
  let lines =
    Markdown.lines_text
      (Markdown.render "| L | C | R |\n|:--|:-:|--:|\n| a | b | c |\n| long | mid | x |")
  in
  assert (List.length lines = 4);
  assert (List.nth lines 2 = " a    |  b  |   c ");
  assert (List.nth lines 3 = " long | mid |   x ");
  let escaped = Markdown.render "| A |\n|---|\n| a \\| b |" in
  assert (List.length (Markdown.lines_text escaped) = 3);
  assert (contains (plain escaped) "a | b");
  let code_pipe =
    Markdown.render "| Code |\n|------|\n| `a|b` |\n| x |"
  in
  assert (List.length (Markdown.lines_text code_pipe) = 4);
  assert (contains (plain code_pipe) "a|b");
  assert
    (List.exists
       (fun item -> item.Markdown.style.code && item.Markdown.text = "a|b")
       (List.concat code_pipe))

let test_markdown_width_aware_tables () =
  let rendered =
    Markdown.render_with_style ~width:24 Markdown.default_style
      "| Name | Description |\n|---|-------------|\n| Alpha | a very long description here |\n| Beta | another long text value |"
  in
  let lines = Markdown.lines_text rendered in
  assert (List.length lines > 4);
  List.iter
    (fun line -> assert (Markdown.display_width line <= 24))
    lines;
  let joined = String.concat "" lines in
  List.iter
    (fun fragment -> assert (contains joined fragment))
    [ "Alpha"; "very"; "long"; "description"; "here"; "another"; "Beta" ];
  let narrow =
    Markdown.render_with_style ~width:5 Markdown.default_style
      "| A | B | C | D |\n|---|---|---|---|\n| alpha | beta | gamma | delta |"
  in
  assert (List.length narrow > 0);
  List.iter
    (fun line -> assert (Markdown.display_width line <= 5))
    (Markdown.lines_text narrow);
  assert (contains (plain narrow) "|");
  let lines = Markdown.lines_text (Markdown.render "first\nsecond") in
  assert (lines = [ "first"; "second" ]);
  let around =
    Markdown.lines_text (Markdown.render "before\n$$\\alpha$$\nafter")
  in
  assert (List.length around = 3);
  assert (List.hd around = "before");
  assert (String.starts_with ~prefix:"  " (List.nth around 1));
  assert (List.nth around 2 = "after");
  let state = State.create ~session_id:"s" ~show_thinking:false in
  State.add_entry state State.Assistant
    "| Name | Description |\n|---|---|\n| Alpha | a very long description here |";
  let transcript =
    View.transcript_lines state ~width:20 |> List.map Markdown.plain
  in
  assert (List.length transcript > 3);
  List.iter
    (fun line -> assert (Markdown.display_width line <= 20))
    transcript

let test_markdown_dollar_and_fenced_math () =
  let inline = Markdown.render "E = $\\alpha$" in
  assert (contains (plain inline) "\xCE\xB1");
  assert
    (List.exists
       (fun item -> item.Markdown.style.tone = Markdown.Math)
       (List.concat inline));
  let display = Markdown.render "$$\\alpha$$" in
  assert (not (contains (plain display) "$$"));
  assert (String.starts_with ~prefix:"  " (Markdown.plain (List.hd display)));
  let fenced =
    Markdown.render "```math\n\\alpha+\\beta\n```"
  in
  assert (contains (plain fenced) "\xCE\xB1");
  assert
    (List.exists
       (fun item -> item.Markdown.style.tone = Markdown.Math)
       (List.concat fenced));
  let code = Markdown.render "`$\\alpha$`" in
  assert (plain code = "$\\alpha$");
  assert
    (not (List.exists
            (fun item -> item.Markdown.style.tone = Markdown.Math)
            (List.concat code)));
  let fenced_code = Markdown.render "```\n$\\alpha$\n```" in
  assert (contains (plain fenced_code) "$\\alpha$");
  let malformed = Markdown.render "$\\frac{a}{b$" in
  assert (plain malformed = "$\\frac{a}{b$");
  let malformed_display = Markdown.render "$$\n\\frac{a}{b\n$$" in
  assert (plain malformed_display = "$$\n\\frac{a}{b\n$$");
  assert
    (not
       (List.exists
          (fun item -> item.Markdown.style.tone = Markdown.Math)
          (List.concat malformed_display)));
  let indented_malformed =
    Markdown.lines_text
      (Markdown.render "$$\n  \\frac{a}{b\n$$")
  in
  assert (indented_malformed = [ "$$"; "  \\frac{a}{b"; "$$" ]);
  let quoted_malformed =
    Markdown.lines_text
      (Markdown.render "> $$\n> \\frac{a}{b\n> $$")
  in
  assert (quoted_malformed = [ "> $$"; "> \\frac{a}{b"; "> $$" ]);
  let list_malformed =
    Markdown.lines_text
      (Markdown.render "- $$\n  \\frac{a}{b\n  $$")
  in
  assert (list_malformed = [ "- $$"; "  \\frac{a}{b"; "  $$" ]);
  assert
    (not
       (List.exists
          (fun item -> item.Markdown.style.tone = Markdown.Math)
          (List.concat malformed)));
  let currency = Markdown.render "$5$" in
  assert (plain currency = "$5$");
  assert
    (not
       (List.exists
          (fun item -> item.Markdown.style.tone = Markdown.Math)
          (List.concat currency)));
  let entities = Markdown.render "&#27;[31m &#10;" in
  let entity_text = plain entities in
  assert (not (contains entity_text "\027"));
  assert (not (contains entity_text "\n"));
  assert (contains entity_text "\\x1B");
  assert (contains entity_text "\\n");
  let entity_link = Markdown.render "[x](https://example.com/&#27;)" in
  assert (not (contains (plain entity_link) "\027"));
  assert (contains (plain entity_link) "\\x1B");
  let footnotes =
    Markdown.render "A [^1] and [very special][^1]\n\n[^1]: note"
  in
  let footnote_text = plain footnotes in
  assert (contains footnote_text "[^1]");
  assert (contains footnote_text "very special");
  assert (contains footnote_text "[^1]: note");
  let blank = Markdown.lines_text (Markdown.render "first\n\nsecond") in
  assert (blank = [ "first"; ""; "second" ]);
  let quoted_blank =
    Markdown.lines_text (Markdown.render "> first\n>\n> second")
  in
  assert (List.exists (fun line -> line = "> ") quoted_blank);
  assert (List.exists (fun line -> line = "> second") quoted_blank);
  let list_blank =
    Markdown.lines_text (Markdown.render "- first\n\n  second")
  in
  assert (List.exists (fun line -> line = "  ") list_blank);
  let list_footnote =
    Markdown.lines_text
      (Markdown.render "- [^1]: first\n\n  second")
  in
  assert (List.exists (fun line -> line = "  second") list_footnote);
  assert
    (not (List.exists (fun line -> line = "- second") list_footnote))

let test_markdown_cmarkit_nested_structure () =
  let lists = plain (Markdown.render "- outer\n  - inner\n- second") in
  assert (contains lists "- outer");
  assert (contains lists "  - inner");
  assert (contains lists "- second");
  let quotes = plain (Markdown.render "> outer\n> > inner") in
  assert (contains quotes "> outer");
  assert (contains quotes "> > inner");
  let nested =
    Markdown.render "**bold and *italic* end** [site](https://example.com) <https://example.com>"
  in
  let spans = List.concat nested in
  assert (contains (plain nested) "bold and italic end");
  assert (contains (plain nested) "site <https://example.com>");
  assert (List.exists (fun item -> item.Markdown.style.bold) spans);
  assert (List.exists (fun item -> item.Markdown.style.italic) spans);
  assert
    (List.exists
       (fun item -> item.Markdown.style.tone = Markdown.Link)
       spans)

let test_markdown_underscore_identifiers () =
  let identifiers = "memory_delete memory_edit scratchpad_update" in
  assert (plain (Markdown.render identifiers) = identifiers);
  let all_italic source expected =
    let rendered = Markdown.render source in
    assert (plain rendered = expected);
    assert
      (List.for_all
         (fun item -> item.Markdown.style.italic)
         (List.concat rendered))
  in
  all_italic "_a_b_" "a_b";
  all_italic "_a__b_" "a__b";
  all_italic "_foo__bar_" "foo__bar";
  all_italic "_\xC3\xA9_" "\xC3\xA9";
  let guillemet_rendered = Markdown.render "\xC2\xAB_em_\xC2\xBB" in
  assert (plain guillemet_rendered = "\xC2\xABem\xC2\xBB");
  assert
    (List.exists
       (fun item ->
         item.Markdown.style.italic && item.Markdown.text = "em")
       (List.concat guillemet_rendered));
  let dash_rendered = Markdown.render "_em_\xE2\x80\x94next" in
  assert (plain dash_rendered = "em\xE2\x80\x94next");
  assert
    (List.exists
       (fun item ->
         item.Markdown.style.italic && item.Markdown.text = "em")
       (List.concat dash_rendered));
  let nbsp_rendered = Markdown.render "_em_\xC2\xA0next" in
  assert (plain nbsp_rendered = "em\xC2\xA0next");
  assert
    (List.exists
       (fun item ->
         item.Markdown.style.italic && item.Markdown.text = "em")
       (List.concat nbsp_rendered));
  let rendered = Markdown.render "_em_ __strong__" in
  assert (plain rendered = "em strong");
  let spans = List.concat rendered in
  assert (List.exists
            (fun item ->
              item.Markdown.style.italic && item.Markdown.text = "em")
            spans);
  assert (List.exists
            (fun item ->
              item.Markdown.style.bold && item.Markdown.text = "strong")
            spans);
  let unicode_identifiers =
    "caf\xC3\xA9_bar_ \xCE\xB1_\xCE\xB2_ _a_\xC3\xA9"
  in
  let unicode_spans =
    List.concat (Markdown.render unicode_identifiers)
  in
  assert (plain (Markdown.render unicode_identifiers) = unicode_identifiers);
  assert
    (List.for_all
       (fun item ->
         not item.Markdown.style.italic && not item.Markdown.style.bold)
       (List.concat (Markdown.render identifiers) @ unicode_spans))

let test_markdown_multiple_backtick_code_spans () =
  let rendered = Markdown.render "``$x$`` and `$y$` and ```$z$```" in
  assert (plain rendered = "$x$ and $y$ and $z$");
  assert (plain (Markdown.render "``a ` b``") = "a ` b");
  let spans = List.concat rendered in
  assert (List.exists
            (fun item -> item.Markdown.style.code && contains item.text "$x$")
            spans);
  assert (not (List.exists
                 (fun item -> item.Markdown.style.tone = Markdown.Math) spans));
  let mixed = Markdown.render "``$x$`` and $$y$$" in
  assert (contains (plain mixed) "$x$");
  assert (not (List.exists
                 (fun item ->
                   item.Markdown.style.tone = Markdown.Math
                   && contains item.text "x")
                 (List.concat mixed)));
  assert (Latex.render "``$x$`` and $y$" = "``$x$`` and y")

let test_markdown_sanitises_controls_and_bad_utf8 () =
  let rendered = Markdown.render "\027[31mred\027[0m \255" in
  let text = plain rendered in
  assert (not (contains text "\027"));
  assert (contains text "\\x1B");
  assert (contains text "\\xFF");
  assert (Markdown.display_width "\027[31m" >= 0)

let test_markdown_wrap_and_clip () =
  let wrapped = Markdown.wrap ~width:3 (span "abcd") in
  assert (plain wrapped = "abc\nd");
  let wide = Markdown.wrap ~width:3 (span "界界") in
  assert (List.length wide = 2);
  assert (Markdown.clip ~offset:1 ~width:2 "abcde" = "bc");
  assert (Markdown.clip ~offset:0 ~width:1 "界" = " ");
  let tiny = Markdown.wrap ~width:1 (span "界") in
  assert (List.length tiny = 1);
  assert (Markdown.display_width (Markdown.plain (List.hd tiny)) <= 1)

let find_entry kind state =
  List.find (fun entry -> entry.State.kind = kind) (State.entries state)

let test_state_streaming_thinking_and_errors () =
  let state = State.create ~session_id:"s" ~show_thinking:false in
  State.handle_record state
    (`Assoc ["type", `String "message_start";
             "message", `Assoc ["role", `String "user"; "content", `String "hello"]]);
  State.handle_record state
    (`Assoc ["type", `String "message_update";
             "message", `Assoc ["role", `String "assistant";
                                "content", `List [`Assoc ["type", `String "text"; "text", `String "Hel"]]]]);
  State.handle_record state
    (`Assoc ["type", `String "message_update";
             "message", `Assoc ["role", `String "assistant";
                                "content", `List [`Assoc ["type", `String "text"; "text", `String "lo"]]]]);
  State.handle_record state
    (`Assoc ["type", `String "message_end";
             "message", `Assoc ["role", `String "assistant"; "content", `String "Hello"]]);
  let assistant = find_entry State.Assistant state in
  assert (assistant.text = "Hello");
  State.handle_record state
    (`Assoc ["type", `String "thinking_update"; "text", `String "reason"]);
  assert (List.for_all (fun entry -> entry.State.kind <> State.Thinking)
           (State.visible_entries state));
  State.toggle_thinking state;
  assert (List.exists (fun entry -> entry.State.kind = State.Thinking)
           (State.visible_entries state));
  State.handle_record state
    (`Assoc ["type", `String "agent_settled"; "aborted", `Bool true;
             "error", `String "generation cancelled"]);
  assert (not state.active);
  assert (List.exists (fun entry -> entry.State.kind = State.Error)
           (State.entries state))

let test_transcript_streaming_assistant_is_plain_text () =
  let state = State.create ~session_id:"s" ~show_thinking:false in
  State.handle_record state
    (`Assoc ["type", `String "message_update";
             "message", `Assoc ["role", `String "assistant";
                                "content", `String "**raw** \027[31mred"]]);
  let lines = View.transcript_lines state ~width:80 in
  let text = plain lines in
  assert (contains text "**raw**");
  assert (contains text "\\x1B[31mred");
  assert (not (contains text "\027"));
  assert
    (List.for_all
       (fun item ->
         not item.Markdown.style.bold && not item.Markdown.style.italic
         && not item.Markdown.style.code)
       (List.concat lines))

let test_transcript_finished_assistant_uses_markdown () =
  let state = State.create ~session_id:"s" ~show_thinking:false in
  State.handle_record state
    (`Assoc ["type", `String "message_update";
             "message", `Assoc ["role", `String "assistant";
                                "content", `String "**bold**"]]);
  State.handle_record state
    (`Assoc ["type", `String "message_end";
             "message", `Assoc ["role", `String "assistant";
                                "content", `String "**bold**"]]);
  let lines = View.transcript_lines state ~width:80 in
  let text = plain lines in
  assert (not (contains text "**bold**"));
  assert (contains text "bold");
  assert
    (List.exists
       (fun item -> item.Markdown.style.bold && contains item.Markdown.text "bold")
       (List.concat lines))

let test_transcript_thinking_is_plain_until_assistant_text () =
  let state = State.create ~session_id:"s" ~show_thinking:true in
  State.handle_record state
    (`Assoc ["type", `String "thinking_update"; "text", `String "**reason**"]);
  let streaming = plain (View.transcript_lines state ~width:80) in
  assert (contains streaming "**reason**");
  assert (find_entry State.Thinking state).streaming;
  State.handle_record state
    (`Assoc ["type", `String "message_update";
             "message", `Assoc ["role", `String "assistant";
                                "content", `String "answer"]]);
  assert (not (find_entry State.Thinking state).streaming);
  let lines = View.transcript_lines state ~width:80 in
  let finished = plain lines in
  assert (not (contains finished "**reason**"));
  assert (contains finished "reason");
  assert
    (List.exists
       (fun item ->
         item.Markdown.style.bold && contains item.Markdown.text "reason")
       (List.concat lines))

let test_transcript_thinking_finishes_on_settlement () =
  let state = State.create ~session_id:"s" ~show_thinking:true in
  State.handle_record state
    (`Assoc ["type", `String "thinking_update"; "text", `String "*reason*"]);
  State.handle_record state
    (`Assoc ["type", `String "agent_settled"; "aborted", `Bool true]);
  assert (not (find_entry State.Thinking state).streaming);
  let lines = View.transcript_lines state ~width:80 in
  let finished = plain lines in
  assert (not (contains finished "*reason*"));
  assert
    (List.exists
       (fun item ->
         item.Markdown.style.italic && contains item.Markdown.text "reason")
       (List.concat lines))

let assert_thinking_finished_markdown event =
  let state = State.create ~session_id:"s" ~show_thinking:true in
  State.handle_record state
    (`Assoc ["type", `String "message_update";
             "message", `Assoc ["role", `String "assistant";
                                "content", `String "answer"]]);
  State.handle_record state
    (`Assoc ["type", `String "thinking_update"; "text", `String "**reason**"]);
  assert (find_entry State.Assistant state).streaming;
  assert (find_entry State.Thinking state).streaming;
  State.handle_record state event;
  assert (not (find_entry State.Assistant state).streaming);
  assert (not (find_entry State.Thinking state).streaming);
  let lines = View.transcript_lines state ~width:80 in
  let finished = plain lines in
  assert (not (contains finished "**reason**"));
  assert
    (List.exists
       (fun item ->
         item.Markdown.style.bold && contains item.Markdown.text "reason")
       (List.concat lines))

let test_transcript_thinking_finishes_on_message_end () =
  assert_thinking_finished_markdown
    (`Assoc
       ["type", `String "message_end";
        "message",
        `Assoc
          ["role", `String "assistant"; "content", `String ""]])

let test_transcript_thinking_finishes_on_request_error () =
  assert_thinking_finished_markdown
    (`Assoc ["type", `String "request_error"; "error", `String "failed"])

let test_transcript_thinking_finishes_on_tool_call_start () =
  assert_thinking_finished_markdown
    (`Assoc
       ["type", `String "tool_call_start"; "toolCallId", `String "c1";
        "toolName", `String "shell"; "summary", `String "shell"])

let test_transcript_thinking_finishes_on_tool_call_start_without_call_id () =
  assert_thinking_finished_markdown
    (`Assoc
       ["type", `String "tool_call_start"; "toolName", `String "shell";
        "summary", `String "shell"])

let test_transcript_thinking_finishes_on_tool_result_without_call_id () =
  assert_thinking_finished_markdown
    (`Assoc
       ["type", `String "tool_result"; "toolName", `String "shell";
        "summary", `String "done"])

let test_state_user_message_start_finishes_only_thinking () =
  let state = State.create ~session_id:"s" ~show_thinking:true in
  State.handle_record state
    (`Assoc
       ["type", `String "message_update";
        "message",
        `Assoc
          ["role", `String "assistant"; "content", `String "answer"]]);
  State.handle_record state
    (`Assoc ["type", `String "thinking_update"; "text", `String "reason"]);
  State.handle_record state
    (`Assoc
       ["type", `String "message_start";
        "message", `Assoc ["role", `String "user"; "content", `String "next"]]);
  assert (not (find_entry State.Thinking state).streaming);
  assert ((find_entry State.Assistant state).streaming)

let test_transcript_streaming_multiline_plain_text_wraps () =
  let state = State.create ~session_id:"s" ~show_thinking:false in
  State.handle_record state
    (`Assoc ["type", `String "message_update";
             "message", `Assoc ["role", `String "assistant";
                                "content", `String "first line\nsecond **raw** line"]]);
  let lines = View.transcript_lines state ~width:16 in
  let text = plain lines in
  assert (not (contains text "\\n"));
  assert (contains text "first");
  assert (contains text "second");
  assert (contains text "**raw**");
  assert (List.length (Markdown.lines_text lines) > 2);
  List.iter
    (fun line -> assert (Markdown.display_width line <= 16))
    (Markdown.lines_text lines)

let test_state_tool_turn_separation () =
  let state = State.create ~session_id:"s" ~show_thinking:false in
  State.handle_record state
    (`Assoc ["type", `String "message_update";
             "message", `Assoc ["role", `String "assistant"; "content", `String "first"]]);
  State.handle_record state
    (`Assoc ["type", `String "tool_result"; "toolName", `String "shell"; "summary", `String "done"]);
  State.handle_record state
    (`Assoc ["type", `String "message_update";
             "message", `Assoc ["role", `String "assistant"; "content", `String "second"]]);
  let assistants =
    List.filter (fun entry -> entry.State.kind = State.Assistant) (State.entries state)
  in
  assert (List.length assistants = 2);
  assert ((List.hd assistants).text = "first");
  assert ((List.nth assistants 1).text = "second")

let test_state_request_error_starts_a_new_message () =
  let state = State.create ~session_id:"s" ~show_thinking:false in
  State.handle_record state
    (`Assoc ["type", `String "message_update";
             "message", `Assoc ["role", `String "assistant";
                                "content", `String "partial"]]);
  State.handle_record state
    (`Assoc ["type", `String "request_error";
             "error", `String "model request failed with status 56"]);
  let assistants =
    List.filter (fun entry -> entry.State.kind = State.Assistant) (State.entries state)
  in
  assert (List.length assistants = 1);
  assert (not (List.hd assistants).streaming);
  assert (List.exists (fun entry -> entry.State.kind = State.Error)
           (State.entries state));
  State.handle_record state
    (`Assoc ["type", `String "message_update";
             "message", `Assoc ["role", `String "assistant";
                                "content", `String "reply"]]);
  let assistants =
    List.filter (fun entry -> entry.State.kind = State.Assistant) (State.entries state)
  in
  assert (List.length assistants = 2);
  assert ((List.hd assistants).text = "partial");
  assert ((List.nth assistants 1).text = "reply")

let test_state_live_tool_calls_and_subagent_count () =
  let state = State.create ~session_id:"s" ~show_thinking:false in
  state.active <- true;
  let plain lines = String.concat "\n" (List.map Markdown.plain lines) in
  State.handle_record state
    (`Assoc ["type", `String "tool_call_start"; "toolCallId", `String "c1";
             "toolName", `String "subagent"; "summary", `String "subagent tasks=2"]);
  assert (List.length state.active_tool_calls = 1);
  assert ((List.hd (State.entries state)).streaming);
  assert
    (plain (View.transcript_lines state ~width:80) = "> subagent tasks=2");
  State.handle_record state
    (`Assoc ["type", `String "subagent_count"; "active", `Int 2]);
  assert (state.active_subagents = 2);
  let spinner = plain (View.transcript_lines ~spinner:"|" state ~width:80) in
  assert (not (contains spinner "subagents:2"));
  assert
    (contains (plain (View.footer_lines state ~image_count:0 ~width:80))
       "subagents:2");
  State.handle_record state
    (`Assoc ["type", `String "tool_result"; "toolCallId", `String "c1";
             "toolName", `String "subagent"; "summary", `String "subagent tasks=2 (ok)"]);
  assert (state.active_tool_calls = []);
  let results =
    List.filter (fun entry -> entry.State.kind = State.Tool_result)
      (State.entries state)
  in
  assert (List.length results = 1);
  assert ((List.hd results).text = "subagent tasks=2 (ok)");
  assert (not (List.hd results).streaming);
  assert (not (contains (plain (View.transcript_lines state ~width:80)) "> "));
  State.handle_record state
    (`Assoc ["type", `String "tool_call_start"; "toolCallId", `String "c2";
             "toolName", `String "shell"; "summary", `String "shell \"sleep 10\""]);
  State.handle_record state
    (`Assoc ["type", `String "agent_settled"; "aborted", `Bool true;
             "error", `String "generation cancelled"]);
  assert (state.active_tool_calls = []);
  assert
    (List.for_all (fun (item : State.entry) -> not item.streaming)
       (State.entries state));
  State.handle_record state
    (`Assoc ["type", `String "subagent_count"; "active", `Int 0]);
  assert (state.active_subagents = 0);
  let start_call id =
    `Assoc ["type", `String "tool_call_start"; "toolCallId", `String id;
            "toolName", `String "shell"; "summary", `String "shell \"true\""]
  in
  State.handle_record state (start_call "c3");
  State.handle_record state (start_call "c3");
  assert (List.length state.active_tool_calls = 1);
  assert
    (List.length
       (List.filter (fun (item : State.entry) -> item.streaming)
          (State.entries state)) = 1)

let test_transcript_streaming_tool_elapsed_updates_on_redraw () =
  let state = State.create ~session_id:"s" ~show_thinking:false in
  State.handle_record state
    (`Assoc ["type", `String "tool_call_start"; "toolCallId", `String "c1";
             "toolName", `String "shell"; "summary", `String "shell \"sleep 2\"";
             "startedAt", `Float 90.0]);
  let cache = View.transcript_cache_empty () in
  let first, cache =
    View.transcript_lines_cached ~cache ~now:90.4 state ~width:80
  in
  let second, _ =
    View.transcript_lines_cached ~cache ~now:91.6 state ~width:80
  in
  assert (plain first = "> shell \"sleep 2\" (0s)");
  assert (plain second = "> shell \"sleep 2\" (2s)")

let test_transcript_elapsed_format_boundaries () =
  let state = State.create ~session_id:"s" ~show_thinking:false in
  State.handle_record state
    (`Assoc ["type", `String "tool_call_start"; "toolCallId", `String "c1";
             "toolName", `String "shell"; "summary", `String "shell \"sleep\"";
             "startedAt", `Float 0.0]);
  let render now = plain (View.transcript_lines ~now state ~width:80) in
  assert (contains (render 0.5) "(1s)");
  assert (contains (render 59.5) "(60s)");
  assert (contains (render 60.0) "(1m0s)");
  assert (contains (render 143.0) "(2m23s)");
  assert (contains (render 3600.0) "(1h0m0s)");
  assert (contains (render 3723.0) "(1h2m3s)")

let test_transcript_streaming_tool_result_is_not_italic () =
  let state = State.create ~session_id:"s" ~show_thinking:false in
  State.handle_record state
    (`Assoc ["type", `String "tool_call_start"; "toolCallId", `String "c1";
             "toolName", `String "shell"; "summary", `String "shell \"sleep\"";
             "startedAt", `Float 0.0]);
  let lines = View.transcript_lines ~now:0.0 state ~width:80 in
  assert
    (List.for_all
       (fun item -> not item.Markdown.style.italic)
       (List.concat lines))

let test_messages_replay_tool_results_concisely () =
  let state = State.create ~session_id:"s" ~show_thinking:false in
  let long_line = String.make 200 'x' in
  let message ?details text =
    `Assoc
      (["role", `String "toolResult";
        "toolName", `String "shell";
        "content",
        `List
          [`Assoc
             ["type", `String "text";
              "text", `String text]]]
       @ match details with
         | Some details -> ["details", details]
         | None -> [])
  in
  let summary =
    `Assoc ["replaySummary", `String ("details summary\n" ^ long_line)]
  in
  State.handle_record state
    (`Assoc
       ["type", `String "response"; "command", `String "get_messages";
        "success", `Bool true;
        "data",
        `Assoc
          ["messages",
           `List
             [message long_line;
              message ~details:summary "fallback content"]]]);
  let tools =
    List.filter (fun entry -> entry.State.kind = State.Tool_result)
      (State.entries state)
  in
  assert (List.length tools = 2);
  let raw = (List.nth tools 0).State.text in
  assert (String.starts_with ~prefix:"shell: " raw);
  assert (not (String.contains raw '\n'));
  assert (String.length raw <= 140);
  assert (not (contains raw "\"role\""));
  let summarized = (List.nth tools 1).State.text in
  assert (not (String.starts_with ~prefix:"shell: " summarized));
  assert (not (String.contains summarized '\n'));
  assert (String.length summarized <= 140);
  assert (not (contains summarized "\"role\""));
  assert (String.starts_with ~prefix:"details summary" summarized)

let test_replayed_tool_call_entries_have_no_blank_separator () =
  let state = State.create ~session_id:"s" ~show_thinking:false in
  let tool_call id command =
    `Assoc
       ["role", `String "assistant";
        "content",
        `List
          [`Assoc ["type", `String "text"; "text", `String ""];
           `Assoc
             ["type", `String "toolCall"; "id", `String id;
              "name", `String "shell";
              "arguments", `Assoc ["command", `String command]]]]
  in
  let tool_result id summary =
    `Assoc
       ["role", `String "toolResult"; "toolCallId", `String id;
        "toolName", `String "shell";
        "content",
        `List [`Assoc ["type", `String "text"; "text", `String "out"]];
        "details", `Assoc ["summary", `String summary]]
  in
  State.handle_record state
    (`Assoc
       ["type", `String "response"; "command", `String "get_messages";
        "success", `Bool true;
        "data",
        `Assoc
          ["messages",
           `List
             [tool_call "c1" "true";
              tool_result "c1" "shell \"true\" (ok)";
              tool_call "c2" "false";
              tool_result "c2" "shell \"false\" (ok)"]]]);
  let lines = plain (View.transcript_lines state ~width:120) in
  let lines = String.split_on_char '\n' lines in
  assert (List.exists (fun line -> contains line "shell \"true\" (ok)") lines);
  assert (List.exists (fun line -> contains line "shell \"false\" (ok)") lines);
  assert (not (List.exists (fun line -> String.trim line = "") lines));
  State.add_entry state State.User "after";
  let with_user = plain (View.transcript_lines state ~width:120) in
  assert (contains with_user "\n\nafter");
  State.add_entry state State.Error "";
  assert (contains (plain (View.transcript_lines state ~width:120)) "error:")

let test_messages_preserve_active_transcript () =
  let state = State.create ~session_id:"s" ~show_thinking:false in
  State.handle_record state
    (`Assoc ["type", `String "message_update";
             "message", `Assoc ["role", `String "assistant"; "content", `String "live"]]);
  State.handle_record state
    (`Assoc ["type", `String "response"; "command", `String "get_messages";
             "success", `Bool true;
             "data", `Assoc ["messages", `List [`Assoc ["role", `String "user"; "content", `String "old"]]]]);
  let texts = List.map (fun entry -> entry.State.text) (State.entries state) in
  assert (List.mem "live" texts);
  assert (List.mem "old" texts)

let test_state_state_and_queue_fields () =
  let state = State.create ~session_id:"old" ~show_thinking:false in
  State.handle_record state
    (`Assoc ["type", `String "response"; "command", `String "get_state";
             "success", `Bool true;
             "data", `Assoc ["sessionId", `String "new";
                             "model", `Assoc ["provider", `String "p"; "modelId", `String "m";
                                              "profile", `String "routine"; "thinking", `String "high"];
                             "isStreaming", `Bool true; "totalTokens", `Int 42;
                             "contextMessages", `Int 7;
                             "contextTokens", `Int 7000;
                             "contextWindow", `Int 1_000_000;
                             "pendingQueue", `Assoc ["steer", `Int 2; "followUp", `Int 1]]]);
  assert (state.session_id = "new");
  assert (state.model = "p/m");
  assert (state.profile = Some "routine");
  assert (state.total_tokens = Some 42);
  assert (state.context_messages = Some 7);
  assert (state.context_tokens = Some 7000);
  assert (state.context_window = Some 1_000_000);
  assert (state.pending_steer = 2);
  assert (state.pending_follow_up = 1);
  State.handle_record state
    (`Assoc ["type", `String "response"; "command", `String "clear_queue";
             "success", `Bool true; "data", `Assoc ["queuedText", `String "queued draft"]]);
  assert (state.queued_text = Some "queued draft")

let test_state_active_subagents () =
  let state = State.create ~session_id:"s" ~show_thinking:false in
  assert (state.active_subagents = 0);
  let update value =
    State.handle_record state
      (`Assoc ["type", `String "response"; "command", `String "get_state";
               "success", `Bool true;
               "data", `Assoc ["activeSubagents", value]])
  in
  update (`Int 2);
  assert (state.active_subagents = 2);
  List.iter
    (fun value ->
      update value;
      assert (state.active_subagents = 2))
    [`Int (-1); `String "3"; `Float 3.0; `Null];
  update (`Int 0);
  assert (state.active_subagents = 0);
  update (`Int 2);
  State.reset_for_session state ~session_id:"next";
  assert (state.active_subagents = 0)

let test_state_todos () =
  let state = State.create ~session_id:"s" ~show_thinking:false in
  assert (state.todo_count = 0);
  let update value =
    State.handle_record state
      (`Assoc ["type", `String "response"; "command", `String "get_state";
               "success", `Bool true; "data", `Assoc ["todoCount", value]])
  in
  update (`Int 2);
  assert (state.todo_count = 2);
  List.iter
    (fun value ->
      update value;
      assert (state.todo_count = 2))
    [`Int (-1); `String "3"; `Float 3.0; `Null];
  update (`Int 0);
  assert (state.todo_count = 0);
  update (`Int 2);
  State.reset_for_session state ~session_id:"next";
  assert (state.todo_count = 0)

let test_state_nested_queue_precedes_flat_aliases () =
  let state = State.create ~session_id:"s" ~show_thinking:false in
  State.handle_record state
    (`Assoc ["type", `String "response"; "command", `String "get_state";
             "success", `Bool true;
             "data", `Assoc ["pendingQueue",
                             `Assoc ["total", `Int 9; "steer", `Int 2;
                                     "followUp", `Int 1; "clearQueue", `Int 3];
                             "pendingSteer", `Int 7; "pendingFollowUp", `Int 8;
                             "pendingClearQueue", `Int 9]]);
  assert (state.pending_steer = 2);
  assert (state.pending_follow_up = 1);
  assert (state.pending_clear = 3);
  assert (state.pending_total = Some 9);
  State.handle_record state
    (`Assoc ["type", `String "response"; "command", `String "get_state";
             "success", `Bool true;
             "data", `Assoc ["pendingQueue", `Assoc ["steer", `Int 4];
                             "pendingSteer", `Int 8; "pendingFollowUp", `Int 6]]);
  assert (state.pending_steer = 4);
  assert (state.pending_follow_up = 6);
  assert (state.pending_total = None)

let test_state_clear_queue_and_settlement () =
  let state = State.create ~session_id:"s" ~show_thinking:false in
  State.handle_record state
    (`Assoc ["type", `String "response"; "command", `String "get_state";
             "success", `Bool true;
             "data", `Assoc ["isStreaming", `Bool true;
                             "pendingQueue", `Assoc ["steer", `Int 2; "followUp", `Int 1]]]);
  State.handle_record state
    (`Assoc ["type", `String "response"; "command", `String "clear_queue";
             "success", `Bool true;
             "data", `Assoc ["steering", `List [`String "steer one"; `String "steer two"];
                             "followUp", `List [`String "follow one"]]]);
  assert (state.pending_steer = 0);
  assert (state.pending_follow_up = 0);
  assert (state.queued_text = Some "steer one\nsteer two\nfollow one");
  state.pending_steer <- 1;
  state.pending_follow_up <- 1;
  state.active <- true;
  State.handle_record state
    (`Assoc ["type", `String "agent_settled"; "aborted", `Bool false]);
  assert (not state.active);
  assert (state.pending_steer = 0);
  assert (state.pending_follow_up = 0)

let test_state_queue_response_ordering () =
  let state = State.create ~session_id:"s" ~show_thinking:false in
  State.note_steer_submission state;
  State.handle_record state
    (`Assoc ["type", `String "response"; "command", `String "get_state";
             "success", `Bool true;
             "data", `Assoc ["pendingQueue", `Assoc ["steer", `Int 0; "followUp", `Int 0]]]);
  assert (state.pending_steer = 1);
  State.handle_record state
    (`Assoc ["type", `String "response"; "command", `String "steer";
             "success", `Bool true; "data", `Assoc ["disposition", `String "queued"]]);
  assert (state.pending_steer = 1);
  State.handle_record state
    (`Assoc ["type", `String "response"; "command", `String "get_state";
             "success", `Bool true;
             "data", `Assoc ["pendingQueue", `Assoc ["steer", `Int 1; "followUp", `Int 0]]]);
  assert (state.pending_steer = 1);
  State.note_follow_up_submission state;
  State.handle_record state
    (`Assoc ["type", `String "response"; "command", `String "get_state";
             "success", `Bool true;
             "data", `Assoc ["pendingQueue", `Assoc ["steer", `Int 1; "followUp", `Int 0]]]);
  assert (state.pending_follow_up = 1);
  State.handle_record state
    (`Assoc ["type", `String "response"; "command", `String "follow_up";
             "success", `Bool true; "data", `Assoc ["disposition", `String "queued"]]);
  assert (state.pending_follow_up = 1);
  State.handle_record state
    (`Assoc ["type", `String "response"; "command", `String "get_state";
             "success", `Bool true;
             "data", `Assoc ["pendingQueue", `Assoc ["steer", `Int 1; "followUp", `Int 1]]]);
  assert (state.pending_steer = 1);
  assert (state.pending_follow_up = 1)

let test_request_shapes () =
  let image =
    { Images.path = "pixel.png"; mime_type = "image/png"; data = "AA=="; size = 1 }
  in
  let images = [ image ] in
  let prompt =
    State.prompt_request ~streaming_behavior:(Some "stream") ~id:"tui-1"
      ~message:"hello" ~images |> Yojson.Basic.to_string
  in
  assert (contains prompt "\"streamingBehavior\":\"stream\"");
  assert (contains prompt
           "\"images\":[{\"type\":\"image\",\"data\":\"AA==\",\"mimeType\":\"image/png\"}]");
  let steer = State.steer_request ~id:"tui-2" ~message:"next" ~images |> Yojson.Basic.to_string in
  let follow = State.follow_up_request ~id:"tui-3" ~message:"next" ~images |> Yojson.Basic.to_string in
  assert (contains steer "\"type\":\"steer\"");
  assert (contains follow "\"type\":\"follow_up\"");
  assert (contains steer "\"images\"");
  assert (contains follow "\"images\"");
  let clear = State.clear_queue_request ~id:"tui-4" |> Yojson.Basic.to_string in
  assert (contains clear "\"type\":\"clear_queue\"");
  assert (not (contains clear "images"));
  let rollback =
    State.rollback_request ~id:"tui-5" ~target_id:"entry-1"
    |> Yojson.Basic.to_string
  in
  assert (contains rollback "\"id\":\"tui-5\"");
  assert (contains rollback "\"type\":\"rollback\"");
  assert (contains rollback "\"targetId\":\"entry-1\"");
  let cost = State.get_cost_request ~id:"tui-cost" |> Yojson.Basic.to_string in
  assert (contains cost "\"id\":\"tui-cost\"");
  assert (contains cost "\"type\":\"get_cost\"");
  let subagents =
    State.get_subagents_request ~id:"tui-subagents" |> Yojson.Basic.to_string
  in
  assert (contains subagents "\"id\":\"tui-subagents\"");
  assert (contains subagents "\"type\":\"get_subagents\"")

let test_slash_dispatch () =
  assert (State.parse_slash "/cost" = State.Cost);
  assert (State.parse_slash "/subagents" = State.Subagents);
  assert (State.parse_slash "/todo" = State.Todo);
  assert (State.parse_slash "/new" = State.New);
  assert (State.parse_slash "/resume" = State.Resume);
  assert (State.parse_slash "/name" = State.Name None);
  assert (State.parse_slash "/name rename me" = State.Name (Some "rename me"));
  assert (State.parse_slash "/compact 2" = State.Compact (Some 2));
  assert (State.parse_slash "/thinking off" = State.Thinking false);
  assert (State.parse_slash "/wrap" = State.Wrap None);
  assert (State.parse_slash "/wrap on" = State.Wrap (Some true));
  assert (State.parse_slash "/wrap off" = State.Wrap (Some false));
  assert (State.parse_slash "/theme" = State.Theme None);
  assert (State.parse_slash "/theme light" = State.Theme (Some Style.Light));
  assert (State.parse_slash "/theme dark" = State.Theme (Some Style.Dark));
  assert (State.parse_slash "/image a.png b.jpg" = State.Image_add ["a.png"; "b.jpg"]);
  assert (State.parse_slash "/image" = State.Image_list);
  assert (State.parse_slash "/image clear" = State.Image_clear);
  assert (State.parse_slash "/scratchpad" = State.Scratchpad);
  assert (State.parse_slash "/fork" = State.Fork (None, None));
  assert (State.parse_slash "/fork entry" = State.Fork (Some "entry", None));
  assert
    (State.parse_slash "/fork entry new"
     = State.Fork (Some "entry", Some "new"));
  assert (State.parse_slash "/rollback" = State.Rollback None);
  assert (State.parse_slash "/rollback entry" = State.Rollback (Some "entry"));
  assert
    (match State.parse_slash "/fork entry new extra" with
     | State.Invalid "invalid arguments for /fork" -> true
     | _ -> false);
  assert
    (match State.parse_slash "/rollback entry extra" with
     | State.Invalid "invalid arguments for /rollback" -> true
     | _ -> false);
  assert
    (State.parse_slash "/scratchpad extra"
     = State.Invalid "invalid arguments for /scratchpad");
  assert (match State.parse_slash "/image clear extra" with State.Invalid _ -> true | _ -> false);
  assert (match State.parse_slash "/compact -1" with State.Invalid _ -> true | _ -> false);
  assert (State.parse_slash "/theme sepia" = State.Invalid "invalid arguments for /theme");
  assert (State.parse_slash "/wrap perhaps" = State.Invalid "invalid arguments for /wrap");
  assert (State.parse_slash "/wrap on extra" = State.Invalid "invalid arguments for /wrap");
  assert (State.parse_slash "/theme light extra" = State.Invalid "invalid arguments for /theme");
  assert (match State.parse_slash "/cost extra" with State.Invalid _ -> true | _ -> false);
  assert (match State.parse_slash "/subagents extra" with State.Invalid _ -> true | _ -> false);
  assert (match State.parse_slash "/todo extra" with State.Invalid _ -> true | _ -> false);
  assert (match State.parse_slash "/unknown" with State.Invalid _ -> true | _ -> false)

let test_image_staging () =
  with_temp_dir (fun directory ->
      let png = Filename.concat directory "pixel.png" in
      write png "\137PNG\013\010\026\010";
      let images = ok (Images.stage Images.empty [ png ]) in
      assert (Images.count images = 1);
      let image = List.hd images in
      assert (image.mime_type = "image/png");
      assert (image.data = "iVBORw0KGgo=");
      assert (contains (Images.list_text images) "pixel.png");
      assert (contains (Yojson.Basic.to_string (Images.to_json images))
                "\"mimeType\":\"image/png\"");
      let bad = Filename.concat directory "bad.txt" in
      write bad "not an image";
      assert (match Images.stage images [ bad ] with Error _ -> true | Ok _ -> false);
      let large = Filename.concat directory "large.png" in
      write large "";
      Unix.truncate large (Images.max_file_bytes + 1);
      assert (match Images.stage Images.empty [ large ] with Error _ -> true | Ok _ -> false);
      let many = List.init (Images.max_images + 1) (fun index ->
          Filename.concat directory (Printf.sprintf "missing-%d.png" index))
      in
      assert (match Images.stage Images.empty many with
              | Error error -> contains error "at most"
              | Ok _ -> false);
      assert (Images.clear = []))

let test_editor_and_keys () =
  let editor = Editor.create () in
  Editor.insert_text editor "abc";
  Editor.left editor;
  Editor.backspace editor;
  assert (Editor.text editor = "ac");
  Editor.newline editor;
  Editor.insert_text editor "next";
  assert (contains (Editor.text editor) "\n");
  let undo = Editor.create () in
  Editor.insert undo (Uchar.of_char 'x');
  Editor.undo undo;
  assert (Editor.text undo = "");
  assert (Keys.of_event (`Key (`Enter, [])) = Keys.Submit);
  assert (Keys.of_event (`Key (`ASCII 'F', [ `Ctrl ])) = Keys.Follow_up);
  assert (Keys.of_event (`Key (`ASCII 'P', [ `Ctrl ])) = Keys.History_previous);
  assert (Keys.of_event (`Key (`ASCII 'N', [ `Ctrl ])) = Keys.History_next);
  assert (Keys.of_event (`Key (`Enter, [ `Meta ])) = Keys.Newline);
  assert (Keys.of_event (`Key (`Arrow `Up, [ `Ctrl ])) = Keys.Scroll_up);
  assert (Keys.of_event (`Key (`ASCII 'B', [ `Ctrl ])) = Keys.Left);
  assert (Keys.of_event (`Key (`ASCII 'D', [ `Ctrl ])) = Keys.Quit);
  assert (Keys.of_event (`Key (`ASCII 'Y', [ `Ctrl ])) = Keys.Yank);
  assert (Keys.of_event (`Key (`ASCII 'Y', [ `Ctrl; `Meta ])) = Keys.Ignore);
  assert (Keys.of_event (`Key (`ASCII 'D', [ `Ctrl; `Meta ])) = Keys.Ignore);
  assert (Keys.of_event (`Key (`ASCII 'Q', [ `Ctrl ])) = Keys.Ignore);
  assert (Keys.of_event (`Key (`Enter, [ `Ctrl ])) = Keys.Ignore);
  assert (Keys.of_event (`Key (`ASCII 'F', [ `Ctrl; `Meta ])) = Keys.Ignore);
  assert (Keys.of_event (`Key (`Backspace, [ `Ctrl; `Meta ])) = Keys.Ignore);
  assert (Keys.of_event (`Key (`Tab, [])) = Keys.Insert_text "  ");
  assert (Keys.of_event (`Key (`Tab, [ `Ctrl ])) = Keys.Ignore);
  assert (Keys.of_event (`Key (`Tab, [ `Meta ])) = Keys.Ignore);
  assert (Keys.of_event (`Key (`Escape, [])) = Keys.Cancel);
  assert (Keys.of_event (`Paste `Start) = Keys.Paste_start);
  assert (not (contains Tui.help_text "Shift-Enter"));
  assert (not (contains Tui.help_text "Ctrl-Enter"));
  assert (not (contains Tui.help_text "Ctrl-Q"));
  assert (contains Tui.help_text "Alt-Enter: insert a newline");
  assert (contains Tui.help_text "Ctrl-Y: paste killed text");
  assert (contains Tui.help_text "Ctrl-P/Ctrl-N: previous/next user message");
  assert (contains Tui.help_text "/wrap [on|off]");
  assert (contains Tui.help_text "/theme [light|dark]");
  assert (contains Tui.help_text "/cost");
  assert (contains Tui.help_text "/scratchpad");
  assert (contains Tui.help_text "/fork [ENTRY_ID [NEW_ID]]");
  assert (contains Tui.help_text "/rollback [ENTRY_ID]")

let test_editor_wrapping_and_clipping () =
  let editor = Editor.create () in
  Editor.set_text editor "abcdefgh";
  Editor.home editor;
  let wrapped, cursor =
    View.editor_lines ~wrap:true editor ~width:3 ~height:4
  in
  assert (List.length wrapped = 4);
  assert (plain [ List.nth wrapped 0 ] = "abc");
  assert (plain [ List.nth wrapped 1 ] = "def");
  assert (plain [ List.nth wrapped 2 ] = "gh");
  assert (plain [ List.nth wrapped 3 ] = "");
  assert (cursor = Some (0, 0));
  let clipped, _ = View.editor_lines ~wrap:false editor ~width:3 ~height:2 in
  assert (List.length clipped = 2);
  assert (plain [ List.hd clipped ] = "abc");
  assert (plain [ List.nth clipped 1 ] = "");
  assert (View.editor_line_count ~wrap:true editor ~width:3 = 3);
  assert (View.editor_line_count ~wrap:false editor ~width:3 = 1);
  Editor.set_text editor "abcdefghijkl";
  let scrolled, cursor =
    View.editor_lines ~wrap:true editor ~width:5 ~height:2
  in
  assert (List.length scrolled = 2);
  assert (plain [ List.hd scrolled ] = "fghij");
  assert (plain [ List.nth scrolled 1 ] = "kl");
  assert (cursor = Some (2, 1));
  assert (Editor.text editor = "abcdefghijkl");
  Editor.set_text editor "\xE7\x95\x8C\xE7\x95\x8C\xE7\x95\x8C";
  let wide, wide_cursor =
    View.editor_lines ~wrap:true editor ~width:1 ~height:2
  in
  assert (List.length wide = 2);
  assert (wide_cursor = Some (0, 1));
  assert (Editor.text editor = "\xE7\x95\x8C\xE7\x95\x8C\xE7\x95\x8C");
  Editor.set_text editor (String.make 40 'x');
  Editor.bot editor;
  let wrapped_height =
    View.editor_input_height ~wrap:true editor ~width:4 ~height:40
  in
  assert (wrapped_height = 9);
  let capped, _ =
    View.editor_lines ~framed:true ~wrap:true editor ~width:4
      ~height:wrapped_height
  in
  assert (List.length capped = 9);
  assert (plain [ List.nth capped 8 ] = "xxxx");
  Editor.set_text editor "one\ntwo\nthree";
  Editor.bot editor;
  let clipped_height =
    View.editor_input_height ~wrap:false editor ~width:4 ~height:40
  in
  assert (clipped_height = 3);
  let clipped, _ =
    View.editor_lines ~framed:true ~wrap:false editor ~width:4
      ~height:clipped_height
  in
  assert (List.length clipped = 3);
  assert (plain [ List.nth clipped 1 ] = "one");
  assert (plain [ List.nth clipped 2 ] = "two");
  Editor.set_text editor ("ab" ^ "\xE7\x95\x8C" ^ "cd");
  Editor.home editor;
  Editor.right editor;
  Editor.right editor;
  Editor.right editor;
  let _, mid_line_cursor =
    View.editor_lines ~wrap:true editor ~width:4 ~height:3
  in
  assert (mid_line_cursor = Some (0, 1))

let test_theme_helpers () =
  assert (Style.default_theme = Style.Dark);
  assert (Style.theme_name Style.Dark = "dark");
  assert (Style.theme_name Style.Light = "light");
  assert (Style.parse_theme "dark" = Some Style.Dark);
  assert (Style.parse_theme "light" = Some Style.Light);
  assert (Style.parse_theme "sepia" = None)

let test_sessions_and_injected_reconnect () =
  with_temp_dir (fun directory ->
      ignore (ok (Store.create ~session_dir:directory ~id:"b" ~cwd:"/tmp/b"));
      ignore (ok (Store.create ~session_dir:directory ~id:"a" ~cwd:"/tmp/a"));
      let infos = ok (Sessions.list directory) in
      assert (List.map (fun info -> info.Sessions.id) infos = [ "a"; "b" ]);
      let selector = Sessions.selector ~current:"b" ~height:1 infos in
      assert ((Option.get (Sessions.selected selector)).id = "b");
      let selector = Sessions.move ~height:1 (-1) selector in
      assert ((Option.get (Sessions.selected selector)).id = "a");
      assert (List.length (Sessions.visible selector) = 1);
      assert (Sessions.switch_plan ~active:true = Sessions.Switch_after_settlement);
      assert (Sessions.switch_plan ~active:false = Sessions.Immediate_switch));
  let log = ref [] in
  let open_connection ~id =
    log := !log @ [ "open:" ^ id ];
    if id = "bad" then Error "cannot open" else Ok id
  in
  let close_connection current =
    log := !log @ [ "close:" ^ current ];
    Ok ()
  in
  let switched =
    ok (Sessions.reconnect ~open_connection ~close_connection ~current:"old" ~target_id:"new")
  in
  assert (switched = ("new", "new"));
  assert (!log = [ "open:new"; "close:old" ]);
  log := [];
  assert (match Sessions.reconnect ~open_connection ~close_connection ~current:"old"
                  ~target_id:"bad" with Error _ -> true | Ok _ -> false);
  assert (!log = [ "open:bad" ])

let set_sandbox_env project read_only network =
  Unix.putenv "BOILERPLATE_PROJECT_DIR" project;
  Unix.putenv "BOILERPLATE_PROJECT_READ_ONLY" read_only;
  Unix.putenv "BOILERPLATE_SANDBOX_NETWORK" network

let test_resume_sandbox_notices_matching () =
  Test_support.run_isolated (fun () ->
    with_temp_dir (fun directory ->
      let project = Filename.concat directory "project" in
      Unix.mkdir project 0o755;
      set_sandbox_env project "true" "public";
      ignore (ok (Store.create ~session_dir:directory ~id:"new" ~cwd:"/tmp/new"));
      let notices =
        ok (Sessions.resume_sandbox_notices ~session_dir:directory ~id:"new")
      in
      let project = Unix.realpath project in
      assert
        (notices =
           [ "sandbox: project=" ^ project ^ " (read-only); network=public" ])))

let test_resume_sandbox_notices_missing_header_fields () =
  Test_support.run_isolated (fun () ->
    with_temp_dir (fun directory ->
      let header =
        Session.header_json ~id:"new" ~cwd:"/tmp/new"
          ~timestamp:"2026-01-01T00:00:00Z" ()
      in
      write (Store.session_path directory "new")
        (Jsonl.encode header ^ "not json\n");
      let project = Filename.concat directory "project" in
      Unix.mkdir project 0o755;
      set_sandbox_env project "false" "public";
      let notices =
        ok (Sessions.resume_sandbox_notices ~session_dir:directory ~id:"new")
      in
      let project = Unix.realpath project in
      assert
        (notices =
           [ "sandbox: project=" ^ project ^ " (read-write); network=public" ])))

let test_resume_sandbox_notices_missing_read_only_is_not_mismatch () =
  Test_support.run_isolated (fun () ->
    with_temp_dir (fun directory ->
      let project = Filename.concat directory "project" in
      Unix.mkdir project 0o755;
      let project = Unix.realpath project in
      let header =
        match
          Session.header_json ~id:"new" ~cwd:"/tmp/new"
            ~timestamp:"2026-01-01T00:00:00Z" ~project_dir:project
            ~network:"off" ()
        with
        | `Assoc fields ->
            `Assoc
              (List.filter
                 (fun (name, _) -> name <> "projectReadOnly")
                 fields)
        | _ -> assert false
      in
      write (Store.session_path directory "new") (Jsonl.encode header);
      set_sandbox_env project "true" "off";
      let notices =
        ok (Sessions.resume_sandbox_notices ~session_dir:directory ~id:"new")
      in
      assert
        (notices =
           [ "sandbox: project=" ^ project ^ " (read-only); network=off" ])))

let test_resume_sandbox_notices_normalise_network_aliases () =
  Test_support.run_isolated (fun () ->
    with_temp_dir (fun directory ->
      let project = Filename.concat directory "project" in
      Unix.mkdir project 0o755;
      let project = Unix.realpath project in
      let header =
        Session.header_json ~id:"new" ~cwd:"/tmp/new"
          ~timestamp:"2026-01-01T00:00:00Z" ~project_dir:project
          ~project_read_only:false ~network:"loop" ()
      in
      write (Store.session_path directory "new") (Jsonl.encode header);
      set_sandbox_env project "false" "loopback";
      let notices =
        ok (Sessions.resume_sandbox_notices ~session_dir:directory ~id:"new")
      in
      assert
        (notices =
           [ "sandbox: project=" ^ project ^ " (read-write); network=loopback" ])))

let test_resume_sandbox_notices_reject_malformed_network () =
  Test_support.run_isolated (fun () ->
    with_temp_dir (fun directory ->
      let header =
        Session.header_json ~id:"new" ~cwd:"/tmp/new"
          ~timestamp:"2026-01-01T00:00:00Z" ~network:"invalid" ()
      in
      write (Store.session_path directory "new") (Jsonl.encode header);
      set_sandbox_env "" "" "";
      let notices =
        ok (Sessions.resume_sandbox_notices ~session_dir:directory ~id:"new")
      in
      let text = String.concat "\n" notices in
      assert (contains text "sandbox: project=none; network=off");
      assert (contains text "warning: could not read session sandbox metadata");
      assert (contains text "invalid session header network")))

let test_resume_sandbox_notices_unreadable_session () =
  Test_support.run_isolated (fun () ->
    with_temp_dir (fun directory ->
      set_sandbox_env "" "" "";
      let notices =
        ok
          (Sessions.resume_sandbox_notices ~session_dir:directory ~id:"missing")
      in
      let text = String.concat "\n" notices in
      assert (contains text "sandbox: project=none; network=off");
      assert (contains text "warning: could not read session sandbox metadata");
      assert (contains text "launch settings are in use")))

let test_resume_sandbox_notices_reject_malformed_metadata () =
  Test_support.run_isolated (fun () ->
    with_temp_dir (fun directory ->
      let header =
        match
          Session.header_json ~id:"new" ~cwd:"/tmp/new"
            ~timestamp:"2026-01-01T00:00:00Z" ()
        with
        | `Assoc fields -> `Assoc (("projectDir", `Int 1) :: fields)
        | _ -> assert false
      in
      write (Store.session_path directory "new") (Jsonl.encode header);
      set_sandbox_env "" "" "";
      let notices =
        ok (Sessions.resume_sandbox_notices ~session_dir:directory ~id:"new")
      in
      let text = String.concat "\n" notices in
      assert (contains text "sandbox: project=none; network=off");
      assert (contains text "warning: could not parse session sandbox metadata");
      assert (contains text "projectDir");
      assert (contains text "launch settings are in use")))

let test_resume_names () =
  with_temp_dir (fun directory ->
      ignore (ok (Store.create ~session_dir:directory ~id:"a" ~cwd:"/tmp/a"));
      ignore
        (ok
           (Store.append_message ~session_dir:directory ~id:"a" ~role:"user"
              ~text:"First user message\nmore"));
      let infos = ok (Sessions.list directory) in
      assert ((List.hd infos).Sessions.name = Some "First user message more");
      let selector = Sessions.selector ~height:3 infos in
      let lines = View.selector_lines selector ~current_id:"a" ~width:120 in
      assert (List.length lines = 2);
      let row = plain [ List.nth lines 1 ] in
      assert (contains row "a");
      assert (contains row "First user message more");
      assert (index_of row "a" < index_of row "First user message more");
      ignore
        (ok
           (Store.set_session_name ~session_dir:directory ~id:"a"
              ~name:"Custom label"));
      let infos = ok (Sessions.list directory) in
      assert ((List.hd infos).Sessions.name = Some "Custom label");
      let selector = Sessions.selector ~height:3 infos in
      let lines = View.selector_lines selector ~current_id:"a" ~width:120 in
      assert (contains (plain lines) "Custom label");
      let long_name = String.make 40 'x' in
      ignore
        (ok
           (Store.set_session_name ~session_dir:directory ~id:"a"
              ~name:long_name));
      let infos = ok (Sessions.list directory) in
      let selector = Sessions.selector ~height:3 infos in
      let narrow = View.selector_lines selector ~current_id:"a" ~width:24 in
      assert (List.length narrow = 2);
      List.iter
        (fun line ->
          assert (Markdown.display_width (plain [ line ]) <= 24))
        narrow;
      let narrow_row = plain [ List.nth narrow 1 ] in
      assert (contains narrow_row "...");
      assert (not (contains narrow_row long_name));
      let state = State.create ~session_id:"a" ~show_thinking:false in
      State.handle_record state
        (`Assoc
           ["type", `String "response"; "command", `String "set_name";
            "success", `Bool true;
            "data", `Assoc ["sessionName", `String "Custom label"]]);
      assert (state.session_name = Some "Custom label");
      let last = List.hd (List.rev (State.entries state)) in
      assert (contains last.State.text "session name: Custom label");
      State.handle_record state
        (`Assoc
           ["type", `String "response"; "command", `String "get_state";
            "success", `Bool true;
            "data",
            `Assoc
              ["projectDir", `String "/tmp/work";
               "sessionName", `String "Custom label"]]);
      assert (state.project_dir = Some "/tmp/work"))

let resume_cache_path directory =
  Filename.concat directory ".resume-cache.json"

let read_file_text path = In_channel.with_open_bin path In_channel.input_all

let replace_once text needle replacement =
  let index = index_of text needle in
  assert (index >= 0);
  let tail = index + String.length needle in
  String.sub text 0 index ^ replacement
  ^ String.sub text tail (String.length text - tail)

let cache_entries directory =
  let json =
    Yojson.Basic.from_string (read_file_text (resume_cache_path directory))
  in
  match Boilerplate.Util.field "version" json, Boilerplate.Util.field "entries" json with
  | Some (`Int version), Some (`Assoc entries) -> (version, entries)
  | _ -> assert false

let test_resume_cache_reuses_unchanged_session () =
  with_temp_dir (fun directory ->
      ignore (ok (Store.create ~session_dir:directory ~id:"a" ~cwd:"/tmp/a"));
      ignore
        (ok
           (Store.append_message ~session_dir:directory ~id:"a" ~role:"user"
              ~text:"Original name"));
      let path = Store.session_path directory "a" in
      Unix.utimes path 1000.0 1000.0;
      let infos = ok (Sessions.list directory) in
      assert ((List.hd infos).Sessions.name = Some "Original name");
      let original = read_file_text path in
      let tampered = replace_once original "Original name" "Tampered name" in
      assert (String.length tampered = String.length original);
      write path tampered;
      Unix.utimes path 1000.0 1000.0;
      let infos = ok (Sessions.list directory) in
      assert ((List.hd infos).Sessions.name = Some "Original name");
      Unix.utimes path 2000.0 2000.0;
      let infos = ok (Sessions.list directory) in
      assert ((List.hd infos).Sessions.name = Some "Tampered name");
      let restored = replace_once tampered "Tampered name" "Original name" in
      assert (String.length restored = String.length tampered);
      write path restored;
      Unix.utimes path 2000.0 2000.0;
      let infos = ok (Sessions.list directory) in
      assert ((List.hd infos).Sessions.name = Some "Tampered name");
      ignore
        (ok
           (Store.append_message ~session_dir:directory ~id:"a" ~role:"user"
              ~text:"second message"));
      Unix.utimes path 2000.0 2000.0;
      let infos = ok (Sessions.list directory) in
      assert ((List.hd infos).Sessions.name = Some "Original name"))

let test_resume_cache_rebuilds_corrupt_cache () =
  with_temp_dir (fun directory ->
      ignore (ok (Store.create ~session_dir:directory ~id:"a" ~cwd:"/tmp/a"));
      ignore
        (ok
           (Store.append_message ~session_dir:directory ~id:"a" ~role:"user"
              ~text:"Alpha"));
      let expect_rebuilt () =
        let infos = ok (Sessions.list directory) in
        assert ((List.hd infos).Sessions.name = Some "Alpha");
        let version, entries = cache_entries directory in
        assert (version = 1);
        assert (List.mem_assoc "a" entries)
      in
      write (resume_cache_path directory) "{not json";
      expect_rebuilt ();
      write (resume_cache_path directory) "[]";
      expect_rebuilt ();
      write (resume_cache_path directory) "null";
      expect_rebuilt ();
      let stats = Unix.stat (Store.session_path directory "a") in
      let stale =
        Printf.sprintf
          "{\"mtime\":\"%.17g\",\"size\":%d,\"name\":\"Stale name\",\"cwd\":\"/tmp/a\",\"marker\":null}"
          stats.Unix.st_mtime stats.Unix.st_size
      in
      write (resume_cache_path directory)
        (Printf.sprintf "{\"version\":99,\"entries\":{\"a\":%s}}" stale);
      expect_rebuilt ();
      let without_marker =
        "{\"mtime\":\"" ^ Printf.sprintf "%.17g" stats.Unix.st_mtime
        ^ "\",\"size\":" ^ string_of_int stats.Unix.st_size
        ^ ",\"name\":\"Stale name\",\"cwd\":\"/tmp/a\"}"
      in
      write (resume_cache_path directory)
        (Printf.sprintf "{\"version\":1,\"entries\":{\"a\":%s}}" without_marker);
      expect_rebuilt ())

let test_resume_cache_skips_unwritable_directory () =
  with_temp_dir (fun directory ->
      ignore (ok (Store.create ~session_dir:directory ~id:"a" ~cwd:"/tmp/a"));
      ignore
        (ok
           (Store.append_message ~session_dir:directory ~id:"a" ~role:"user"
              ~text:"Alpha"));
      Unix.chmod directory 0o555;
      Fun.protect
        ~finally:(fun () -> Unix.chmod directory 0o755)
        (fun () ->
          let infos = ok (Sessions.list directory) in
          assert ((List.hd infos).Sessions.name = Some "Alpha");
          assert (not (Sys.file_exists (resume_cache_path directory)))))

let test_resume_cache_tracks_removed_sessions () =
  with_temp_dir (fun directory ->
      ignore
        (ok (Store.create ~session_dir:directory ~id:"parent" ~cwd:"/tmp/p"));
      ignore
        (ok
           (Store.create ~session_dir:directory ~id:"parent-sub-0-aaaaaa"
              ~cwd:"/tmp/c"));
      let find id infos =
        List.find (fun info -> info.Sessions.id = id) infos
      in
      let infos = ok (Sessions.list directory) in
      assert (
        match (find "parent-sub-0-aaaaaa" infos).Sessions.subagent with
        | Some child ->
          child.Sessions.parent_id = Some "parent" && child.Sessions.depth = 1
        | None -> false);
      Sys.remove (Store.session_path directory "parent");
      let infos = ok (Sessions.list directory) in
      assert (
        match (find "parent-sub-0-aaaaaa" infos).Sessions.subagent with
        | Some child ->
          child.Sessions.parent_id = None && child.Sessions.depth = 1
        | None -> false);
      let _, entries = cache_entries directory in
      assert (List.mem_assoc "parent-sub-0-aaaaaa" entries);
      assert (not (List.mem_assoc "parent" entries)))

let test_resume_cache_reuses_header_marker () =
  with_temp_dir (fun directory ->
      ignore
        (ok (Store.create ~session_dir:directory ~id:"parent" ~cwd:"/tmp/p"));
      ignore
        (ok
           (Store.create_subagent ~session_dir:directory ~id:"child1"
              ~cwd:"/tmp/c" ~parent_id:"parent" ~depth:1));
      let child_path = Store.session_path directory "child1" in
      Unix.utimes child_path 1000.0 1000.0;
      let child_subagent infos =
        (List.find (fun info -> info.Sessions.id = "child1") infos).Sessions.subagent
      in
      let expect_marked = function
        | Some sub ->
          sub.Sessions.parent_id = Some "parent" && sub.Sessions.depth = 1
        | None -> false
      in
      let first = ok (Sessions.list directory) in
      assert (expect_marked (child_subagent first));
      let original = read_file_text child_path in
      let tampered =
        replace_once original "\"parentId\":\"parent\""
          "\"parentId\":\"father\""
      in
      assert (String.length tampered = String.length original);
      write child_path tampered;
      Unix.utimes child_path 1000.0 1000.0;
      let second = ok (Sessions.list directory) in
      assert (expect_marked (child_subagent second));
      let _, entries = cache_entries directory in
      let stored = List.assoc "child1" entries in
      match Boilerplate.Util.field "marker" stored with
      | Some (`Assoc fields) ->
        assert (List.assoc_opt "parent_id" fields = Some (`String "parent"));
        assert (List.assoc_opt "depth" fields = Some (`Int 1))
      | _ -> assert false)

let test_resume_cache_rechecks_readability () =
  with_temp_dir (fun directory ->
      ignore (ok (Store.create ~session_dir:directory ~id:"a" ~cwd:"/tmp/a"));
      ignore
        (ok
           (Store.append_message ~session_dir:directory ~id:"a" ~role:"user"
              ~text:"Alpha"));
      let path = Store.session_path directory "a" in
      let infos = ok (Sessions.list directory) in
      assert ((List.hd infos).Sessions.readable);
      Unix.chmod path 0o000;
      Fun.protect
        ~finally:(fun () -> Unix.chmod path 0o600)
        (fun () ->
          let infos = ok (Sessions.list directory) in
          assert (not (List.hd infos).Sessions.readable);
          let _, entries = cache_entries directory in
          assert (not (List.mem_assoc "a" entries)));
      let infos = ok (Sessions.list directory) in
      assert ((List.hd infos).Sessions.readable);
      assert ((List.hd infos).Sessions.name = Some "Alpha"))

let test_resume_cache_keeps_entries_on_stat_failure () =
  with_temp_dir (fun directory ->
      ignore (ok (Store.create ~session_dir:directory ~id:"a" ~cwd:"/tmp/a"));
      ignore (ok (Store.create ~session_dir:directory ~id:"b" ~cwd:"/tmp/b"));
      let infos = ok (Sessions.list directory) in
      assert (List.length infos = 2);
      let path = Store.session_path directory "a" in
      Sys.remove path;
      Unix.symlink "/nonexistent/session" path;
      let infos = ok (Sessions.list directory) in
      let broken = List.find (fun info -> info.Sessions.id = "a") infos in
      assert (not broken.Sessions.readable);
      let _, entries = cache_entries directory in
      assert (List.mem_assoc "a" entries);
      assert (List.mem_assoc "b" entries);
      Sys.remove path;
      ignore (ok (Store.create ~session_dir:directory ~id:"a" ~cwd:"/tmp/a"));
      let infos = ok (Sessions.list directory) in
      let restored = List.find (fun info -> info.Sessions.id = "a") infos in
      assert restored.Sessions.readable)

let test_resume_cache_skips_unreadable_session () =
  with_temp_dir (fun directory ->
      ignore (ok (Store.create ~session_dir:directory ~id:"a" ~cwd:"/tmp/a"));
      write (Store.session_path directory "bad") "not a session\n";
      let find infos =
        List.find (fun info -> info.Sessions.id = "bad") infos
      in
      let infos = ok (Sessions.list directory) in
      assert (not (find infos).Sessions.readable);
      let _, entries = cache_entries directory in
      assert (List.mem_assoc "a" entries);
      assert (not (List.mem_assoc "bad" entries));
      Sys.remove (Store.session_path directory "bad");
      ignore (ok (Store.create ~session_dir:directory ~id:"bad" ~cwd:"/tmp/b"));
      let infos = ok (Sessions.list directory) in
      assert (find infos).Sessions.readable;
      assert ((find infos).Sessions.cwd = Some "/tmp/b"))

let mk_info ?name ?(mtime = 0.0) ?subagent id : Sessions.info =
  { Sessions.id; Sessions.name = name; Sessions.cwd = Some "/tmp";
    Sessions.readable = true; Sessions.detail = ""; Sessions.mtime = mtime;
    Sessions.subagent }

let entry_ids rows =
  List.filter_map
    (fun (row : Sessions.row) ->
      match row.Sessions.kind with
      | Sessions.Entry info -> Some info.Sessions.id
      | Sessions.Unparented_group _ -> None)
    rows

let row_depths rows =
  List.map (fun (row : Sessions.row) -> row.Sessions.depth) rows

let row_by_id rows id =
  List.find
    (fun (row : Sessions.row) ->
      match row.Sessions.kind with
      | Sessions.Entry info -> info.Sessions.id = id
      | Sessions.Unparented_group _ -> false)
    rows

let test_resume_subagent_grouping () =
  let child ?parent ?(depth = 1) () : Sessions.subagent =
    { Sessions.parent_id = parent; depth }
  in
  let infos =
    [ mk_info "p" ~mtime:20.0 ~name:"Parent session";
      mk_info "a" ~mtime:10.0 ~name:"Alpha";
      mk_info "p-sub-0-111111" ~mtime:30.0 ~name:"Child one"
        ~subagent:(child ~parent:"p" ());
      mk_info "p-sub-1-222222" ~mtime:15.0 ~name:"Child two"
        ~subagent:(child ~parent:"p" ());
      mk_info "p-sub-0-111111-sub-0-333333" ~mtime:35.0 ~name:"Grandchild"
        ~subagent:(child ~parent:"p-sub-0-111111" ~depth:2 ());
      mk_info "ghost-sub-0-444444" ~mtime:40.0 ~name:"Orphan"
        ~subagent:(child ()) ]
  in
  let selector = Sessions.selector ~height:20 infos in
  let rows = Sessions.visible selector in
  assert (List.length rows = 3);
  assert (
    match (List.nth rows 0).Sessions.kind with
    | Sessions.Entry info ->
      info.Sessions.id = "p"
      && (List.nth rows 0).Sessions.child_count = 2
      && (List.nth rows 0).Sessions.depth = 0
      && not (List.nth rows 0).Sessions.expanded
    | Sessions.Unparented_group _ -> false);
  assert (
    match (List.nth rows 1).Sessions.kind with
    | Sessions.Entry info -> info.Sessions.id = "a"
    | Sessions.Unparented_group _ -> false);
  assert (
    match (List.nth rows 2).Sessions.kind with
    | Sessions.Unparented_group { count } -> count = 1
    | Sessions.Entry _ -> false);
  let expanded =
    Sessions.expand (Sessions.selector ~current:"p" ~height:20 infos)
  in
  let rows = Sessions.visible expanded in
  assert (entry_ids rows = [ "p"; "p-sub-0-111111"; "p-sub-1-222222"; "a" ]);
  assert (row_depths rows = [ 0; 1; 1; 0; 0 ]);
  assert ((row_by_id rows "p-sub-0-111111").Sessions.child_count = 1);
  let expanded_child =
    Sessions.expand (Sessions.move ~height:20 1 expanded)
  in
  let rows = Sessions.visible expanded_child in
  assert
    (entry_ids rows
     = [ "p"; "p-sub-0-111111"; "p-sub-0-111111-sub-0-333333";
         "p-sub-1-222222"; "a" ]);
  assert (row_depths rows = [ 0; 1; 2; 1; 0; 0 ]);
  let collapsed_grandchild =
    Sessions.collapse (Sessions.move ~height:20 1 expanded_child)
  in
  assert
    ((Option.get (Sessions.selected collapsed_grandchild)).Sessions.id
     = "p-sub-0-111111");
  (* Collapsing a child row selects its parent row without collapsing it. *)
  assert
    (entry_ids (Sessions.visible collapsed_grandchild)
     = [ "p"; "p-sub-0-111111"; "p-sub-0-111111-sub-0-333333";
         "p-sub-1-222222"; "a" ]);
  let collapsed_child = Sessions.collapse collapsed_grandchild in
  let rows = Sessions.visible collapsed_child in
  assert (entry_ids rows = [ "p"; "p-sub-0-111111"; "p-sub-1-222222"; "a" ]);
  assert (
    match (row_by_id rows "p-sub-0-111111").Sessions.expanded with
    | false -> true
    | true -> false);
  let parent_selected =
    Sessions.collapse (Sessions.move ~height:20 1 collapsed_child)
  in
  assert ((Option.get (Sessions.selected parent_selected)).Sessions.id = "p");
  let collapsed =
    Sessions.toggle
      (Sessions.expand (Sessions.selector ~current:"p" ~height:20 infos))
  in
  assert
    (entry_ids (Sessions.visible collapsed)
     = [ "p"; "a" ]);
  let no_children = Sessions.expand (Sessions.move ~height:20 1 collapsed) in
  assert
    (entry_ids (Sessions.visible no_children) = [ "p"; "a" ]);
  let on_group = Sessions.move ~height:20 2 (Sessions.selector ~height:20 infos) in
  assert (Sessions.selected on_group = None);
  assert (
    match Option.get (Sessions.selected_row on_group) with
    | { Sessions.kind = Sessions.Unparented_group { count }; _ } -> count = 1
    | _ -> false);
  let group_open = Sessions.toggle on_group in
  let rows = Sessions.visible group_open in
  assert (entry_ids rows = [ "p"; "a"; "ghost-sub-0-444444" ]);
  assert (row_depths rows = [ 0; 0; 0; 1 ]);
  let current_orphan =
    Sessions.selector ~current:"ghost-sub-0-444444" ~height:20 infos
  in
  assert (
    (Option.get (Sessions.selected current_orphan)).Sessions.id
    = "ghost-sub-0-444444");
  assert (
    List.exists
      (fun (row : Sessions.row) ->
        match row.Sessions.kind with
        | Sessions.Entry info -> info.Sessions.id = "ghost-sub-0-444444"
        | Sessions.Unparented_group _ -> false)
      (Sessions.visible current_orphan));
  let current_grandchild =
    Sessions.selector ~current:"p-sub-0-111111-sub-0-333333" ~height:20 infos
  in
  assert
    ((Option.get (Sessions.selected current_grandchild)).Sessions.id
     = "p-sub-0-111111-sub-0-333333");
  assert (
    List.mem 2 (row_depths (Sessions.visible current_grandchild)));
  let cycle =
    [ mk_info "x" ~subagent:(child ~parent:"y" ~depth:1 ());
      mk_info "y" ~subagent:(child ~parent:"x" ~depth:1 ()) ]
  in
  let cycle_rows = Sessions.visible (Sessions.selector ~height:20 cycle) in
  assert (List.length cycle_rows = 1);
  assert (
    match (List.hd cycle_rows).Sessions.kind with
    | Sessions.Unparented_group { count } -> count = 2
    | Sessions.Entry _ -> false);
  let lines =
    View.selector_lines expanded ~current_id:"p" ~width:120
  in
  assert (
    contains (plain [ List.hd lines ]) "Right expand");
  assert (contains (plain [ List.hd lines ]) "Left collapse");
  let parent_line = plain [ List.nth lines 1 ] in
  assert (contains parent_line "*> - ");
  assert (contains parent_line " [2 sub]");
  let child_line = plain [ List.nth lines 2 ] in
  assert (contains child_line "+ ");
  assert (contains child_line "sub: Child one");
  let narrow =
    View.selector_lines expanded ~current_id:"p" ~width:40
  in
  List.iter
    (fun line -> assert (Markdown.display_width (plain [ line ]) <= 40))
    narrow

let test_resume_subagent_listing () =
  with_temp_dir (fun directory ->
      ignore (ok (Store.create ~session_dir:directory ~id:"parent" ~cwd:"/tmp/p"));
      ignore (ok (Store.create ~session_dir:directory ~id:"old" ~cwd:"/tmp/o"));
      ignore
        (ok
           (Store.create_subagent ~session_dir:directory ~id:"parent-sub-0-aaaaaa"
              ~cwd:"/tmp/p" ~parent_id:"parent" ~depth:1));
      (* Marker wins over the legacy id shape: the id looks like a child of
         "old" but the header names "parent" and depth 2. *)
      ignore
        (ok
           (Store.create_subagent
              ~session_dir:directory ~id:"old-sub-0-dddddd" ~cwd:"/tmp/p"
              ~parent_id:"parent" ~depth:2));
      (* Marker naming a missing parent is still a subagent child. *)
      ignore
        (ok
           (Store.create_subagent ~session_dir:directory ~id:"marked-orphan"
              ~cwd:"/tmp/o" ~parent_id:"absent" ~depth:1));
      (* Legacy foreground child with an existing parent. *)
      ignore
        (ok (Store.create ~session_dir:directory ~id:"old-sub-0-bbbbbb"
               ~cwd:"/tmp/o"));
      ignore
        (ok
           (Store.append_message ~session_dir:directory ~id:"old-sub-0-bbbbbb"
              ~role:"user" ~text:"legacy child work"));
      (* Legacy foreground child whose parent is missing. *)
      ignore
        (ok (Store.create ~session_dir:directory ~id:"ghost-sub-0-cccccc"
               ~cwd:"/tmp/o"));
      (* Legacy background child id. *)
      ignore
        (ok (Store.create ~session_dir:directory ~id:"sub-123-abcdef-0-123456"
               ~cwd:"/tmp/o"));
      let pin id mtime =
        Unix.utimes (Store.session_path directory id) mtime mtime
      in
      pin "parent" 200.0;
      pin "old" 300.0;
      pin "parent-sub-0-aaaaaa" 500.0;
      pin "old-sub-0-bbbbbb" 400.0;
      let infos = ok (Sessions.list directory) in
      let find id =
        List.find (fun info -> info.Sessions.id = id) infos
      in
      assert ((find "parent").Sessions.subagent = None);
      assert ((find "old").Sessions.subagent = None);
      assert (
        match (find "parent-sub-0-aaaaaa").Sessions.subagent with
        | Some child ->
          child.Sessions.parent_id = Some "parent" && child.Sessions.depth = 1
        | None -> false);
      assert (
        match (find "old-sub-0-dddddd").Sessions.subagent with
        | Some child ->
          child.Sessions.parent_id = Some "parent" && child.Sessions.depth = 2
        | None -> false);
      assert (
        match (find "marked-orphan").Sessions.subagent with
        | Some child ->
          child.Sessions.parent_id = Some "absent" && child.Sessions.depth = 1
        | None -> false);
      assert (
        match (find "old-sub-0-bbbbbb").Sessions.subagent with
        | Some child ->
          child.Sessions.parent_id = Some "old" && child.Sessions.depth = 1
        | None -> false);
      assert (
        match (find "ghost-sub-0-cccccc").Sessions.subagent with
        | Some child -> child.Sessions.parent_id = None && child.Sessions.depth = 1
        | None -> false);
      assert (
        match (find "sub-123-abcdef-0-123456").Sessions.subagent with
        | Some child -> child.Sessions.parent_id = None && child.Sessions.depth = 1
        | None -> false);
      let mtimes = List.map (fun info -> info.Sessions.mtime) infos in
      let rec non_increasing = function
        | first :: (second :: _ as rest) ->
          first >= second && non_increasing rest
        | _ -> true
      in
      assert (non_increasing mtimes);
      let earlier id1 id2 =
        let position target =
          let rec find index = function
            | [] -> failwith ("missing session " ^ target)
            | info :: rest ->
              if info.Sessions.id = target then index else find (index + 1) rest
          in
          find 0 infos
        in
        position id1 < position id2
      in
      assert (earlier "old-sub-0-bbbbbb" "old");
      assert (earlier "old" "parent");
      let selector = Sessions.selector ~current:"old" ~height:20 infos in
      let rows = Sessions.visible selector in
      assert (entry_ids rows = [ "old"; "parent" ]);
      assert ((List.nth rows 0).Sessions.child_count = 1);
      assert ((List.nth rows 1).Sessions.child_count = 2);
      assert (
        match (List.nth rows 2).Sessions.kind with
        | Sessions.Unparented_group { count } -> count = 3
        | Sessions.Entry _ -> false);
      let lines =
        View.selector_lines selector ~current_id:"old" ~width:100
      in
      let text = plain lines in
      assert (contains text "unparented subagents");
      assert (contains text " [3 sub]");
      let opened = Sessions.expand selector in
      let lines = View.selector_lines opened ~current_id:"old" ~width:100 in
      let text = plain lines in
      assert (contains text "sub: legacy child work"))

let test_view_layout () =
  let state = State.create ~session_id:"session" ~show_thinking:false in
  state.context_tokens <- Some 42;
  state.context_window <- Some 1000;
  State.add_entry state State.User "hello";
  let footer = View.footer_lines state ~image_count:2 ~width:120 in
  let text = plain footer in
  assert (contains text "session");
  assert (not (contains text "session:"));
  assert
    (List.exists
       (fun (item : Markdown.span) -> item.text = "session" && item.style.bold)
       (List.hd footer));
  List.iter
    (fun width ->
      let first = plain [ List.hd (View.footer_lines state ~image_count:0 ~width) ] in
      assert (contains first "session");
      assert (not (contains first "session:"));
      assert (not (contains first "s:")))
    [ 30; 80; 120 ];
  state.profile <- Some "routine";
  state.model <- "provider/model";
  state.thinking <- "high";
  let ordered = plain (View.footer_lines state ~image_count:0 ~width:120) in
  assert (contains ordered "routine");
  assert (contains ordered "provider/model");
  assert (contains ordered "high");
  assert (index_of ordered "routine" < index_of ordered "provider/model");
  assert (index_of ordered "provider/model" < index_of ordered "high");
  assert (not (contains ordered "profile:"));
  assert (not (contains ordered "model:"));
  assert (not (contains ordered "thinking:"));
  assert (not (contains ordered "project:"));
  assert (contains text "pending:0");
  assert (not (contains text "pending queue total"));
  assert (contains text "images:2");
  assert (contains text "4%/1K");
  assert (contains text "CH:n/a");
  assert (index_of text "4%/1K" < index_of text "CH:n/a");
  state.cache_hit_rate <- Some 0.176;
  List.iter
    (fun width ->
      let footer =
        plain (View.footer_lines state ~image_count:2 ~width)
      in
      assert (contains footer "4%/1K");
      assert (contains footer "CH:18%");
      assert (index_of footer "4%/1K" < index_of footer "CH:18%"))
    [ 80; 120 ];
  let narrow = plain (View.footer_lines state ~image_count:2 ~width:30) in
  assert (contains narrow "4%/1K");
  assert (not (contains narrow "CH:"));
  state.cache_hit_rate <- None;
  state.prompt_tokens <- Some 950;
  state.completion_tokens <- Some 11395;
  let token_footer = plain (View.footer_lines state ~image_count:0 ~width:120) in
  assert (contains token_footer "↑950");
  assert (contains token_footer "↓11.4K");
  assert (not (contains token_footer "tokens:"));
  state.prompt_tokens <- Some 1_000_000;
  let mega_footer = plain (View.footer_lines state ~image_count:0 ~width:160) in
  assert (contains mega_footer "↑1M");
  state.completion_tokens <- Some 1_500_000;
  let decimal_mega_footer =
    plain (View.footer_lines state ~image_count:0 ~width:160)
  in
  assert (contains decimal_mega_footer "↓1.5M");
  state.context_tokens <- Some 150_000;
  state.context_window <- Some 1_048_576;
  let context_footer = plain (View.footer_lines state ~image_count:0 ~width:160) in
  assert (contains context_footer "14%/1M");
  assert (not (contains context_footer "context:"));
  state.project_dir <- Some "/tmp/example/project";
  let project_footer = plain (View.footer_lines state ~image_count:0 ~width:160) in
  assert (contains project_footer "/tmp/example/project");
  state.git_branch <- Some "main";
  let branch_footer = plain (View.footer_lines state ~image_count:0 ~width:160) in
  assert (contains branch_footer "/tmp/example/project@main");
  state.git_branch <- None;
  state.project_dir <- Some "/very/long/path/to/the/attached/project/directory";
  let truncated_project =
    plain (View.footer_lines state ~image_count:0 ~width:160)
  in
  assert (contains truncated_project "...");
  assert (not (contains truncated_project "/very/long/path/to/the/attached/project/directory"));
  let editor = Editor.create () in
  Editor.insert_text editor "draft";
  let lines, cursor = View.editor_lines editor ~width:20 ~height:3 in
  assert (List.length lines = 3);
  assert (plain [ List.hd lines ] = "draft");
  assert (cursor <> None);
  let padded = View.viewport ~top:0 ~height:3 [ span "one" ] in
  assert (List.length padded = 3);
  assert (View.scroll_offset ~total_lines:10 ~height:4 ~offset:99 = 6)

let test_footer_context_percent () =
  let state = State.create ~session_id:"context" ~show_thinking:false in
  state.prompt_tokens <- Some 0;
  state.completion_tokens <- Some 0;
  let check tokens window messages expected =
    state.context_tokens <- tokens;
    state.context_window <- window;
    state.context_messages <- messages;
    List.iter
      (fun width ->
        let lines = View.footer_lines state ~image_count:0 ~width in
        let line = plain [ List.nth lines 1 ] in
        assert (contains line expected);
        assert (not (contains line "context:")))
      [ 30; 80; 120 ]
  in
  check (Some 1) (Some 200) None "1%/200";
  check (Some 3) (Some 200) None "2%/200";
  check (Some 149) (Some 1000) None "15%/1K";
  check (Some 0) (Some 1000) None "0%/1K";
  check (Some 1500) (Some 1000) None "150%/1K";
  check (Some 1500) None None "1.5K";
  check None (Some 1000) None "?%/1K";
  check None None (Some 7) "7";
  check None None None "?"

let test_active_subagents_display () =
  let state = State.create ~session_id:"s" ~show_thinking:false in
  let footer width = plain (View.footer_lines state ~image_count:0 ~width) in
  List.iter
    (fun width -> assert (contains (footer width) "subagents:0"))
    [ 80; 120 ];
  state.active_subagents <- 2;
  List.iter
    (fun width -> assert (contains (footer width) "subagents:2"))
    [ 80; 120 ];
  let narrow = footer 30 in
  assert (contains narrow "  a:2");
  assert (index_of narrow "q:" < index_of narrow "i:");
  assert (index_of narrow "i:" < index_of narrow "a:2");
  state.active_subagents <- 0;
  assert (not (contains (footer 30) "a:"));
  state.active_subagents <- 2;
  state.active <- true;
  let streaming_line =
    View.transcript_lines ~spinner:"|" state ~width:120
    |> List.find (fun line -> contains (plain [ line ]) "| streaming")
  in
  assert (not (contains (plain [ streaming_line ]) "subagents:2"));
  assert (contains (footer 120) "subagents:2");
  state.active_subagents <- 0;
  let zero_streaming =
    plain (View.transcript_lines ~spinner:"|" state ~width:120)
  in
  assert (not (contains zero_streaming "subagents:"))

let test_tui_theme_ansi () =
  let styled tone code text =
    [ { Markdown.text = text;
        style = { Markdown.default_style with tone; code } } ]
  in
  let heading = styled Markdown.Heading false "heading" in
  let code = styled Markdown.Tool true "code" in
  let user = styled Markdown.User false "user" in
  let dark =
    render_ansi (View.lines_image ~width:40 [ heading; code ])
  in
  let light =
    render_ansi (View.lines_image ~theme:Style.Light ~width:40 [ heading; code ])
  in
  let light_user =
    render_ansi (View.lines_image ~theme:Style.Light ~width:40 [ user ])
  in
  let dark_user =
    render_ansi (View.lines_image ~width:40 [ user ])
  in
  assert (contains dark "\027[0;96m");
  assert (contains dark "\027[0;33m");
  assert (contains light "\027[0;34m");
  assert (contains light "\027[0;35m");
  assert (not (contains light "\027[0;96m"));
  assert (not (contains light "\027[0;33m"));
  assert (contains light_user "\027[0;34m");
  assert (not (contains light_user "\027[0;32m"));
  assert (contains dark_user "\027[0;92m");
  let assistant = styled Markdown.Assistant false "content" in
  let default = styled Markdown.Default false "content" in
  let light_assistant =
    render_ansi (View.lines_image ~theme:Style.Light ~width:40 [ assistant ])
  in
  let light_default =
    render_ansi (View.lines_image ~theme:Style.Light ~width:40 [ default ])
  in
  assert (light_assistant = light_default);
  let default_dark =
    render_ansi (View.lines_image ~width:40 [ heading ])
  in
  let explicit_dark =
    render_ansi (View.lines_image ~theme:Style.Dark ~width:40 [ heading ])
  in
  assert (default_dark = explicit_dark)

let write_fake_server directory script =
  let path = Filename.concat directory "fake-rpc-server" in
  write path script;
  Unix.chmod path 0o755;
  path

let test_nonblocking_rpc_and_cli_non_tty () =
  Test_support.run_isolated (fun () ->
      with_temp_dir (fun directory ->
          let server =
            write_fake_server directory
              "#!/bin/sh\nwhile IFS= read -r line; do\n  case \"$line\" in\n    *get_state*) while [ ! -f \"$RPC_RELEASE\" ]; do sleep 0.01; done; printf '%s\\n' '{\"type\":\"response\",\"command\":\"get_state\",\"success\":true,\"data\":{\"sessionId\":\"fake\"}}' ;;\n  esac\ndone\n"
          in
          let release = Filename.concat directory "release" in
          Unix.putenv "RPC_RELEASE" release;
          Unix.putenv "BOILERPLATE_BIN" server;
          let connection =
            ok (Rpc.open_connection ~session_dir:directory ~id:"fake"
                  ~provider_model:"provider/model" ~models_path:"unused")
          in
          ok (Rpc.send_request connection (State.get_state_request ~id:"one"));
          (match ok (Rpc.read_line_nonblocking connection) with
           | `Would_block -> ()
           | _ -> failwith "nonblocking read blocked or returned unexpected data");
          write release "";
          let fd = Rpc.output_fd connection in
          let deadline = Unix.gettimeofday () +. 5. in
          let rec read_line () =
            match ok (Rpc.read_line_nonblocking connection) with
            | `Line line -> line
            | `Eof -> failwith "fake RPC server reached EOF"
            | `Would_block ->
              if Unix.gettimeofday () >= deadline then failwith "timed out waiting for RPC line";
              let ready, _, _ = Unix.select [ fd ] [] [] 0.05 in
              ignore ready;
              read_line ()
          in
          let line = read_line () in
          let state = State.create ~session_id:"fake" ~show_thinking:false in
          State.handle_record state (Yojson.Basic.from_string line);
          assert (state.session_id = "fake");
          ok (Rpc.close_connection connection));
      let executable =
        Unix.realpath (Filename.concat (Filename.dirname Sys.executable_name) "../bin/main.exe")
      in
      let session_dir = Filename.temp_file "tui-nontty" "" in
      Sys.remove session_dir;
      let out, input, err =
        Unix.open_process_args_full executable
          [| executable; "--session-dir"; session_dir;
             "tui"; "--id"; "demo"; "--provider-model"; "provider/model";
             "--models-path"; "unused" |]
          (Unix.environment ())
      in
      output_string input "/quit\n";
      close_out input;
      let output = read_all out in
      let errors = read_all err in
      let status = Unix.close_process_full (out, input, err) in
      ignore output;
      assert (match status with Unix.WEXITED 1 -> true | _ -> false);
      assert (contains errors "requires a TTY"))

let test_fake_rpc_cancellation () =
  Test_support.run_isolated (fun () ->
      with_temp_dir (fun directory ->
          let server =
            write_fake_server directory
              "#!/usr/bin/env python3\nimport sys, signal\ndef stop(signum, frame):\n  print('{\"type\":\"agent_settled\",\"aborted\":true,\"error\":\"generation cancelled\"}', flush=True)\n  sys.exit(0)\nsignal.signal(signal.SIGINT, stop)\nfor line in sys.stdin:\n  if '\"prompt\"' in line:\n    print('{\"type\":\"response\",\"command\":\"prompt\",\"success\":true,\"data\":{\"disposition\":\"started\"}}', flush=True)\n"
          in
          Unix.putenv "BOILERPLATE_BIN" server;
          let connection =
            ok (Rpc.open_connection ~session_dir:directory ~id:"cancel"
                  ~provider_model:"provider/model" ~models_path:"unused")
          in
          ok (Rpc.send_request connection (State.prompt_request ~streaming_behavior:None
                                           ~id:"cancel-1" ~message:"work" ~images:[]));
          let fd = Rpc.output_fd connection in
          let deadline = Unix.gettimeofday () +. 5. in
          let rec read_line () =
            match ok (Rpc.read_line_nonblocking connection) with
            | `Line line -> line
            | `Eof -> failwith "fake cancellation server reached EOF"
            | `Would_block ->
              if Unix.gettimeofday () >= deadline then failwith "timed out waiting for cancellation";
              ignore (Unix.select [ fd ] [] [] 0.05);
              read_line ()
          in
          let state = State.create ~session_id:"cancel" ~show_thinking:false in
          State.handle_record state (Yojson.Basic.from_string (read_line ()));
          assert (state.active);
          ok (Rpc.interrupt_connection connection);
          let rec wait_settled () =
            let record = Yojson.Basic.from_string (read_line ()) in
            State.handle_record state record;
            match record with
            | `Assoc fields -> (
              match List.assoc_opt "type" fields with
              | Some (`String "agent_settled") -> ()
              | _ -> wait_settled ())
            | _ -> wait_settled ()
          in
          wait_settled ();
          assert (not state.active);
          assert (List.exists (fun entry -> entry.State.kind = State.Error)
                   (State.entries state));
          ok (Rpc.close_connection connection)))

let runtime_options directory id =
  { Tui.session_dir = directory; id; provider_model = "provider/model";
    models_path = "unused"; profile = None; thinking = None; show_thinking = false;
    resume = false }

let read_file path =
  let channel = open_in_bin path in
  Fun.protect ~finally:(fun () -> close_in channel) (fun () -> read_all channel)

let wait_for_path path =
  let deadline = Unix.gettimeofday () +. 5. in
  let rec loop () =
    if Sys.file_exists path then ()
    else if Unix.gettimeofday () >= deadline then failwith ("timed out waiting for " ^ path)
    else (
      ignore (Unix.select [] [] [] 0.01);
      loop ())
  in
  loop ()

let wait_for_lines path count =
  let deadline = Unix.gettimeofday () +. 5. in
  let rec loop () =
    let lines =
      if Sys.file_exists path then
        read_file path |> String.split_on_char '\n' |> List.filter (fun line -> line <> "")
      else []
    in
    if List.length lines >= count then ()
    else if Unix.gettimeofday () >= deadline then failwith ("timed out waiting for lines in " ^ path)
    else (
      ignore (Unix.select [] [] [] 0.01);
      loop ())
  in
  loop ()

let with_runtime directory script f =
  let server = write_fake_server directory script in
  Unix.putenv "BOILERPLATE_BIN" server;
  let connection =
    ok (Rpc.open_connection ~session_dir:directory ~id:"old"
          ~provider_model:"provider/model" ~models_path:"unused")
  in
  let runtime = Tui.create_runtime (runtime_options directory "old") connection in
  Fun.protect
    ~finally:(fun () -> ignore (Rpc.close_connection (Tui.connection runtime)))
    (fun () -> f runtime)

let test_ctrl_y_pastes_text_killed_by_ctrl_k () =
  Test_support.run_isolated (fun () ->
      with_temp_dir (fun directory ->
          with_runtime directory "#!/bin/sh\nexit 0\n" (fun runtime ->
              let editor = Tui.editor runtime in
              let ctrl_k = Keys.of_event (`Key (`ASCII 'K', [ `Ctrl ])) in
              let ctrl_y = Keys.of_event (`Key (`ASCII 'Y', [ `Ctrl ])) in
              Editor.set_text editor "alpha beta";
              Tui.handle_action runtime (fun () -> ()) Keys.Home;
              Tui.handle_action runtime (fun () -> ()) ctrl_k;
              assert (Editor.text editor = "");
              Tui.handle_action runtime (fun () -> ()) ctrl_y;
              assert (Editor.text editor = "alpha beta"))))

let test_ctrl_y_pastes_text_killed_by_ctrl_u () =
  Test_support.run_isolated (fun () ->
      with_temp_dir (fun directory ->
          with_runtime directory "#!/bin/sh\nexit 0\n" (fun runtime ->
              let editor = Tui.editor runtime in
              let ctrl_u = Keys.of_event (`Key (`ASCII 'U', [ `Ctrl ])) in
              let ctrl_y = Keys.of_event (`Key (`ASCII 'Y', [ `Ctrl ])) in
              Editor.set_text editor "hello world";
              Tui.handle_action runtime (fun () -> ()) ctrl_u;
              assert (Editor.text editor = "");
              Tui.handle_action runtime (fun () -> ()) ctrl_y;
              assert (Editor.text editor = "hello world"))))

let test_ctrl_y_with_empty_clipboard_leaves_editor_unchanged () =
  Test_support.run_isolated (fun () ->
      with_temp_dir (fun directory ->
          with_runtime directory "#!/bin/sh\nexit 0\n" (fun runtime ->
              let editor = Tui.editor runtime in
              let ctrl_y = Keys.of_event (`Key (`ASCII 'Y', [ `Ctrl ])) in
              Editor.set_text editor "draft";
              Tui.handle_action runtime (fun () -> ()) ctrl_y;
              assert (Editor.text editor = "draft"))))

let test_typing_requests_redraw () =
  Test_support.run_isolated (fun () ->
      with_temp_dir (fun directory ->
          with_runtime directory "#!/bin/sh\nexit 0\n" (fun runtime ->
              Tui.mark_drawn runtime;
              assert (not (Tui.redraw_requested runtime));
              Tui.handle_action runtime (fun () -> ())
                (Keys.Insert (Uchar.of_char 'a'));
              assert (Editor.text (Tui.editor runtime) = "a");
              assert (Tui.redraw_requested runtime);
              Tui.mark_drawn runtime;
              Tui.handle_action runtime (fun () -> ()) (Keys.Insert_text "b");
              assert (Editor.text (Tui.editor runtime) = "ab");
              assert (Tui.redraw_requested runtime))))

let test_thinking_toggle_shows_in_footer_without_notice () =
  Test_support.run_isolated (fun () ->
      with_temp_dir (fun directory ->
          with_runtime directory "#!/bin/sh\nexit 0\n" (fun runtime ->
              let state = Tui.state runtime in
              state.thinking <- "high";
              let footer () =
                plain (View.footer_lines state ~image_count:0 ~width:120)
              in
              assert (contains (footer ()) "high (hide)");
              assert (State.entries state = []);
              Tui.mark_drawn runtime;
              Tui.handle_action runtime (fun () -> ()) Keys.Toggle_thinking;
              assert state.show_thinking;
              assert (contains (footer ()) "high (show)");
              assert (State.entries state = []);
              assert (Tui.redraw_requested runtime);
              Editor.set_text (Tui.editor runtime) "/thinking off";
              Tui.submit runtime ~follow_up:false;
              assert (not state.show_thinking);
              assert (contains (footer ()) "high (hide)");
              assert (State.entries state = []))))

let test_theme_runtime_commands () =
  Test_support.run_isolated (fun () ->
      with_temp_dir (fun directory ->
          with_runtime directory "#!/bin/sh\nwhile IFS= read -r line; do :; done\n"
            (fun runtime ->
              let last_entry () =
                List.hd (List.rev (State.entries (Tui.state runtime)))
              in
              assert (Tui.theme runtime = Style.Dark);
              Tui.mark_drawn runtime;
              Editor.set_text (Tui.editor runtime) "/theme";
              Tui.submit runtime ~follow_up:false;
              assert ((last_entry ()).State.text = "theme: dark");
              Editor.set_text (Tui.editor runtime) "/theme light";
              Tui.submit runtime ~follow_up:false;
              assert (Tui.theme runtime = Style.Light);
              assert (Tui.redraw_requested runtime);
              assert ((last_entry ()).State.text = "theme: light");
              Editor.set_text (Tui.editor runtime) "/theme dark";
              Tui.submit runtime ~follow_up:false;
              assert (Tui.theme runtime = Style.Dark);
              assert ((last_entry ()).State.text = "theme: dark");
              Editor.set_text (Tui.editor runtime) "/theme sepia";
              Tui.submit runtime ~follow_up:false;
              assert (Tui.theme runtime = Style.Dark);
              assert ((last_entry ()).State.kind = State.Error);
              assert ((last_entry ()).State.text = "invalid arguments for /theme"))))

let test_todo_display () =
  let empty = State_report.todo_text (`Assoc ["todoItems", `List []]) in
  assert (empty = "Todo list is empty.");
  let data =
    `Assoc
      ["todoItems", `List
         [`Assoc ["todoId", `String "todo-1"; "status", `String "pending";
                  "text", `String "Open task"; "sequence", `Int 1];
          `Assoc ["todoId", `String "todo-2"; "status", `String "cancelled";
                  "text", `String "Hidden"; "sequence", `Int 2]]]
  in
  let rendered = State_report.todo_text data in
  assert (contains rendered "- [pending] todo-1: Open task");
  assert (not (contains rendered "Hidden"))

let test_todo_footer () =
  let state = State.create ~session_id:"s" ~show_thinking:false in
  let footer width = plain (View.footer_lines state ~image_count:0 ~width) in
  List.iter
    (fun width -> assert (contains (footer width) "todo:0"))
    [30; 80; 120];
  state.todo_count <- 2;
  List.iter
    (fun width -> assert (contains (footer width) "todo:2"))
    [30; 80; 120];
  List.iter
    (fun width ->
      let rendered = footer width in
      assert (index_of rendered "subagents:0" < index_of rendered "todo:2"))
    [80; 120];
  state.active_subagents <- 2;
  let narrow = footer 30 in
  assert (contains narrow "a:2");
  assert (index_of narrow "a:2" < index_of narrow "todo:2")

let test_subagents_display () =
  let empty =
    State_report.subagents_text (`Assoc ["children", `List []])
  in
  assert (empty = "No running subagents.");
  let data =
    `Assoc
      ["children", `List
         [`Assoc ["id", `String "abc123"; "phase", `String "tool";
                  "lastTool", `String "shell"; "lastText", `String ""];
          `Assoc ["id", `String "def456"; "phase", `String "model";
                  "lastTool", `Null; "lastText", `String "working\non task"]]]
  in
  let rendered = State_report.subagents_text data in
  assert (contains rendered "abc123: tool (tool shell)");
  assert (contains rendered "def456: model (working on task)")

let test_subagents_runtime_command () =
  Test_support.run_isolated (fun () ->
      with_temp_dir (fun directory ->
          let marker = Filename.concat directory "subagents-response" in
          Unix.putenv "RPC_SUBAGENTS_MARKER" marker;
          let script =
            "#!/usr/bin/env python3\nimport json, os, sys\nfor line in sys.stdin:\n  request = json.loads(line)\n  if request.get('type') == 'get_subagents':\n    response = {'id': request.get('id'), 'type': 'response', 'command': 'get_subagents', 'success': True, 'data': {'children': [{'id': 'abc123', 'phase': 'tool', 'lastTool': 'shell', 'lastText': ''}, {'id': 'def456', 'phase': 'model', 'lastTool': None, 'lastText': 'working'}]}}\n    print(json.dumps(response), flush=True)\n    open(os.environ['RPC_SUBAGENTS_MARKER'], 'w').close()\n"
          in
          with_runtime directory script (fun runtime ->
              Editor.set_text (Tui.editor runtime) "/subagents";
              Tui.submit runtime ~follow_up:false;
              wait_for_path marker;
              Tui.read_rpc runtime;
              let entries = State.entries (Tui.state runtime) in
              let notice =
                List.find (fun entry -> entry.State.kind = State.Notice) entries
              in
              assert (contains notice.State.text "abc123: tool (tool shell)");
              assert (contains notice.State.text "def456: model (working)"))))

let test_cost_runtime_command () =
  Test_support.run_isolated (fun () ->
      with_temp_dir (fun directory ->
          let marker = Filename.concat directory "cost-response" in
          Unix.putenv "RPC_COST_MARKER" marker;
          let script =
            "#!/usr/bin/env python3\nimport json, os, sys\nfor line in sys.stdin:\n  request = json.loads(line)\n  if request.get('type') == 'get_cost':\n    response = {'id': request.get('id'), 'type': 'response', 'command': 'get_cost', 'success': True, 'data': {'own': {'modelCalls': 1, 'cost': 0.1, 'costSubtotal': 0.1, 'cacheHitRate': 0.2}, 'inclusive': {'modelCalls': 2, 'cost': 0.3, 'costSubtotal': 0.3, 'cacheHitRate': 0.25}, 'models': [{'model': {'provider': 'local', 'modelId': 'model-name', 'profile': None, 'thinking': 'off'}, 'modelCalls': 2, 'cost': 0.3, 'costSubtotal': 0.3, 'cacheHitRate': 0.25}]}}\n    print(json.dumps(response), flush=True)\n    open(os.environ['RPC_COST_MARKER'], 'w').close()\n"
          in
          with_runtime directory script (fun runtime ->
              Editor.set_text (Tui.editor runtime) "/cost";
              Tui.submit runtime ~follow_up:false;
              wait_for_path marker;
              Tui.read_rpc runtime;
              let entries = State.entries (Tui.state runtime) in
              let notice =
                List.find (fun entry -> entry.State.kind = State.Notice) entries
              in
              assert (contains notice.State.text "own:");
              assert (contains notice.State.text "inclusive:");
              assert (contains notice.State.text "local/model-name");
              assert (contains notice.State.text "cost (USD): $0.300000"))))

let test_todo_runtime_command () =
  Test_support.run_isolated (fun () ->
      with_temp_dir (fun directory ->
          let marker = Filename.concat directory "todo-response" in
          Unix.putenv "RPC_TODO_MARKER" marker;
          let script =
            "#!/usr/bin/env python3\nimport json, os, sys\nfor line in sys.stdin:\n  request = json.loads(line)\n  if request.get('type') == 'get_state':\n    items = [{'todoId': 'todo-1', 'status': 'pending', 'text': 'Open task', 'sequence': 1}, {'todoId': 'todo-2', 'status': 'in_progress', 'text': 'Active task', 'sequence': 2}, {'todoId': 'todo-3', 'status': 'completed', 'text': 'Done task', 'sequence': 3}, {'todoId': 'todo-4', 'status': 'cancelled', 'text': 'Hidden task', 'sequence': 4}]\n    response = {'id': request.get('id'), 'type': 'response', 'command': 'get_state', 'success': True, 'data': {'todoCount': 2, 'todoItems': items}}\n    print(json.dumps(response), flush=True)\n    open(os.environ['RPC_TODO_MARKER'], 'w').close()\n"
          in
          with_runtime directory script (fun runtime ->
              Editor.set_text (Tui.editor runtime) "/todo";
              Tui.submit runtime ~follow_up:false;
              wait_for_path marker;
              Tui.read_rpc runtime;
              assert ((Tui.state runtime).todo_count = 2);
              let entries = State.entries (Tui.state runtime) in
              let notice =
                List.find (fun entry -> entry.State.kind = State.Notice) entries
              in
              assert (contains notice.State.text "- [pending] todo-1: Open task");
              assert (contains notice.State.text "- [in_progress] todo-2: Active task");
              assert (contains notice.State.text "- [completed] todo-3: Done task");
              assert (not (contains notice.State.text "Hidden task")))))

let test_wrap_runtime_command () =
  Test_support.run_isolated (fun () ->
      with_temp_dir (fun directory ->
          with_runtime directory "#!/bin/sh\nwhile IFS= read -r line; do :; done\n"
            (fun runtime ->
              let state = Tui.state runtime in
              let submit text =
                Editor.set_text (Tui.editor runtime) text;
                Tui.submit runtime ~follow_up:false
              in
              assert state.wrap;
              submit "/wrap";
              assert (not state.wrap);
              submit "/wrap";
              assert state.wrap;
              submit "/wrap off";
              assert (not state.wrap);
              submit "/wrap on";
              assert state.wrap;
              submit "/wrap perhaps";
              assert state.wrap;
              let entries = State.entries state in
              assert ((List.hd (List.rev entries)).State.kind = State.Error))))

let test_scratchpad_runtime_command () =
  Test_support.run_isolated (fun () ->
      with_temp_dir (fun directory ->
          let memory = Filename.concat directory "memory" in
          Unix.putenv "BOILERPLATE_MEMORY" memory;
          with_runtime directory "#!/bin/sh\nwhile IFS= read -r line; do :; done\n"
            (fun runtime ->
              let last_entry () =
                List.hd (List.rev (State.entries (Tui.state runtime)))
              in
              Tui.mark_drawn runtime;
              Editor.set_text (Tui.editor runtime) "/scratchpad";
              Tui.submit runtime ~follow_up:false;
              assert ((last_entry ()).State.kind = State.Notice);
              assert ((last_entry ()).State.text = "Scratchpad is empty.");
              let scratchpad = Filename.concat memory "SCRATCHPAD.md" in
              write scratchpad
                ("- [ ] <!-- scratchpad:one --> implement /scratchpad\n\
                 - [x] <!-- scratchpad:two --> write tests\n");
              Editor.set_text (Tui.editor runtime) "/scratchpad";
              Tui.submit runtime ~follow_up:false;
              assert ((last_entry ()).State.kind = State.Notice);
              assert
                ((last_entry ()).State.text =
                 "- [ ] implement /scratchpad\n- [x] write tests");
              assert (read_file scratchpad =
                      "- [ ] <!-- scratchpad:one --> implement /scratchpad\n\
                       - [x] <!-- scratchpad:two --> write tests\n");
              Editor.set_text (Tui.editor runtime) "/scratchpad extra";
              Tui.submit runtime ~follow_up:false;
              assert ((last_entry ()).State.kind = State.Error);
              assert
                ((last_entry ()).State.text =
                 "invalid arguments for /scratchpad"))))

let create_session_with_entry directory id =
  ignore (ok (Store.create ~session_dir:directory ~id ~cwd:directory));
  ok (Store.append_message ~session_dir:directory ~id ~role:"user" ~text:"hello")

let session_log_server =
  "#!/bin/sh\nprintf '%s\\n' \"$*\" >> \"$RPC_SESSION_LOG\"\nwhile IFS= read -r line; do :; done\n"

let rollback_test_server =
  "#!/bin/sh\nwhile IFS= read -r line; do\n  printf '%s\\n' \"$line\" >> \"$RPC_REQUEST_LOG\"\n  case \"$line\" in\n    *rollback*) rid=$(printf '%s\\n' \"$line\" | sed -n 's/.*\"id\":\"\\([^\"]*\\)\".*/\\1/p'); printf '{\"type\":\"response\",\"id\":\"%s\",\"command\":\"rollback\",\"success\":true,\"data\":{\"entryId\":\"marker-id\"}}\\n' \"$rid\" ;;\n  esac\ndone\n"

let wait_for_notice runtime text =
  let deadline = Unix.gettimeofday () +. 5. in
  let rec loop () =
    Tui.read_rpc runtime;
    let found =
      List.exists
        (fun entry ->
          entry.State.kind = State.Notice && entry.State.text = text)
        (State.entries (Tui.state runtime))
    in
    if found then ()
    else if Unix.gettimeofday () >= deadline then
      failwith ("timed out waiting for notice " ^ text)
    else (
      ignore
        (Unix.select [ Rpc.output_fd (Tui.connection runtime) ] [] [] 0.02);
      loop ())
  in
  loop ()

let test_fork_explicit_entry_switches_session () =
  Test_support.run_isolated (fun () ->
      with_temp_dir (fun directory ->
          let entry_id = create_session_with_entry directory "old" in
          let log = Filename.concat directory "fork-connections" in
          Unix.putenv "RPC_SESSION_LOG" log;
          with_runtime directory session_log_server (fun runtime ->
              Editor.set_text (Tui.editor runtime)
                ("/fork " ^ entry_id ^ " new");
              Tui.submit runtime ~follow_up:false;
              assert ((Tui.state runtime).session_id = "new");
              assert (Sys.file_exists (Store.session_path directory "new"));
              wait_for_lines log 2;
              assert (contains (read_file log) "--id new"))))

let test_fork_picker_enter_selects_entry () =
  Test_support.run_isolated (fun () ->
      with_temp_dir (fun directory ->
          let entry_id = create_session_with_entry directory "old" in
          let log = Filename.concat directory "fork-picker-connections" in
          Unix.putenv "RPC_SESSION_LOG" log;
          with_runtime directory session_log_server (fun runtime ->
              Editor.set_text (Tui.editor runtime) "/fork";
              Tui.submit runtime ~follow_up:false;
              assert ((Tui.state runtime).session_id = "old");
              Tui.handle_action runtime (fun () -> ()) Keys.Submit;
              let new_id = (Tui.state runtime).session_id in
              assert (new_id <> "old");
              assert (Sys.file_exists (Store.session_path directory new_id));
              assert
                (contains (read_file (Store.session_path directory new_id)) entry_id);
              wait_for_lines log 2;
              assert (contains (read_file log) ("--id " ^ new_id)))))

let test_fork_picker_right_expands_and_selects_assistant () =
  Test_support.run_isolated (fun () ->
      with_temp_dir (fun directory ->
          ignore (ok (Store.create ~session_dir:directory ~id:"old" ~cwd:directory));
          ignore
            (ok
               (Store.append_message ~session_dir:directory ~id:"old" ~role:"user"
                  ~text:"hello"));
          let assistant_id =
            ok
              (Store.append_message ~session_dir:directory ~id:"old"
                 ~role:"assistant" ~text:"world")
          in
          let log = Filename.concat directory "fork-picker-fold-connections" in
          Unix.putenv "RPC_SESSION_LOG" log;
          with_runtime directory session_log_server (fun runtime ->
              Editor.set_text (Tui.editor runtime) "/fork";
              Tui.submit runtime ~follow_up:false;
              assert ((Tui.state runtime).session_id = "old");
              Tui.handle_action runtime (fun () -> ()) Keys.Right;
              Tui.handle_action runtime (fun () -> ()) Keys.Down;
              Tui.handle_action runtime (fun () -> ()) Keys.Submit;
              let new_id = (Tui.state runtime).session_id in
              assert (new_id <> "old");
              assert (Sys.file_exists (Store.session_path directory new_id));
              assert
                (contains (read_file (Store.session_path directory new_id)) assistant_id);
              wait_for_lines log 2;
              assert (contains (read_file log) ("--id " ^ new_id)))))

let test_rollback_explicit_target_sends_request_and_reports_target () =
  Test_support.run_isolated (fun () ->
      with_temp_dir (fun directory ->
          let requests = Filename.concat directory "rollback-requests" in
          Unix.putenv "RPC_REQUEST_LOG" requests;
          with_runtime directory rollback_test_server (fun runtime ->
              Editor.set_text (Tui.editor runtime) "/rollback target";
              Tui.submit runtime ~follow_up:false;
              wait_for_lines requests 1;
              let log = read_file requests in
              assert (contains log "\"id\":\"tui-1\"");
              assert (contains log "\"type\":\"rollback\"");
              assert (contains log "\"targetId\":\"target\"");
              wait_for_notice runtime "rolled back to target")))

let test_rollback_picker_enter_sends_selected_target () =
  Test_support.run_isolated (fun () ->
      with_temp_dir (fun directory ->
          let entry_id = create_session_with_entry directory "old" in
          let requests = Filename.concat directory "rollback-picker-requests" in
          Unix.putenv "RPC_REQUEST_LOG" requests;
          with_runtime directory rollback_test_server (fun runtime ->
              Editor.set_text (Tui.editor runtime) "/rollback";
              Tui.submit runtime ~follow_up:false;
              assert (not (Sys.file_exists requests) || read_file requests = "");
              Tui.handle_action runtime (fun () -> ()) Keys.Submit;
              wait_for_lines requests 1;
              let log = read_file requests in
              assert (contains log "\"type\":\"rollback\"");
              assert (contains log ("\"targetId\":\"" ^ entry_id ^ "\""));
              wait_for_notice runtime ("rolled back to " ^ entry_id))))

let test_rollback_while_active_is_rejected () =
  Test_support.run_isolated (fun () ->
      with_temp_dir (fun directory ->
          let requests = Filename.concat directory "active-rollback-requests" in
          Unix.putenv "RPC_REQUEST_LOG" requests;
          with_runtime directory rollback_test_server (fun runtime ->
              (Tui.state runtime).active <- true;
              Editor.set_text (Tui.editor runtime) "/rollback target";
              Tui.submit runtime ~follow_up:false;
              let entries = State.entries (Tui.state runtime) in
              let last = List.hd (List.rev entries) in
              assert (last.State.kind = State.Error);
              assert
                (last.State.text = "cannot roll back while a prompt is active");
              assert (not (Sys.file_exists requests) || read_file requests = ""))))

let test_rollback_refreshes_messages_and_state () =
  Test_support.run_isolated (fun () ->
      with_temp_dir (fun directory ->
          let requests = Filename.concat directory "rollback-refresh-requests" in
          Unix.putenv "RPC_REQUEST_LOG" requests;
          with_runtime directory rollback_test_server (fun runtime ->
              Editor.set_text (Tui.editor runtime) "/rollback target";
              Tui.submit runtime ~follow_up:false;
              wait_for_notice runtime "rolled back to target";
              wait_for_lines requests 3;
              let log = read_file requests in
              assert (contains log "\"type\":\"get_state\"");
              assert (contains log "\"type\":\"get_messages\""))))

let test_concurrent_rollbacks_report_each_target () =
  Test_support.run_isolated (fun () ->
      with_temp_dir (fun directory ->
          let requests = Filename.concat directory "rollback-concurrent-requests" in
          Unix.putenv "RPC_REQUEST_LOG" requests;
          with_runtime directory rollback_test_server (fun runtime ->
              Editor.set_text (Tui.editor runtime) "/rollback first";
              Tui.submit runtime ~follow_up:false;
              Editor.set_text (Tui.editor runtime) "/rollback second";
              Tui.submit runtime ~follow_up:false;
              wait_for_notice runtime "rolled back to first";
              wait_for_notice runtime "rolled back to second";
              wait_for_lines requests 6;
              let log = read_file requests in
              assert (contains log "\"id\":\"tui-1\"");
              assert (contains log "\"targetId\":\"first\"");
              assert (contains log "\"id\":\"tui-2\"");
              assert (contains log "\"targetId\":\"second\""))))

let test_slash_command_requests_redraw () =
  Test_support.run_isolated (fun () ->
      with_temp_dir (fun directory ->
          let requests = Filename.concat directory "requests.log" in
          Unix.putenv "RPC_REQUEST_LOG" requests;
          with_runtime directory
            "#!/bin/sh\nwhile IFS= read -r line; do\n  printf '%s\\n' \"$line\" >> \"$RPC_REQUEST_LOG\"\n  case \"$line\" in\n    *get_state*) printf '%s\\n' '{\"id\":\"tui-1\",\"type\":\"response\",\"command\":\"get_state\",\"success\":true,\"data\":{\"sessionId\":\"old\",\"sessionFile\":\"/tmp/old.jsonl\",\"model\":{\"provider\":\"local\",\"modelId\":\"model\",\"profile\":\"routine\",\"thinking\":\"high\"},\"isStreaming\":false,\"tokenStreaming\":true,\"totalTokens\":42,\"cachedPromptTokens\":7,\"cacheHitRate\":0.5,\"modelCalls\":2,\"contextMessages\":3,\"sessionEntries\":5,\"usageRecords\":4,\"systemPromptSource\":\"embedded\"}}' ;;\n  esac\ndone\n"
            (fun runtime ->
              Tui.mark_drawn runtime;
              Editor.set_text (Tui.editor runtime) "/help";
              Tui.submit runtime ~follow_up:false;
              assert (Tui.redraw_requested runtime);
              assert (Editor.text (Tui.editor runtime) = "");
              Editor.set_text (Tui.editor runtime) "/state";
              Tui.submit runtime ~follow_up:false;
              assert (Editor.text (Tui.editor runtime) = "");
              wait_for_lines requests 1;
              assert (contains (read_file requests) "get_state");
              let deadline = Unix.gettimeofday () +. 5. in
              let rec wait_state_notice () =
                Tui.read_rpc runtime;
                let entries = State.entries (Tui.state runtime) in
                if
                  List.exists
                    (fun entry -> contains entry.State.text "session: old")
                    entries
                then ()
                else if Unix.gettimeofday () >= deadline then
                  failwith "timed out waiting for /state notice"
                else (
                  ignore
                    (Unix.select
                       [ Rpc.output_fd (Tui.connection runtime) ]
                       [] [] 0.02);
                  wait_state_notice ())
              in
              wait_state_notice ();
              let transcript =
                plain (View.transcript_lines (Tui.state runtime) ~width:80)
              in
              List.iter
                (fun expected -> assert (contains transcript expected))
                [ "session: old";
                  "file: /tmp/old.jsonl";
                  "model: local/model profile=routine thinking=high";
                  "prompt active: false";
                  "token streaming: enabled";
                  "total tokens: 42";
                  "cached prompt tokens: 7";
                  "cache hit rate: 50.0%";
                  "model calls: 2";
                  "context messages: 3";
                  "session entries: 5";
                  "usage records: 4";
                  "system prompt source: embedded" ])))

let test_user_history_recall_preserves_draft () =
  Test_support.run_isolated (fun () ->
      with_temp_dir (fun directory ->
          with_runtime directory "#!/bin/sh\nwhile IFS= read -r line; do :; done\n"
            (fun runtime ->
              let state = Tui.state runtime in
              let editor = Tui.editor runtime in
              State.add_entry state State.User "first";
              State.add_entry state State.Assistant "answer";
              State.add_entry state State.User "second";
              Editor.set_text editor "draft";
              Tui.handle_action runtime (fun () -> ()) Keys.History_previous;
              assert (Editor.text editor = "second");
              Tui.handle_action runtime (fun () -> ()) Keys.History_previous;
              assert (Editor.text editor = "first");
              Tui.handle_action runtime (fun () -> ()) Keys.History_previous;
              assert (Editor.text editor = "first");
              Tui.handle_action runtime (fun () -> ()) Keys.History_next;
              assert (Editor.text editor = "second");
              Tui.handle_action runtime (fun () -> ()) Keys.History_next;
              assert (Editor.text editor = "draft");
              Tui.handle_action runtime (fun () -> ()) Keys.History_next;
              assert (Editor.text editor = "draft"))))

let test_history_next_clamps_after_messages_shrink () =
  Test_support.run_isolated (fun () ->
      with_temp_dir (fun directory ->
          with_runtime directory "#!/bin/sh\nwhile IFS= read -r line; do :; done\n"
            (fun runtime ->
              let state = Tui.state runtime in
              let editor = Tui.editor runtime in
              State.add_entry state State.User "first";
              State.add_entry state State.User "second";
              State.add_entry state State.User "third";
              Editor.set_text editor "draft";
              Tui.handle_action runtime (fun () -> ()) Keys.History_previous;
              Tui.handle_action runtime (fun () -> ()) Keys.History_previous;
              Tui.handle_action runtime (fun () -> ()) Keys.History_previous;
              assert (Editor.text editor = "first");
              State.reset_for_session state ~session_id:"old";
              State.add_entry state State.User "remaining";
              Tui.handle_action runtime (fun () -> ()) Keys.History_next;
              assert (Editor.text editor = "remaining");
              Tui.handle_action runtime (fun () -> ()) Keys.History_next;
              assert (Editor.text editor = "draft"))))

let test_history_next_handles_empty_message_list () =
  Test_support.run_isolated (fun () ->
      with_temp_dir (fun directory ->
          with_runtime directory "#!/bin/sh\nwhile IFS= read -r line; do :; done\n"
            (fun runtime ->
              let state = Tui.state runtime in
              let editor = Tui.editor runtime in
              State.add_entry state State.User "first";
              State.add_entry state State.User "second";
              Editor.set_text editor "draft";
              Tui.handle_action runtime (fun () -> ()) Keys.History_previous;
              Tui.handle_action runtime (fun () -> ()) Keys.History_previous;
              assert (Editor.text editor = "first");
              State.reset_for_session state ~session_id:"old";
              Tui.handle_action runtime (fun () -> ()) Keys.History_next;
              assert (Editor.text editor = "draft");
              State.add_entry state State.User "new";
              Tui.handle_action runtime (fun () -> ()) Keys.History_next;
              assert (Editor.text editor = "draft"))))

let test_history_previous_handles_empty_message_list () =
  Test_support.run_isolated (fun () ->
      with_temp_dir (fun directory ->
          with_runtime directory "#!/bin/sh\nwhile IFS= read -r line; do :; done\n"
            (fun runtime ->
              let state = Tui.state runtime in
              let editor = Tui.editor runtime in
              State.add_entry state State.User "first";
              State.add_entry state State.User "second";
              Editor.set_text editor "draft";
              Tui.handle_action runtime (fun () -> ()) Keys.History_previous;
              Tui.handle_action runtime (fun () -> ()) Keys.History_previous;
              assert (Editor.text editor = "first");
              State.reset_for_session state ~session_id:"old";
              Tui.handle_action runtime (fun () -> ()) Keys.History_previous;
              assert (Editor.text editor = "draft");
              (* Keep the editor equal to the old recalled text so a stale
                 browsing record would still be observable. *)
              Editor.set_text editor "first";
              Tui.handle_action runtime (fun () -> ()) Keys.History_next;
              assert (Editor.text editor = "first"))))

let test_editing_recalled_message_drops_history_draft () =
  Test_support.run_isolated (fun () ->
      with_temp_dir (fun directory ->
          with_runtime directory "#!/bin/sh\nwhile IFS= read -r line; do :; done\n"
            (fun runtime ->
              let state = Tui.state runtime in
              let editor = Tui.editor runtime in
              State.add_entry state State.User "first";
              State.add_entry state State.User "second";
              Editor.set_text editor "draft";
              Tui.handle_action runtime (fun () -> ()) Keys.History_previous;
              Tui.handle_action runtime (fun () -> ()) Keys.History_previous;
              assert (Editor.text editor = "first");
              Tui.handle_action runtime (fun () -> ())
                (Keys.Insert (Uchar.of_char 'x'));
              assert (Editor.text editor = "firstx");
              Tui.handle_action runtime (fun () -> ()) Keys.History_next;
              assert (Editor.text editor = "firstx");
              Tui.handle_action runtime (fun () -> ()) Keys.History_previous;
              assert (Editor.text editor = "second");
              Tui.handle_action runtime (fun () -> ()) Keys.History_next;
              assert (Editor.text editor = "firstx"))))

let test_backspace_ends_history_browsing () =
  Test_support.run_isolated (fun () ->
      with_temp_dir (fun directory ->
          with_runtime directory "#!/bin/sh\nwhile IFS= read -r line; do :; done\n"
            (fun runtime ->
              let state = Tui.state runtime in
              let editor = Tui.editor runtime in
              State.add_entry state State.User "first";
              State.add_entry state State.User "second";
              Editor.set_text editor "draft";
              Tui.handle_action runtime (fun () -> ()) Keys.History_previous;
              Tui.handle_action runtime (fun () -> ()) Keys.History_previous;
              assert (Editor.text editor = "first");
              Tui.handle_action runtime (fun () -> ()) Keys.Backspace;
              assert (Editor.text editor = "firs");
              Tui.handle_action runtime (fun () -> ()) Keys.History_next;
              assert (Editor.text editor = "firs");
              Tui.handle_action runtime (fun () -> ()) Keys.History_previous;
              assert (Editor.text editor = "second");
              Tui.handle_action runtime (fun () -> ()) Keys.History_next;
              assert (Editor.text editor = "firs"))))

let test_paste_submit_ends_history_browsing () =
  Test_support.run_isolated (fun () ->
      with_temp_dir (fun directory ->
          with_runtime directory "#!/bin/sh\nwhile IFS= read -r line; do :; done\n"
            (fun runtime ->
              let state = Tui.state runtime in
              let editor = Tui.editor runtime in
              State.add_entry state State.User "first";
              Editor.set_text editor "draft";
              Tui.handle_action runtime (fun () -> ()) Keys.History_previous;
              Tui.handle_action runtime (fun () -> ()) Keys.Paste_start;
              Tui.handle_action runtime (fun () -> ()) Keys.Submit;
              assert (Editor.text editor = "first\n");
              (* Keep the editor equal to the recalled text so a stale
                 browsing record would still be observable. *)
              Editor.set_text editor "first";
              Tui.handle_action runtime (fun () -> ()) Keys.History_next;
              assert (Editor.text editor = "first"))))

let test_up_down_remain_editor_movement () =
  Test_support.run_isolated (fun () ->
      with_temp_dir (fun directory ->
          with_runtime directory "#!/bin/sh\nwhile IFS= read -r line; do :; done\n"
            (fun runtime ->
              let editor = Tui.editor runtime in
              Editor.set_text editor "one\ntwo";
              Tui.handle_action runtime (fun () -> ()) Keys.Up;
              assert (fst (Editor.cursor_coordinates editor) = 0);
              Tui.handle_action runtime (fun () -> ()) Keys.Down;
              assert (fst (Editor.cursor_coordinates editor) = 1))))

let test_multiline_submit () =
  Test_support.run_isolated (fun () ->
      with_temp_dir (fun directory ->
          with_runtime directory
            "#!/bin/sh\nwhile IFS= read -r line; do :; done\n"
            (fun runtime ->
              Tui.handle_action runtime (fun () -> ()) (Keys.Insert_text "line one");
              Tui.handle_action runtime (fun () -> ()) Keys.Newline;
              Tui.handle_action runtime (fun () -> ()) (Keys.Insert_text "line two");
              assert (Editor.text (Tui.editor runtime) = "line one\nline two");
              Tui.handle_action runtime (fun () -> ()) Keys.Submit;
              assert (Editor.text (Tui.editor runtime) = ""))))

let test_wrapping_does_not_change_submitted_text () =
  Test_support.run_isolated (fun () ->
      with_temp_dir (fun directory ->
          let log = Filename.concat directory "requests.jsonl" in
          Unix.putenv "REQUEST_LOG" log;
          with_runtime directory
            "#!/bin/sh\nwhile IFS= read -r line; do\n  printf '%s\\n' \"$line\" >> \"$REQUEST_LOG\"\ndone\n"
            (fun runtime ->
              let text = String.make 37 'x' in
              Editor.set_text (Tui.editor runtime) text;
              ignore
                (View.editor_lines ~wrap:true (Tui.editor runtime) ~width:5 ~height:3);
              Tui.submit runtime ~follow_up:false;
              wait_for_lines log 1;
              let line =
                read_file log |> String.split_on_char '\n'
                |> List.find (fun line -> line <> "")
              in
              match Yojson.Basic.from_string line with
              | `Assoc fields -> (
                match List.assoc_opt "message" fields with
                | Some (`String submitted) -> assert (submitted = text)
                | _ -> assert false)
              | _ -> assert false)))

let test_bracketed_paste_batches_inserts () =
  Test_support.run_isolated (fun () ->
      with_temp_dir (fun directory ->
          with_runtime directory "#!/bin/sh\nwhile IFS= read -r line; do :; done\n"
            (fun runtime ->
              let actions =
                [ Keys.Paste_start ]
                @ List.init 20000 (fun _ -> Keys.Insert (Uchar.of_char 'x'))
                @ [ Keys.Submit; Keys.Insert (Uchar.of_char '\xE9');
                    Keys.Insert_text " end"; Keys.Newline; Keys.Follow_up;
                    Keys.Paste_end ]
              in
              let started = Unix.gettimeofday () in
              Tui.handle_actions runtime (fun () -> ()) actions;
              let elapsed = Unix.gettimeofday () -. started in
              assert (elapsed < 2.0);
              assert
                (Editor.text (Tui.editor runtime)
                 = String.make 20000 'x' ^ "\n\xC3\xA9 end\n");
              Tui.handle_actions runtime (fun () -> ()) [ Keys.Submit ];
              assert (Editor.text (Tui.editor runtime) = ""))))

let test_handle_actions_quit_mid_burst_preserves_earlier_inserts () =
  Test_support.run_isolated (fun () ->
      with_temp_dir (fun directory ->
          with_runtime directory "#!/bin/sh\nwhile IFS= read -r line; do :; done\n"
            (fun runtime ->
              Tui.handle_actions runtime (fun () -> ())
                [ Keys.Insert (Uchar.of_char 'a');
                  Keys.Insert (Uchar.of_char 'b'); Keys.Quit;
                  Keys.Insert (Uchar.of_char 'c') ];
              assert (Editor.text (Tui.editor runtime) = "ab"))))

let test_handle_actions_follow_up_suppressed_during_paste () =
  Test_support.run_isolated (fun () ->
      with_temp_dir (fun directory ->
          with_runtime directory "#!/bin/sh\nwhile IFS= read -r line; do :; done\n"
            (fun runtime ->
              (Tui.state runtime).active <- true;
              Tui.handle_actions runtime (fun () -> ())
                [ Keys.Paste_start; Keys.Insert_text "draft";
                  Keys.Follow_up; Keys.Paste_end ];
              assert (Editor.text (Tui.editor runtime) = "draft"))))

let test_handle_actions_paste_swallowed_by_selector () =
  Test_support.run_isolated (fun () ->
      with_temp_dir (fun directory ->
          ignore (ok (Store.create ~session_dir:directory ~id:"old" ~cwd:"/tmp/old"));
          ignore (ok (Store.create ~session_dir:directory ~id:"new" ~cwd:"/tmp/new"));
          with_runtime directory "#!/bin/sh\nwhile IFS= read -r line; do :; done\n"
            (fun runtime ->
              Tui.open_resume runtime;
              Tui.handle_actions runtime (fun () -> ())
                [ Keys.Paste_start; Keys.Insert_text "x";
                  Keys.Insert (Uchar.of_char 'y'); Keys.Paste_end ];
              assert (Editor.text (Tui.editor runtime) = ""))))

let write_png directory =
  let path = Filename.concat directory "pixel.png" in
  write path "\137PNG\013\010\026\010";
  path

let real_main_exe () =
  Unix.realpath (Filename.concat (Filename.dirname Sys.executable_name) "../bin/main.exe")

let write_real_registry ?(reasoning=false) directory ~images =
  let path = Filename.concat directory "models.json" in
  let input = if images then "[\"text\",\"image\"]" else "[\"text\"]" in
  let compatibility =
    if reasoning then ",\"compat\":{\"supportsReasoningEffort\":true}" else ""
  in
  let reasoning_metadata =
    if reasoning then
      ",\"reasoning\":true,\"thinkingLevelMap\":{\"off\":\"low\",\"minimal\":\"low\",\"low\":\"low\",\"medium\":\"high\",\"high\":\"high\",\"xhigh\":\"max\",\"max\":\"max\"}"
    else ""
  in
  write path
    ("{\"providers\":{\"local\":{\"baseUrl\":\"http://127.0.0.1:9/v1\","
     ^ "\"apiKey\":\"local\"" ^ compatibility
     ^ ",\"models\":[{\"id\":\"model\",\"input\":" ^ input
     ^ reasoning_metadata ^ "}]}}}");
  path

let write_real_curl directory =
  let path = Filename.concat directory "fake-curl" in
  write path
    ("#!/bin/sh\nout=\nrequest=\n"
     ^ "while [ $# -gt 0 ]; do\n"
     ^ "  case \"$1\" in\n"
     ^ "    --output) out=$2; shift 2 ;;\n"
     ^ "    --data-binary) request=$2; shift 2 ;;\n"
     ^ "    *) shift ;;\n"
     ^ "  esac\ndone\n"
     ^ "dir=$CURL_DIR\ncount=0\n"
     ^ "if [ -f \"$dir/count\" ]; then count=$(cat \"$dir/count\"); fi\n"
     ^ "count=$((count + 1))\nprintf '%s' \"$count\" > \"$dir/count\"\n"
     ^ "if [ -n \"$request\" ]; then\n"
     ^ "  cp \"${request#@}\" \"$dir/request-$count.json\"\n"
     ^ "else\n  cat > \"$dir/request-$count.json\"\nfi\n"
     ^ ": > \"$dir/call-$count.ready\"\n"
     ^ "while [ ! -s \"$dir/release-$count\" ]; do sleep 0.02; done\n"
     ^ "printf '%s' '{\"choices\":[{\"message\":{\"role\":\"assistant\",\"content\":\"reply\"}}]}' > \"$out\"\n");
  Unix.chmod path 0o755;
  path

let with_real_runtime ?(profile=None) ?(thinking=None)
    ?(provider_model="local/model") ?(profiles="") directory id config f =
  let executable = real_main_exe () in
  Unix.putenv "BOILERPLATE_BIN" executable;
  Unix.putenv "BOILERPLATE_CONFIG" "";
  Unix.putenv "BOILERPLATE_PROFILES" profiles;
  Unix.putenv "BOILERPLATE_PROJECT_DIR" "";
  Unix.putenv "BOILERPLATE_PROJECT_READ_ONLY" "";
  Unix.putenv "CURL_DIR" directory;
  Unix.putenv "CURL" (Filename.concat directory "fake-curl");
  let options =
    { Tui.session_dir = directory; id; provider_model;
      models_path = config; profile; thinking; show_thinking = false; resume = false }
  in
  let connection =
    ok
      (Rpc.open_connection_with_options ~session_dir:directory ~id
         ~provider_model ~models_path:config ~profile ~thinking)
  in
  let runtime = Tui.create_runtime options connection in
  Fun.protect
    ~finally:(fun () ->
      for number = 1 to 16 do
        write (Filename.concat directory (Printf.sprintf "release-%d" number)) "release"
      done;
      if (Tui.state runtime).active then
        ignore (Rpc.interrupt_connection (Tui.connection runtime));
      ignore (Rpc.close_connection (Tui.connection runtime)))
    (fun () -> f runtime)

let json_field name json =
  match json with `Assoc fields -> List.assoc_opt name fields | _ -> None

let read_runtime_record runtime =
  let deadline = Unix.gettimeofday () +. 10. in
  let rec loop () =
    let connection = Tui.connection runtime in
    match Rpc.read_line_nonblocking connection with
    | Error error -> failwith error
    | Ok `Eof ->
      Tui.read_errors runtime;
      failwith ("real RPC server reached EOF: " ^ Tui.server_errors runtime)
    | Ok (`Line line) ->
      let record = Yojson.Basic.from_string line in
      Tui.handle_rpc_record runtime record;
      record
    | Ok `Would_block ->
      if Unix.gettimeofday () >= deadline then
        failwith "timed out waiting for real RPC record";
      ignore (Unix.select [ Rpc.output_fd connection ] [] [] 0.05);
      loop ()
  in
  loop ()

let read_response runtime command =
  let rec loop () =
    let record = read_runtime_record runtime in
    match json_field "type" record, json_field "command" record with
    | Some (`String "response"), Some (`String name) when name = command -> record
    | _ -> loop ()
  in
  loop ()

let read_settled runtime =
  let rec loop () =
    let record = read_runtime_record runtime in
    match json_field "type" record with
    | Some (`String "agent_settled") -> record
    | _ -> loop ()
  in
  loop ()

let release_model_call directory number =
  write (Filename.concat directory (Printf.sprintf "release-%d" number)) "release"

let assert_disposition record expected =
  match json_field "data" record with
  | Some (`Assoc fields) ->
    assert (List.assoc_opt "disposition" fields = Some (`String expected))
  | _ -> failwith "submission response has no data object"

let test_real_server_tui_steering_and_images () =
  Test_support.run_isolated (fun () ->
      with_temp_dir (fun directory ->
          let config = write_real_registry directory ~images:true in
          ignore (write_real_curl directory);
          with_real_runtime directory "real" config (fun runtime ->
              Editor.set_text (Tui.editor runtime) "start";
              Tui.submit runtime ~follow_up:false;
              assert_disposition (read_response runtime "prompt") "started";
              wait_for_path (Filename.concat directory "call-1.ready");
              ok (Tui.stage_images runtime [ write_png directory ]);
              Editor.set_text (Tui.editor runtime) "steer image";
              Tui.submit runtime ~follow_up:false;
              assert_disposition (read_response runtime "steer") "queued";
              Editor.set_text (Tui.editor runtime) "follow final";
              Tui.submit runtime ~follow_up:true;
              assert_disposition (read_response runtime "follow_up") "queued";
              assert ((Tui.state runtime).pending_steer = 1);
              assert ((Tui.state runtime).pending_follow_up = 1);
              ok
                (Rpc.send_request (Tui.connection runtime)
                   (State.get_state_request ~id:"real-state"));
              let state_response = read_response runtime "get_state" in
              (match json_field "data" state_response with
               | Some data -> (
                 match json_field "pendingQueue" data with
                 | Some (`Assoc fields) ->
                   assert (List.assoc_opt "steer" fields = Some (`Int 1));
                   assert (List.assoc_opt "followUp" fields = Some (`Int 1))
                 | _ -> failwith "get_state has no nested pendingQueue")
               | None -> failwith "get_state has no data");
              release_model_call directory 1;
              wait_for_path (Filename.concat directory "call-2.ready");
              let second_request =
                read_file (Filename.concat directory "request-2.json")
              in
              if not (contains second_request "steer image") then
                failwith second_request;
              assert (contains second_request "image_url");
              release_model_call directory 2;
              wait_for_path (Filename.concat directory "call-3.ready");
              let third_request = read_file (Filename.concat directory "request-3.json") in
              assert (index_of third_request "steer image"
                      < index_of third_request "follow final");
              release_model_call directory 3;
              let settled = read_settled runtime in
              assert (json_field "aborted" settled = Some (`Bool false));
              assert (not (Tui.state runtime).active);
              assert ((Tui.state runtime).pending_steer = 0);
              assert ((Tui.state runtime).pending_follow_up = 0);

              Editor.set_text (Tui.editor runtime) "cancel";
              Tui.submit runtime ~follow_up:false;
              assert_disposition (read_response runtime "prompt") "started";
              wait_for_path (Filename.concat directory "call-4.ready");
              Editor.set_text (Tui.editor runtime) "discard steer";
              Tui.submit runtime ~follow_up:false;
              assert_disposition (read_response runtime "steer") "queued";
              Editor.set_text (Tui.editor runtime) "discard follow";
              Tui.submit runtime ~follow_up:true;
              assert_disposition (read_response runtime "follow_up") "queued";
              ok
                (Rpc.send_request (Tui.connection runtime)
                   (State.clear_queue_request ~id:"real-clear"));
              let cleared = read_response runtime "clear_queue" in
              (match json_field "data" cleared with
               | Some (`Assoc fields) ->
                 assert (List.assoc_opt "steering" fields
                         = Some (`List [ `String "discard steer" ]));
                 assert (List.assoc_opt "followUp" fields
                         = Some (`List [ `String "discard follow" ]))
               | _ -> failwith "clear_queue has no data object");
              assert ((Tui.state runtime).pending_steer = 0);
              assert ((Tui.state runtime).pending_follow_up = 0);
              Tui.cancel_generation runtime;
              let cancelled = read_settled runtime in
              assert (json_field "aborted" cancelled = Some (`Bool true));
              assert (not (Tui.state runtime).active))))

let test_real_server_tui_rejected_image_restores () =
  Test_support.run_isolated (fun () ->
      with_temp_dir (fun directory ->
          let config = write_real_registry directory ~images:false in
          ignore (write_real_curl directory);
          with_real_runtime directory "rejected" config (fun runtime ->
              Editor.set_text (Tui.editor runtime) "start";
              Tui.submit runtime ~follow_up:false;
              assert_disposition (read_response runtime "prompt") "started";
              wait_for_path (Filename.concat directory "call-1.ready");
              ok (Tui.stage_images runtime [ write_png directory ]);
              Editor.set_text (Tui.editor runtime) "bad image";
              Tui.submit runtime ~follow_up:false;
              let rejected = read_response runtime "steer" in
              assert (json_field "success" rejected = Some (`Bool false));
              assert (Editor.text (Tui.editor runtime) = "bad image");
              assert (List.length (Tui.images runtime) = 1);
              assert ((Tui.state runtime).pending_steer = 0);
              Tui.cancel_generation runtime;
              ignore (read_settled runtime))))

let test_real_server_tui_session_switch_and_compact () =
  Test_support.run_isolated (fun () ->
      with_temp_dir (fun directory ->
          let config = write_real_registry ~reasoning:true directory ~images:false in
          ignore (write_real_curl directory);
          ignore (ok (Store.create ~session_dir:directory ~id:"old" ~cwd:directory));
          List.iteri
            (fun index role ->
              ignore
                (ok
                   (Store.append_message ~session_dir:directory ~id:"old" ~role
                      ~text:(Printf.sprintf "message-%d" index))))
            [ "user"; "assistant"; "user"; "assistant" ];
          let profiles =
            "{\"routine\":{\"provider\":\"local\",\"model\":\"model\",\"thinking\":\"high\"}}"
          in
          with_real_runtime ~profile:(Some "routine") ~thinking:(Some "medium")
            ~provider_model:"" ~profiles directory "old" config (fun runtime ->
              ok
                (Rpc.send_request (Tui.connection runtime)
                   (State.get_state_request ~id:"initial-state"));
              let initial = read_response runtime "get_state" in
              (match json_field "data" initial with
               | Some data -> (
                 match json_field "model" data with
                 | Some (`Assoc fields) ->
                   assert (List.assoc_opt "provider" fields = Some (`String "local"));
                   assert (List.assoc_opt "modelId" fields = Some (`String "model"));
                   assert (List.assoc_opt "profile" fields = Some (`String "routine"));
                   assert (List.assoc_opt "thinking" fields = Some (`String "medium"))
                 | _ -> failwith "initial state has no model")
               | None -> failwith "initial state has no data");
              Tui.request_new runtime;
              let new_id = (Tui.state runtime).session_id in
              assert (new_id <> "old");
              let switched = read_response runtime "get_state" in
              assert (json_field "sessionId" (Option.get (json_field "data" switched))
                      = Some (`String new_id));
              ignore (read_response runtime "get_messages");
              (* The selector lists sessions newest first: pin mtimes so "old"
                 sorts above the freshly created session. *)
              let now = Unix.gettimeofday () in
              Unix.utimes (Store.session_path directory "old") (now +. 10.)
                (now +. 10.);
              Unix.utimes (Store.session_path directory new_id) now now;
              Tui.open_resume runtime;
              Tui.handle_action runtime (fun () -> ()) Keys.Up;
              Tui.handle_action runtime (fun () -> ()) Keys.Submit;
              let resumed = read_response runtime "get_state" in
              assert (json_field "sessionId" (Option.get (json_field "data" resumed))
                      = Some (`String "old"));
              ignore (read_response runtime "get_messages");
              Editor.set_text (Tui.editor runtime) "/compact 0";
              Tui.submit runtime ~follow_up:false;
              let compacted = read_response runtime "compact" in
              assert (json_field "success" compacted = Some (`Bool true));
              assert (json_field "entryId" (Option.get (json_field "data" compacted))
                      <> None))))

let test_tui_image_project_root () =
  Test_support.run_isolated (fun () ->
      with_temp_dir (fun directory ->
          let project = Filename.concat directory "project" in
          Unix.mkdir project 0o755;
          write (Filename.concat project "pixel.png") "\137PNG\013\010\026\010";
          Unix.putenv "BOILERPLATE_PROJECT_DIR" project;
          Unix.putenv "BOILERPLATE_PROJECT_READ_ONLY" "true";
          with_runtime directory "#!/bin/sh\nwhile IFS= read -r line; do :; done\n"
            (fun runtime ->
              ok (Tui.stage_images runtime [ "pixel.png" ]);
              assert (List.length (Tui.images runtime) = 1);
              assert ((List.hd (Tui.images runtime)).path = "pixel.png"))))

let test_rejected_prompt_restores_input () =
  Test_support.run_isolated (fun () ->
      with_temp_dir (fun directory ->
          let marker = Filename.concat directory "prompt-response" in
          Unix.putenv "RPC_RESPONSE_MARKER" marker;
          with_runtime directory
            "#!/bin/sh\nwhile IFS= read -r line; do\n  case \"$line\" in\n    *prompt*) printf '%s\\n' '{\"id\":\"tui-1\",\"type\":\"response\",\"command\":\"prompt\",\"success\":false,\"error\":\"rejected\"}' ; : > \"$RPC_RESPONSE_MARKER\" ;;\n  esac\ndone\n"
            (fun runtime ->
              ok (Tui.stage_images runtime [ write_png directory ]);
              Editor.set_text (Tui.editor runtime) "draft";
              Tui.submit runtime ~follow_up:false;
              assert (Editor.text (Tui.editor runtime) = "");
              wait_for_path marker;
              Tui.read_rpc runtime;
              assert (Editor.text (Tui.editor runtime) = "draft");
              assert (List.length (Tui.images runtime) = 1))))

let test_empty_clear_does_not_restore_draft () =
  Test_support.run_isolated (fun () ->
      with_temp_dir (fun directory ->
          let prompt = Filename.concat directory "empty-clear-prompt" in
          let cleared = Filename.concat directory "empty-clear-response" in
          Unix.putenv "RPC_PROMPT_MARKER" prompt;
          Unix.putenv "RPC_CLEAR_MARKER" cleared;
          with_runtime directory
            "#!/bin/sh\nwhile IFS= read -r line; do\n  case \"$line\" in\n    *prompt*) printf '%s\\n' '{\"id\":\"tui-1\",\"type\":\"response\",\"command\":\"prompt\",\"success\":true,\"data\":{\"disposition\":\"started\"}}' ; : > \"$RPC_PROMPT_MARKER\" ;;\n    *clear_queue*) printf '%s\\n' '{\"id\":\"clear\",\"type\":\"response\",\"command\":\"clear_queue\",\"success\":true,\"data\":{\"steering\":[],\"followUp\":[]}}' ; : > \"$RPC_CLEAR_MARKER\" ;;\n  esac\ndone\n"
            (fun runtime ->
              Editor.set_text (Tui.editor runtime) "draft";
              Tui.submit runtime ~follow_up:false;
              wait_for_path prompt;
              Tui.read_rpc runtime;
              assert ((Tui.state runtime).active);
              Editor.set_text (Tui.editor runtime) "";
              ok
                (Rpc.send_request (Tui.connection runtime)
                   (State.clear_queue_request ~id:"clear"));
              wait_for_path cleared;
              Tui.read_rpc runtime;
              assert (Editor.text (Tui.editor runtime) = ""))))

let test_successful_prompt_does_not_restore () =
  Test_support.run_isolated (fun () ->
      with_temp_dir (fun directory ->
          let marker = Filename.concat directory "prompt-started" in
          Unix.putenv "RPC_RESPONSE_MARKER" marker;
          with_runtime directory
            "#!/bin/sh\nwhile IFS= read -r line; do\n  case \"$line\" in\n    *prompt*) printf '%s\\n' '{\"id\":\"tui-1\",\"type\":\"response\",\"command\":\"prompt\",\"success\":true,\"data\":{\"disposition\":\"started\"}}' ; printf '%s\\n' '{\"id\":\"tui-1\",\"type\":\"response\",\"command\":\"prompt\",\"success\":false,\"error\":\"late rejection\"}' ; : > \"$RPC_RESPONSE_MARKER\" ;;\n  esac\ndone\n"
            (fun runtime ->
              ok (Tui.stage_images runtime [ write_png directory ]);
              Editor.set_text (Tui.editor runtime) "draft";
              Tui.submit runtime ~follow_up:false;
              wait_for_path marker;
              Tui.read_rpc runtime;
              assert (Editor.text (Tui.editor runtime) = "");
              assert (Tui.images runtime = []))))

let test_active_rejections_restore_each_request () =
  Test_support.run_isolated (fun () ->
      with_temp_dir (fun directory ->
          let marker = Filename.concat directory "active-responses" in
          let requests = Filename.concat directory "active-requests" in
          Unix.putenv "RPC_RESPONSE_MARKER" marker;
          Unix.putenv "RPC_REQUEST_LOG" requests;
          with_runtime directory
            "#!/bin/sh\nwhile IFS= read -r line; do\n  printf '%s\\n' \"$line\" >> \"$RPC_REQUEST_LOG\"\n  case \"$line\" in\n    *steer*) printf '%s\\n' '{\"id\":\"tui-1\",\"type\":\"response\",\"command\":\"steer\",\"success\":false,\"error\":\"rejected steer\"}' ;;\n    *follow_up*) printf '%s\\n' '{\"id\":\"tui-2\",\"type\":\"response\",\"command\":\"follow_up\",\"success\":false,\"error\":\"rejected follow\"}' ;;\n  esac\n  printf 'x\\n' >> \"$RPC_RESPONSE_MARKER\"\ndone\n"
            (fun runtime ->
              (Tui.state runtime).active <- true;
              ok (Tui.stage_images runtime [ write_png directory ]);
              Editor.set_text (Tui.editor runtime) "steer draft";
              Tui.submit runtime ~follow_up:false;
              ok (Tui.stage_images runtime [ write_png directory ]);
              Editor.set_text (Tui.editor runtime) "follow draft";
              Tui.submit runtime ~follow_up:true;
              wait_for_lines marker 2;
              Tui.read_rpc runtime;
              let log = read_file requests in
              assert (contains log "\"type\":\"steer\"");
              assert (contains log "\"type\":\"follow_up\"");
              assert (contains log "\"images\"");
              let restored = Editor.text (Tui.editor runtime) in
              assert (contains restored "steer draft");
              assert (contains restored "follow draft");
              assert (List.length (Tui.images runtime) = 2))))

let test_active_accepted_steer_and_follow_up_are_echoed () =
  Test_support.run_isolated (fun () ->
      with_temp_dir (fun directory ->
          let marker = Filename.concat directory "accepted-responses" in
          Unix.putenv "RPC_RESPONSE_MARKER" marker;
          with_runtime directory
            "#!/bin/sh\nwhile IFS= read -r line; do\n  case \"$line\" in\n    *steer*) printf '%s\\n' '{\"id\":\"tui-1\",\"type\":\"response\",\"command\":\"steer\",\"success\":true,\"data\":{\"disposition\":\"queued\"}}' ;;\n    *follow_up*) printf '%s\\n' '{\"id\":\"tui-2\",\"type\":\"response\",\"command\":\"follow_up\",\"success\":true,\"data\":{\"disposition\":\"queued\"}}' ;;\n  esac\n  printf 'x\\n' >> \"$RPC_RESPONSE_MARKER\"\ndone\n"
            (fun runtime ->
              (Tui.state runtime).active <- true;
              Editor.set_text (Tui.editor runtime) "steer text";
              Tui.submit runtime ~follow_up:false;
              Editor.set_text (Tui.editor runtime) "follow text";
              Tui.submit runtime ~follow_up:true;
              wait_for_lines marker 2;
              Tui.read_rpc runtime;
              let texts =
                State.visible_entries (Tui.state runtime)
                |> List.filter (fun entry -> entry.State.kind = State.User)
                |> List.map (fun entry -> entry.State.text)
              in
              assert (texts = ["steer text"; "follow text"]))))

let test_out_of_order_responses_restore_only_rejected_request () =
  Test_support.run_isolated (fun () ->
      with_temp_dir (fun directory ->
          let marker = Filename.concat directory "out-of-order" in
          Unix.putenv "RPC_RESPONSE_MARKER" marker;
          with_runtime directory
            "#!/bin/sh\nwhile IFS= read -r line; do\n  case \"$line\" in\n    *tui-2*) printf '%s\\n' '{\"id\":\"tui-2\",\"type\":\"response\",\"command\":\"steer\",\"success\":true,\"data\":{\"disposition\":\"queued\"}}' ; printf '%s\\n' '{\"id\":\"tui-1\",\"type\":\"response\",\"command\":\"steer\",\"success\":false,\"error\":\"rejected first\"}' ; : > \"$RPC_RESPONSE_MARKER\" ;;\n  esac\ndone\n"
            (fun runtime ->
              (Tui.state runtime).active <- true;
              ok (Tui.stage_images runtime [ write_png directory ]);
              Editor.set_text (Tui.editor runtime) "first";
              Tui.submit runtime ~follow_up:false;
              Editor.set_text (Tui.editor runtime) "second";
              Tui.submit runtime ~follow_up:false;
              wait_for_path marker;
              Tui.read_rpc runtime;
              let restored = Editor.text (Tui.editor runtime) in
              assert (restored = "first");
              assert (not (contains restored "second"));
              assert (List.length (Tui.images runtime) = 1))))

let test_idle_ctrl_f_is_noop () =
  Test_support.run_isolated (fun () ->
      with_temp_dir (fun directory ->
          let requests = Filename.concat directory "idle-requests" in
          Unix.putenv "RPC_REQUEST_LOG" requests;
          with_runtime directory
            "#!/bin/sh\nwhile IFS= read -r line; do\n  printf '%s\\n' \"$line\" >> \"$RPC_REQUEST_LOG\"\ndone\n"
            (fun runtime ->
              Editor.set_text (Tui.editor runtime) "draft";
              Tui.handle_action runtime (fun () -> ()) Keys.Follow_up;
              assert (Editor.text (Tui.editor runtime) = "draft");
              Tui.handle_action runtime (fun () -> ()) Keys.Paste_start;
              Tui.handle_action runtime (fun () -> ()) Keys.Follow_up;
              Tui.handle_action runtime (fun () -> ()) Keys.Paste_end;
              assert (Editor.text (Tui.editor runtime) = "draft");
              assert (not (Sys.file_exists requests) || read_file requests = ""))))

let test_rpc_burst_is_drained () =
  Test_support.run_isolated (fun () ->
      with_temp_dir (fun directory ->
          let marker = Filename.concat directory "burst-done" in
          Unix.putenv "RPC_BURST_MARKER" marker;
          with_runtime directory
            "#!/usr/bin/env python3\nimport os, sys\nfor line in sys.stdin:\n  if '\"get_state\"' in line:\n    for i in range(10):\n      print('{\"type\":\"response\",\"command\":\"get_state\",\"success\":true,\"data\":{\"contextMessages\":%d}}' % i, flush=True)\n    open(os.environ['RPC_BURST_MARKER'], 'w').close()\n"
            (fun runtime ->
              ok (Rpc.send_request (Tui.connection runtime)
                    (State.get_state_request ~id:"burst"));
              wait_for_path marker;
              Tui.read_rpc runtime;
              assert ((Tui.state runtime).context_messages = Some 9))))

let test_footer_refreshes_from_get_state () =
  Test_support.run_isolated (fun () ->
      with_temp_dir (fun directory ->
          let first_response = Filename.concat directory "cache-first-response" in
          let second_response = Filename.concat directory "cache-second-response" in
          Unix.putenv "RPC_CACHE_FIRST_RESPONSE" first_response;
          Unix.putenv "RPC_CACHE_SECOND_RESPONSE" second_response;
          let script =
            "#!/usr/bin/env python3\nimport os, sys\ncount = 0\nfor line in sys.stdin:\n  if '\"get_state\"' not in line:\n    continue\n  count += 1\n  if count == 1:\n    rate, branch = '0.176', '\"develop\"'\n    marker = os.environ['RPC_CACHE_FIRST_RESPONSE']\n  elif count == 2:\n    rate, branch = 'null', 'null'\n    marker = os.environ['RPC_CACHE_SECOND_RESPONSE']\n  else:\n    continue\n  print('{\"type\":\"response\",\"command\":\"get_state\",\"success\":true,\"data\":{\"projectDir\":\"/tmp/example/project\",\"gitBranch\":' + branch + ',\"contextTokens\":42,\"contextWindow\":1000,\"cacheHitRate\":' + rate + '}}', flush=True)\n  open(marker, 'w').close()\n"
          in
          with_runtime directory script (fun runtime ->
              let footer () =
                plain
                  (View.footer_lines (Tui.state runtime) ~image_count:0 ~width:120)
              in
              let request_and_read marker id =
                ok
                  (Rpc.send_request (Tui.connection runtime)
                     (State.get_state_request ~id));
                wait_for_path marker;
                Tui.read_rpc runtime
              in
              request_and_read first_response "cache-first";
              let populated = footer () in
              assert (contains populated "/tmp/example/project@develop");
              assert (contains populated "4%/1K");
              assert (contains populated "CH:18%");
              assert (index_of populated "4%/1K" < index_of populated "CH:18%");
              request_and_read second_response "cache-second";
              let cleared = footer () in
              assert (contains cleared "/tmp/example/project");
              assert (not (contains cleared "@develop"));
              assert (contains cleared "CH:n/a");
              assert (not (contains cleared "CH:18%")))))

let test_ctrl_l_refreshes_footer () =
  Test_support.run_isolated (fun () ->
      with_temp_dir (fun directory ->
          let marker = Filename.concat directory "ctrl-l-state" in
          let log = Filename.concat directory "ctrl-l-requests" in
          Unix.putenv "RPC_CTRL_L_MARKER" marker;
          Unix.putenv "RPC_CTRL_L_LOG" log;
          let script =
            "#!/usr/bin/env python3\nimport os, sys\nfor line in sys.stdin:\n  f = open(os.environ['RPC_CTRL_L_LOG'], 'a')\n  f.write(line)\n  f.close()\n  if '\"get_state\"' not in line:\n    continue\n  print('{\"type\":\"response\",\"command\":\"get_state\",\"success\":true,\"data\":{\"projectDir\":\"/tmp/example/project\",\"gitBranch\":\"develop\"}}', flush=True)\n  open(os.environ['RPC_CTRL_L_MARKER'], 'w').close()\n"
          in
          with_runtime directory script (fun runtime ->
              let footer () =
                plain
                  (View.footer_lines (Tui.state runtime) ~image_count:0 ~width:120)
              in
              assert (not (contains (footer ()) "@develop"));
              Tui.handle_action runtime (fun () -> ())
                (Keys.of_event (`Key (`ASCII 'L', [ `Ctrl ])));
              wait_for_path marker;
              Tui.read_rpc runtime;
              assert (contains (footer ()) "/tmp/example/project@develop");
              assert (State.entries (Tui.state runtime) = []);
              let state_requests () =
                read_file log |> String.split_on_char '\n'
                |> List.filter (fun line -> contains line "get_state")
                |> List.length
              in
              assert (state_requests () = 1);
              ignore (ok (Store.create ~session_dir:directory ~id:"other" ~cwd:"/tmp/other"));
              Tui.open_resume runtime;
              Tui.handle_action runtime (fun () -> ())
                (Keys.of_event (`Key (`ASCII 'L', [ `Ctrl ])));
              wait_for_lines log 2;
              Tui.read_rpc runtime;
              assert (state_requests () = 2))))

let test_subagent_count_refreshes_footer () =
  Test_support.run_isolated (fun () ->
      with_temp_dir (fun directory ->
          let marker = Filename.concat directory "subagent-count-state" in
          let log = Filename.concat directory "subagent-count-requests" in
          Unix.putenv "RPC_SUBAGENT_COUNT_MARKER" marker;
          Unix.putenv "RPC_SUBAGENT_COUNT_LOG" log;
          let script =
            "#!/usr/bin/env python3\nimport os, sys\nfor line in sys.stdin:\n  with open(os.environ['RPC_SUBAGENT_COUNT_LOG'], 'a') as log:\n    log.write(line)\n  if '\"get_state\"' in line:\n    print('{\"type\":\"response\",\"command\":\"get_state\",\"success\":true,\"data\":{\"cost\":0.5}}', flush=True)\n    open(os.environ['RPC_SUBAGENT_COUNT_MARKER'], 'w').close()\n"
          in
          with_runtime directory script (fun runtime ->
              Tui.handle_rpc_record runtime
                (`Assoc ["type", `String "subagent_count"; "active", `Int 1]);
              assert ((Tui.state runtime).active_subagents = 1);
              wait_for_path marker;
              Tui.read_rpc runtime;
              assert ((Tui.state runtime).cost = Some 0.5);
              let footer =
                plain
                  (View.footer_lines (Tui.state runtime) ~image_count:0 ~width:120)
              in
              assert (contains footer "cost:$0.50");
              let state_requests =
                read_file log |> String.split_on_char '\n'
                |> List.filter (fun line -> contains line "get_state")
                |> List.length
              in
              assert (state_requests = 1))))

let test_stderr_drains_and_eof_is_quiescent () =
  Test_support.run_isolated (fun () ->
      with_temp_dir (fun directory ->
          let marker = Filename.concat directory "stderr-done" in
          Unix.putenv "RPC_STDERR_MARKER" marker;
          with_runtime directory
            "#!/usr/bin/env python3\nimport os, sys\nsys.stderr.write('x' * 5000)\nsys.stderr.flush()\nos.close(2)\nopen(os.environ['RPC_STDERR_MARKER'], 'w').close()\nfor line in sys.stdin:\n  pass\n"
            (fun runtime ->
              wait_for_path marker;
              Tui.read_errors runtime;
              assert (Tui.error_eof runtime);
              assert (String.length (Tui.server_errors runtime) >= 5000))))


let test_stderr_drains_on_fatal_stdout_eof () =
  Test_support.run_isolated (fun () ->
    with_temp_dir (fun directory ->
        with_runtime directory
          "#!/bin/sh\nprintf 'fatal-child-diagnostic' >&2\nexit 0\n"
          (fun runtime ->
            let connection = Tui.connection runtime in
            let deadline = Unix.gettimeofday () +. 5. in
            let rec await_stdout_eof () =
              match Rpc.read_line_nonblocking connection with
              | Ok `Eof -> ()
              | Ok (`Line _) -> await_stdout_eof ()
              | Ok `Would_block when Unix.gettimeofday () < deadline ->
                ignore (Unix.select [] [] [] 0.01);
                await_stdout_eof ()
              | Ok `Would_block -> failwith "timed out waiting for RPC stdout EOF"
              | Error error -> failwith error
            in
            await_stdout_eof ();
            Tui.read_rpc runtime;
            Tui.read_errors runtime;
            assert (contains (Tui.server_errors runtime) "fatal-child-diagnostic"))))

let test_resume_selector_switches_session () =
  Test_support.run_isolated (fun () ->
      with_temp_dir (fun directory ->
          ignore (ok (Store.create ~session_dir:directory ~id:"old" ~cwd:"/tmp/old"));
          ignore (ok (Store.create ~session_dir:directory ~id:"new" ~cwd:"/tmp/new"));
          let log = Filename.concat directory "connections" in
          Unix.putenv "RPC_SESSION_LOG" log;
          with_runtime directory
            "#!/bin/sh\nprintf '%s\\n' \"$*\" >> \"$RPC_SESSION_LOG\"\nwhile IFS= read -r line; do :; done\n"
            (fun runtime ->
              Tui.open_resume runtime;
              Tui.handle_action runtime (fun () -> ()) Keys.Up;
              Tui.handle_action runtime (fun () -> ()) Keys.Submit;
              assert ((Tui.state runtime).session_id = "new");
              wait_for_lines log 2;
              assert (contains (read_file log) "--id new");
              assert (Sys.file_exists (Store.session_path directory "old")))))

let test_session_switch_clears_history_browsing () =
  Test_support.run_isolated (fun () ->
      with_temp_dir (fun directory ->
          ignore (ok (Store.create ~session_dir:directory ~id:"old" ~cwd:"/tmp/old"));
          ignore (ok (Store.create ~session_dir:directory ~id:"new" ~cwd:"/tmp/new"));
          with_runtime directory "#!/bin/sh\nwhile IFS= read -r line; do :; done\n"
            (fun runtime ->
              let editor = Tui.editor runtime in
              State.add_entry (Tui.state runtime) State.User "old message";
              Editor.set_text editor "draft";
              Tui.handle_action runtime (fun () -> ()) Keys.History_previous;
              assert (Editor.text editor = "old message");
              Tui.request_switch runtime "new";
              assert ((Tui.state runtime).session_id = "new");
              State.add_entry (Tui.state runtime) State.User "new message";
              Tui.handle_action runtime (fun () -> ()) Keys.History_next;
              assert (Editor.text editor = "old message");
              Tui.handle_action runtime (fun () -> ()) Keys.History_previous;
              assert (Editor.text editor = "new message"))))

let test_resume_switch_reports_sandbox_mismatch () =
  Test_support.run_isolated (fun () ->
    with_temp_dir (fun directory ->
      let old_project = Filename.concat directory "old-project" in
      let new_project = Filename.concat directory "new-project" in
      Unix.mkdir old_project 0o755;
      Unix.mkdir new_project 0o755;
      set_sandbox_env old_project "true" "off";
      ignore (ok (Store.create ~session_dir:directory ~id:"new" ~cwd:"/tmp/new"));
      set_sandbox_env new_project "false" "public";
      with_runtime directory
        "#!/bin/sh\nwhile IFS= read -r line; do :; done\n"
        (fun runtime ->
          Tui.request_switch runtime "new";
          let messages_response =
            `Assoc
              ["type", `String "response"; "command", `String "get_messages";
               "success", `Bool true;
               "data",
               `Assoc
                 ["messages",
                  `List
                    [`Assoc ["role", `String "user"; "content", `String "hello"];
                     `Assoc
                       ["role", `String "assistant"; "content", `String "world"]]]]
          in
          Tui.handle_rpc_record runtime messages_response;
          Tui.handle_rpc_record runtime messages_response;
          let text =
            State.entries (Tui.state runtime)
            |> List.map (fun entry -> entry.State.text)
            |> String.concat "\n"
          in
          let old_project = Unix.realpath old_project in
          let new_project = Unix.realpath new_project in
          assert (contains text "switched to session new");
          assert (contains text "hello");
          assert (contains text "world");
          assert (contains text ("sandbox: project=" ^ new_project));
          assert (contains text "warning: session header records");
          assert (contains text ("project=" ^ old_project));
          assert (contains text "network=off");
          assert (contains text "launch settings are in use"))))

let test_resume_selector_subagent_keys () =
  Test_support.run_isolated (fun () ->
      with_temp_dir (fun directory ->
          ignore (ok (Store.create ~session_dir:directory ~id:"old" ~cwd:"/tmp/old"));
          ignore (ok (Store.create ~session_dir:directory ~id:"other" ~cwd:"/tmp/other"));
          ignore
            (ok
               (Store.create_subagent ~session_dir:directory ~id:"old-sub-0-aaaaaa"
                  ~cwd:"/tmp/old" ~parent_id:"old" ~depth:1));
          ignore
            (ok
               (Store.create_subagent ~session_dir:directory ~id:"orphan-sub-0-bbbbbb"
                  ~cwd:"/tmp/old" ~parent_id:"absent" ~depth:1));
          let pin id mtime =
            Unix.utimes (Store.session_path directory id) mtime mtime
          in
          pin "old" 300.0;
          pin "other" 200.0;
          with_runtime directory
            "#!/bin/sh\nwhile IFS= read -r line; do :; done\n"
            (fun runtime ->
              Tui.open_resume runtime;
              Tui.handle_action runtime (fun () -> ()) Keys.Right;
              Tui.handle_action runtime (fun () -> ()) Keys.Down;
              Tui.handle_action runtime (fun () -> ()) Keys.Left;
              Tui.handle_action runtime (fun () -> ()) Keys.Left;
              Tui.handle_action runtime (fun () -> ()) Keys.Down;
              Tui.handle_action runtime (fun () -> ()) Keys.Down;
              Tui.handle_action runtime (fun () -> ()) Keys.Submit;
              assert ((Tui.state runtime).session_id = "old");
              Tui.handle_action runtime (fun () -> ()) Keys.Down;
              Tui.handle_action runtime (fun () -> ()) Keys.Submit;
              assert
                ((Tui.state runtime).session_id = "orphan-sub-0-bbbbbb"))))

let test_resume_selector_jk_moves_up () =
  Test_support.run_isolated (fun () ->
      with_temp_dir (fun directory ->
          ignore (ok (Store.create ~session_dir:directory ~id:"old" ~cwd:"/tmp/old"));
          ignore (ok (Store.create ~session_dir:directory ~id:"new" ~cwd:"/tmp/new"));
          (* newest first: "new" then "old", so the current "old" sits at index 1 *)
          Unix.utimes (Store.session_path directory "new") 300.0 300.0;
          Unix.utimes (Store.session_path directory "old") 200.0 200.0;
          with_runtime directory "#!/bin/sh\nwhile IFS= read -r line; do :; done\n"
            (fun runtime ->
              Tui.open_resume runtime;
              Tui.handle_action runtime (fun () -> ())
                (Keys.Insert (Uchar.of_char 'k'));
              Tui.handle_action runtime (fun () -> ()) Keys.Submit;
              assert ((Tui.state runtime).session_id = "new"))))

let test_resume_selector_jk_moves_down () =
  Test_support.run_isolated (fun () ->
      with_temp_dir (fun directory ->
          ignore (ok (Store.create ~session_dir:directory ~id:"old" ~cwd:"/tmp/old"));
          ignore (ok (Store.create ~session_dir:directory ~id:"new" ~cwd:"/tmp/new"));
          (* newest first: "old" then "new", so the current "old" sits at index 0 *)
          Unix.utimes (Store.session_path directory "old") 300.0 300.0;
          Unix.utimes (Store.session_path directory "new") 200.0 200.0;
          with_runtime directory "#!/bin/sh\nwhile IFS= read -r line; do :; done\n"
            (fun runtime ->
              Tui.open_resume runtime;
              Tui.handle_action runtime (fun () -> ())
                (Keys.Insert (Uchar.of_char 'j'));
              Tui.handle_action runtime (fun () -> ()) Keys.Submit;
              assert ((Tui.state runtime).session_id = "new"))))

let test_resume_selector_n_creates_new_session () =
  Test_support.run_isolated (fun () ->
      with_temp_dir (fun directory ->
          ignore (ok (Store.create ~session_dir:directory ~id:"old" ~cwd:"/tmp/old"));
          ignore (ok (Store.create ~session_dir:directory ~id:"new" ~cwd:"/tmp/new"));
          with_runtime directory "#!/bin/sh\nwhile IFS= read -r line; do :; done\n"
            (fun runtime ->
              Tui.open_resume runtime;
              Tui.handle_action runtime (fun () -> ())
                (Keys.Insert (Uchar.of_char 'n'));
              let id = (Tui.state runtime).session_id in
              assert (id <> "old");
              assert (String.length id >= 4 && String.sub id 0 4 = "tui-");
              assert (Sys.file_exists (Store.session_path directory id)))))

let test_entry_picker_jk_moves_selection () =
  Test_support.run_isolated (fun () ->
      with_temp_dir (fun directory ->
          ignore (ok (Store.create ~session_dir:directory ~id:"old" ~cwd:"/tmp/old"));
          ignore
            (ok (Store.append_message ~session_dir:directory ~id:"old" ~role:"user"
                   ~text:"one"));
          let second =
            ok
              (Store.append_message ~session_dir:directory ~id:"old" ~role:"user"
                 ~text:"two")
          in
          ignore
            (ok (Store.append_message ~session_dir:directory ~id:"old" ~role:"user"
                   ~text:"three"));
          let log = Filename.concat directory "rpc-log" in
          Unix.putenv "RPC_LOG" log;
          with_runtime directory
            "#!/bin/sh\nwhile IFS= read -r line; do printf '%s\\n' \"$line\" >> \"$RPC_LOG\"; done\n"
            (fun runtime ->
              Editor.set_text (Tui.editor runtime) "/rollback";
              Tui.submit runtime ~follow_up:false;
              (* The picker starts on the last entry; k moves up to the second. *)
              Tui.handle_action runtime (fun () -> ())
                (Keys.Insert (Uchar.of_char 'k'));
              Tui.handle_action runtime (fun () -> ()) Keys.Submit;
              let deadline = Unix.gettimeofday () +. 5. in
              let rec wait () =
                let text = if Sys.file_exists log then read_file log else "" in
                if contains text second then ()
                else if Unix.gettimeofday () >= deadline then
                  failwith
                    ("timed out waiting for rollback to " ^ second ^ "; log: " ^ text)
                else (
                  ignore (Unix.select [] [] [] 0.01);
                  wait ())
              in
              wait ())))

let test_accepted_active_requests_do_not_restore () =
  Test_support.run_isolated (fun () ->
      with_temp_dir (fun directory ->
          let marker = Filename.concat directory "accepted-active" in
          Unix.putenv "RPC_RESPONSE_MARKER" marker;
          with_runtime directory
            "#!/bin/sh\nwhile IFS= read -r line; do\n  case \"$line\" in\n    *steer*) printf '%s\\n' '{\"id\":\"tui-1\",\"type\":\"response\",\"command\":\"steer\",\"success\":true,\"data\":{\"disposition\":\"queued\"}}' ; printf '%s\\n' '{\"id\":\"tui-1\",\"type\":\"response\",\"command\":\"steer\",\"success\":false,\"error\":\"late rejection\"}' ;;\n    *follow_up*) printf '%s\\n' '{\"id\":\"tui-2\",\"type\":\"response\",\"command\":\"follow_up\",\"success\":true,\"data\":{\"disposition\":\"queued\"}}' ; printf '%s\\n' '{\"id\":\"tui-2\",\"type\":\"response\",\"command\":\"follow_up\",\"success\":false,\"error\":\"late rejection\"}' ;;\n  esac\n  printf 'x\\n' >> \"$RPC_RESPONSE_MARKER\"\ndone\n"
            (fun runtime ->
              (Tui.state runtime).active <- true;
              ok (Tui.stage_images runtime [ write_png directory ]);
              Editor.set_text (Tui.editor runtime) "steer draft";
              Tui.submit runtime ~follow_up:false;
              ok (Tui.stage_images runtime [ write_png directory ]);
              Editor.set_text (Tui.editor runtime) "follow draft";
              Tui.submit runtime ~follow_up:true;
              wait_for_lines marker 2;
              Tui.read_rpc runtime;
              assert (Editor.text (Tui.editor runtime) = "");
              assert (Tui.images runtime = []))))

let cancellation_server_script =
  "#!/bin/sh\n: > \"$RPC_STARTED_MARKER\"\ntrap '' INT\nwhile IFS= read -r line; do\n  printf '%s\\n' \"$line\" >> \"$RPC_EVENT_LOG\"\n  case \"$line\" in\n    *clear_queue*) printf '%s\\n' '{\"type\":\"agent_settled\",\"aborted\":true,\"error\":\"generation cancelled\"}' ; printf 'settled\\n' >> \"$RPC_EVENT_LOG\" ; : > \"$RPC_SETTLED_MARKER\" ;;\n  esac\ndone\n"

let test_cancel_observes_clear_queue_before_settlement () =
  Test_support.run_isolated (fun () ->
      with_temp_dir (fun directory ->
          let events = Filename.concat directory "cancel-events" in
          let marker = Filename.concat directory "cancel-settled" in
          let started = Filename.concat directory "cancel-started" in
          Unix.putenv "RPC_EVENT_LOG" events;
          Unix.putenv "RPC_SETTLED_MARKER" marker;
          Unix.putenv "RPC_STARTED_MARKER" started;
          with_runtime directory cancellation_server_script (fun runtime ->
              wait_for_path started;
              (Tui.state runtime).active <- true;
              assert ((Tui.state runtime).active);
              Tui.cancel_generation runtime;
              wait_for_path marker;
              Tui.read_rpc runtime;
              let log = read_file events in
              assert (index_of log "clear_queue" >= 0);
              assert (index_of log "clear_queue" < index_of log "settled");
              assert (not (Tui.state runtime).active))))

let test_switch_waits_for_cancellation () =
  Test_support.run_isolated (fun () ->
      with_temp_dir (fun directory ->
          ignore (ok (Store.create ~session_dir:directory ~id:"old" ~cwd:"/tmp/old"));
          ignore (ok (Store.create ~session_dir:directory ~id:"new" ~cwd:"/tmp/new"));
          let events = Filename.concat directory "switch-events" in
          let marker = Filename.concat directory "switch-settled" in
          let started = Filename.concat directory "switch-started" in
          Unix.putenv "RPC_EVENT_LOG" events;
          Unix.putenv "RPC_SETTLED_MARKER" marker;
          Unix.putenv "RPC_STARTED_MARKER" started;
          with_runtime directory cancellation_server_script (fun runtime ->
              wait_for_path started;
              (Tui.state runtime).active <- true;
              Tui.request_switch runtime "new";
              wait_for_path marker;
              Tui.read_rpc runtime;
              assert ((Tui.state runtime).session_id = "new");
              let log = read_file events in
              assert (index_of log "clear_queue" >= 0);
              assert (index_of log "clear_queue" < index_of log "settled");
              assert (Sys.file_exists (Store.session_path directory "old")))))

let test_late_rejection_after_cancel_does_not_duplicate_input () =
  Test_support.run_isolated (fun () ->
      with_temp_dir (fun directory ->
          let started = Filename.concat directory "late-started" in
          let prompt_started = Filename.concat directory "late-prompt-started" in
          let late = Filename.concat directory "late-rejected" in
          Unix.putenv "RPC_STARTED_MARKER" started;
          Unix.putenv "RPC_PROMPT_STARTED" prompt_started;
          Unix.putenv "RPC_LATE_MARKER" late;
          with_runtime directory
            "#!/bin/sh\n: > \"$RPC_STARTED_MARKER\"\ntrap '' INT\nwhile IFS= read -r line; do\n  case \"$line\" in\n    *prompt*) printf '%s\\n' '{\"id\":\"tui-1\",\"type\":\"response\",\"command\":\"prompt\",\"success\":true,\"data\":{\"disposition\":\"started\"}}' ; : > \"$RPC_PROMPT_STARTED\" ;;\n    *clear_queue*) printf '%s\\n' '{\"id\":\"tui-1\",\"type\":\"response\",\"command\":\"prompt\",\"success\":false,\"error\":\"late rejection\"}' ; : > \"$RPC_LATE_MARKER\" ;;\n  esac\ndone\n"
            (fun runtime ->
              wait_for_path started;
              ok (Tui.stage_images runtime [ write_png directory ]);
              Editor.set_text (Tui.editor runtime) "draft";
              Tui.submit runtime ~follow_up:false;
              wait_for_path prompt_started;
              Tui.read_rpc runtime;
              assert ((Tui.state runtime).active);
              Tui.cancel_generation runtime;
              wait_for_path late;
              Tui.read_rpc runtime;
              assert (Editor.text (Tui.editor runtime) = "draft");
              assert (Tui.images runtime = []))))

let ignore_interrupt_server =
  "#!/bin/sh\ntrap '' INT\nwhile IFS= read -r line; do :; done\n"

let test_clear_queue_prepends_to_editor_text () =
  Test_support.run_isolated (fun () ->
      with_temp_dir (fun directory ->
          with_runtime directory ignore_interrupt_server (fun runtime ->
              Editor.set_text (Tui.editor runtime) "typed during generation";
              Tui.handle_rpc_record runtime
                (`Assoc ["type", `String "response"; "command", `String "clear_queue";
                         "success", `Bool true;
                         "data", `Assoc ["steering", `List [`String "queued steer"];
                                         "followUp", `List []]]);
              assert
                (Editor.text (Tui.editor runtime)
                 = "queued steer\ntyped during generation"))))

let test_cancel_clear_queue_preserves_typed_text () =
  Test_support.run_isolated (fun () ->
      with_temp_dir (fun directory ->
          with_runtime directory ignore_interrupt_server (fun runtime ->
              Editor.set_text (Tui.editor runtime) "last draft";
              Tui.submit runtime ~follow_up:false;
              Editor.set_text (Tui.editor runtime) "typed during generation";
              Tui.cancel_generation runtime;
              Tui.handle_rpc_record runtime
                (`Assoc ["type", `String "response"; "command", `String "clear_queue";
                         "success", `Bool true;
                         "data", `Assoc ["steering", `List [`String "queued steer"];
                                         "followUp", `List []]]);
              assert
                (Editor.text (Tui.editor runtime)
                 = "queued steer\ntyped during generation");
              (Tui.state runtime).active <- false)))

let test_footer_context_refreshes_on_turn_and_compaction () =
  Test_support.run_isolated (fun () ->
      with_temp_dir (fun directory ->
          let requests = Filename.concat directory "state-requests" in
          let responses = Filename.concat directory "state-responses" in
          Unix.putenv "RPC_REQUEST_LOG" requests;
          Unix.putenv "RPC_STATE_RESPONSE" responses;
          let script =
            "#!/bin/sh\nwhile IFS= read -r line; do\n  printf '%s\\n' \"$line\" >> \"$RPC_REQUEST_LOG\"\n  case \"$line\" in\n    *get_state*) printf '%s\\n' '{\"type\":\"response\",\"command\":\"get_state\",\"success\":true,\"data\":{\"contextTokens\":42,\"contextWindow\":1000}}' ; printf 'x\\n' >> \"$RPC_STATE_RESPONSE\" ;;\n  esac\ndone\n"
          in
          with_runtime directory script (fun runtime ->
              let request_count () =
                if Sys.file_exists requests then
                  read_file requests |> String.split_on_char '\n'
                  |> List.filter (fun line -> line <> "") |> List.length
                else 0
              in
              Tui.handle_rpc_record runtime
                (`Assoc
                   ["type", `String "message_update";
                    "message",
                    `Assoc ["role", `String "assistant"; "content", `String "hi"]]);
              assert (request_count () = 0);
              (Tui.state runtime).context_tokens <- Some 1;
              Tui.handle_rpc_record runtime
                (`Assoc ["type", `String "agent_settled"; "aborted", `Bool false]);
              wait_for_lines responses 1;
              Tui.read_rpc runtime;
              assert (request_count () = 1);
              assert ((Tui.state runtime).context_tokens = Some 42);
              assert ((Tui.state runtime).context_window = Some 1000);
              (Tui.state runtime).context_tokens <- Some 1;
              Tui.handle_rpc_record runtime
                (`Assoc
                   ["type", `String "context_compacted"; "entryId", `String "e1";
                    "keepUserTurns", `Int 0; "beforeMessages", `Int 5;
                    "afterMessages", `Int 2]);
              wait_for_lines responses 2;
              Tui.read_rpc runtime;
              assert (request_count () = 2);
              assert ((Tui.state runtime).context_tokens = Some 42);
              (Tui.state runtime).context_tokens <- Some 1;
              Tui.handle_rpc_record runtime
                (`Assoc
                   ["type", `String "response"; "command", `String "compact";
                    "success", `Bool true;
                    "data", `Assoc ["entryId", `String "e2"]]);
              wait_for_lines responses 3;
              Tui.read_rpc runtime;
              assert (request_count () = 3);
              assert ((Tui.state runtime).context_tokens = Some 42);
              (Tui.state runtime).context_tokens <- Some 1;
              Tui.handle_rpc_record runtime
                (`Assoc
                   ["type", `String "response"; "command", `String "compact";
                    "success", `Bool false; "error", `String "busy"]);
              assert (request_count () = 3);
              assert ((Tui.state runtime).context_tokens = Some 1))))

let test_switch_clears_staged_images () =
  Test_support.run_isolated (fun () ->
      with_temp_dir (fun directory ->
          with_runtime directory ignore_interrupt_server (fun runtime ->
              Editor.set_text (Tui.editor runtime) "old draft";
              Tui.submit runtime ~follow_up:false;
              (Tui.state runtime).active <- false;
              ok (Tui.stage_images runtime [ write_png directory ]);
              assert (List.length (Tui.images runtime) = 1);
              Tui.request_switch runtime "new";
              assert ((Tui.state runtime).session_id = "new");
              assert (Tui.images runtime = []))))

let test_switch_clears_cancel_restore_state () =
  Test_support.run_isolated (fun () ->
      with_temp_dir (fun directory ->
          with_runtime directory ignore_interrupt_server (fun runtime ->
              Editor.set_text (Tui.editor runtime) "old draft";
              Tui.submit runtime ~follow_up:false;
              (Tui.state runtime).active <- false;
              Tui.request_switch runtime "new";
              Editor.set_text (Tui.editor runtime) "";
              (Tui.state runtime).active <- true;
              Tui.cancel_generation runtime;
              Tui.handle_rpc_record runtime
                (`Assoc ["type", `String "agent_settled"; "aborted", `Bool true]);
              assert (Editor.text (Tui.editor runtime) = "");
              assert (Tui.images runtime = []))))

let unicode code =
  Zed_char.to_utf8 (Zed_char.unsafe_of_uChar (Uchar.of_int code))

let test_latex_symbols_fractions_and_scripts () =
  let rendered =
    Latex.render_inline "\\alpha+\\beta\\leq\\gamma\\to\\infty"
  in
  assert
    (rendered =
     unicode 0x03B1 ^ "+" ^ unicode 0x03B2 ^ unicode 0x2264
     ^ unicode 0x03B3 ^ unicode 0x2192 ^ unicode 0x221E);
  assert (Latex.render_inline "\\frac{a}{b}" = "(a)/(b)");
  assert (Latex.render_inline "\\binom{n}{k}" = "\\binom{n}{k}");
  assert (Latex.render_inline "\\sqrt{x}" = "sqrt(x)");
  assert (Latex.render_inline "\\sqrt[3]{x}" = "\\sqrt[3]{x}");
  assert
    (Latex.render_inline "x^{10}_i"
     = "x" ^ unicode 0x00B9 ^ unicode 0x2070 ^ unicode 0x1D62);
  assert
    (Latex.render_inline "\\frac{x^{2}}{\\sqrt{y}}"
     = "(x" ^ unicode 0x00B2 ^ ")/(sqrt(y))");
  assert (Latex.render_inline "\\frac{{a+b}}{c}" = "(a+b)/(c)");
  assert (Latex.render_inline "x^{a+b}" = "x^{a+b}");
  assert (Latex.render_inline "\\unknown{x}" = "\\unknown{x}");
  assert (Latex.render_inline "\\unknown{x}{y}" = "\\unknown{x}{y}");
  assert (Latex.render_inline "\\left[x\\right]" = "\\left[x\\right]");
  assert (Latex.render_inline "x[0]" = "x[0]");
  assert
    (Latex.render_inline "\\hat{x}+\\bar{y}+\\vec{z}+\\tilde{w}"
     = "\\hat{x}+\\bar{y}+\\vec{z}+\\tilde{w}");
  assert (Latex.render_inline "\\text{hello world}" = "hello world")

let test_latex_operator_table () =
  let cases =
    [ "\\pm", 0x00B1; "\\times", 0x00D7; "\\cdot", 0x22C5;
      "\\le", 0x2264; "\\ge", 0x2265; "\\neq", 0x2260;
      "\\approx", 0x2248; "\\equiv", 0x2261; "\\Rightarrow", 0x21D2;
      "\\leftrightarrow", 0x2194; "\\in", 0x2208; "\\notin", 0x2209;
      "\\subset", 0x2282; "\\subseteq", 0x2286; "\\cup", 0x222A;
      "\\cap", 0x2229; "\\forall", 0x2200; "\\exists", 0x2203;
      "\\partial", 0x2202; "\\nabla", 0x2207; "\\sum", 0x2211;
      "\\prod", 0x220F; "\\int", 0x222B; "\\oint", 0x222E ]
  in
  List.iter
    (fun (source, code) -> assert (Latex.render_inline source = unicode code))
    cases;
  List.iter
    (fun command ->
      assert (Latex.render_inline ("\\" ^ command ^ "{R}") = "R"))
    [ "text"; "mathrm"; "mathbf"; "mathbb" ]

let test_latex_nesting_depth_fallback () =
  let rec nest count text =
    if count = 0 then text else nest (count - 1) ("{" ^ text ^ "}")
  in
  assert (Latex.render_inline (nest 64 "x") = "x");
  let source = nest 65 "x" in
  assert (Latex.render_inline source = source)

let test_latex_malformed_input_is_preserved () =
  assert (Latex.render_inline "\\frac{a}{b" = "\\frac{a}{b");
  assert (Latex.render_inline "\\alpha}" = "\\alpha}");
  assert (Latex.render "\\(x" = "\\(x");
  assert (Latex.render "$$x" = "$$x");
  assert (Latex.render_inline "\\left(x\\right]" = "\\left(x\\right]");
  assert (Latex.render_inline "\\begin{pmatrix}a&b" = "\\begin{pmatrix}a&b")

let test_latex_currency_and_code_boundaries () =
  let source = "Cost $5 and $10$; `$x$` and \\$y$ and $z$" in
  let rendered = Latex.render source in
  assert (contains rendered "Cost $5 and $10$");
  assert (contains rendered "`$x$`");
  assert (contains rendered "\\$y$");
  assert (Latex.render "\\$$x$$" = "\\$$x$$");
  assert (Latex.render "\\\\(x\\)" = "\\\\(x\\)");
  assert (not (contains rendered "$z$"));
  assert (contains rendered "and z")

let test_latex_display_and_unsupported_environments () =
  let source =
    "before\n$$\\begin{pmatrix}a&b\\\\c&d\\end{pmatrix}$$\nafter"
  in
  assert (Latex.render source = source);
  assert (Latex.render "\\[x\\]" = "x");
  assert (Latex.render "\\(x+1\\)" = "x+1");
  assert (Latex.render_display "a\\\\b" = "a\nb");
  let array = "\\begin{array}{cc}a&b\\\\c&d\\end{array}" in
  assert (Latex.render_inline array = array);
  let spaced = "\\begin{pmatrix}a&b\\\\[3pt]c&d\\end{pmatrix}" in
  assert (Latex.render_inline spaced = spaced);
  assert (Latex.render_inline "\\left|x\\right|" = "\\left|x\\right|")

let test_markdown_math_styles_and_wrapping () =
  let inline = Markdown.render "E=$\\alpha$ and `$x$`" in
  let spans = List.concat inline in
  assert (List.exists (fun item -> item.Markdown.style.tone = Markdown.Math) spans);
  assert (contains (plain inline) "$x$");
  assert (contains (plain (Markdown.render "```\n$$x$$\n```")) "$$x$$");
  assert (contains (plain (Markdown.render "`$$x$$`")) "$$x$$");
  let display = Markdown.render "$$\n\\alpha\n$$" in
  assert (not (contains (plain display) "$$"));
  assert (String.starts_with ~prefix:"  " (Markdown.plain (List.hd display)));
  assert (List.exists
            (fun line ->
              List.exists
                (fun item -> item.Markdown.style.tone = Markdown.Math) line)
            display);
  let equation = Markdown.render "E = $x^{10}+\\alpha+\\beta+\\gamma+\\delta$" in
  let wrapped = Markdown.wrap_lines ~width:8 equation in
  assert (List.length wrapped > 1);
  assert
    (List.for_all
       (fun line -> Markdown.display_width (Markdown.plain line) <= 8)
       wrapped)

let test_spinner_step_active_frames () =
  let frame, redraw, deadline =
    Tui.spinner_step ~now:0.0 ~deadline:0.0 ~active:true ~frame:0
  in
  assert (frame = 1);
  assert redraw;
  assert (deadline > 0.0);
  let frame, redraw, later =
    Tui.spinner_step ~now:0.05 ~deadline ~active:true ~frame
  in
  assert (frame = 1);
  assert (not redraw);
  assert (later = deadline);
  let frame, redraw, _ =
    Tui.spinner_step ~now:deadline ~deadline ~active:true ~frame
  in
  assert (frame = 2);
  assert redraw;
  let frame, redraw, deadline =
    Tui.spinner_step ~now:0.0 ~deadline:0.0 ~active:true ~frame:3
  in
  assert (frame = 0);
  assert redraw;
  assert (deadline > 0.0)

let test_spinner_step_inactive_reset () =
  let frame, redraw, deadline =
    Tui.spinner_step ~now:5.0 ~deadline:5.0 ~active:false ~frame:2
  in
  assert (frame = 0);
  assert (not redraw);
  assert (deadline = 0.0)

let test_transcript_cache_reuses_unchanged_lines () =
  let state = State.create ~session_id:"s" ~show_thinking:false in
  State.add_entry state State.Assistant "hello **world**";
  let cache = View.transcript_cache_empty () in
  let first, cache =
    View.transcript_lines_cached ~cache state ~width:80
  in
  let second, _ = View.transcript_lines_cached ~cache state ~width:80 in
  assert (first == second);
  assert (plain first = plain (View.transcript_lines state ~width:80))

let test_transcript_cache_invalidates_on_revision () =
  let state = State.create ~session_id:"s" ~show_thinking:false in
  State.add_entry state State.Assistant "hello";
  let cache = View.transcript_cache_empty () in
  let first, cache = View.transcript_lines_cached ~cache state ~width:80 in
  State.add_entry state State.User "next";
  let second, _ = View.transcript_lines_cached ~cache state ~width:80 in
  assert (contains (plain second) "next");
  assert (first != second)

let test_transcript_cache_invalidates_on_session_reset () =
  let state = State.create ~session_id:"old" ~show_thinking:false in
  State.add_entry state State.Assistant "old session text";
  let cache = View.transcript_cache_empty () in
  let first, cache = View.transcript_lines_cached ~cache state ~width:80 in
  State.reset_for_session state ~session_id:"new";
  let second, _ = View.transcript_lines_cached ~cache state ~width:80 in
  assert (not (contains (plain second) "old session text"));
  assert (contains (plain second) "No messages yet");
  assert (first != second)

let test_transcript_cache_invalidates_on_thinking_visibility () =
  let state = State.create ~session_id:"s" ~show_thinking:false in
  State.add_entry state State.Thinking "hidden reasoning";
  let cache = View.transcript_cache_empty () in
  let hidden, cache = View.transcript_lines_cached ~cache state ~width:80 in
  State.toggle_thinking state;
  let shown, _ = View.transcript_lines_cached ~cache state ~width:80 in
  assert (not (contains (plain hidden) "hidden reasoning"));
  assert (contains (plain shown) "hidden reasoning");
  assert (hidden != shown)

let test_transcript_cache_invalidates_on_streaming_update () =
  let state = State.create ~session_id:"s" ~show_thinking:false in
  State.handle_record state
    (`Assoc ["type", `String "message_start";
             "message", `Assoc ["role", `String "assistant";
                                "content", `String "hello"]]);
  let cache = View.transcript_cache_empty () in
  let first, cache = View.transcript_lines_cached ~cache state ~width:80 in
  State.handle_record state
    (`Assoc ["type", `String "message_update";
             "message", `Assoc ["role", `String "assistant";
                                "content", `String " world"]]);
  let second, _ = View.transcript_lines_cached ~cache state ~width:80 in
  assert (contains (plain second) "hello world");
  assert (first != second)

let test_transcript_cache_invalidates_on_width () =
  let state = State.create ~session_id:"s" ~show_thinking:false in
  State.add_entry state State.Assistant "a long transcript line with several words";
  let cache = View.transcript_cache_empty () in
  let _, cache = View.transcript_lines_cached ~cache state ~width:120 in
  let narrow, _ = View.transcript_lines_cached ~cache state ~width:20 in
  List.iter
    (fun line -> assert (Markdown.display_width line <= 20))
    (Markdown.lines_text narrow)

let test_transcript_cache_updates_spinner () =
  let state = State.create ~session_id:"s" ~show_thinking:false in
  State.add_entry state State.Assistant "hello";
  state.active <- true;
  let cache = View.transcript_cache_empty () in
  let first, cache =
    View.transcript_lines_cached ~cache ~spinner:"|" state ~width:80
  in
  let second, _ =
    View.transcript_lines_cached ~cache ~spinner:"/" state ~width:80
  in
  assert (contains (plain first) "| streaming");
  assert (contains (plain second) "/ streaming");
  assert (not (contains (plain second) "| streaming"));
  assert (contains (plain second) "hello")

let test_viewport_plan_reserves_indicator_row () =
  let plan =
    View.plan_viewport ~total_lines:10 ~height:4 ~offset:2
      ~indicator:(Some "^ more above")
  in
  assert (plan.View.offset = 2);
  assert (plan.View.content_height = 3);
  assert (plan.View.top = 5);
  let lines = List.init 10 (fun index -> span (string_of_int index)) in
  let visible =
    View.viewport ?indicator:plan.View.indicator ~top:plan.View.top ~height:4 lines
  in
  assert (List.length visible = 4);
  assert (contains (plain visible) "^ more above")

let test_viewport_plan_hides_indicator_at_bottom () =
  let plan =
    View.plan_viewport ~total_lines:10 ~height:4 ~offset:0
      ~indicator:(Some "^ more above")
  in
  assert (plan.View.indicator = None);
  assert (plan.View.content_height = 4);
  assert (plan.View.top = 6)

let test_transcript_streaming_survives_narrow_widths () =
  let state =
    State.create ~session_id:"a-very-long-session-identifier"
      ~show_thinking:false
  in
  state.model <- "provider/very-long-model-name";
  state.active <- true;
  List.iter
    (fun width ->
      let text = plain (View.transcript_lines ~spinner:"|" state ~width) in
      assert (contains text "| streaming");
      let footer = plain (View.footer_lines state ~image_count:0 ~width) in
      assert (not (contains footer "STREAMING")))
    [ 39; 40; 41; 50; 60; 99 ]

let test_tui_aesthetic_layout_helpers () =
  let state = State.create ~session_id:"s" ~show_thinking:true in
  let empty = plain (View.transcript_lines state ~width:80) in
  assert (contains empty "No messages yet");
  assert (contains empty "/help");
  State.add_entry state State.User "hello";
  State.add_entry state State.Assistant "world";
  State.add_entry state State.Tool_result "tool ok";
  State.add_entry state State.Tool_result "ls -l *improvement*.md";
  State.add_entry state State.Notice "notice text";
  State.add_entry state State.Thinking "hmm";
  State.add_entry state State.Error "boom";
  state.active <- true;
  let lines = View.transcript_lines ~spinner:"|" state ~width:80 in
  let text = plain lines in
  assert (not (contains text "user: "));
  assert (not (contains text "assistant: "));
  assert (not (contains text "tool_result: "));
  assert (not (contains text "notice: "));
  assert (contains text "thinking: ");
  assert (contains text "error: ");
  let all_spans = List.concat lines in
  assert
    (List.exists
       (fun item ->
         item.Markdown.text = "thinking: "
         && item.Markdown.style.tone = Markdown.Thinking
         && not item.Markdown.style.bold)
       all_spans);
  assert
    (List.exists
       (fun item ->
         item.Markdown.text = "error: "
         && item.Markdown.style.tone = Markdown.Error
         && item.Markdown.style.bold)
       all_spans);
  assert (contains text "hello");
  assert (contains text "world");
  assert (contains text "tool ok");
  assert (contains text "ls -l *improvement*.md");
  assert (contains text "notice text");
  assert
    (List.exists
       (fun item ->
         contains item.Markdown.text "improvement"
         && item.Markdown.style.code
         && not item.Markdown.style.italic
         && not item.Markdown.style.bold)
       all_spans);
  let has_tone tone fragment =
    List.exists
      (fun item ->
        item.Markdown.style.tone = tone
        && contains item.Markdown.text fragment)
      all_spans
  in
  assert (has_tone Markdown.User "hello");
  assert (has_tone Markdown.Assistant "world");
  assert (has_tone Markdown.Tool "tool ok");
  assert (has_tone Markdown.Tool "ls -l");
  assert (has_tone Markdown.Tool "notice text");
  assert (has_tone Markdown.Thinking "hmm");
  assert (has_tone Markdown.Error "boom");
  assert (contains text "| streaming");
  assert (List.exists (fun line -> line = []) lines);
  let scrolled =
    View.viewport ~indicator:"^ more above" ~top:0 ~height:2
      [ span "one"; span "two"; span "three" ]
  in
  assert (List.length scrolled = 2);
  assert (contains (plain scrolled) "^ more above");
  assert (not (contains (plain scrolled) "two"));
  let editor = Editor.create () in
  Editor.insert_text editor "draft";
  let tiny, _ = View.editor_lines ~framed:true editor ~width:1 ~height:1 in
  assert (List.length tiny = 1);
  let framed, cursor = View.editor_lines ~framed:true editor ~width:2 ~height:2 in
  assert (List.length framed = 2);
  assert (cursor <> None);
  let expected_divider = "\xE2\x94\x80\xE2\x94\x80" in
  assert (plain [ List.hd framed ] = expected_divider);
  assert (Markdown.display_width expected_divider = 2);
  let one_cell_framed, _ =
    View.editor_lines ~framed:true editor ~width:1 ~height:2
  in
  assert (plain [ List.hd one_cell_framed ] = "\xE2\x94\x80");
  let footer = View.footer_lines ~separator:true state ~image_count:0 ~width:2 in
  assert (List.length footer = 3);
  assert (plain [ List.hd footer ] = expected_divider);
  let one_cell_footer =
    View.footer_lines ~separator:true state ~image_count:0 ~width:1
  in
  let one_cell_divider = plain [ List.hd one_cell_footer ] in
  assert (one_cell_divider = "\xE2\x94\x80");
  assert (Markdown.display_width one_cell_divider = 1);
  let narrow = plain (View.footer_lines state ~image_count:0 ~width:10) in
  assert (contains narrow "q:0");
  assert (contains narrow "i:0")

let test_terminal_title_sanitization () =
  assert (Terminal_title.sanitize "demo\027]2;evil\007" = "demo]2;evil");
  assert (Terminal_title.sanitize "\n\r\t  hi  " = "  hi  ");
  assert (Terminal_title.sanitize "a\xC2\x9Bb\xC2\x9Cc" = "abc");
  assert (String.length (Terminal_title.sanitize (String.make 400 'x')) = 256);
  let nearly_full = String.make 255 'x' ^ "\xC3\xA9" in
  let truncated = Terminal_title.sanitize nearly_full in
  assert (String.length truncated = 255);
  assert (Terminal_title.sanitize (String.make 254 'x' ^ "\xC3\xA9")
          = String.make 254 'x' ^ "\xC3\xA9");
  assert (Terminal_title.sanitize "\xE0\x1B[31m" = "[31m");
  assert (Terminal_title.sanitize "\xE0\x07x" = "x");
  assert (Terminal_title.sanitize "\xC0\xAF\xED\xA0\x80\xF4\x90\x80\x80" = "");
  assert (Terminal_title.sanitize "\xE2\x82" = "");
  assert (Terminal_title.sanitize "\xC2\x07" = "");
  assert (Terminal_title.sanitize "\xC3\x07" = "");
  assert (Terminal_title.sanitize "\xC3\x1B]2;evil" = "]2;evil");
  assert (Terminal_title.sanitize "\xE1\x07\x80" = "");
  assert (Terminal_title.sanitize "\xED\x1B\x80" = "");
  assert (Terminal_title.sanitize "\xF4\x07\x80\x80" = "");
  assert (Terminal_title.sanitize "\xC3\xA9" = "\xC3\xA9");
  assert (Terminal_title.sanitize "\xE2\x82\xAC" = "\xE2\x82\xAC");
  assert (Terminal_title.sanitize "\xF0\x9F\x98\x80" = "\xF0\x9F\x98\x80");
  assert (Terminal_title.compose ~prefix:"" "" = "");
  assert (Terminal_title.compose ~prefix:"nereus " "" = "");
  assert (Terminal_title.compose ~prefix:"nereus " "\027" = "");
  assert
    (Terminal_title.compose ~prefix:"nereus " "my session" = "nereus my session");
  assert
    (Terminal_title.compose ~prefix:"bad\027]2;evil " "session"
    = "bad]2;evil session")

let terminal_title_sequence_helper () =
  Terminal_title.reset ();
  Terminal_title.set "demo";
  Terminal_title.reset ();
  Terminal_title.set "demo";
  Terminal_title.reset ()

let with_env name value f =
  let previous = Sys.getenv_opt name in
  Fun.protect
    ~finally:(fun () ->
      match previous with
      | Some previous -> Unix.putenv name previous
      | None -> Unix.putenv name "")
    (fun () ->
      Unix.putenv name value;
      f ())

let rec count_occurrences text fragment index count =
  let length = String.length fragment in
  if index + length > String.length text then count
  else if String.sub text index length = fragment then
    count_occurrences text fragment (index + length) (count + 1)
  else count_occurrences text fragment (index + 1) count

let test_terminal_title_reset_sequence () =
  with_env "TERM" "xterm" (fun () ->
      with_env "BOILERPLATE_TITLE_PREFIX" "" (fun () ->
          let script = Test_support.find_on_path "script" in
          let command =
            Printf.sprintf "%s --terminal-title-sequence"
              (Filename.quote Sys.executable_name)
          in
          let server_out, server_in, server_err =
            Unix.open_process_args_full script
              [| script; "-qec"; command; "/dev/null" |]
              (Unix.environment ())
          in
          close_out server_in;
          let output = read_all server_out in
          let errors = read_all server_err in
          let status = Unix.close_process_full (server_out, server_in, server_err) in
          assert (match status with Unix.WEXITED 0 -> true | _ -> false);
          assert (errors = "");
          let expected =
            "\027]2;demo\007\027]2;\007\027]2;demo\007\027]2;\007"
          in
          assert (contains output expected);
          assert (count_occurrences output "\027]2;\007" 0 0 = 2)))

let test_terminal_title_prefix_from_env () =
  let previous = Sys.getenv_opt "BOILERPLATE_TITLE_PREFIX" in
  Fun.protect
    ~finally:(fun () ->
      match previous with
      | Some value -> Unix.putenv "BOILERPLATE_TITLE_PREFIX" value
      | None -> Unix.putenv "BOILERPLATE_TITLE_PREFIX" "")
    (fun () ->
      Unix.putenv "BOILERPLATE_TITLE_PREFIX" "";
      assert (Terminal_title.title_prefix () = "");
      Unix.putenv "BOILERPLATE_TITLE_PREFIX" "  nereus  ";
      assert (Terminal_title.title_prefix () = "nereus ");
      assert
        (Terminal_title.compose ~prefix:(Terminal_title.title_prefix ())
           "my session"
        = "nereus my session"))

let test_state_cost_and_footer () =
  let state = State.create ~session_id:"cost" ~show_thinking:false in
  State.handle_record state
    (`Assoc
       ["type", `String "response"; "command", `String "get_state";
        "success", `Bool true;
        "data", `Assoc ["cost", `Float 0.126]]);
  assert (state.cost = Some 0.126);
  let footer = plain (View.footer_lines state ~image_count:0 ~width:120) in
  assert (contains footer "cost:$0.13");
  State.handle_record state
    (`Assoc
       ["type", `String "response"; "command", `String "get_state";
        "success", `Bool true;
        "data", `Assoc ["cost", `Float 0.124]]);
  assert (state.cost = Some 0.124);
  let footer = plain (View.footer_lines state ~image_count:0 ~width:120) in
  assert (contains footer "cost:$0.12");
  List.iter
    (fun width ->
      let footer = plain (View.footer_lines state ~image_count:0 ~width) in
      assert (not (contains footer "cost:")))
    [30; 40; 80];
  State.handle_record state
    (`Assoc
       ["type", `String "response"; "command", `String "get_state";
        "success", `Bool true; "data", `Assoc ["cost", `Null]]);
  assert (state.cost = None);
  let footer = plain (View.footer_lines state ~image_count:0 ~width:120) in
  assert (contains footer "cost:unknown");
  State.handle_record state
    (`Assoc
       ["type", `String "response"; "command", `String "get_state";
        "success", `Bool true; "data", `Assoc ["cost", `Int 0]]);
  assert (state.cost = Some 0.);
  List.iter
    (fun value ->
      State.handle_record state
        (`Assoc
           ["type", `String "response"; "command", `String "get_state";
            "success", `Bool true; "data", `Assoc ["cost", value]]);
      assert (state.cost = None))
    [`Float nan; `Float infinity; `Float (-1.)];
  State.reset_for_session state ~session_id:"next";
  assert (state.cost = None)

let run_tests () =
  Test_support.run_tests
    [ test_terminal_title_sanitization;
      test_terminal_title_reset_sequence;
      test_terminal_title_prefix_from_env;
      test_cancel_observes_clear_queue_before_settlement;
      test_markdown_blocks_and_inlines;
      test_markdown_tables;
      test_markdown_cmarkit_tables;
      test_markdown_width_aware_tables;
      test_markdown_dollar_and_fenced_math;
      test_markdown_cmarkit_nested_structure;
      test_markdown_underscore_identifiers;
      test_markdown_multiple_backtick_code_spans;
      test_markdown_sanitises_controls_and_bad_utf8;
      test_markdown_wrap_and_clip;
      test_state_streaming_thinking_and_errors;
      test_transcript_streaming_assistant_is_plain_text;
      test_transcript_finished_assistant_uses_markdown;
      test_transcript_thinking_is_plain_until_assistant_text;
      test_transcript_thinking_finishes_on_settlement;
      test_transcript_thinking_finishes_on_message_end;
      test_transcript_thinking_finishes_on_request_error;
      test_transcript_thinking_finishes_on_tool_call_start;
      test_transcript_thinking_finishes_on_tool_call_start_without_call_id;
      test_transcript_thinking_finishes_on_tool_result_without_call_id;
      test_state_user_message_start_finishes_only_thinking;
      test_transcript_streaming_multiline_plain_text_wraps;
      test_state_tool_turn_separation;
      test_state_request_error_starts_a_new_message;
      test_state_live_tool_calls_and_subagent_count;
      test_transcript_streaming_tool_elapsed_updates_on_redraw;
      test_transcript_elapsed_format_boundaries;
      test_transcript_streaming_tool_result_is_not_italic;
      test_messages_replay_tool_results_concisely;
      test_replayed_tool_call_entries_have_no_blank_separator;
      test_messages_preserve_active_transcript;
      test_state_state_and_queue_fields;
      test_state_active_subagents;
      test_state_todos;
      test_subagents_display;
      test_todo_display;
      test_subagents_runtime_command;
      test_cost_runtime_command;
      test_todo_runtime_command;
      test_state_nested_queue_precedes_flat_aliases;
      test_state_clear_queue_and_settlement;
      test_state_queue_response_ordering;
      test_request_shapes;
      test_slash_dispatch;
      test_theme_helpers;
      test_image_staging;
      test_tui_image_project_root;
      test_editor_and_keys;
      test_editor_wrapping_and_clipping;
      test_ctrl_y_pastes_text_killed_by_ctrl_k;
      test_ctrl_y_pastes_text_killed_by_ctrl_u;
      test_ctrl_y_with_empty_clipboard_leaves_editor_unchanged;
      test_typing_requests_redraw;
      test_thinking_toggle_shows_in_footer_without_notice;
      test_theme_runtime_commands;
      test_wrap_runtime_command;
      test_scratchpad_runtime_command;
      test_fork_explicit_entry_switches_session;
      test_fork_picker_enter_selects_entry;
      test_fork_picker_right_expands_and_selects_assistant;
      test_rollback_explicit_target_sends_request_and_reports_target;
      test_rollback_picker_enter_sends_selected_target;
      test_rollback_while_active_is_rejected;
      test_rollback_refreshes_messages_and_state;
      test_concurrent_rollbacks_report_each_target;
      test_slash_command_requests_redraw;
      test_user_history_recall_preserves_draft;
      test_history_next_clamps_after_messages_shrink;
      test_history_next_handles_empty_message_list;
      test_history_previous_handles_empty_message_list;
      test_editing_recalled_message_drops_history_draft;
      test_backspace_ends_history_browsing;
      test_paste_submit_ends_history_browsing;
      test_up_down_remain_editor_movement;
      test_multiline_submit;
      test_wrapping_does_not_change_submitted_text;
      test_bracketed_paste_batches_inserts;
      test_handle_actions_quit_mid_burst_preserves_earlier_inserts;
      test_handle_actions_follow_up_suppressed_during_paste;
      test_handle_actions_paste_swallowed_by_selector;
      test_sessions_and_injected_reconnect;
      test_resume_sandbox_notices_matching;
      test_resume_sandbox_notices_missing_header_fields;
      test_resume_sandbox_notices_missing_read_only_is_not_mismatch;
      test_resume_sandbox_notices_normalise_network_aliases;
      test_resume_sandbox_notices_reject_malformed_network;
      test_resume_sandbox_notices_unreadable_session;
      test_resume_sandbox_notices_reject_malformed_metadata;
      test_resume_names;
      test_resume_cache_reuses_unchanged_session;
      test_resume_cache_rebuilds_corrupt_cache;
      test_resume_cache_skips_unwritable_directory;
      test_resume_cache_tracks_removed_sessions;
      test_resume_cache_reuses_header_marker;
      test_resume_cache_rechecks_readability;
      test_resume_cache_keeps_entries_on_stat_failure;
      test_resume_cache_skips_unreadable_session;
      test_resume_subagent_grouping;
      test_resume_subagent_listing;
      test_resume_selector_subagent_keys;
      test_resume_selector_jk_moves_up;
      test_resume_selector_jk_moves_down;
      test_resume_selector_n_creates_new_session;
      test_entry_picker_jk_moves_selection;
      test_view_layout;
      test_footer_context_percent;
      test_state_cost_and_footer;
      test_active_subagents_display;
      test_todo_footer;
      test_tui_theme_ansi;
      test_nonblocking_rpc_and_cli_non_tty;
      test_fake_rpc_cancellation;
      test_rejected_prompt_restores_input;
      test_empty_clear_does_not_restore_draft;
      test_successful_prompt_does_not_restore;
      test_active_rejections_restore_each_request;
      test_active_accepted_steer_and_follow_up_are_echoed;
      test_out_of_order_responses_restore_only_rejected_request;
      test_idle_ctrl_f_is_noop;
      test_rpc_burst_is_drained;
      test_footer_refreshes_from_get_state;
      test_ctrl_l_refreshes_footer;
      test_subagent_count_refreshes_footer;
      test_stderr_drains_and_eof_is_quiescent;
      test_stderr_drains_on_fatal_stdout_eof;
      test_resume_selector_switches_session;
      test_session_switch_clears_history_browsing;
      test_resume_switch_reports_sandbox_mismatch;
      test_accepted_active_requests_do_not_restore;
      test_switch_waits_for_cancellation;
      test_real_server_tui_steering_and_images;
      test_real_server_tui_rejected_image_restores;
      test_real_server_tui_session_switch_and_compact;
      test_late_rejection_after_cancel_does_not_duplicate_input;
      test_clear_queue_prepends_to_editor_text;
      test_cancel_clear_queue_preserves_typed_text;
      test_footer_context_refreshes_on_turn_and_compaction;
      test_switch_clears_staged_images;
      test_switch_clears_cancel_restore_state;
      test_latex_symbols_fractions_and_scripts;
      test_latex_operator_table;
      test_latex_nesting_depth_fallback;
      test_latex_malformed_input_is_preserved;
      test_latex_currency_and_code_boundaries;
      test_latex_display_and_unsupported_environments;
      test_markdown_math_styles_and_wrapping;
      test_transcript_streaming_survives_narrow_widths;
      test_spinner_step_active_frames;
      test_spinner_step_inactive_reset;
      test_transcript_cache_reuses_unchanged_lines;
      test_transcript_cache_invalidates_on_revision;
      test_transcript_cache_invalidates_on_session_reset;
      test_transcript_cache_invalidates_on_thinking_visibility;
      test_transcript_cache_invalidates_on_streaming_update;
      test_transcript_cache_invalidates_on_width;
      test_transcript_cache_updates_spinner;
      test_viewport_plan_reserves_indicator_row;
      test_viewport_plan_hides_indicator_at_bottom;
      test_tui_aesthetic_layout_helpers ];
  print_endline "test_tui: ok"

let () =
  if Array.length Sys.argv = 2 && Sys.argv.(1) = "--terminal-title-sequence" then
    terminal_title_sequence_helper ()
  else run_tests ()
