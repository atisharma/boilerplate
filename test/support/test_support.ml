let rec wait_for pid =
  try Unix.waitpid [] pid with
  | Unix.Unix_error (Unix.EINTR, _, _) -> wait_for pid

let run_isolated f =
  flush_all ();
  match Unix.fork () with
  | 0 ->
    (try
       Unix.putenv "OCAML_AGENT_CONFIG" "";
       List.iter
         (fun name -> Unix.putenv name "")
         [ "OCAML_AGENT_SYSTEM_PROMPT_FILE";
           "OCAML_AGENT_APPEND_SYSTEM_PROMPT_FILE"; "OCAML_AGENT_CONTEXT_DIR" ];
       f ();
       exit 0
     with exn ->
       Printf.eprintf "isolated test failed: %s\n" (Printexc.to_string exn);
       exit 1)
  | pid ->
    let _, status = wait_for pid in
    match status with
    | Unix.WEXITED 0 -> ()
    | Unix.WEXITED code ->
      failwith (Printf.sprintf "isolated test exited with status %d" code)
    | Unix.WSIGNALED signal ->
      failwith (Printf.sprintf "isolated test terminated by signal %d" signal)
    | Unix.WSTOPPED signal ->
      failwith (Printf.sprintf "isolated test stopped by signal %d" signal)

let run_tests tests = List.iter run_isolated tests

let find_on_path name =
  let path =
    match Sys.getenv_opt "PATH" with
    | Some value -> value
    | None -> "/usr/bin:/bin"
  in
  let rec search = function
    | [] -> failwith ("executable not found on PATH: " ^ name)
    | directory :: rest ->
      let candidate = Filename.concat directory name in
      (try
         Unix.access candidate [Unix.X_OK];
         candidate
       with Unix.Unix_error _ -> search rest)
  in
  search (String.split_on_char ':' path)

let write_text path text =
  let channel = open_out_bin path in
  Fun.protect
    ~finally:(fun () -> close_out channel)
    (fun () -> output_string channel text)

let rec find_project_root directory =
  if Sys.file_exists (Filename.concat directory "dune-project") then directory
  else
    let parent = Filename.dirname directory in
    if parent = directory then
      failwith ("could not find project root from: " ^ directory)
    else find_project_root parent

let project_root () =
  find_project_root (Filename.dirname (Unix.realpath Sys.executable_name))

let project_file relative_path =
  Filename.concat (project_root ()) relative_path

let configure_python directory =
  (* The fake reranker needs only importable modules. Keep their third-party
     imports hermetic while using a discovered Python. *)
  let python =
    match Sys.getenv_opt "OCAML_AGENT_PYTHON" with
    | Some value when value <> "" -> value
    | _ -> find_on_path "python3"
  in
  let stubs = Filename.concat directory "python-stubs" in
  Unix.mkdir stubs 0o755;
  write_text (Filename.concat stubs "torch.py") "";
  write_text (Filename.concat stubs "transformers.py") "";
  let pythonpath =
    match Sys.getenv_opt "PYTHONPATH" with
    | Some value when value <> "" -> stubs ^ ":" ^ value
    | _ -> stubs
  in
  Unix.putenv "PYTHONPATH" pythonpath;
  Unix.putenv "OCAML_AGENT_PYTHON" python;
  python
