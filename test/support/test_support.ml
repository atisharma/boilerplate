let rec wait_for pid =
  try Unix.waitpid [] pid with
  | Unix.Unix_error (Unix.EINTR, _, _) -> wait_for pid

let run_isolated f =
  flush_all ();
  match Unix.fork () with
  | 0 ->
    (try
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
