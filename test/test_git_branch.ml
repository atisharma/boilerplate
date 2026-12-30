module Git_branch = Boilerplate.Git_branch

let rec remove_tree path =
  if (Unix.lstat path).Unix.st_kind = Unix.S_DIR then (
    Array.iter (fun name -> remove_tree (Filename.concat path name)) (Sys.readdir path);
    Unix.rmdir path)
  else Sys.remove path

let with_temp_dir f =
  let path = Filename.temp_file "boilerplate-git-branch-test" "" in
  Sys.remove path;
  Unix.mkdir path 0o755;
  Fun.protect ~finally:(fun () -> remove_tree path) (fun () -> f path)

let mkdir path = Unix.mkdir path 0o755

let write path text =
  let channel = open_out_bin path in
  Fun.protect
    ~finally:(fun () -> close_out channel)
    (fun () -> output_string channel text)

let test_branch_from_git_dir () =
  with_temp_dir (fun directory ->
      assert (Git_branch.of_directory directory = None);
      let dot_git = Filename.concat directory ".git" in
      mkdir dot_git;
      write (Filename.concat dot_git "HEAD") "ref: refs/heads/feature/foo\n";
      assert (Git_branch.of_directory directory = Some "feature/foo");
      write (Filename.concat dot_git "HEAD")
        "0123456789abcdef0123456789abcdef01234567\n";
      assert (Git_branch.of_directory directory = None);
      write (Filename.concat dot_git "HEAD") "ref: refs/heads/\n";
      assert (Git_branch.of_directory directory = None);
      write (Filename.concat dot_git "HEAD") "ref: refs/heads/main\njunk\n";
      assert (Git_branch.of_directory directory = None);
      write (Filename.concat dot_git "HEAD") "ref: refs/heads/ma\027in\n";
      assert (Git_branch.of_directory directory = None))

let test_branch_from_worktree_file () =
  with_temp_dir (fun directory ->
      let worktree_git = Filename.concat directory "worktree-git" in
      mkdir worktree_git;
      write (Filename.concat worktree_git "HEAD") "ref: refs/heads/develop\n";
      let repo = Filename.concat directory "repo" in
      mkdir repo;
      write (Filename.concat repo ".git") "gitdir: ../worktree-git\n";
      assert (Git_branch.of_directory repo = Some "develop");
      write (Filename.concat repo ".git")
        ("gitdir: " ^ worktree_git ^ "\n");
      assert (Git_branch.of_directory repo = Some "develop");
      write (Filename.concat repo ".git") "gitdir: \n";
      assert (Git_branch.of_directory repo = None))

let () =
  test_branch_from_git_dir ();
  test_branch_from_worktree_file ()
