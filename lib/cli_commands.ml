let session_commands =
  [ "new"; "append"; "continue"; "run"; "run-tools"; "rpc"; "rpc-client";
    "terminal"; "tui"; "shell"; "show"; "page"; "search"; "fork"; "rollback";
    "context-edit"; "branch-summary"; "custom-message"; "compact";
    "compact-auto"; "import-pi"; "list" ]

let known_commands =
  session_commands
  @ [ "session-index"; "skills-list"; "skill"; "memory"; "get-search-results";
      "get-search-content"; "fetch-content"; "web-search" ]
