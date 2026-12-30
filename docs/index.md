# boilerplate documentation

User documentation for boilerplate.

Design inspiration: pi for session JSONL and agent-loop conventions.

- [Configuration](configuration.md): configuration file, models and profiles,
  sandbox, search, rerank, prompts, skills, memory, and terminal settings.
- [Deployment](deployment.md): install the binary, wrapper, and documentation
  into a stable prefix.
- [Remote Wayland windows](waypipe-remote.md): run boilerplate over SSH with
  Waypipe so the agent's windows open on your local display.
- [Security](security.md): filesystem and network boundaries, secrets mounts,
  credentials, and safe operating guidance.
- [TUI and interactive use](tui.md): full-screen TUI, keybindings, thinking
  display, steering and follow-up, and generation cancellation.
- [Tools, images, and context](tools.md): multimodal images, automatic context
  compaction, memory and session recall, and web search and fetching.
- [CLI and sessions](cli.md): session layout, project attachment, command
  examples, and model request failures.
- [Current scope](scope.md): implemented features, deferred work, and limits.
- [Versioning](versioning.md): version scheme, compatibility surfaces, and
  release procedure.

The agent reads these files on demand from `.boilerplate-docs/` inside
its sandbox. Start at `.boilerplate-docs/index.md` when answering questions
about boilerplate itself.
