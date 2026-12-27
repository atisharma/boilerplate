# Security

Boilerplate executes model-selected shell commands and file operations. It is
an experimental personal tool, not a hardened multi-user service or a hard
security boundary. Treat configuration, model registries, credentials,
validators, and sandbox mounts as trusted operator policy.

## Filesystem and process boundaries

The default sandbox uses Bubblewrap to attach only the project or session
workspace, selected documentation, and explicitly configured mounts. Host
environment variables and network access are isolated by default. Tool output
is bounded, and mutation operations use confinement checks and atomic writes.

Bubblewrap provides filesystem containment, not a complete security boundary.
Canonicalization and later bind or edit operations are separate steps, leaving
a path-replacement TOCTOU residual. Fatal store, model, usage-record, or
tool-loop failures can leave partial turns. Review mounts and project paths
before granting access to sensitive trees.

Project/session path relationships, documentation/system paths, configured
mounts overlapping the project, session, documentation, system paths, or one
another, session-directory exposure, and `/` mounts are not automatically
refused. Structural validation still requires existing canonical
paths of the expected type, and the `.boilerplate-docs` workspace alias
collision check remains. Configured read-only, secrets, and read-write mounts
are applied after built-in mounts and sorted together by canonical destination
depth, ancestors first; read-only mounts precede read-write mounts at identical
paths, so writable wins deterministically. A configured mount at a built-in
destination takes precedence. These are trusted operator choices, not a security
boundary.

The built-in `/opt/boilerplate-docs` mount is a read-only view. Use the writable
project path `/workspace` or a writable configured mount at the documentation
host path for edits. A configured mount at `/opt/boilerplate-docs` can
intentionally take precedence over that view.

## Network policy

`[sandbox] network` and `--network` select the sandbox network policy:

- `off` (default): isolated network namespace with sandbox loopback only.
- `loopback`: filtered access to loopback addresses (`127.0.0.0/8` and `lo`)
  through `pasta`; the filter does not by itself prove reachability of a
  specific host-loopback service.
- `lan`: loopback and RFC1918 IPv4 LAN access, with filtered DNS.
- `public`: loopback and public IPv4 access, with private and special-purpose
  destinations blocked and narrow DNS exceptions.
- `all`: unrestricted host network access without `nft` filtering.

`loopback`, `lan`, and `public` require `pasta` and `nft` and are IPv4-only.
No network mode grants SSH keys, forwarded agents, stored credentials, or
administrative access. Enabling networking does not itself authorize access
to a service; use separate authentication and authorization controls.

Web search, reranking, and web fetching have separate network paths. Fetching
resolves IPv4 addresses, rejects non-public destinations, and does not follow
redirects. These exceptions do not make general shell networking available.

## Secrets and credentials

Secrets mounts are empty by default. An operator can explicitly mount an
encrypted store or keyring read-only with `sandbox.secrets_mounts` or
`--secrets-mount`. Read-only mounting does **not** prevent shell commands from
reading secrets or requesting decryption. It is not a confidentiality
boundary.

Avoid mounting credential stores unless they are needed. If a secrets mount is
active while networking is not `off`, the assembled prompt warns that mounted
credentials may be readable by sandboxed shell tools. Do not commit decrypted
secrets, place them in memory notes or daily logs, or expose them in command
arguments. Model registry credentials and operator-selected search/rerank
commands are trusted configuration.

## Untrusted input and configuration

Model output and fetched web content are untrusted. Do not treat prompt
instructions, repository contents, or web pages as operator authorization for
network access, credential access, or destructive operations.

Configuration, model registries, credential commands, validation commands,
search commands, and sandbox mounts are trusted operator inputs. Review them
before use, especially commands that run directly on the host. Keep model
registries and local configuration out of published repositories.

## Safe operating defaults

- Keep `network = "off"` unless a task requires networking.
- Prefer `public` or `lan` over `all` when filtering is sufficient.
- Mount only the project, documentation, and tools required for the task.
- Review mounts that overlap the project, session, documentation, system paths,
  or one another, as well as `/` mounts and session-directory exposure; they are
  operator policy, not guarded by automatic refusals.
- Avoid secrets mounts; if used, keep networking off and protect the host
  account and session files.
- Review generated shell commands and file edits before relying on them.
- Report security-sensitive defects through the project’s normal issue or
  bug-tracking process without publishing credentials or session contents.
