# Run boilerplate with remote Wayland windows

Use Waypipe to run `boilerplate` on another machine while the agent's graphical
applications open on your local Wayland display. This needs no root access on
either machine.

## Prerequisites

Install Waypipe on the local Wayland machine and on the remote host. The remote
host needs a `boilerplate` session configured with the default sandbox wrapper
that supports Wayland passthrough; see
[Wayland passthrough](configuration.md#wayland-passthrough). For X11-only
applications, also install `xwayland-satellite` and `Xwayland` 23.1 or newer on
the remote host; GTK, Qt, SDL, and Firefox applications use the Wayland backend
without them.

## Install the remote entry script

`waypipe server` needs `XDG_RUNTIME_DIR` to create its display socket, and a
plain SSH command does not always provide one. Save this script on the remote
host at a fixed path:

```bash
#!/usr/bin/env bash
set -euo pipefail

if [ -z "${XDG_RUNTIME_DIR:-}" ] || [ ! -d "$XDG_RUNTIME_DIR" ] || [ ! -w "$XDG_RUNTIME_DIR" ]; then
    for candidate in "/run/user/$(id -u)" "$HOME/.local/state/waypipe-runtime"; do
        if [ ! -d "$candidate" ]; then
            mkdir -p "$candidate" 2>/dev/null || continue
            chmod 0700 "$candidate" 2>/dev/null || continue
        fi
        if [ -d "$candidate" ] && [ -w "$candidate" ]; then
            export XDG_RUNTIME_DIR="$candidate"
            break
        fi
    done
fi

if [ -z "${XDG_RUNTIME_DIR:-}" ] || [ ! -d "$XDG_RUNTIME_DIR" ] || [ ! -w "$XDG_RUNTIME_DIR" ]; then
    echo "waypipe-server-env: no writable XDG_RUNTIME_DIR available" >&2
    exit 1
fi

exec waypipe "$@"
```

Make the script executable. It prefers an existing writable `XDG_RUNTIME_DIR`,
then `/run/user/<uid>`, then a persistent user-owned
`$HOME/.local/state/waypipe-runtime` with mode `0700`. The last option survives
reboots and needs no root setup. Waypipe passes the exported `XDG_RUNTIME_DIR`
to its child processes, so `boilerplate` and its sandbox see the same runtime
directory as `waypipe server`.

## Add a local helper

Add this function to your local shell startup file and replace the
`WAYPIPE_REMOTE_BIN` placeholder with the path where you installed the script
on the remote host:

```bash
export WAYPIPE_REMOTE_BIN='/path/to/waypipe-server-env'
wssh() {
    local host=$1 cmd=$2 display=$((90 + RANDOM % 10)) inner quoted
    inner="mkdir -p /tmp/.X11-unix
if command -v xwayland-satellite >/dev/null; then
    __EGL_VENDOR_LIBRARY_FILENAMES=/usr/share/glvnd/egl_vendor.d/50_mesa.json LIBGL_ALWAYS_SOFTWARE=1 xwayland-satellite :$display -glamor none >/dev/null 2>&1 &
    sat_pid=\$!
    trap 'kill \$sat_pid 2>/dev/null' EXIT
    for _ in \$(seq 1 50); do [ -S /tmp/.X11-unix/X$display ] && break; sleep 0.1; done
    export DISPLAY=:$display
fi
$cmd"
    quoted="'${inner//\'/\'\\\'\'}'"
    waypipe --remote-bin "$WAYPIPE_REMOTE_BIN" ssh -t "$host" "bash -c $quoted"
}
```

When `xwayland-satellite` is on the remote host, `wssh` picks a display number
from `:90` to `:99`, starts the satellite on that display inside the Waypipe
session, and waits for its socket before running your command. It stops the
satellite process when the session exits. Mesa's software GL environment and
`-glamor none` are needed for X11 content to render through the satellite;
without them, X11 windows appear but render as black boxes. Waypipe 0.11.0 does
not accept `--xwls`, so starting `xwayland-satellite` in the remote command
works with that version.

Then start a session with:

```bash
wssh remote "cd my-project-dir; boilerplate"
```

The local shell must have `WAYLAND_DISPLAY` and `XDG_RUNTIME_DIR` set, which a
Wayland desktop normally provides.

## Why the command needs quoting

`waypipe ssh` prefixes only the first remote command with `waypipe server`.
With `waypipe ssh -t remote "cd my-project-dir; boilerplate"`, the outer SSH
shell splits the string at the semicolon: `waypipe server` receives only
`cd my-project-dir`, and `boilerplate` starts outside the Waypipe session with
no `WAYLAND_DISPLAY`. The same happens with `&&` and other shell operators.
The `wssh` function wraps the command in a single quoted `bash -c '...'` so
`waypipe server` runs the entire command with `WAYLAND_DISPLAY` set.

If you do not use the helper, quote the remote command yourself and start
`xwayland-satellite :<display>` with `export DISPLAY=:<display>` inside that
quoted command if you want X11 support:

```bash
waypipe --remote-bin "$WAYPIPE_REMOTE_BIN" ssh -t remote \
    "bash -c 'cd my-project-dir; boilerplate'"
```

## Verify the connection

Run the diagnostic through `wssh` rather than plain SSH:

```bash
wssh remote 'echo "WAYLAND_DISPLAY=$WAYLAND_DISPLAY"; echo "DISPLAY=$DISPLAY"; echo "XDG_RUNTIME_DIR=$XDG_RUNTIME_DIR"; ls -l "$XDG_RUNTIME_DIR" /tmp/.X11-unix'
```

Expect `WAYLAND_DISPLAY=wayland-<random>` with a socket of that name in
`XDG_RUNTIME_DIR`, and `DISPLAY=:<90-99>` with the matching
`/tmp/.X11-unix/X<display>` when `xwayland-satellite` is installed. Inside a
`boilerplate` session started the same way, the sandbox reports
`XDG_RUNTIME_DIR=/tmp/wayland-runtime`, `WAYLAND_DISPLAY` set to the socket
name (the basename if the host used an absolute path), and
`XDG_SESSION_TYPE=wayland`, and
`test -S "$XDG_RUNTIME_DIR/$WAYLAND_DISPLAY"` succeeds. When `DISPLAY` is set,
the matching X11 socket is also present in the sandbox and `GDK_BACKEND`,
`QT_QPA_PLATFORM`, `SDL_VIDEODRIVER`, and `MOZ_ENABLE_WAYLAND` point to
Wayland unless the host set those variables.

## Scope

The sandbox mounts only the Wayland display socket and, when `DISPLAY` is set,
the matching X11 socket from the host. It gives the agent a private writable
`XDG_RUNTIME_DIR`. Other sockets in the remote runtime directory, such as
D-Bus and PipeWire, are not mounted, so graphical applications launched by the
agent have window forwarding but no remote portal or audio access. X11 has no
per-client isolation: mounting its socket lets the agent capture the display
and inject input into it, so use it only on displays you trust the sandbox
with.
