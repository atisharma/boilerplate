#!/usr/bin/env bash
# Run one command with a session workspace as the only writable data tree.
set -euo pipefail

session_dir="${1:?usage: sandbox.sh <session_dir> <workspace> [command...]}"
workspace="${2:?usage: sandbox.sh <session_dir> <workspace> [command...]}"
shift 2
if [ ! -d "$session_dir" ] || [ ! -d "$workspace" ]; then
    echo "sandbox.sh: session directory or workspace does not exist" >&2
    exit 1
fi
if [ "$#" -eq 0 ]; then
    echo "sandbox.sh: no command supplied" >&2
    exit 2
fi
session_dir=$(realpath "$session_dir")
workspace=$(realpath "$workspace")
if [ "$workspace" = / ] || [ "$(dirname "$workspace")" != "$session_dir" ] \
    || [[ "$(basename "$workspace")" != *.workspace ]]; then
    echo "sandbox.sh: workspace must be a direct *.workspace child of the session directory" >&2
    exit 1
fi

args=(bwrap --die-with-parent --unshare-all --unshare-net --clearenv)
args+=(--ro-bind /usr /usr --ro-bind /lib /lib --ro-bind-try /lib64 /lib64)
args+=(--ro-bind /bin /bin --ro-bind-try /sbin /sbin)
args+=(--proc /proc --dev /dev --tmpfs /tmp)
for path in /etc/passwd /etc/group /etc/hosts /etc/resolv.conf /etc/nsswitch.conf /etc/ld.so.cache; do
    if [ -e "$path" ]; then
        args+=(--ro-bind "$path" "$path")
    fi
done
for path in /etc/ssl/certs /etc/ssl/cert.pem; do
    if [ -e "$path" ]; then
        args+=(--ro-bind "$path" "$path")
    fi
done
args+=(--bind "$workspace" /workspace)
args+=(--chdir /workspace)
args+=(--setenv HOME /workspace)
args+=(--setenv PATH /usr/bin:/bin)
args+=(--setenv LANG C.UTF-8)
args+=(-- "$@")
exec "${args[@]}"
