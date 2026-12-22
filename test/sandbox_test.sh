#!/usr/bin/env bash
set -euo pipefail

project_dir=$(cd "$(dirname "$0")/.." && pwd)
workspace_root=$(mktemp -d)
session_dir="$workspace_root"
workspace="$workspace_root/session.workspace"
mkdir "$workspace"
trap 'rm -rf "$workspace_root"' EXIT

run_sandbox() {
    "$project_dir/sandbox.sh" "$session_dir" "$workspace" "$@"
}

run_sandbox /bin/sh -c 'printf persisted > result.txt'
test "$(cat "$workspace/result.txt")" = persisted

if HOST_SECRET=must-not-leak run_sandbox /bin/sh -c 'printenv HOST_SECRET' >/dev/null 2>&1; then
    echo 'sandbox exposed a host environment variable' >&2
    exit 1
fi

host_secret="$workspace_root/host-secret"
printf 'must-not-leak' > "$host_secret"
if run_sandbox /bin/sh -c "cat '$host_secret'" >/dev/null 2>&1; then
    echo 'sandbox exposed a host file outside the workspace' >&2
    exit 1
fi

rm -f /tmp/escape
run_sandbox /bin/sh -c 'printf bad > /tmp/escape'
test ! -e /tmp/escape

if grep -q -- '--share-net' "$project_dir/sandbox.sh"; then
    echo 'sandbox enables shared networking' >&2
    exit 1
fi

ln -s / "$workspace_root/escape.workspace"
if "$project_dir/sandbox.sh" "$session_dir" "$workspace_root/escape.workspace" /bin/true >/dev/null 2>&1; then
    echo 'sandbox accepted an escaping workspace symlink' >&2
    exit 1
fi

printf 'sandbox_test: ok\n'
