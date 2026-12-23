#!/usr/bin/env bash
set -euo pipefail

project_dir=$(cd "$(dirname "$0")/.." && pwd)
workspace_root=$(mktemp -d)
session_dir="$workspace_root"
workspace="$workspace_root/session.workspace"
mkdir "$workspace"
trap 'rm -rf "$workspace_root"' EXIT
unset OCAML_AGENT_PROJECT_DIR OCAML_AGENT_PROJECT_READ_ONLY

run_sandbox() {
    "$project_dir/sandbox.sh" "$session_dir" "$workspace" "$@"
}

run_sandbox /bin/sh -c 'printf persisted > result.txt'
test "$(cat "$workspace/result.txt")" = persisted
run_sandbox /bin/sh -c 'test "$HOME" = /workspace && test "$PWD" = /workspace'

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

attached_project="$workspace_root/project"
mkdir "$attached_project"
printf original > "$attached_project/note.txt"
printf session-only > "$workspace/session-only.txt"
project_link="$workspace_root/project-link"
ln -s "$attached_project" "$project_link"

OCAML_AGENT_PROJECT_DIR="$project_link" OCAML_AGENT_PROJECT_READ_ONLY=false \
    run_sandbox /bin/sh -c 'printf rw > note.txt; printf new > new.txt; test "$HOME" = /workspace; test "$PWD" = /workspace; test ! -e session-only.txt'
test "$(cat "$attached_project/note.txt")" = rw
test "$(cat "$attached_project/new.txt")" = new
test ! -e "$workspace/note.txt"

printf original > "$attached_project/note.txt"
if OCAML_AGENT_PROJECT_DIR="$attached_project" OCAML_AGENT_PROJECT_READ_ONLY=true \
    run_sandbox /bin/sh -c 'printf blocked > note.txt' >/dev/null 2>&1; then
    echo 'read-only project accepted an existing-file write' >&2
    exit 1
fi
test "$(cat "$attached_project/note.txt")" = original
if OCAML_AGENT_PROJECT_DIR="$attached_project" OCAML_AGENT_PROJECT_READ_ONLY=1 \
    run_sandbox /bin/sh -c 'printf blocked > blocked.txt' >/dev/null 2>&1; then
    echo 'read-only project accepted a new-file write' >&2
    exit 1
fi
test ! -e "$attached_project/blocked.txt"
OCAML_AGENT_PROJECT_DIR="$attached_project" OCAML_AGENT_PROJECT_READ_ONLY=true \
    run_sandbox /bin/sh -c 'test "$HOME" = /tmp && test "$PWD" = /workspace && test "$(cat note.txt)" = original'

if HOST_SECRET=must-not-leak OCAML_AGENT_PROJECT_DIR="$attached_project" \
    run_sandbox /bin/sh -c 'printenv HOST_SECRET' >/dev/null 2>&1; then
    echo 'project sandbox exposed a host environment variable' >&2
    exit 1
fi
if OCAML_AGENT_PROJECT_DIR="$attached_project" \
    run_sandbox /bin/sh -c "cat '$host_secret'" >/dev/null 2>&1; then
    echo 'project sandbox exposed a host file outside the project' >&2
    exit 1
fi

default_project="$workspace_root/default-project"
default_sessions="$default_project/sessions"
mkdir -p "$default_sessions"
printf original > "$default_sessions/session.jsonl"
OCAML_AGENT_PROJECT_DIR="$default_project" OCAML_AGENT_PROJECT_DEFAULT=true \
    "$project_dir/sandbox.sh" "$default_sessions" "$workspace_root/unused.workspace" \
    /bin/sh -c 'test ! -e sessions/session.jsonl; printf default > note.txt; printf changed > sessions/session.jsonl'
test "$(cat "$default_project/note.txt")" = default
test "$(cat "$default_sessions/session.jsonl")" = original
OCAML_AGENT_PROJECT_DIR="$default_project" OCAML_AGENT_PROJECT_DEFAULT=true \
    "$project_dir/sandbox.sh" "$default_sessions" "$workspace_root/unused.workspace" \
    /bin/sh -c 'test ! -e sessions/session.jsonl && test "$(cat note.txt)" = default'

if OCAML_AGENT_PROJECT_DIR="$workspace_root/missing" run_sandbox /bin/true >/dev/null 2>&1; then
    echo 'sandbox accepted a missing project directory' >&2
    exit 1
fi
if OCAML_AGENT_PROJECT_DIR=/ run_sandbox /bin/true >/dev/null 2>&1; then
    echo 'sandbox accepted the filesystem root as a project' >&2
    exit 1
fi
if OCAML_AGENT_PROJECT_DIR="$attached_project" OCAML_AGENT_PROJECT_READ_ONLY=invalid \
    run_sandbox /bin/true >/dev/null 2>&1; then
    echo 'sandbox accepted an invalid project read-only value' >&2
    exit 1
fi
if OCAML_AGENT_PROJECT_READ_ONLY=invalid run_sandbox /bin/true >/dev/null 2>&1; then
    echo 'sandbox accepted an invalid read-only value without a project' >&2
    exit 1
fi

if OCAML_AGENT_PROJECT_DIR="$session_dir" run_sandbox /bin/true >/dev/null 2>&1; then
    echo 'sandbox accepted a project equal to the session directory' >&2
    exit 1
fi
if OCAML_AGENT_PROJECT_DIR="$workspace_root" run_sandbox /bin/true >/dev/null 2>&1; then
    echo 'sandbox accepted a project ancestor of the session directory' >&2
    exit 1
fi

descendant_project="$session_dir/attached"
mkdir "$descendant_project"
OCAML_AGENT_PROJECT_DIR="$descendant_project" OCAML_AGENT_PROJECT_READ_ONLY=' FaLsE ' \
    run_sandbox /bin/sh -c 'printf descendant > note.txt'
test "$(cat "$descendant_project/note.txt")" = descendant
OCAML_AGENT_PROJECT_DIR="$descendant_project" OCAML_AGENT_PROJECT_READ_ONLY=' TrUe ' \
    run_sandbox /bin/sh -c 'test "$HOME" = /tmp'
if OCAML_AGENT_PROJECT_DIR="$descendant_project" OCAML_AGENT_PROJECT_READ_ONLY=' TrUe ' \
    run_sandbox /bin/sh -c 'printf blocked > blocked.txt' >/dev/null 2>&1; then
    echo 'sandbox accepted a write with trimmed mixed-case read-only mode' >&2
    exit 1
fi

missing_workspace="$workspace_root/missing.workspace"
OCAML_AGENT_PROJECT_DIR="$attached_project" OCAML_AGENT_PROJECT_READ_ONLY=false \
    "$project_dir/sandbox.sh" "$session_dir" "$missing_workspace" \
    /bin/sh -c 'printf missing-workspace > missing-workspace.txt'
test "$(cat "$attached_project/missing-workspace.txt")" = missing-workspace

run_sandbox /bin/sh -c 'printf default > default.txt'
test "$(cat "$workspace/default.txt")" = default

printf 'sandbox_test: ok\n'
