#!/usr/bin/env bash
set -euo pipefail

project_dir=$(cd "$(dirname "$0")/.." && pwd)
workspace_root=$(mktemp -d)
mount_root=$(mktemp -d "${TMPDIR:-/tmp}/boilerplate-sandbox-mounts.XXXXXX")
session_dir="$workspace_root"
workspace="$workspace_root/session.workspace"
mkdir "$workspace"
trap 'rm -rf "$workspace_root" "$mount_root"' EXIT
unset BOILERPLATE_PROJECT_DIR BOILERPLATE_PROJECT_READ_ONLY BOILERPLATE_SANDBOX_NETWORK BOILERPLATE_RESULTS_DIR BOILERPLATE_SANDBOX_ENV_FILE

run_sandbox() {
    "$project_dir/sandbox.sh" "$session_dir" "$workspace" "$@"
}

fake_bin="$mount_root/fake-bin"
mkdir "$fake_bin"
printf '#!/bin/sh\nexit 0\n' > "$fake_bin/bwrap"
chmod +x "$fake_bin/bwrap"
run_fake_sandbox() {
    PATH="$fake_bin:$PATH" "$project_dir/sandbox.sh" "$session_dir" "$workspace" "$@"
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

env_file="$workspace_root/sandbox.env"
printf '%s\n' \
    'SANDBOX_ENV_VALUE=from-env-file' \
    'SANDBOX_ENV_SPACED="value with spaces"' > "$env_file"
BOILERPLATE_SANDBOX_ENV_FILE="$env_file" run_sandbox /bin/sh -c '
    test "$1" = "two words"
    test "$2" = "literal \$HOME; \"quoted\""
    test "$SANDBOX_ENV_VALUE" = from-env-file
    test "$SANDBOX_ENV_SPACED" = "value with spaces"
    test "$(printenv SANDBOX_ENV_VALUE)" = from-env-file
    test "$(printenv SANDBOX_ENV_SPACED)" = "value with spaces"
    if (printf blocked > /opt/boilerplate-env) 2>/dev/null; then exit 1; fi
' sh 'two words' "literal \$HOME; \"quoted\""

if BOILERPLATE_SANDBOX_ENV_FILE="$workspace_root/missing.env" run_sandbox /bin/true >/dev/null 2>&1; then
    echo 'sandbox accepted a missing env file' >&2
    exit 1
fi
if BOILERPLATE_SANDBOX_ENV_FILE="$workspace_root" run_sandbox /bin/true >/dev/null 2>&1; then
    echo 'sandbox accepted a non-regular env file' >&2
    exit 1
fi
bad_env="$workspace_root/bad.env"
printf '%s\n' 'SANDBOX_BAD_VALUE=present' 'false' > "$bad_env"
if BOILERPLATE_SANDBOX_ENV_FILE="$bad_env" run_sandbox /bin/true >/dev/null 2>&1; then
    echo 'sandbox ignored a failing final env-file status' >&2
    exit 1
fi
printf '%s\n' 'if then' > "$bad_env"
if BOILERPLATE_SANDBOX_ENV_FILE="$bad_env" run_sandbox /bin/true >/dev/null 2>&1; then
    echo 'sandbox accepted a malformed env file' >&2
    exit 1
fi
(
    cd "$workspace_root"
    BOILERPLATE_SANDBOX_ENV_FILE=sandbox.env \
        "$project_dir/sandbox.sh" "$session_dir" "$workspace" \
        /bin/sh -c 'test "$SANDBOX_ENV_VALUE" = from-env-file'
)
env_status=0
BOILERPLATE_SANDBOX_ENV_FILE="$env_file" \
    "$project_dir/sandbox.sh" "$session_dir" "$workspace" \
    /bin/sh -c 'exit 7' >/dev/null 2>&1 || env_status=$?
test "$env_status" = 7
run_sandbox /bin/sh -c 'test ! -e /opt/boilerplate-env; test -z "${SANDBOX_ENV_VALUE:-}"'
BOILERPLATE_SANDBOX_ENV_FILE='' run_sandbox /bin/sh -c 'test ! -e /opt/boilerplate-env; test -z "${SANDBOX_ENV_VALUE:-}"'

unset WAYLAND_DISPLAY XDG_RUNTIME_DIR DISPLAY XAUTHORITY
run_sandbox /bin/sh -c 'test -z "${WAYLAND_DISPLAY:-}" && test ! -e /tmp/wayland-runtime'
if WAYLAND_DISPLAY=wayland-test run_sandbox /bin/true >/dev/null 2>&1; then
    echo 'sandbox accepted WAYLAND_DISPLAY without XDG_RUNTIME_DIR' >&2
    exit 1
fi
wayland_dir="$mount_root/wayland"
mkdir "$wayland_dir"
python3 -c 'import socket, sys; s = socket.socket(socket.AF_UNIX, socket.SOCK_STREAM); s.bind(sys.argv[1]); s.listen(1); conn, _ = s.accept(); conn.sendall(b"ok"); conn.close()' \
    "$wayland_dir/wayland-test" &
wayland_pid=$!
for _ in {1..50}; do
    [ -S "$wayland_dir/wayland-test" ] && break
    sleep 0.1
done
WAYLAND_DISPLAY=wayland-test XDG_RUNTIME_DIR="$wayland_dir" SDL_VIDEODRIVER=wayland \
    run_sandbox /usr/bin/python3 -c '
import os, socket
assert os.environ["WAYLAND_DISPLAY"] == "wayland-test"
assert os.environ["XDG_RUNTIME_DIR"] == "/tmp/wayland-runtime"
assert os.environ["XDG_SESSION_TYPE"] == "wayland"
for key, value in [("GDK_BACKEND", "wayland"), ("QT_QPA_PLATFORM", "wayland"),
                   ("SDL_VIDEODRIVER", "wayland"), ("MOZ_ENABLE_WAYLAND", "1")]:
    assert os.environ.get(key) == value, key
st = os.stat(os.environ["XDG_RUNTIME_DIR"])
assert (st.st_mode & 0o777) == 0o700
with socket.socket(socket.AF_UNIX, socket.SOCK_STREAM) as s:
    s.connect(os.path.join(os.environ["XDG_RUNTIME_DIR"], os.environ["WAYLAND_DISPLAY"]))
    assert s.recv(2) == b"ok"
'
wait "$wayland_pid"
if WAYLAND_DISPLAY=wayland-missing XDG_RUNTIME_DIR="$wayland_dir" \
    run_sandbox /bin/true >/dev/null 2>&1; then
    echo 'sandbox accepted a missing Wayland socket' >&2
    exit 1
fi
mkdir -p /tmp/.X11-unix
x11_socket=/tmp/.X11-unix/X97
python3 -c 'import socket, sys; s = socket.socket(socket.AF_UNIX, socket.SOCK_STREAM); s.bind(sys.argv[1]); s.listen(1); conn, _ = s.accept(); conn.sendall(b"x11"); conn.close()' \
    "$x11_socket" &
x11_pid=$!
for _ in {1..50}; do
    [ -S "$x11_socket" ] && break
    sleep 0.1
done
DISPLAY=:97 WAYLAND_DISPLAY=wayland-test XDG_RUNTIME_DIR="$wayland_dir" \
    run_sandbox /usr/bin/python3 -c '
import os, socket
assert os.environ["DISPLAY"] == ":97"
with socket.socket(socket.AF_UNIX, socket.SOCK_STREAM) as s:
    s.connect("/tmp/.X11-unix/X97")
    assert s.recv(3) == b"x11"
'
wait "$x11_pid"
rm -f "$x11_socket"
if DISPLAY=:96 WAYLAND_DISPLAY=wayland-test XDG_RUNTIME_DIR="$wayland_dir" \
    run_sandbox /bin/true >/dev/null 2>&1; then
    echo 'sandbox accepted a missing X11 socket' >&2
    exit 1
fi

rm -f /tmp/escape
run_sandbox /bin/sh -c 'printf bad > /tmp/escape'
test ! -e /tmp/escape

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

BOILERPLATE_PROJECT_DIR="$project_link" BOILERPLATE_PROJECT_READ_ONLY=false \
    run_sandbox /bin/sh -c 'printf rw > note.txt; printf new > new.txt; test "$HOME" = /workspace; test "$PWD" = /workspace; test ! -e session-only.txt'
test "$(cat "$attached_project/note.txt")" = rw
test "$(cat "$attached_project/new.txt")" = new
test ! -e "$workspace/note.txt"

printf original > "$attached_project/note.txt"
if BOILERPLATE_PROJECT_DIR="$attached_project" BOILERPLATE_PROJECT_READ_ONLY=true \
    run_sandbox /bin/sh -c 'printf blocked > note.txt' >/dev/null 2>&1; then
    echo 'read-only project accepted an existing-file write' >&2
    exit 1
fi
test "$(cat "$attached_project/note.txt")" = original
if BOILERPLATE_PROJECT_DIR="$attached_project" BOILERPLATE_PROJECT_READ_ONLY=1 \
    run_sandbox /bin/sh -c 'printf blocked > blocked.txt' >/dev/null 2>&1; then
    echo 'read-only project accepted a new-file write' >&2
    exit 1
fi
test ! -e "$attached_project/blocked.txt"
BOILERPLATE_PROJECT_DIR="$attached_project" BOILERPLATE_PROJECT_READ_ONLY=true \
    run_sandbox /bin/sh -c 'test "$HOME" = /tmp && test "$PWD" = /workspace && test "$(cat note.txt)" = original'

if HOST_SECRET=must-not-leak BOILERPLATE_PROJECT_DIR="$attached_project" \
    run_sandbox /bin/sh -c 'printenv HOST_SECRET' >/dev/null 2>&1; then
    echo 'project sandbox exposed a host environment variable' >&2
    exit 1
fi
if BOILERPLATE_PROJECT_DIR="$attached_project" \
    run_sandbox /bin/sh -c "cat '$host_secret'" >/dev/null 2>&1; then
    echo 'project sandbox exposed a host file outside the project' >&2
    exit 1
fi

default_project="$workspace_root/default-project"
default_sessions="$default_project/sessions"
mkdir -p "$default_sessions"
printf original > "$default_sessions/session.jsonl"
BOILERPLATE_PROJECT_DIR="$default_project" BOILERPLATE_PROJECT_READ_ONLY=false \
    "$project_dir/sandbox.sh" "$default_sessions" "$workspace_root/unused.workspace" \
    /bin/sh -c 'test "$(cat sessions/session.jsonl)" = original; printf default > note.txt; printf changed > sessions/session.jsonl'
test "$(cat "$default_project/note.txt")" = default
test "$(cat "$default_sessions/session.jsonl")" = changed
BOILERPLATE_PROJECT_DIR="$default_project" BOILERPLATE_PROJECT_READ_ONLY=false \
    "$project_dir/sandbox.sh" "$default_sessions" "$workspace_root/unused.workspace" \
    /bin/sh -c 'test "$(cat sessions/session.jsonl)" = changed && test "$(cat note.txt)" = default'

ro_mount="$mount_root/ro"
ro_two="$mount_root/ro2"
rw_mount="$mount_root/rw"
mkdir "$ro_mount" "$ro_two" "$rw_mount"
printf original > "$ro_mount/file.txt"
printf original > "$rw_mount/file.txt"
BOILERPLATE_SANDBOX_READ_ONLY_MOUNTS="$ro_mount"$'\n'"$ro_two" \
BOILERPLATE_SANDBOX_READ_WRITE_MOUNTS="$rw_mount" \
BOILERPLATE_SANDBOX_PATH_PREPEND="$ro_mount"$'\n'"$ro_two" \
    run_sandbox /bin/sh -c "
        test \"\$(cat '$ro_mount/file.txt')\" = original || exit 1
        printf changed > '$rw_mount/file.txt' || exit 1
        if (printf bad > '$ro_mount/file.txt') 2>/dev/null; then exit 1; fi
        test \"\$PATH\" = '$ro_mount:$ro_two:/usr/bin:/bin' || exit 1
    "
test "$(cat "$rw_mount/file.txt")" = changed
test "$(cat "$ro_mount/file.txt")" = original
BOILERPLATE_SANDBOX_READ_ONLY_MOUNTS=/dev run_fake_sandbox /bin/true
BOILERPLATE_SANDBOX_READ_WRITE_MOUNTS="$rw_mount"$'\n'"$rw_mount" \
    run_fake_sandbox /bin/true
BOILERPLATE_SANDBOX_READ_ONLY_MOUNTS="$session_dir" run_fake_sandbox /bin/true
BOILERPLATE_SANDBOX_READ_ONLY_MOUNTS=// run_fake_sandbox /bin/true

rw_parent="$mount_root/rw-parent"
rw_child="$rw_parent/child"
mkdir -p "$rw_child"
printf parent-original > "$rw_parent/parent.txt"
printf child-original > "$rw_child/child.txt"
BOILERPLATE_SANDBOX_READ_WRITE_MOUNTS="$rw_parent" \
BOILERPLATE_SANDBOX_READ_ONLY_MOUNTS="$rw_child" \
    run_sandbox /bin/sh -c "
        printf parent-rw > '$rw_parent/parent.txt' || exit 1
        if (printf blocked > '$rw_child/child.txt') 2>/dev/null; then exit 1; fi
        test \"\$(cat '$rw_child/child.txt')\" = child-original || exit 1
    "
test "$(cat "$rw_parent/parent.txt")" = parent-rw
test "$(cat "$rw_child/child.txt")" = child-original

ro_parent="$mount_root/ro-parent"
ro_child="$ro_parent/child"
mkdir -p "$ro_child"
printf parent-original > "$ro_parent/parent.txt"
printf child-original > "$ro_child/child.txt"
BOILERPLATE_SANDBOX_READ_ONLY_MOUNTS="$ro_parent" \
BOILERPLATE_SANDBOX_READ_WRITE_MOUNTS="$ro_child" \
    run_sandbox /bin/sh -c "
        if (printf blocked > '$ro_parent/parent.txt') 2>/dev/null; then exit 1; fi
        printf child-rw > '$ro_child/child.txt' || exit 1
        test \"\$(cat '$ro_parent/parent.txt')\" = parent-original || exit 1
    "
test "$(cat "$ro_parent/parent.txt")" = parent-original
test "$(cat "$ro_child/child.txt")" = child-rw

same_mount="$mount_root/same"
same_link="$mount_root/same-link"
mkdir "$same_mount"
ln -s "$same_mount" "$same_link"
printf original > "$same_mount/file.txt"
BOILERPLATE_SANDBOX_READ_ONLY_MOUNTS="$same_mount" \
BOILERPLATE_SANDBOX_READ_WRITE_MOUNTS="$same_link" \
    run_sandbox /bin/sh -c "printf writable > '$same_mount/file.txt'"
test "$(cat "$same_mount/file.txt")" = writable

if BOILERPLATE_PROJECT_DIR="$workspace_root/missing" run_sandbox /bin/true >/dev/null 2>&1; then
    echo 'sandbox accepted a missing project directory' >&2
    exit 1
fi
BOILERPLATE_PROJECT_DIR=/ run_fake_sandbox /bin/true
if BOILERPLATE_PROJECT_DIR="$attached_project" BOILERPLATE_PROJECT_READ_ONLY=invalid \
    run_sandbox /bin/true >/dev/null 2>&1; then
    echo 'sandbox accepted an invalid project read-only value' >&2
    exit 1
fi
if BOILERPLATE_PROJECT_READ_ONLY=invalid run_sandbox /bin/true >/dev/null 2>&1; then
    echo 'sandbox accepted an invalid read-only value without a project' >&2
    exit 1
fi

BOILERPLATE_PROJECT_DIR="$session_dir" run_fake_sandbox /bin/true
BOILERPLATE_PROJECT_DIR="$workspace_root" run_fake_sandbox /bin/true

descendant_project="$session_dir/attached"
mkdir "$descendant_project"
BOILERPLATE_PROJECT_DIR="$descendant_project" BOILERPLATE_PROJECT_READ_ONLY=' FaLsE ' \
    run_sandbox /bin/sh -c 'printf descendant > note.txt'
test "$(cat "$descendant_project/note.txt")" = descendant
BOILERPLATE_PROJECT_DIR="$descendant_project" BOILERPLATE_PROJECT_READ_ONLY=' TrUe ' \
    run_sandbox /bin/sh -c 'test "$HOME" = /tmp'
if BOILERPLATE_PROJECT_DIR="$descendant_project" BOILERPLATE_PROJECT_READ_ONLY=' TrUe ' \
    run_sandbox /bin/sh -c 'printf blocked > blocked.txt' >/dev/null 2>&1; then
    echo 'sandbox accepted a write with trimmed mixed-case read-only mode' >&2
    exit 1
fi

missing_workspace="$workspace_root/missing.workspace"
BOILERPLATE_PROJECT_DIR="$attached_project" BOILERPLATE_PROJECT_READ_ONLY=false \
    "$project_dir/sandbox.sh" "$session_dir" "$missing_workspace" \
    /bin/sh -c 'printf missing-workspace > missing-workspace.txt'
test "$(cat "$attached_project/missing-workspace.txt")" = missing-workspace

run_sandbox /bin/sh -c 'printf default > default.txt'
test "$(cat "$workspace/default.txt")" = default

docs_dir="$mount_root/docs"
bad_docs="$mount_root/bad-docs"
mkdir "$bad_docs"
mkdir "$docs_dir"
printf 'documentation content' > "$docs_dir/index.md"
BOILERPLATE_DOCS_DIR="$docs_dir" \
    run_sandbox /bin/sh -c '
        test "$(cat /opt/boilerplate-docs/index.md)" = "documentation content" || exit 1
        if (printf blocked > /opt/boilerplate-docs/index.md) 2>/dev/null; then exit 1; fi
    '
test ! -e "$workspace/.boilerplate-docs"
BOILERPLATE_PROJECT_DIR="$attached_project" BOILERPLATE_PROJECT_READ_ONLY=false \
BOILERPLATE_DOCS_DIR="$docs_dir" \
    run_sandbox /bin/sh -c 'test "$(cat /opt/boilerplate-docs/index.md)" = "documentation content"'
test ! -e "$attached_project/.boilerplate-docs"
if BOILERPLATE_DOCS_DIR="$bad_docs" run_sandbox /bin/true >/dev/null 2>&1; then
    echo 'sandbox accepted documentation directory without index.md' >&2
    exit 1
fi
if BOILERPLATE_DOCS_DIR="$mount_root/missing-docs" run_sandbox /bin/true >/dev/null 2>&1; then
    echo 'sandbox accepted missing documentation directory' >&2
    exit 1
fi

results_dir="$session_dir/session.results"
mkdir -m 700 "$results_dir"
printf 'saved result' > "$results_dir/saved.txt"
BOILERPLATE_RESULTS_DIR="$results_dir" \
    run_sandbox /bin/sh -c '
        test "$(cat /opt/boilerplate-results/saved.txt)" = "saved result" || exit 1
        if (printf blocked > /opt/boilerplate-results/saved.txt) 2>/dev/null; then exit 1; fi
    '
test "$(cat "$results_dir/saved.txt")" = "saved result"

bad_results="$mount_root/outside.results"
mkdir "$bad_results"
if BOILERPLATE_RESULTS_DIR="$bad_results" run_sandbox /bin/true >/dev/null 2>&1; then
    echo 'sandbox accepted a results directory outside the session directory' >&2
    exit 1
fi
nested_results="$session_dir/nested/results.results"
mkdir -p "$nested_results"
if BOILERPLATE_RESULTS_DIR="$nested_results" run_sandbox /bin/true >/dev/null 2>&1; then
    echo 'sandbox accepted a nested results directory' >&2
    exit 1
fi
ln -s "$mount_root" "$session_dir/escape.results"
if BOILERPLATE_RESULTS_DIR="$session_dir/escape.results" run_sandbox /bin/true >/dev/null 2>&1; then
    echo 'sandbox accepted an escaping results symlink' >&2
    exit 1
fi

# Network policy tests use local listeners and never contact public Internet hosts.
(
    network_root=$(mktemp -d "${TMPDIR:-/tmp}/boilerplate-sandbox-network.XXXXXX")
    server_pid=
    trap 'if [ -n "$server_pid" ]; then kill "$server_pid" 2>/dev/null || true; wait "$server_pid" 2>/dev/null || true; fi; rm -rf "$network_root"' EXIT

    tool_path="$network_root/tool-path"
    mkdir "$tool_path"
    for tool in bash dirname realpath basename sed tr; do
        ln -s "$(command -v "$tool")" "$tool_path/$tool"
    done

    expect_missing_tool() {
        local mode=$1
        local tool=$2
        local error_file="$network_root/missing-$tool.log"
        local status
        if PATH="$tool_path" BOILERPLATE_SANDBOX_NETWORK="$mode" \
            /bin/bash "$project_dir/sandbox.sh" "$session_dir" "$workspace" \
            /bin/true >"$error_file" 2>&1; then
            printf 'sandbox_test: %s succeeded without %s\n' "$mode" "$tool" >&2
            exit 1
        else
            status=$?
        fi
        if [ "$status" -ne 1 ]; then
            printf 'sandbox_test: missing %s returned %s instead of 1\n' \
                "$tool" "$status" >&2
            exit 1
        fi
        if ! grep -q "requires $tool" "$error_file"; then
            printf 'sandbox_test: missing %s error was unclear\n' "$tool" >&2
            exit 1
        fi
    }

    expect_missing_tool loopback pasta
    # The sandbox checks for nft before invoking pasta, so a true stub suffices.
    ln -s /bin/true "$tool_path/pasta"
    expect_missing_tool lan nft

    invalid_error="$network_root/invalid.log"
    if BOILERPLATE_SANDBOX_NETWORK=' invalid ' run_sandbox /bin/true \
        >"$invalid_error" 2>&1; then
        echo 'sandbox_test: sandbox accepted an invalid network policy' >&2
        exit 1
    else
        invalid_status=$?
    fi
    if [ "$invalid_status" -ne 1 ] || ! grep -q 'invalid network policy' "$invalid_error"; then
        echo 'sandbox_test: invalid network policy did not fail clearly' >&2
        exit 1
    fi

    for value in off FALSE 0 no ' Off '; do
        BOILERPLATE_SANDBOX_NETWORK="$value" run_sandbox /bin/true
    done
    for value in all ON true 1 yes ' All '; do
        BOILERPLATE_SANDBOX_NETWORK="$value" run_sandbox /bin/true
    done

    filtered_available=false
    if command -v pasta >/dev/null 2>&1 && command -v nft >/dev/null 2>&1; then
        filtered_available=true
        for value in ' LoOp ' ' PRIVATE ' ' PUBLIC ' internet; do
            BOILERPLATE_SANDBOX_NETWORK="$value" run_sandbox /bin/true
        done
    fi

    if [ ! -x /usr/bin/curl ]; then
        echo 'sandbox_test: /usr/bin/curl is required for network tests' >&2
        exit 1
    fi
    # pasta auto-scans non-ephemeral loopback forwarding ports. Use a low
    # port so this hermetic listener does not depend on ephemeral-port behavior.
    port_file="$network_root/port"
    python3 -c '
import sys
from http.server import BaseHTTPRequestHandler, HTTPServer

class Handler(BaseHTTPRequestHandler):
    def do_GET(self):
        self.send_response(200)
        self.end_headers()
        self.wfile.write(b"ok")

    def log_message(self, *args):
        pass

for port in range(20000, 30000):
    try:
        server = HTTPServer(("0.0.0.0", port), Handler)
        break
    except OSError:
        continue
else:
    raise RuntimeError("no local HTTP port available")
with open(sys.argv[1], "w", encoding="ascii") as output:
    output.write(str(server.server_port))
server.serve_forever()
' "$port_file" &
    server_pid=$!
    for _ in {1..50}; do
        [ -s "$port_file" ] && break
        sleep 0.1
    done
    if [ ! -s "$port_file" ]; then
        echo 'sandbox_test: local HTTP server did not start' >&2
        exit 1
    fi
    port=$(cat "$port_file")

    # Do not select an address copied into the pasta namespace: connecting to
    # that address would reach the guest rather than the host listener.
    private_ip=
    if [ "$filtered_available" = true ] && command -v ip >/dev/null 2>&1; then
        guest_addresses=$(
            pasta --config-net --no-map-gw -t none -u none -4 -- \
                /bin/sh -c 'ip -4 -o addr show scope global' 2>/dev/null
        )
        while IFS= read -r address_line; do
            if [[ $address_line =~ ^[[:space:]]*[0-9]+:[[:space:]]+([^[:space:]]+)[[:space:]]+inet[[:space:]]+([^[:space:]]+) ]]; then
                address=${BASH_REMATCH[2]%/*}
                case "$address" in
                    10.*|192.168.*|172.1[6-9].*|172.2[0-9].*|172.3[01].*)
                        ;;
                    *)
                        continue
                        ;;
                esac
                case "$guest_addresses" in
                    *"inet $address/"*)
                        continue
                        ;;
                esac
                private_ip=$address
                break
            fi
        done < <(ip -4 -o addr show scope global)
    fi

    fetch() {
        local mode=$1
        local target=$2
        local port=$3
        if [ "$mode" = default ]; then
            run_sandbox /usr/bin/curl --fail --silent --show-error --max-time 2 \
                "http://$target:$port/"
        else
            BOILERPLATE_SANDBOX_NETWORK="$mode" run_sandbox \
                /usr/bin/curl --fail --silent --show-error --max-time 2 \
                "http://$target:$port/"
        fi
    }

    expect_reachable() {
        local mode=$1
        local target=$2
        local port=$3
        local output
        if ! output=$(fetch "$mode" "$target" "$port" 2>/dev/null); then
            printf 'sandbox_test: %s could not reach %s\n' "$mode" "$target" >&2
            exit 1
        fi
        if [ "$output" != ok ]; then
            printf 'sandbox_test: %s received an unexpected response from %s\n' \
                "$mode" "$target" >&2
            exit 1
        fi
    }

    expect_blocked() {
        local mode=$1
        local target=$2
        local port=$3
        local error_file="$network_root/blocked-$mode-$target.log"
        local status
        if fetch "$mode" "$target" "$port" >/dev/null 2>"$error_file"; then
            printf 'sandbox_test: %s unexpectedly reached %s\n' "$mode" "$target" >&2
            exit 1
        else
            status=$?
        fi
        case "$status" in
            7|28)
                ;;
            *)
                printf 'sandbox_test: blocked fetch from %s returned curl exit %s\n' \
                    "$mode" "$status" >&2
                cat "$error_file" >&2
                exit 1
                ;;
        esac
    }

    unset BOILERPLATE_SANDBOX_NETWORK
    # The all-mode control proves that the client and local listener work.
    expect_reachable all 127.0.0.1 "$port"
    expect_blocked default 127.0.0.1 "$port"
    expect_blocked '' 127.0.0.1 "$port"

    if [ "$filtered_available" = true ]; then
        expect_reachable loopback 127.0.0.1 "$port"
        expect_reachable lan 127.0.0.1 "$port"
        expect_reachable public 127.0.0.1 "$port"
        public_resolv="$network_root/public-resolv.conf"
        private_resolv="$network_root/private-resolv.conf"
        printf 'nameserver 8.8.8.8\n' > "$public_resolv"
        printf 'nameserver 192.168.1.53\n' > "$private_resolv"
        ruleset() {
            local mode=$1
            local resolv=$2
            BOILERPLATE_SANDBOX_RESOLV_CONF="$resolv" \
                pasta --config-net --no-map-gw -t none -u none -4 -- \
                "$project_dir/sandbox-network.sh" "$mode" -- nft list ruleset \
                2>/dev/null
        }
        public_rules=$(ruleset public "$public_resolv")
        case "$public_rules" in
            *"ip daddr 8.8.8.8 udp dport 53 accept"*) ;;
            *)
                echo 'sandbox_test: public mode did not allow public resolver DNS' >&2
                exit 1
                ;;
        esac
        for reserved in 192.0.2.0/24 192.12.109.0/24 198.18.0.0/15 203.0.113.0/24 224.0.0.0/4; do
            case "$public_rules" in
                *"ip daddr $reserved drop"*) ;;
                *)
                    echo "sandbox_test: public mode did not block reserved range $reserved" >&2
                    exit 1
                    ;;
            esac
        done
        lan_public_rules=$(ruleset lan "$public_resolv")
        case "$lan_public_rules" in
            *"8.8.8.8"*)
                echo 'sandbox_test: lan mode allowed a public DNS resolver' >&2
                exit 1
                ;;
        esac
        lan_private_rules=$(ruleset lan "$private_resolv")
        case "$lan_private_rules" in
            *"ip daddr 192.168.1.53 udp dport 53 accept"*) ;;
            *)
                echo 'sandbox_test: lan mode did not allow a private resolver' >&2
                exit 1
                ;;
        esac
        if [ -n "$private_ip" ]; then
            expect_reachable all "$private_ip" "$port"
            expect_reachable lan "$private_ip" "$port"
            expect_blocked public "$private_ip" "$port"
        else
            echo 'sandbox_test: no usable private IPv4 address; skipped private listener checks' >&2
        fi
    else
        echo 'sandbox_test: pasta/nft unavailable; skipped filtered connectivity checks' >&2
    fi
)

printf 'sandbox_test: ok\n'
