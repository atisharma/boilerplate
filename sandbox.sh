#!/usr/bin/env bash
# Run one command with an attached project or isolated session workspace.
set -euo pipefail

session_dir="${1:?usage: sandbox.sh <session_dir> <workspace> [command...]}"
workspace="${2:?usage: sandbox.sh <session_dir> <workspace> [command...]}"
shift 2
project_dir="${BOILERPLATE_PROJECT_DIR:-}"
project_read_only="${BOILERPLATE_PROJECT_READ_ONLY:-false}"
project_read_only=$(
    printf '%s' "$project_read_only" \
        | tr '[:upper:]' '[:lower:]' \
        | sed 's/^[[:space:]]*//; s/[[:space:]]*$//'
)
case "$project_read_only" in
    true|1)
        project_read_only=true
        ;;
    false|0|"")
        project_read_only=false
        ;;
    *)
        echo "sandbox.sh: BOILERPLATE_PROJECT_READ_ONLY must be true, false, 1, or 0" >&2
        exit 1
        ;;
esac
network_mode=${BOILERPLATE_SANDBOX_NETWORK:-}
network_mode=$(
    printf '%s' "$network_mode" \
        | tr '[:upper:]' '[:lower:]' \
        | sed 's/^[[:space:]]*//; s/[[:space:]]*$//'
)
filtered=false
case "$network_mode" in
    ""|off|false|0|no)
        network_mode=off
        ;;
    on|true|1|yes|all)
        network_mode=all
        ;;
    loopback|loop)
        network_mode=loopback
        filtered=true
        ;;
    lan|private)
        network_mode=lan
        filtered=true
        ;;
    public|internet)
        network_mode=public
        filtered=true
        ;;
    *)
        printf 'sandbox.sh: invalid network policy "%s": expected off, loopback, lan, public, or all\n' \
            "$network_mode" >&2
        exit 1
        ;;
esac
script_dir=$(cd -- "$(dirname -- "${BASH_SOURCE[0]}")" && pwd)
helper="$script_dir/sandbox-network.sh"
if [ "$filtered" = true ]; then
    if ! command -v pasta >/dev/null 2>&1; then
        printf 'sandbox.sh: network policy %s requires pasta\n' "$network_mode" >&2
        exit 1
    fi
    if ! command -v nft >/dev/null 2>&1; then
        printf 'sandbox.sh: network policy %s requires nft\n' "$network_mode" >&2
        exit 1
    fi
    if [ ! -x "$helper" ]; then
        printf 'sandbox.sh: network policy %s requires executable %s\n' \
            "$network_mode" "$helper" >&2
        exit 1
    fi
fi
if [ ! -d "$session_dir" ]; then
    echo "sandbox.sh: session directory or workspace does not exist" >&2
    exit 1
fi
if [ -z "$project_dir" ] && [ ! -d "$workspace" ]; then
    echo "sandbox.sh: session directory or workspace does not exist" >&2
    exit 1
fi
if [ "$#" -eq 0 ]; then
    echo "sandbox.sh: no command supplied" >&2
    exit 2
fi
session_dir=$(realpath "$session_dir")
results_dir=""
if [ -n "${BOILERPLATE_RESULTS_DIR:-}" ]; then
    if [ ! -d "$BOILERPLATE_RESULTS_DIR" ]; then
        echo "sandbox.sh: results directory does not exist: $BOILERPLATE_RESULTS_DIR" >&2
        exit 1
    fi
    if ! results_dir=$(realpath "$BOILERPLATE_RESULTS_DIR"); then
        echo "sandbox.sh: could not canonicalize results directory" >&2
        exit 1
    fi
    if [ "$(dirname "$results_dir")" != "$session_dir" ] \
        || [[ "$(basename "$results_dir")" != *.results ]]; then
        echo "sandbox.sh: results directory must be a direct *.results child of the session directory" >&2
        exit 1
    fi
fi
home=/workspace
if [ -z "$project_dir" ]; then
    workspace=$(realpath "$workspace")
    if [ "$workspace" = / ] || [ "$(dirname "$workspace")" != "$session_dir" ] \
        || [[ "$(basename "$workspace")" != *.workspace ]]; then
        echo "sandbox.sh: workspace must be a direct *.workspace child of the session directory" >&2
        exit 1
    fi
else
    if [ ! -d "$project_dir" ]; then
        echo "sandbox.sh: project directory does not exist or is not a directory" >&2
        exit 1
    fi
    if ! project_dir=$(realpath "$project_dir"); then
        echo "sandbox.sh: could not canonicalize project directory" >&2
        exit 1
    fi
    if [ "$project_dir" = / ]; then
        echo "sandbox.sh: project directory must not be the filesystem root" >&2
        exit 1
    fi
    if [ "$project_dir" = "$session_dir" ]; then
        echo "sandbox.sh: session directory must be outside the attached project" >&2
        exit 1
    fi
    if [[ "$session_dir" == "$project_dir"/* ]]; then
        case "${BOILERPLATE_PROJECT_DEFAULT:-false}" in
            true|1)
                session_relative="${session_dir#"$project_dir"/}"
                ;;
            *)
                echo "sandbox.sh: session directory must be outside the attached project" >&2
                exit 1
                ;;
        esac
    fi
    if [ "$project_read_only" = true ]; then
        home=/tmp
    fi
fi

args=(bwrap --die-with-parent --unshare-all)
case "$network_mode" in
    off)
        args+=(--unshare-net)
        ;;
    all|loopback|lan|public)
        args+=(--share-net)
        ;;
esac
args+=(--clearenv)
mount_paths=""
append_mounts() {
    local mode="$1"
    local list="$2"
    local mount existing root
    [ -n "$list" ] || return 0
    while IFS= read -r mount; do
        [ -n "$mount" ] || continue
        if [ "$mount" = / ] || [ ! -e "$mount" ]; then
            echo "sandbox.sh: invalid sandbox mount: $mount" >&2
            exit 1
        fi
        mount=$(realpath "$mount")
        if [ "$mount" = / ]; then
            echo "sandbox.sh: invalid sandbox mount: /" >&2
            exit 1
        fi
        if [ ! -f "$mount" ] && [ ! -d "$mount" ]; then
            echo "sandbox.sh: sandbox mount must be a regular file or directory: $mount" >&2
            exit 1
        fi
        for root in /usr /bin /sbin /lib /lib64 /etc /proc /dev /tmp; do
            if [ "$mount" = "$root" ] \
                || [[ "$mount" == "$root"/* ]] \
                || [[ "$root" == "$mount"/* ]]; then
                echo "sandbox.sh: sandbox mount overlaps system mount: $mount" >&2
                exit 1
            fi
        done
        if [ -n "$project_dir" ] \
            && { [ "$mount" = "$project_dir" ] \
                 || [[ "$mount" == "$project_dir"/* ]] \
                 || [[ "$project_dir" == "$mount"/* ]]; }; then
            echo "sandbox.sh: sandbox mount overlaps the attached project" >&2
            exit 1
        fi
        if [ "$mount" = "$session_dir" ] \
            || [[ "$mount" == "$session_dir"/* ]] \
            || [[ "$session_dir" == "$mount"/* ]]; then
            echo "sandbox.sh: sandbox mount overlaps the session directory" >&2
            exit 1
        fi
        while IFS= read -r existing; do
            [ -n "$existing" ] || continue
            if [ "$mount" = "$existing" ] \
                || [[ "$mount" == "$existing"/* ]] \
                || [[ "$existing" == "$mount"/* ]]; then
                echo "sandbox.sh: sandbox mounts overlap: $mount" >&2
                exit 1
            fi
        done <<< "$mount_paths"
        mount_paths="${mount_paths}${mount_paths:+$'\n'}$mount"
        if [ "$mode" = ro ]; then
            args+=(--ro-bind "$mount" "$mount")
        else
            args+=(--bind "$mount" "$mount")
        fi
    done <<< "$list"
}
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
if [ -n "$results_dir" ]; then
    args+=(--ro-bind "$results_dir" /opt/boilerplate-results)
fi
if [ -n "$project_dir" ]; then
    if [ "$project_read_only" = true ]; then
        args+=(--ro-bind "$project_dir" /workspace)
    else
        args+=(--bind "$project_dir" /workspace)
    fi
    if [ -n "${session_relative:-}" ]; then
        args+=(--tmpfs "/workspace/$session_relative")
    fi
else
    args+=(--bind "$workspace" /workspace)
fi
if [ -n "${BOILERPLATE_DOCS_DIR:-}" ]; then
    if [ ! -d "$BOILERPLATE_DOCS_DIR" ]; then
        echo "sandbox.sh: documentation directory does not exist: $BOILERPLATE_DOCS_DIR" >&2
        exit 1
    fi
    docs_dir=$(realpath "$BOILERPLATE_DOCS_DIR") || exit 1
    if [ ! -f "$docs_dir/index.md" ]; then
        echo "sandbox.sh: documentation directory is missing index.md: $BOILERPLATE_DOCS_DIR" >&2
        exit 1
    fi
    args+=(--ro-bind "$docs_dir" /opt/boilerplate-docs)
fi
append_mounts ro "${BOILERPLATE_SANDBOX_READ_ONLY_MOUNTS:-}"
append_mounts rw "${BOILERPLATE_SANDBOX_READ_WRITE_MOUNTS:-}"
sandbox_path=/usr/bin:/bin
prepended=
if [ -n "${BOILERPLATE_SANDBOX_PATH_PREPEND:-}" ]; then
    while IFS= read -r prepend; do
        [ -n "$prepend" ] || continue
        prepended="${prepended}${prepended:+:}$prepend"
    done <<< "$BOILERPLATE_SANDBOX_PATH_PREPEND"
fi
if [ -n "$prepended" ]; then
    sandbox_path="$prepended:$sandbox_path"
fi
args+=(--chdir /workspace)
args+=(--setenv HOME "$home")
args+=(--setenv PATH "$sandbox_path")
args+=(--setenv LANG C.UTF-8)
args+=(-- "$@")
case "$network_mode" in
    loopback|lan|public)
        exec pasta --config-net --no-map-gw -t none -u none -4 -- \
            "$helper" "$network_mode" -- "${args[@]}"
        ;;
    *)
        exec "${args[@]}"
        ;;
esac
