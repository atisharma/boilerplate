#!/usr/bin/env bash
# Run one command with an attached project or isolated session workspace.
set -euo pipefail

session_dir="${1:?usage: sandbox.sh <session_dir> <workspace> [command...]}"
workspace="${2:?usage: sandbox.sh <session_dir> <workspace> [command...]}"
shift 2
project_dir="${OCAML_AGENT_PROJECT_DIR:-}"
project_read_only="${OCAML_AGENT_PROJECT_READ_ONLY:-false}"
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
        echo "sandbox.sh: OCAML_AGENT_PROJECT_READ_ONLY must be true, false, 1, or 0" >&2
        exit 1
        ;;
esac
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
        case "${OCAML_AGENT_PROJECT_DEFAULT:-false}" in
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

args=(bwrap --die-with-parent --unshare-all --unshare-net --clearenv)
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
append_mounts ro "${OCAML_AGENT_SANDBOX_READ_ONLY_MOUNTS:-}"
append_mounts rw "${OCAML_AGENT_SANDBOX_READ_WRITE_MOUNTS:-}"
sandbox_path=/usr/bin:/bin
prepended=
if [ -n "${OCAML_AGENT_SANDBOX_PATH_PREPEND:-}" ]; then
    while IFS= read -r prepend; do
        [ -n "$prepend" ] || continue
        prepended="${prepended}${prepended:+:}$prepend"
    done <<< "$OCAML_AGENT_SANDBOX_PATH_PREPEND"
fi
if [ -n "$prepended" ]; then
    sandbox_path="$prepended:$sandbox_path"
fi
args+=(--chdir /workspace)
args+=(--setenv HOME "$home")
args+=(--setenv PATH "$sandbox_path")
args+=(--setenv LANG C.UTF-8)
args+=(-- "$@")
exec "${args[@]}"
