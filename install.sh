#!/usr/bin/env bash
# Install boilerplate binary, sandbox wrapper, and documentation.
# Usage: ./install.sh [PREFIX]
# Default PREFIX is ~/.local
#
# Build the binary first as your own user:
#   dune build @all
# Then install (with su for a root-owned prefix):
#   su -c './install.sh /usr/local'
set -euo pipefail

PREFIX="${1:-$HOME/.local}"
BIN_DIR="$PREFIX/bin"
SHARE_DIR="$PREFIX/share/boilerplate"
CONFIG_DIR="$PREFIX/etc/boilerplate"

REPO_ROOT="$(cd "$(dirname "$0")" && pwd)"

BINARY="$REPO_ROOT/_build/default/bin/main.exe"
WRAPPER="$REPO_ROOT/sandbox.sh"
NETWORK_WRAPPER="$REPO_ROOT/sandbox-network.sh"

if [ ! -f "$BINARY" ]; then
    echo "Error: binary not found at $BINARY" >&2
    echo "Build it first: dune build @all" >&2
    exit 1
fi

if [ ! -f "$WRAPPER" ]; then
    echo "Error: sandbox wrapper not found at $WRAPPER" >&2
    exit 1
fi

if [ ! -f "$NETWORK_WRAPPER" ]; then
    echo "Error: network wrapper not found at $NETWORK_WRAPPER" >&2
    exit 1
fi

echo "Installing to $PREFIX"

# Create directories
install -d "$BIN_DIR" "$SHARE_DIR/docs" "$CONFIG_DIR"

# Install binary and wrappers
install -m 0755 "$BINARY" "$BIN_DIR/boilerplate"
install -m 0755 "$WRAPPER" "$BIN_DIR/sandbox.sh"
install -m 0755 "$NETWORK_WRAPPER" "$BIN_DIR/sandbox-network.sh"

# Install documentation
cp -a "$REPO_ROOT/docs/." "$SHARE_DIR/docs/"

# Write config file
cat > "$CONFIG_DIR/config.toml" << EOF
[agent]
docs_dir = "$SHARE_DIR/docs"

[sandbox]
wrapper = "$BIN_DIR/sandbox.sh"
EOF

echo "Installed:"
echo "  Binary:      $BIN_DIR/boilerplate"
echo "  Wrapper:     $BIN_DIR/sandbox.sh"
echo "  Net wrapper: $BIN_DIR/sandbox-network.sh"
echo "  Docs:        $SHARE_DIR/docs"
echo "  Config:      $CONFIG_DIR/config.toml"
echo ""
echo "Add $BIN_DIR to your PATH and set BOILERPLATE_CONFIG=$CONFIG_DIR/config.toml"
