#!/usr/bin/env bash
# Uninstall boilerplate binary, sandbox wrapper, and documentation.
# Usage: ./uninstall.sh [PREFIX]
# Default PREFIX is ~/.local
set -euo pipefail

PREFIX="${1:-$HOME/.local}"
BIN_DIR="$PREFIX/bin"
SHARE_DIR="$PREFIX/share/boilerplate"
CONFIG_DIR="$PREFIX/etc/boilerplate"

echo "Uninstalling from $PREFIX"

# Remove binary and wrappers
rm -f "$BIN_DIR/boilerplate"
rm -f "$BIN_DIR/sandbox.sh"
rm -f "$BIN_DIR/sandbox-network.sh"

# Remove documentation
rm -rf "$SHARE_DIR"

# Remove config
rm -rf "$CONFIG_DIR"

# Remove empty parent directories if they're now empty
rmdir "$SHARE_DIR" 2>/dev/null || true
rmdir "$CONFIG_DIR" 2>/dev/null || true

echo "Uninstalled from $PREFIX"
