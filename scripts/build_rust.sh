#!/usr/bin/env bash
set -euo pipefail

ROOT_DIR="$(cd "$(dirname "$0")/.." && pwd)"
cd "$ROOT_DIR"

echo "Building event_horizon_link (release)..."
cargo build --release

SYSTEM_ID="${WOLFRAM_SYSTEM_ID:-MacOSX-ARM64}"
LIB_DIR="$ROOT_DIR/EventHorizonLink/LibraryResources/$SYSTEM_ID"
mkdir -p "$LIB_DIR"

rm -f "$LIB_DIR/libevent_horizon_link.dylib"
cp "$ROOT_DIR/target/release/libevent_horizon_link.dylib" "$LIB_DIR/libevent_horizon_link.dylib"
codesign --force --sign - "$LIB_DIR/libevent_horizon_link.dylib" 2>/dev/null || true
echo "Installed: $LIB_DIR/libevent_horizon_link.dylib"
