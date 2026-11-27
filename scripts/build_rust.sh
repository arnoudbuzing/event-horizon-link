#!/usr/bin/env bash
set -euo pipefail

ROOT_DIR="$(cd "$(dirname "$0")/.." && pwd)"
cd "$ROOT_DIR"

echo "Building event_horizon_link (MacOSX-ARM64 release)..."
cargo build --release

MAC_DIR="$ROOT_DIR/EventHorizonLink/LibraryResources/MacOSX-ARM64"
mkdir -p "$MAC_DIR"
rm -f "$MAC_DIR/libevent_horizon_link.dylib"
cp "$ROOT_DIR/target/release/libevent_horizon_link.dylib" "$MAC_DIR/libevent_horizon_link.dylib"
codesign --force --sign - "$MAC_DIR/libevent_horizon_link.dylib" 2>/dev/null || true
echo "Installed: $MAC_DIR/libevent_horizon_link.dylib"

if [[ "${1:-}" == "--all" ]]; then
  echo "Cross-compiling Linux-x86-64 (glibc 2.28)..."
  cargo zigbuild --release --target x86_64-unknown-linux-gnu.2.28
  LIN_DIR="$ROOT_DIR/EventHorizonLink/LibraryResources/Linux-x86-64"
  mkdir -p "$LIN_DIR"
  cp "$ROOT_DIR/target/x86_64-unknown-linux-gnu/release/libevent_horizon_link.so" "$LIN_DIR/libevent_horizon_link.so"
  echo "Installed: $LIN_DIR/libevent_horizon_link.so"

  echo "Cross-compiling Windows-x86-64..."
  cargo zigbuild --release --target x86_64-pc-windows-gnu
  WIN_DIR="$ROOT_DIR/EventHorizonLink/LibraryResources/Windows-x86-64"
  mkdir -p "$WIN_DIR"
  cp "$ROOT_DIR/target/x86_64-pc-windows-gnu/release/event_horizon_link.dll" "$WIN_DIR/event_horizon_link.dll"
  echo "Installed: $WIN_DIR/event_horizon_link.dll"
fi
