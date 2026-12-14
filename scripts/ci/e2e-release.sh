#!/usr/bin/env bash
# SPDX-License-Identifier: AGPL-3.0-or-later
set -euo pipefail

# Run the cross-package E2E suite against the release CLI binary.
#
# PR CI provisions the debug CLI for speed. Release qualification must not
# silently inherit that choice: this script builds the release binary, points
# CARGO_BIN_EXE_copybook at it, and runs the same E2E tests.

repo_root="$(git rev-parse --show-toplevel)"
cd "$repo_root"

cargo build -p copybook-cli --release

exe="copybook"
case "$(uname -s 2>/dev/null || true)" in
  MINGW*|MSYS*|CYGWIN*) exe="copybook.exe" ;;
esac
if [ ! -x "target/release/$exe" ]; then
  echo "error: release CLI not found at target/release/$exe" >&2
  exit 1
fi

export CARGO_BIN_EXE_copybook="$repo_root/target/release/$exe"
echo "Running copybook-e2e against $CARGO_BIN_EXE_copybook"
cargo nextest run -p copybook-e2e "$@"
