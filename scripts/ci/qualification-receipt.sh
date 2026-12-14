#!/usr/bin/env bash
# SPDX-License-Identifier: AGPL-3.0-or-later
set -euo pipefail

# Produce the canonical full-workspace qualification receipt.
#
# Why this script exists
# ----------------------
# nextest writes target/nextest/ci/junit.xml for every `--profile ci` run,
# including narrow diagnostic runs such as `cargo nextest run -p copybook-error
# --profile ci`. Those runs overwrite the full-suite receipt. This script runs
# the canonical scope once and archives the result under
# target/qualification/junit.xml, which `xtask docs sync-tests` /
# `verify-tests` read first and validate against the current workspace test
# inventory.
#
# Usage:
#   scripts/ci/qualification-receipt.sh            # run the canonical suite
#   scripts/ci/qualification-receipt.sh --archive  # archive an existing run
#
# No extra arguments are accepted: a partial scope must not produce the
# qualification receipt.

repo_root="$(git rev-parse --show-toplevel)"
cd "$repo_root"

receipt_dir="target/qualification"
mkdir -p "$receipt_dir"

archive_inventory() {
  cargo nextest list \
    --workspace \
    --exclude copybook-bench \
    --exclude copybook-bdd \
    --profile ci \
    --message-format json \
    > "$receipt_dir/inventory.json"
}

if [ "${1:-}" = "--archive" ]; then
  if [ "$#" -ne 1 ]; then
    echo "error: --archive takes no additional arguments" >&2
    exit 2
  fi
  if [ ! -f target/nextest/ci/junit.xml ]; then
    echo "error: target/nextest/ci/junit.xml does not exist; run the full suite first" >&2
    exit 2
  fi
  cp -p target/nextest/ci/junit.xml "$receipt_dir/junit.xml"
  archive_inventory
  echo "Archived existing qualification receipt: $receipt_dir/junit.xml"
  exit 0
fi

if [ "$#" -ne 0 ]; then
  echo "error: qualification receipt is full-workspace only; extra arguments are not accepted" >&2
  echo "usage: scripts/ci/qualification-receipt.sh [--archive]" >&2
  exit 2
fi

# Cross-package E2E locates the CLI through CARGO_BIN_EXE at runtime.
cargo build -p copybook-cli --bin copybook
exe="copybook"
case "$(uname -s 2>/dev/null || true)" in
  MINGW*|MSYS*|CYGWIN*) exe="copybook.exe" ;;
esac
export CARGO_BIN_EXE_copybook="$repo_root/target/debug/$exe"

cargo nextest run \
  --workspace \
  --exclude copybook-bench \
  --exclude copybook-bdd \
  --profile ci \
  --failure-output=immediate \
  --status-level=all \
  2>&1 | tee "$receipt_dir/nextest.log"

cp -p target/nextest/ci/junit.xml "$receipt_dir/junit.xml"
archive_inventory

skipped="$(grep -c '<skipped' "$receipt_dir/junit.xml" || true)"
if [ "$skipped" -eq 0 ]; then
  echo "warning: receipt contains no <skipped> entries; check junit.report-skipped and the nextest version" >&2
fi

echo "Archived qualification receipt: $receipt_dir/junit.xml (skipped testcases: $skipped)"
