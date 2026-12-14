#!/usr/bin/env bash
# SPDX-License-Identifier: AGPL-3.0-or-later
# One-shot bootstrap for local copybook-rs development.
# Installs the cargo subcommands referenced by the justfile so `just <recipe>`
# works out of the box after a fresh clone.
set -euo pipefail

# Prefer cargo.exe on Git Bash/Windows to avoid stale MSYS cargo binaries.
# Never under WSL: Windows interop exposes cargo.exe there, but the Windows
# binary mangles paths (\\wsl.localhost\...) and breaks incremental builds.
if [ -z "${WSL_DISTRO_NAME:-}" ] && ! grep -qi microsoft /proc/version 2>/dev/null && command -v cargo.exe >/dev/null 2>&1; then
  CARGO_BIN="cargo.exe"
else
  CARGO_BIN="cargo"
fi

# name -> crate name (kept separate in case they ever diverge)
TOOLS=(
  "cargo-nextest:cargo-nextest"
  "cargo-deny:cargo-deny"
  "cargo-watch:cargo-watch"
  "cargo-llvm-cov:cargo-llvm-cov"
  "cargo-mutants:cargo-mutants"
)

install_one() {
  local bin_name="$1" crate="$2"
  if command -v "$bin_name" >/dev/null 2>&1; then
    echo "==> $bin_name already installed, skipping"
    return
  fi
  echo "==> Installing $crate"
  if command -v cargo-binstall >/dev/null 2>&1; then
    "$CARGO_BIN" binstall --no-confirm "$crate"
  else
    "$CARGO_BIN" install --locked "$crate"
  fi
}

version_ge() {
  awk -v have="$1" -v need="$2" 'BEGIN {
    split(have, h, "."); split(need, n, ".");
    for (i = 1; i <= 3; i++) {
      if (h[i] + 0 > n[i] + 0) exit 0;
      if (h[i] + 0 < n[i] + 0) exit 1;
    }
    exit 0;
  }'
}

echo "==> copybook-rs dev environment setup"
for entry in "${TOOLS[@]}"; do
  install_one "${entry%%:*}" "${entry##*:}"
done

# `.config/nextest.toml` uses junit.report-skipped, added in nextest 0.9.143.
NEXTEST_MIN="0.9.143"
if command -v cargo-nextest >/dev/null 2>&1; then
  NEXTEST_HAVE="$("$CARGO_BIN" nextest --version | awk '{print $2}')"
  if ! version_ge "$NEXTEST_HAVE" "$NEXTEST_MIN"; then
    echo "==> cargo-nextest $NEXTEST_HAVE is older than $NEXTEST_MIN; installing 0.9.152"
    if command -v cargo-binstall >/dev/null 2>&1; then
      "$CARGO_BIN" binstall --no-confirm --force --version 0.9.152 cargo-nextest
    else
      "$CARGO_BIN" install --locked --force --version 0.9.152 cargo-nextest
    fi
  fi
fi

if ! command -v just >/dev/null 2>&1; then
  echo "NOTE: 'just' is not installed. Install it from https://github.com/casey/just"
  echo "      or run: cargo install just"
fi

echo "==> Done. Try 'just ci-quick' to validate your setup."
