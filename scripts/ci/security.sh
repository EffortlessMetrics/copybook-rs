#!/usr/bin/env bash
# SPDX-License-Identifier: AGPL-3.0-or-later
set -euo pipefail

# Prefer cargo.exe on Git Bash/Windows to avoid stale MSYS cargo binaries.
# Never under WSL: Windows interop exposes cargo.exe there, but the Windows
# binary mangles paths (\\wsl.localhost\...) and breaks incremental builds.
if [ -z "${WSL_DISTRO_NAME:-}" ] && ! grep -qi microsoft /proc/version 2>/dev/null && command -v cargo.exe >/dev/null 2>&1; then
  CARGO_BIN="cargo.exe"
else
  CARGO_BIN="cargo"
fi

echo "==> Running cargo deny check"
# cargo-deny is fast and should gate all PRs. It initializes the shared
# advisory database under ~/.cargo/advisory-db.
"$CARGO_BIN" deny check

# cargo-audit is networky: run only when Cargo.lock changes or on schedule.
# Give it its own advisory database so it cannot fail because cargo-deny has
# already populated the shared default database (RUSTSEC advisory db format
# collision). This mirrors the full CI security job.
if [[ -n "${BASE_SHA:-}" && -n "${HEAD_SHA:-}" ]]; then
  if git diff --name-only "${BASE_SHA}...${HEAD_SHA}" 2>/dev/null | grep -q '^Cargo\.lock$'; then
    echo "==> Cargo.lock changed, running cargo audit"
    "$CARGO_BIN" install --locked cargo-audit >/dev/null 2>&1 || true
    "$CARGO_BIN" audit --db ~/.cargo/advisory-dbs
  else
    echo "==> Cargo.lock unchanged - skipping cargo-audit (policy)"
  fi
else
  echo "==> No base/head SHA available - skipping cargo-audit (policy)"
fi

echo "✅ Security gates passed"
