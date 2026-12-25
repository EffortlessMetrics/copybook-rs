#!/usr/bin/env bash
# SPDX-License-Identifier: AGPL-3.0-or-later
set -euo pipefail

# Pre-publication packaging check for the xtask publish plan.
#
# `cargo publish --dry-run` cannot succeed before the plan's `=0.9.0` pins
# exist on crates.io. This script instead packages each plan crate with
# `[patch.crates-io]` overrides pointing at the workspace siblings, which
# proves manifest resolution and tarball creation without a registry.
#
# Usage:
#   scripts/ci/package-plan.sh                 # hygiene + package closure
#   scripts/ci/package-plan.sh --hygiene-only  # fast file-list check
#   scripts/ci/package-plan.sh --install-cli   # also install the packaged CLI

repo_root="$(git rev-parse --show-toplevel)"
cd "$repo_root"

mode="package"
case "${1:-}" in
  "") ;;
  --hygiene-only) mode="hygiene" ;;
  --install-cli) mode="install" ;;
  *)
    echo "error: unknown argument '${1}'" >&2
    echo "usage: scripts/ci/package-plan.sh [--hygiene-only|--install-cli]" >&2
    exit 2
    ;;
esac
if [ "$#" -gt 1 ]; then
  echo "error: at most one mode argument is accepted" >&2
  exit 2
fi

PYTHON="${PYTHON:-python3}"
if ! command -v "$PYTHON" >/dev/null 2>&1; then
  PYTHON="python"
fi
if ! command -v "$PYTHON" >/dev/null 2>&1; then
  echo "error: python3/python is required to read the publish plan" >&2
  exit 2
fi

work_dir="$(mktemp -d "${TMPDIR:-/tmp}/copybook-package-plan.XXXXXX")"
trap 'rm -rf "$work_dir"' EXIT

plan_json="$work_dir/plan.json"
cargo run --locked -p xtask -- publish plan --format json > "$plan_json"

target_dir_file="$work_dir/target-dir"
rows=()
while IFS= read -r row; do rows+=("$row"); done < <("$PYTHON" - "$plan_json" "$target_dir_file" <<'PY'
import json
import subprocess
import sys
from pathlib import Path

# Rows go to bash and into TOML strings: keep LF endings and forward slashes
# on Windows too.
sys.stdout.reconfigure(newline="\n")
with open(sys.argv[1], encoding="utf-8") as handle:
    plan = json.load(handle)
metadata = json.loads(
    subprocess.check_output(
        ["cargo", "metadata", "--locked", "--format-version", "1", "--no-deps"], text=True
    )
)
with open(sys.argv[2], "w", encoding="utf-8") as handle:
    handle.write(Path(metadata["target_directory"]).as_posix())
dirs = {
    package["name"]: Path(package["manifest_path"]).parent.as_posix()
    for package in metadata["packages"]
}
for entry in plan:
    name = entry["package"]
    print(f"{name}\t{dirs[name]}")
PY
)
target_dir="$(cat "$target_dir_file")"

if [ "${#rows[@]}" -eq 0 ]; then
  echo "error: publish plan is empty" >&2
  exit 1
fi

names=()
dirs_by_name=()
for row in "${rows[@]}"; do
  IFS=$'\t' read -r name dir <<< "$row"
  names+=("$name")
  dirs_by_name+=("$dir")
done

patch_args_for() {
  local skip="$1"
  local args=()
  local i
  for i in "${!names[@]}"; do
    if [ "${names[$i]}" != "$skip" ]; then
      args+=(--config "patch.crates-io.${names[$i]}.path=\"${dirs_by_name[$i]}\"")
    fi
  done
  printf '%s\n' "${args[@]}"
}

echo "=== Plan hygiene (${#names[@]} crates) ==="
for name in "${names[@]}"; do
  if ! files="$(cargo package --locked -p "$name" --list --allow-dirty)"; then
    echo "error: cargo package --list failed for $name" >&2
    exit 1
  fi
  files="${files//\\//}"
  if printf '%s\n' "$files" | grep -E '(^|/)(tests|fixtures|target)/|(^|/)\.env($|\.)'; then
    echo "error: $name would publish workspace-only payload above" >&2
    exit 1
  fi
  echo "  $name: package file list OK"
done

if [ "$mode" = "hygiene" ]; then
  echo "Package hygiene check passed."
  exit 0
fi

# No --locked here: the [patch] overrides change resolution by design. The
# real upload runs `cargo publish --locked` without overrides.
echo "=== Package closure (${#names[@]} crates) ==="
for name in "${names[@]}"; do
  patches=()
  while IFS= read -r arg; do patches+=("$arg"); done < <(patch_args_for "$name")
  echo "  packaging $name"
  cargo package -p "$name" --no-verify --allow-dirty "${patches[@]}"
done

if [ "$mode" = "install" ]; then
  echo "=== Install packaged CLI ==="
  cli_version="$("$PYTHON" - "$plan_json" <<'PY'
import json
import sys

with open(sys.argv[1], encoding="utf-8") as handle:
    plan = json.load(handle)
for entry in plan:
    if entry["package"] == "copybook-cli":
        print(entry["version"])
        break
else:
    raise SystemExit("copybook-cli missing from publish plan")
PY
)"
  install_dir="$work_dir/extracted"
  mkdir -p "$install_dir"
  crate_archive="$target_dir/package/copybook-cli-${cli_version}.crate"
  if [ ! -f "$crate_archive" ]; then
    echo "error: packaged CLI archive not found at $crate_archive" >&2
    exit 1
  fi
  # Read from stdin: GNU tar takes a "C:/..." archive name for a remote host.
  tar -xzf - -C "$install_dir" < "$crate_archive"
  patches=()
  while IFS= read -r arg; do patches+=("$arg"); done < <(patch_args_for "copybook-cli")
  cargo install \
    --path "$install_dir/copybook-cli-${cli_version}" \
    --root "$work_dir/install" \
    --debug \
    "${patches[@]}"
  installed="$work_dir/install/bin/copybook"
  [ -x "$installed" ] || installed="${installed}.exe"
  "$installed" --version
  "$installed" explain CBKE501 --format json >/dev/null
  echo "Packaged CLI installed and executed successfully."
fi

echo "Package plan check passed for ${#names[@]} crates."
