#!/usr/bin/env bash
# SPDX-License-Identifier: AGPL-3.0-or-later
# Exact-version readiness against the registry index used for resolution.
#
# Background (#996): the ordered publisher waited a fixed 60s after every
# successful upload. Cargo's own publish already establishes upload
# completion, so the only remaining question before publishing a dependent is
# whether the exact package/version is resolvable from the same sparse index
# Cargo resolves. This helper answers that with injectable boundaries so
# tests stay deterministic:
#
#   CRATES_INDEX_BASE_URL  index root (default https://index.crates.io)
#   CURL_BIN               curl binary (default curl)
#   SLEEP_BIN              sleep binary (default sleep)
#
# Usage:
#   probe_package_version <package> <version>
#     exit 0  exact version is listed and not yanked
#     exit 1  reachable index, exact version not listed (absent, different
#             version, yanked version, or malformed entry) — readiness unconfirmed
#     exit 2  lookup/tool failure (index unreachable, curl missing/failed
#             for transport reasons) — readiness unknown. A crate's first
#             publish also looks like this: the index answers 404 until the
#             package exists.
#     On exit 0, INDEX_ENTRY holds the matching index line.
#   wait_for_version <package> <version> [max_attempts] [delay_seconds]
#     polls probe_package_version; exit 0 on first ready, exit 1 when the
#     bound expires (reports which package is blocked). Lookup failures are
#     retried within the same bound: one transient error must not strand a
#     half-published plan.
#   verify_published_checksum <package> <version> <crate-file>
#     compares the index checksum with a locally packaged .crate. Call it
#     after a successful probe or wait; exit 0 only on an exact match.
set -euo pipefail

CURL_BIN="${CURL_BIN:-curl}"
SLEEP_BIN="${SLEEP_BIN:-sleep}"
CRATES_INDEX_BASE_URL="${CRATES_INDEX_BASE_URL:-https://index.crates.io}"

index_path_for() {
  local name="$1"
  local len="${#name}"
  if [ "${len}" -le 0 ]; then
    return 1
  fi
  if [ "${len}" -eq 1 ]; then
    printf '1/%s' "${name}"
  elif [ "${len}" -eq 2 ]; then
    printf '2/%s' "${name}"
  elif [ "${len}" -eq 3 ]; then
    printf '3/%s' "${name:0:1}/${name}"
  else
    printf '%s/%s/%s' "${name:0:2}" "${name:2:2}" "${name}"
  fi
}

probe_package_version() {
  local package="$1"
  local version="$2"
  local path
  local body
  INDEX_ENTRY=""
  if ! path="$(index_path_for "${package}")"; then
    printf 'probe: refusing empty package name\n' >&2
    return 2
  fi
  if ! body="$("${CURL_BIN}" -sfL --max-time 30 "${CRATES_INDEX_BASE_URL}/${path}" 2>/dev/null)"; then
    printf 'probe: index lookup failed for %s\n' "${package}" >&2
    return 2
  fi
  if [ -z "${body}" ]; then
    printf 'probe: empty index entry for %s\n' "${package}" >&2
    return 1
  fi
  # Cargo cannot resolve a yanked version for a new dependency. Bind the
  # checksum to the same unique, available package/version row on resume.
  if INDEX_ENTRY="$(printf '%s\n' "${body}" | python3 -c '
import json
import sys

package, version = sys.argv[1:]
try:
    rows = [json.loads(line) for line in sys.stdin]
except ValueError:
    sys.exit(1)
matches = [row for row in rows if isinstance(row, dict)
           and row.get("name") == package and row.get("vers") == version]
if len(matches) != 1 or matches[0].get("yanked") is not False:
    sys.exit(1)
print(json.dumps(matches[0]))
' "${package}" "${version}")"; then
    return 0
  fi
  printf 'probe: %s@%s missing, yanked or invalid in index\n' "${package}" "${version}" >&2
  return 1
}

wait_for_version() {
  local package="$1"
  local version="$2"
  local max_attempts="${3:-12}"
  local delay_seconds="${4:-10}"
  local attempt=1
  local rc=0
  while [ "${attempt}" -le "${max_attempts}" ]; do
    # Capture the probe status via `||`: `$?` after an `if` compound would
    # read the compound's own (zero) status instead of the probe's, and a
    # bare failing call would trip `set -e`. Reset first so a later success
    # cannot inherit an earlier failure code.
    rc=0
    probe_package_version "${package}" "${version}" || rc=$?
    if [ "${rc}" -eq 0 ]; then
      echo "  ${package}@${version} resolvable (attempt ${attempt}/${max_attempts})"
      return 0
    fi
    if [ "${attempt}" -eq "${max_attempts}" ]; then
      break
    fi
    echo "  ${package}@${version} not yet resolvable (attempt ${attempt}/${max_attempts}); waiting ${delay_seconds}s"
    "${SLEEP_BIN}" "${delay_seconds}"
    attempt=$((attempt + 1))
  done
  echo "  FAILED: ${package}@${version} not resolvable after ${max_attempts} attempts; blocking dependent publish" >&2
  return 1
}

verify_published_checksum() {
  local package="$1"
  local version="$2"
  local crate_file="$3"
  local published
  local packaged
  published="$(printf '%s\n' "${INDEX_ENTRY:-}" | sed -n 's/.*"cksum"[[:space:]]*:[[:space:]]*"\([0-9a-f]\{64\}\)".*/\1/p')"
  if [ -z "${published}" ]; then
    echo "  FAILED: no index checksum for ${package}@${version}" >&2
    return 1
  fi
  if ! packaged="$(sha256sum < "${crate_file}")"; then
    echo "  FAILED: cannot hash ${crate_file}" >&2
    return 1
  fi
  packaged="${packaged%% *}"
  if [ "${published}" != "${packaged}" ]; then
    echo "  FAILED: ${package}@${version} on the registry (${published}) was not built from this source (${packaged})" >&2
    return 1
  fi
}
