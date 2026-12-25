#!/usr/bin/env bash
# SPDX-License-Identifier: AGPL-3.0-or-later
#
# Usage: package_binaries.sh <version> <target-triple> <bindir>
# Emit a native archive (Windows ZIP or Unix tar.gz) and a .sha256 file.
set -euo pipefail
if [ "$#" -ne 3 ]; then
  echo "usage: package_binaries.sh <version> <target-triple> <bindir>" >&2
  exit 1
fi
exec python3 "$(dirname "${BASH_SOURCE[0]}")/release_assets.py" package \
  --version "$1" --triple "$2" --bindir "$3"
