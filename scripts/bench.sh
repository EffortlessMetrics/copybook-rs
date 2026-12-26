#!/usr/bin/env bash
# SPDX-License-Identifier: AGPL-3.0-or-later
set -euo pipefail

# The PR and weekly jobs must read the same validated Criterion samples.
# Pin the CI build target even when a caller has a local TARGET_CPU override.
export TARGET_CPU=x86-64-v3 BUILD_PROFILE=release
exec bash scripts/bench-enhanced.sh
