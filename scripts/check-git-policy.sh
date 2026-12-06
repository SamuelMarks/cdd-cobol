#!/usr/bin/env bash
# @file scripts/check-git-policy.sh
# @brief Enforce repository git policy prohibiting remote push references.
set -euo pipefail

PATTERN="git"" push"
if grep -rn --exclude=check-git-policy.sh "$PATTERN" Makefile scripts/ tools/ src/ 2>/dev/null | grep -v "Strictly prohibits"; then
    echo "ERROR: prohibited remote push reference found!" >&2
    exit 1
fi
echo "[OK] Git policy verified (push strictly prohibited)."
