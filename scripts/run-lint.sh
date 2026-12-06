#!/usr/bin/env bash
# @file scripts/run-lint.sh
# @brief Execute repository policy, format, shell, Python, config, doc, and type gates.
set -euo pipefail

# 1. Repository git policy enforcement
bash scripts/check-git-policy.sh

# 2. Code formatting & encoding verification
python3 scripts/format-code.py --check

# 3. Shell script static analysis (ShellCheck at strictest style level)
if command -v shellcheck >/dev/null 2>&1; then
    shellcheck --severity=style scripts/*.sh
    echo "[OK] ShellCheck (--severity=style) passed on scripts/*.sh."
fi

# 4. Python 100% doc coverage, strict typing, Ruff linting, & JSON/YAML validation
python3 scripts/check-python-quality.py

# 5. Self-hosted COBOL 100% documentation & strong-typing static linters
make doc-check
make type-check
