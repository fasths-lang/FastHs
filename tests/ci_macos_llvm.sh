#!/usr/bin/env bash
# Exercise both runner layouts without changing the host toolchain.
set -euo pipefail
root="$(mktemp -d)"
trap 'rm -rf "$root"' EXIT
export GITHUB_PATH="$root/path"
brew() {
  case "$*" in
    --prefix) echo "$root" ;;
    "list llvm"|"install llvm") echo "$*" >> "$root/brew"; [[ "$1" = install ]] ;;
    "--prefix llvm") echo "$root/opt/llvm" ;;
    *) return 1 ;;
  esac
}
for version in llvm@18 llvm; do
  mkdir -p "$root/opt/$version/bin"
  for tool in clang opt llvm-objdump; do
    stub="$root/opt/$version/bin/$tool"
    printf '%s\n' '#!/bin/sh' 'test "$1" = --version' > "$stub"
    chmod +x "$stub"
  done
done
(RUNNER_ARCH=X64; source tools/ci_macos_llvm.sh)
test ! -e "$root/brew"
test "$(cat "$GITHUB_PATH")" = "$root/opt/llvm@18/bin"
(RUNNER_ARCH=ARM64; source tools/ci_macos_llvm.sh)
test "$(tail -1 "$root/brew")" = "install llvm"
test "$(tail -1 "$GITHUB_PATH")" = "$root/opt/llvm/bin"
rm "$root/opt/llvm@18/bin/opt"
export -f brew
export root
if RUNNER_ARCH=X64 bash tools/ci_macos_llvm.sh 2>/dev/null; then exit 1; fi
test "$(wc -l < "$GITHUB_PATH")" -eq 2

# The hosted Intel runner needs more time to compile whole suites. The
# Apple Silicon, Linux and Windows budgets must remain unchanged.
python3 -I -B - <<'PY'
import os
from pathlib import Path
import runpy
import sys
from unittest.mock import patch

for runner, arch, stack, full in (("macOS", "X64", 900, 6000),
                                   ("macOS", "ARM64", 300, 1800),
                                   ("Windows", "X64", 300, 1800),
                                   ("Linux", "X64", 300, 1800)):
    with patch.dict(os.environ, RUNNER_OS=runner, RUNNER_ARCH=arch):
        for file, key, expected in (("tests/run.py", "STACK_SUITE_TIMEOUT", stack),
                                    ("qa/gate.py", "REGRESSION_TIMEOUT", full)):
            sys.path.insert(0, str(Path(file).resolve().parent))
            actual = runpy.run_path(file)[key]
            sys.path.pop(0)
            if actual != expected:
                raise AssertionError((runner, arch, file, expected, actual))
PY
