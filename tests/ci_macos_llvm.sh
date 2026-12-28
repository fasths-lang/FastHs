#!/usr/bin/env bash
# Exercise macOS tool selection without changing the host toolchain.
set -euo pipefail
root="$(mktemp -d)"
trap 'rm -rf "$root"' EXIT
export GITHUB_PATH="$root/path"
brew() {
  case "$*" in
    "list llvm"|"install llvm") echo "$*" >> "$root/brew"; [[ "$1" = install ]] ;;
    "--prefix llvm") echo "$root/opt/llvm" ;;
    *) return 1 ;;
  esac
}
export -f brew
export root
if RUNNER_ARCH=X64 bash tools/ci_macos_llvm.sh 2>"$root/error"; then exit 1; fi
grep -q 'Unsupported macOS runner architecture X64' "$root/error"
test ! -e "$root/brew"
test ! -e "$GITHUB_PATH"

mkdir -p "$root/opt/llvm/bin"
for tool in clang opt llvm-objdump; do
  stub="$root/opt/llvm/bin/$tool"
  printf '%s\n' '#!/bin/sh' 'test "$1" = --version' > "$stub"
  chmod +x "$stub"
done
RUNNER_ARCH=ARM64 bash tools/ci_macos_llvm.sh
test "$(tail -1 "$root/brew")" = "install llvm"
test "$(cat "$GITHUB_PATH")" = "$root/opt/llvm/bin"
rm "$root/opt/llvm/bin/opt"
if RUNNER_ARCH=ARM64 bash tools/ci_macos_llvm.sh 2>/dev/null; then exit 1; fi
test "$(wc -l < "$GITHUB_PATH")" -eq 1

# Normal runs keep all supported platforms. A targeted manual run must
# schedule only Apple Silicon, including when documentation would pass.
python3 -I -B - <<'CHECK'
import json
from pathlib import Path
import re

workflows = Path(".github/workflows")
native = (workflows / "native.yml").read_text()
p0 = (workflows / "p0.yml").read_text()
assert "macos-15-intel" not in native + p0
assert "os: [macos-15, windows-2022]" in p0
assert "apple_silicon_only:" in native and "default: false" in native
assert "documentation:\n    if: ${{ !inputs.apple_silicon_only }}" in native
targets = re.search(r"""fromJSON\(inputs.apple_silicon_only && '([^']+)' \|\| '([^']+)'\)""", native)
assert targets and json.loads(targets[1]) == ["macos-15"]
assert json.loads(targets[2]) == ["ubuntu-24.04", "macos-15", "windows-2022"]
CHECK
