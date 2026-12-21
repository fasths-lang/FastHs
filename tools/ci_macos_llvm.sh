#!/usr/bin/env bash
# Both hosted CI jobs must select the same Clang, opt and disassembler.
set -euo pipefail
case "$RUNNER_ARCH" in
  X64)
    # Intel images include LLVM 18. Homebrew's current LLVM has no Intel
    # macOS bottle and installing it can spend the entire job building LLVM.
    bin="$(brew --prefix)/opt/llvm@18/bin"
    ;;
  ARM64)
    brew list llvm >/dev/null 2>&1 || brew install llvm
    bin="$(brew --prefix llvm)/bin"
    ;;
  *)
    echo "Unsupported macOS runner architecture $RUNNER_ARCH" >&2
    exit 1
    ;;
esac
for tool in clang opt llvm-objdump; do
  "$bin/$tool" --version
done
printf '%s\n' "$bin" >> "$GITHUB_PATH"
