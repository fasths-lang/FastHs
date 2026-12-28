#!/usr/bin/env bash
# Both macOS workflows use one Homebrew toolchain on Apple Silicon.
set -euo pipefail
if [[ "$RUNNER_ARCH" != ARM64 ]]; then
  echo "Unsupported macOS runner architecture $RUNNER_ARCH" >&2
  exit 1
fi
brew list llvm >/dev/null 2>&1 || brew install llvm
bin="$(brew --prefix llvm)/bin"
for tool in clang opt llvm-objdump; do
  "$bin/$tool" --version
done
printf '%s\n' "$bin" >> "$GITHUB_PATH"
