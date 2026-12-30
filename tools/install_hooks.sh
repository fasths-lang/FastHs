#!/usr/bin/env bash
# Keep the existing identity checks, including hooks outside .git/hooks.
set -euo pipefail
cd "$(git rev-parse --show-toplevel)"
previous=$(git rev-parse --path-format=absolute --git-path hooks)
directory="$(git rev-parse --path-format=absolute --git-common-dir)/fasths-hooks"
if [[ "$previous" == "$directory" ]]; then
    test -x "$directory/pre-commit"
    echo "FastHs pre-commit checks already installed."
    exit 0
fi
mkdir "$directory"
for hook in "$previous"/*; do
    [[ -f "$hook" && -x "$hook" && "$hook" != *.sample ]] || continue
    name=$(basename "$hook")
    if [[ "$name" == pre-commit ]]; then name=before-commit; fi
    ln -s "$hook" "$directory/$name"
done
cat > "$directory/pre-commit" <<'HOOK'
#!/usr/bin/env bash
set -euo pipefail
prior="$(dirname "$0")/before-commit"
if [[ -x "$prior" ]]; then "$prior" "$@"; fi
git show :tools/local_ci.py | python3 -IB -
HOOK
chmod +x "$directory/pre-commit"
git config --local core.hooksPath "$directory"
echo "FastHs pre-commit checks installed in $directory"
