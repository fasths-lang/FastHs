#!/usr/bin/env bash
# Arguments: output of build_rattle.py, output of build_local.py, a fresh report directory.
set -euo pipefail
here=$(cd "$(dirname "$0")" && pwd)
rattle=$(realpath "$1")
local_build=$(realpath "$2")
mkdir "$3"
result=$(realpath "$3")
mkdir "$result/bin" "$result/samples"
cmp "$local_build/main.rs" "$rattle/main.rs"
cp "$rattle"/{kernels,compress,decompress}.proved "$result/bin/"
cp "$local_build"/{fhs,fzlib,fzlib1,variants,rust,rust-release} "$result/bin/"
cp "$here/run.py" "$result/bin/"
cp "$local_build/local-build.json" "$rattle/rattle-build.json" "$result/"
for seed in 20261219 20261220 20261221; do
  timeout 300 bwrap --die-with-parent --unshare-all --new-session --cap-drop ALL \
    --clearenv --setenv PATH /usr/bin:/bin --setenv LC_ALL C.UTF-8 --setenv HOME /tmp \
    --ro-bind /usr /usr --symlink usr/lib /lib --symlink usr/lib64 /lib64 --symlink usr/bin /bin \
    --dev /dev --proc /proc --tmpfs /tmp --ro-bind "$result/bin" /w \
    --bind "$result/samples" /report --chdir /w \
    python3 run.py --seed "$seed" --out "/report/$seed.json"
done
