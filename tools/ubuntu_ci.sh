#!/usr/bin/env bash
# Each lane runs in its own disposable checkout.
set -euo pipefail
# Historical fixtures select the previous language explicitly.
export FASTHS_COMPAT_FLAGS="--allow-io --legacy-regions"
export PATH="/usr/lib/llvm-18/bin:$PATH"
case "$1" in
    docs)
        python3 -c 'import markdown_it, pygments; assert markdown_it.__version__ == "3.0.0" and pygments.__version__ == "2.17.2"'
        make test-ci
        python3 tools/render_guides.py --check
        python3 tests/test_preview_docs.py
        bash tests/ci_macos_llvm.sh
        python3 tests/test_playground.py Snapshot
        python3 bench/rattle/score.py bench/rattle/race-20261220/a.json --pair bench/rattle/race-20261220/b.json
        ;;
    native)
        make bootstrap-check test
        python3 -B qa/ad/test_loops.py -v
        sh tests/sanitize_parallel.sh
        python3 tests/check_series.py
        (ulimit -S -s 8192 && make test-kuda)
        RUNS=3 GHC='' BENCH_OUT=build/native-results.md python3 bench/run.py
        make z3-coverage-check
        ;;
    proof)
        export PATH="/usr/lib/llvm-19/bin:$PATH"
        test -x /usr/lib/llvm-19/bin/clang
        python3 qa/gate.py pr --seed 419 --out build/proof
        make test-design test-design-editor
        ;;
    performance)
        PERF_BASE=HEAD^ make perf
        ;;
    *)
        echo "Unknown Ubuntu check: $1" >&2
        exit 1
        ;;
esac
