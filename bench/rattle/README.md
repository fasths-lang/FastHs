# Rattle comparison

Read the [two-run summary](REPORT.md) alongside the [scoring implementation](score.py). It reports the small and large inputs separately, including the workloads where each program lost. The original [baseline](results.json) and later runs have separate identities.

For a fresh study, choose a clean output directory and provide an independent Rattle source tree and compiler. Review [the measurement script](measure.sh) for CPU requirements. Run these commands from the FastHs root.

~~~sh
work=$(mktemp -d)
python3 bench/rattle/build_rattle.py "$RATTLE_SRC" "$RATTLE_BIN" "$work/rattle" --rebuilds 5
python3 bench/rattle/build_local.py "$PWD" "$work/local" --rebuilds 5
bash bench/rattle/measure.sh "$work/rattle" "$work/local" "$work/report"
python3 -B bench/rattle/summarize.py "$work/report" --archive "$work/results.json"
~~~

An independent pair needs two fresh measurements. The scorer rejects overlapping samples. Keep the [GPU comparison](gpu_score.py) separate.
