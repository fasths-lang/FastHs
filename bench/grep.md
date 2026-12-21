# Byte-oriented grep comparison

Build the compiler and test matching semantics before measuring a peer. On Linux provide musl and a separately built `bgrep` at the path below. The [driver](grep.py) checks matches and counts on empty lines, binary input and multi-byte data.

~~~sh
make bin/fhs rt/fastrt.o rt/parallel.o
python3 bench/grep.py --libc musl --self-test
python3 bench/grep.py --libc musl --bgrep bench/build/grep/bgrep --check-only
python3 bench/grep.py --libc musl --bgrep bench/build/grep/bgrep --rev HEAD --mib 64 --warmups 2 --runs 24
~~~

The corpus comes from the committed `lib` and `src` trees. Use `--rev` to pin the same public commit across comparisons. This produces a new measurement with different inputs from the historical December report.

Record the exact peer revision, libc, file sizes, cache state and resident memory. Treat `--max-ratio` and `--max-rss-kib` as machine-specific gates.
