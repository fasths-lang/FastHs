#!/usr/bin/env python3
"""Regenerate the standalone report for the archived WSL run on 2026-12-17."""
from html import escape
import json
from summarize import RESULTS, summarize

TITLES = {
    "bench.b": ("Brainfuck · bench.b", "Silent mode, Fletcher-16 checksum 23280"),
    "mandel.b": ("Brainfuck · mandel.b", "Silent mode, Fletcher-16 checksum 11962"),
    "matmul": ("Matrix product", "1500 × 1500 doubles, full product, center check"),
    "primes": ("Prime prefixes", "Atkin sieve to 5,000,000, trie lookup of 32338 and nine checked results"),
    "base64": ("Base64", "128 KiB × 8192, total encode and decode time"),
    "json": ("JSON mean", "115,077,073 bytes, 524,288 records, three verified means"),
}

NOTES = {
    "bench.b": "FastHs includes construction of the jump table and uses a fixed 30,000-cell tape. The upstream interpreter uses recursion and a dynamic tape. Both inputs stay in bounds.",
    "mandel.b": "The interpreter is the same for both inputs. Its rank changes with the program.",
    "matmul": "FastHs, C and plain Rust transpose the matrix before each series of dot products. C++ uses Eigen and a second Rust variant uses ndarray.",
    "primes": "There is no upstream C version. FastHs uses a persistent Data.Trie. Check memory during construction.",
    "base64": "The aklomp C library uses SIMD. Clang optimized away work in the scalar C encoder. The affected sample is retained only in the raw data and CSV.",
    "json": "FastHs parses objects one at a time with Data.Aeson. Building a full DOM hit the recursion guard at 256, 4096 and 12793. The libraries differ in parsing and field retention.",
}

HEAD = """<!doctype html>
<html lang="en"><meta charset="utf-8"><meta name="viewport" content="width=device-width, initial-scale=1">
<title>Six FastHs workloads on WSL2</title>
<style>
*{box-sizing:border-box}body{margin:0;background:#f4f6f7;color:#172739;font:15px/1.65 system-ui,sans-serif}
main{max-width:1040px;margin:auto;padding:32px 18px 70px}
h1,h2,p{margin:0}h1{font-size:clamp(26px,5vw,40px);letter-spacing:-.04em}h2{font-size:21px}
small,p{color:#4d6377}small{font-weight:650;letter-spacing:.04em}a{color:#07576a}
article,footer{margin:18px 0;background:white;border:1px solid #dde6e9;border-radius:14px;padding:22px}
header p{margin:8px 0}footer p{margin:10px 0}nav{position:sticky;top:0;background:#f4f6f7;padding:12px 0;z-index:1}
nav label{display:inline-block;font-weight:600;cursor:pointer;border-radius:8px;padding:8px 14px;margin-right:4px}
input{position:absolute;opacity:0}.panel{display:none}
#time:checked~nav [for=time],#rss:checked~nav [for=rss],#wall:checked~nav [for=wall]{background:#14394a;color:white}
#time:focus-visible~nav [for=time],#rss:focus-visible~nav [for=rss],#wall:focus-visible~nav [for=wall]{outline:3px solid #ca6412}
#time:checked~.time,#rss:checked~.rss,#wall:checked~.wall{display:block}
.row{display:grid;grid-template-columns:240px 1fr 130px 110px 114px;align-items:center;
gap:12px;text-align:right;font-variant-numeric:tabular-nums;padding:7px 0;border-bottom:1px solid #eef2f4}
.row span:first-child{text-align:left}.row.h{font-size:12px;color:#536679;margin-top:12px}
.row i{display:block;background:#95aeca;border-radius:4px;height:10px;min-width:1px}
.f{color:#006e65;font-weight:700}.f i{background:#008679}aside{margin-top:14px;color:#466175;font-size:14px}
@media(max-width:740px){.row{grid-template-columns:minmax(96px,1fr) 62px 58px 63px;gap:6px;font-size:12px}
.row span:nth-child(2){display:none}article,footer{padding:14px}nav label{padding:8px;font-size:13px}
.row.h{font-size:11px}}
@media print{article{break-inside:avoid}nav{display:none}body{background:white}}
</style><main><header><small>WSL2 / 2026-12-17 / INTEL CORE i7-13700</small>
<h1>FastHs, C, C++ and Rust</h1>
<p>FastHs 0.3.0-rc.4 · logical CPU 2 · one thread · one warm-up and five measured rounds</p>
<p>Each implementation starts in a fresh process. Lower medians rank first. Bars scale independently per workload. Ratios above one mean FastHs used more time or memory than that row.</p>
</header>
<input type="radio" id="time" name="metric" checked><input type="radio" id="rss" name="metric"><input type="radio" id="wall" name="metric">
<nav><label for="time">Kernel time</label><label for="rss">Sampled peak RSS</label><label for="wall">Wall time</label></nav>"""


def panel(rows, ident, metric, note):
    memory = ident == "rss"
    detail = {"time": ("mad_s", "MAD"), "rss": ("rss_start_mib", "Initial MiB"),
              "wall": ("median_s", "Kernel seconds")}[ident]
    unit = "MiB" if memory else "s"
    precision = 1 if memory else 4
    yield f'<div class="panel {ident}"><p>{note}</p>'
    for case, (title, desc) in TITLES.items():
        group = sorted([r for r in rows if r["case"] == case and r["status"] == "ok"],
                       key=lambda r: r[metric])
        ref = next(r[metric] for r in group if r["name"].endswith("-hs"))
        yield f'<article><h2>{title}</h2><p>{desc}</p>'
        yield (f'<div class="row h"><span>Program</span><span></span><span>Median {unit}</span>'
               f'<span>{detail[1]}</span><span>FastHs / peer</span></div>')
        for row in group:
            label = escape(row["variant"])
            size = 100 * row[metric] / group[-1][metric]
            style = "f" if row["name"].endswith("-hs") else ""
            yield (f'<div class="row {style}"><span>{label}</span><span><i style="width:{size:.3f}%"></i></span>'
                   f'<span>{row[metric]:.{precision}f}</span><span>{row[detail[0]]:.{precision}f}</span>'
                   f'<span>{ref/row[metric]:.2f}×</span></div>')
        yield f'<aside>{NOTES[case]}</aside></article>'
    yield '</div>'


def render():
    meta, rows = summarize(*((RESULTS / f).read_text().splitlines() for f in ["samples.jsonl", "gcc.jsonl"]))
    diag = json.loads((RESULTS / "diagnostics.json").read_text())["json_exponents"]
    a, b = (diag[k]["median_ns"]/1e9 for k in ["original", "zero_exponent"])
    yield HEAD
    yield from panel(rows, "time", "median_s", "Time between benchmark signals excludes startup, input, checks and output. MAD is the median absolute deviation in seconds.")
    yield from panel(rows, "rss", "rss_peak_mib", "RSS sampled about every 10 ms includes loaded input. Brief peaks may be missed.")
    yield from panel(rows, "wall", "wall_s", "Process lifetime including startup, input, validation, signals and output.")
    yield f"""<footer><h2>JSON control experiment</h2>
<p>For the first 65,536 records (14,384,653 bytes), zeroing only the exponent digits of x and y changed the median of three runs from {a:.4f} s to {b:.4f} s ({a/b:.1f}×). Both inputs were validated independently. This decimal conversion experiment is excluded from the tables.</p>
<h2>Method</h2><p>FastHs ports and C, C++ and Rust implementations from
<a href="https://github.com/kostya/benchmarks/tree/{meta['upstream']}">kostya/benchmarks 83852b2</a>. Randomized order within each workload, six additional GCC runs, 35 included results and one exclusion. Energy consumption was not measured.</p>
<p>FastHs used Clang 18 -O2 and the default CPU for JSON. Other tests used -march=native. The stack verifier at the time rejected the native JSON blsr instruction. C used Clang 20 or GCC 13, C++ used GCC 13, both at -O3. Rust 1.100 used release mode with target-cpu=native.</p></footer></main></html>"""


if __name__ == "__main__":
    print("\n".join(render()))
