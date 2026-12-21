#!/usr/bin/env python3
"""Validate, export and visualize the paired Linux measurements."""
import argparse
import csv
import json
from pathlib import Path

from compare import PAIRS, summarize

RESULTS = Path(__file__).resolve().parent / "results"
LABELS = {
    "bench.b": ("Brainfuck · bench.b", "Fold runs, precompute jumps and detect positive clear loops. Bytecode compilation is timed."),
    "mandel.b": ("Brainfuck · mandel.b", "The same interpreter checks the complete Fletcher-16 result for each input."),
    "base64": ("Base64", "128 KiB × 8192, encoding followed by decoding. Bulk writes validate bounds and region ownership."),
    "json": ("JSON mean", "Process 115,077,073 bytes and 524,288 records in one pass. Preserve summation order, check extra fields and include page faults."),
    "matmul": ("Matrix product", "1500 × 1500 doubles. Pack four columns, compute two rows at a time and preserve each dot product order."),
    "primes": ("Prime prefixes", "Atkin sieve to 5,000,000. Build a bounded decimal trie, query prefix 32338 and sort."),
}
METRICS = [("median_ns", "Kernel time", 1e6, "ms"), ("wall_ns", "Wall time", 1e6, "ms"),
           ("peak_bytes", "Sampled peak RSS", 2**20, "MiB")]
HEAD = """<!doctype html><html lang="en"><meta charset="utf-8">
<meta name="viewport" content="width=device-width, initial-scale=1"><title>FastHs benchmarks · Linux</title>
<style>
*{box-sizing:border-box}body{background:#f4f6f8;font:15px/1.6 system-ui,sans-serif;color:#162836;margin:0}
main{max-width:990px;padding:35px 18px 70px;margin:auto}article,header{padding:24px;background:white;border:1px solid #dfe6eb;border-radius:14px;margin:14px 0}
h1,h2,p{margin:0}p{color:#465e70;margin:8px 0}h2{font-size:20px}header{background:#103441;color:white}
header p,header small{color:#c5d7de}header b{color:#89ecd4;font-size:32px}h1{font-size:clamp(22px,4vw,32px)}
input{position:absolute;opacity:0}nav{position:sticky;background:#f4f6f8;top:0;padding:10px 0;z-index:2}
label{display:inline-block;font-weight:650;padding:9px 14px;cursor:pointer;border-radius:9px}
#t0:checked~nav [for=t0],#t1:checked~nav [for=t1],#t2:checked~nav [for=t2]{background:#006e62;color:white}
#t0:focus-visible~nav [for=t0],#t1:focus-visible~nav [for=t1],#t2:focus-visible~nav [for=t2]{outline:2px solid #a54819}
.metric{display:none}#t0:checked~.m0,#t1:checked~.m1,#t2:checked~.m2{display:block}
section{display:grid;grid-template-columns:2fr 1.2fr 1.2fr 1fr;gap:12px;border-bottom:1px solid #edf0f2;padding:10px 0;font-variant-numeric:tabular-nums}
section span:not(:first-child){text-align:right}section i{display:block;height:6px;background:#92a9c0;border-radius:5px;margin:5px 0 0 auto;min-width:1px}
section strong{color:#006e62}summary{cursor:pointer;color:#465e70}details{margin-top:15px;color:#425565;font-size:13px}
.head{font-size:13px;color:#516b7a}td,th{font-variant-numeric:tabular-nums;text-align:right;padding:4px 9px}td:first-child,th:first-child{text-align:left}
table{border-collapse:collapse;width:100%}tr:nth-child(even){background:#f1f5f6}.scroll{overflow:auto}
@media(max-width:590px){article,header{padding:14px}section{gap:5px;grid-template-columns:1.25fr 1fr 1fr .8fr;font-size:12px}
label{padding:8px 7px;font-size:13px}.head{font-size:11px}header b{font-size:24px}td,th{padding:3px 5px}}
</style><main>"""


def export(data, path):
    results = summarize(data)
    if results != data["results"]:
        raise ValueError("summary disagrees with primary measurements")
    with path.with_suffix(".csv").open("w") as out:
        fields = ["case", "variant"] + list(results["json"]["before"])
        writer = csv.DictWriter(out, fieldnames=fields, lineterminator="\n")
        writer.writeheader()
        for case, group in results.items():
            for label, row in group.items():
                writer.writerow(dict(case=case, variant=label, **row))
    json_stats = results["json"]["after"]
    parts = [HEAD, f"""<header><small>LINUX / WSL2 / INTEL CORE i7-13700 / 2026-12-17</small>
    <h1>FastHs paired comparison</h1><p>JSON kernel speedup <b>{json_stats['speedup']:.1f}×</b> ·
    wall speedup <b>{json_stats['wall_speedup']:.1f}×</b></p>
    <p>Six inputs, each checked independently. One warm-up and five randomized paired rounds. Ratios compare the original median with the new median.</p></header>"""]
    tabs = ""
    for i, (_, label, _, _) in enumerate(METRICS):
        parts.append(f'<input type="radio" id="t{i}" name="metric" {"checked" if i == 0 else ""}>')
        tabs += f'<label for="t{i}">{label}</label>'
    parts.append("<nav>"+tabs+"</nav>")
    for i, (metric, title, scale, unit) in enumerate(METRICS):
        parts.append(f'<div class="metric m{i}"><article><h2>{title} · {unit}</h2>')
        parts.append('<section class="head"><span>Workload</span><span>Original rc.4</span><span>Optimized</span><span>Old / new</span></section>')
        for case in PAIRS:
            a, b = (results[case][v][metric]/scale for v in ("before", "after"))
            parts.append(f"""<section><span>{LABELS[case][0]}</span>
                <span>{a:,.2f}<i style="width:{100*a/max(a,b):.3f}%"></i></span>
                <span>{b:,.2f}<i style="width:{100*b/max(a,b):.3f}%;background:#008579"></i></span>
                <span><strong>{a/b:.2f}×</strong></span></section>""")
        parts.append("<p>Bars scale per row. Lower is better. Sampling RSS every 10 ms can miss brief peaks.</p></article></div>")
    for case, (title, description) in LABELS.items():
        parts.append(f"<article><h2>{title}</h2><p>{description}</p>")
        for label, note in [("same_source", "Original kernel, updated runtime and libraries"),
                            ("dom", "Full Data.Aeson DOM, originally blocked by the recursion guard")]:
            if label in results[case]:
                stat = results[case][label]
                speed = f"（{stat['speedup']:.2f}×）" if label == "same_source" else ""
                parts.append(f"<p>{note}, Kernel time {stat['median_ns']/1e6:,.3f} ms {speed}.</p>")
        parts.append('<details><summary>Five kernel times and median absolute deviation (ms)</summary><div class="scroll"><table>'
                     '<tr><th>Version</th><th>1</th><th>2</th><th>3</th><th>4</th><th>5</th><th>MAD</th></tr>')
        for version, stats in results[case].items():
            name = dict(before="Original", after="Optimized", same_source="Original source", dom="DOM")[version]
            values = sorted((r["turn"], r["ns"]) for r in data["samples"]
                            if r["case"] == case and r["variant"] == version and r["turn"])
            cells = "".join(f"<td>{v/1e6:.3f}</td>" for _,v in values)
            parts.append(f'<tr><td>{name}</td>{cells}<td>{stats["mad_ns"]/1e6:.3f}</td></tr>')
        parts.append("</table></div></details></article>")
    parts.append("<p>One thread on logical CPU 2, timer on CPU 0. Kernel time uses explicit signals. Wall time covers the full process. "
                 "All programs passed native stack checks. JSON output was compared byte for byte, Base64 by prefixes and length. Other cases check sums, center elements or full results.</p></main></html>")
    path.with_suffix(".html").write_text("\n".join(parts))


if __name__ == "__main__":
    parser = argparse.ArgumentParser()
    parser.add_argument("--input", type=Path, default=RESULTS / "paired.json")
    parser.add_argument("--out", type=Path, default=RESULTS / "paired-summary")
    args = parser.parse_args()
    export(json.loads(args.input.read_text()), args.out)
