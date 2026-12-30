"""Machine-readable evidence and a compact GitHub job summary."""
import json

from .policy import evaluate


def display(value, metric):
    if metric == "wall_ns":
        return f"{value / 1e6:.3f} ms"
    return f"{value:,}"


def table(rows):
    result = ["| Reference | Workload | Metric | Before | After | Change | 95% ratio CI | Finding |",
              "|---|---|---|---:|---:|---:|---|---|"]
    for row in rows:
        ref, metric = row["reference"], row["metric"]
        a, b = [display(row[k], metric) for k in ("before", "after")]
        ratio = row["ratio"]
        delta = f"{ratio - 1:+.2%}" if ratio is not None else ("new" if row["after"] else "—")
        ci = "–".join(f"{n:.3f}" for n in row.get("ci95", [])) or "—"
        result.append(f"| {ref} | {row['label']} | {metric} | {a} | {b} | {delta} | {ci} | {row['status']} |")
    return result


def hotspots(inputs):
    """Keep the busiest routine and the largest growth, even if the totals tie."""
    lines = ["<details><summary>Instruction hotspots by input</summary>", "",
             "| Input | Busiest verified routine | Candidate Ir | Largest increase vs base "
             "| Largest increase vs anchor |", "|---|---|---:|---|---|"]
    for name, item in inputs.items():
        frames = {role: p["cache"]["frame_ir"] for role, p in item["profiles"].items()}
        current = frames["candidate"]
        busiest = max(current, key=current.get)
        changes = []
        for role in ("base", "anchor"):
            growth = {f: n - frames[role].get(f, 0) for f, n in current.items()}
            changed = max(growth, key=growth.get)
            changes.append(f"`{changed}` +{growth[changed]:,}" if growth[changed] > 0 else "—")
        lines.append(f"| {name} | `{busiest}` | {current[busiest]:,} | {changes[0]} | {changes[1]} |")
    return [*lines, "", "</details>", ""]


def markdown(data):
    policy = data["policy"]
    findings = policy["comparisons"]
    revisions = data["revisions"]
    flags = [r for r in findings if r["status"] in ("regression", "warning")]
    summary = ", ".join(f"{n} {status}" for status, n in sorted(policy["counts"].items()))
    lines = [f"## FastHs performance · {data['suite']} · {data['mode']}", "",
             f"Candidate `{revisions['candidate'][:12]}` vs base `{revisions['base'][:12]}` "
             f"and v0.5.0-rc.1 `{revisions['anchor'][:12]}`.", "",
             f"{len(data['inputs'])} inputs, {len(data['programs'])} certified programs per revision. "
             f"Comparisons across both references include {summary}.", "",
             "Lower is better. Ir counts guest instructions. Model cycles cover 1,000 scalar loop "
             "iterations in llvm-mca. Wall time includes process startup. RSS uses KiB.", ""]
    if data["suite"] == "smoke":
        lines += ["**Smoke only. No timing verdicts or performance gate.**", ""]
    if flags:
        lines += ["### Review first", "", *table(flags), ""]
    lines += hotspots(data["inputs"])
    if data.get("bootstrap"):
        lines += ["### Clean bootstrap", "", "One observation per revision for context only.", "",
                  "| Revision | Wall time | Peak KiB |", "|---|---:|---:|"]
        for role, stats in data["bootstrap"].items():
            lines.append(f"| {role} | {stats['wall_ns'] / 1e9:.2f} s | {stats['rss_kib']:,} |")
        lines.append("")
    lines += ["<details><summary>All workload comparisons</summary>", "", *table(findings),
              "", "</details>", "", "The JSON artifact includes every observation, source and binary "
              "digests, verified-frame counts, allocator statistics, loop assembly and resource pressure.", ""]
    return "\n".join(lines)


def publish(data, out, enforce):
    data["policy"] = evaluate(data)
    data["mode"] = "enforced" if enforce else "advisory"
    summary = markdown(data)
    (out / "report.json").write_text(json.dumps(data, indent=2, allow_nan=False) + "\n")
    (out / "summary.md").write_text(summary)
    print(summary.partition("<details>")[0], flush=True)
    if enforce and data["policy"]["counts"].get("regression"):
        raise SystemExit("Performance regression. See summary.md and report.json.")
