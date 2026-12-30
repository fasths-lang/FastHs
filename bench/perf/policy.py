"""Per-workload policy. A fast workload never compensates for a slower one."""
from collections import Counter
import random
from statistics import median

from .measure import COMPILER_PHASES, ROLES, SEEDS, repetitions
from .probes import CPUS, EVENTS, KERNELS
from .workloads import cases

THRESHOLDS = {
    "Ir": (2, 5), "verified_ir": (2, 5), "model_cycles": (3, 8),
    "text_bytes": (5, 15), "stack_bytes": (5, 15),
    "region_peak_bytes": (5, 15), "allocations": (5, 15), "rss_kib": (5, 15),
    "bytes_copied": (5, 15), "aggregate_materializations": (5, 15),
    "wall_ns": (5, 10),
}
BOOTSTRAPS = 10_000
MIN_WALL_NS = 100_000_000


def verdict(metric, ratio):
    warn, limit = THRESHOLDS[metric]
    if ratio >= 1 + limit / 100:
        return "regression"
    if ratio >= 1 + warn / 100:
        return "warning"
    return "within"


def fixed(metric, reference, candidate):
    if any(type(x) is not int or x < 0 for x in (reference, candidate)):
        raise ValueError("missing or negative counter")
    if reference == 0:
        ratio = None
        status = "regression" if candidate else "within"
    else:
        ratio = candidate / reference
        status = verdict(metric, ratio)
    return dict(before=reference, after=candidate, ratio=ratio, status=status)


def describe(values):
    center = median(values)
    return dict(median=center, mad=median(abs(x - center) for x in values),
                minimum=min(values), maximum=max(values))


def paired(suite, phase, rows, reference, metric):
    warmups, trials = repetitions(suite, phase)
    expected = [(seed, i) for seed in SEEDS for i in range(-warmups, trials)]
    if [(row["seed"], row["block"]) for row in rows] != expected:
        raise ValueError("missing, duplicate or misordered blocks")
    before, after = [], []
    groups = {seed: [] for seed in SEEDS}
    for row in rows:
        values = row["values"]
        if sorted(row["order"]) != sorted(ROLES) or set(values) != set(ROLES):
            raise ValueError("incomplete paired block")
        if any(type(v[metric]) is not int or v[metric] <= 0 for v in values.values()):
            raise ValueError("invalid observation")
        if row["block"] >= 0:
            before.append(values[reference][metric])
            after.append(values["candidate"][metric])
            groups[row["seed"]].append(after[-1] / before[-1])

    # Resample paired ratios within each seed, keeping each block intact.
    ratio = median([a / b for a, b in zip(after, before)])
    per_seed = [median(group) for group in groups.values()]
    out = dict(before=median(before), after=median(after), ratio=ratio, seed_ratios=per_seed,
               statistics=[describe(before), describe(after)])
    if suite == "smoke":
        return dict(out, status="smoke")
    rng = random.Random(96937)
    samples = sorted(median(x for group in groups.values() for x in rng.choices(group, k=trials))
                     for _ in range(BOOTSTRAPS))
    low, high = samples[BOOTSTRAPS // 40], samples[-BOOTSTRAPS // 40 - 1]
    out["ci95"] = [low, high]
    if metric == "wall_ns" and min(out["before"], out["after"]) < MIN_WALL_NS:
        status = "short"
    elif low <= 1 <= high or 0.95 < ratio < 1.05:
        status = "inconclusive"
    else:
        status = verdict(metric, min(low, *per_seed))
        if status == "within" and verdict(metric, ratio) != "within":
            status = "inconclusive"
    return dict(out, status=status)


def evaluate(data):
    suite = data["suite"]
    matrix = cases(suite)
    results = []
    for ref in ROLES[:-1]:
        def compare(label, metric, obj, value):
            score = fixed(metric, value(obj[ref]), value(obj["candidate"]))
            results.append(dict(reference=ref, label=label, metric=metric, **score))

        for program in sorted({case.program for case in matrix}):
            builds = data["programs"][program]["builds"]
            compare(program, "text_bytes", builds, lambda b: b["text_bytes"])
            compare(program, "stack_bytes", builds, lambda b: b["certificate"]["stack_bytes"])
            if program in KERNELS:
                for cpu in CPUS:
                    compare(f"{program}/{cpu}", "model_cycles", builds,
                            lambda b: b["models"][cpu]["summary"]["TotalCycles"])
        for case in matrix:
            profiles = data["inputs"][case.name]["profiles"]
            for role in ROLES:
                events = profiles[role]["cache"]["events"]
                if any(type(events[key]) is not int or events[key] < 0 for key in EVENTS):
                    raise ValueError("invalid Cachegrind count")
            compare(case.name, "Ir", profiles, lambda p: p["cache"]["events"]["Ir"])
            compare(case.name, "verified_ir", profiles, lambda p: p["cache"]["verified_ir"])
            if all(profiles[role]["memory"]["aggregate_materializations"] is not None
                   for role in (ref, "candidate")):
                compare(case.name, "aggregate_materializations", profiles,
                        lambda p: p["memory"]["aggregate_materializations"])
            for metric in ("allocations", "region_peak_bytes", "bytes_copied"):
                compare(case.name, metric, profiles, lambda p: p["memory"][metric])
        for label, phase, rows in (
                [(case.name, "native", data["runs"][case.name]) for case in matrix] +
                [(p, p, data["compiler_runs"][p]) for p in COMPILER_PHASES]):
            for metric in ("wall_ns", "rss_kib"):
                score = paired(suite, phase, rows, ref, metric)
                results.append(dict(reference=ref, label=label, metric=metric, **score))
    return dict(comparisons=results, thresholds=THRESHOLDS,
                counts=dict(Counter(r["status"] for r in results)))
