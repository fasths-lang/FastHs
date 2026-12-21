"""Reconstruct the requested inputs and match recorded observations to the model.

Rebuilding a digest never contributes execution counts or substitutes for a job.
"""
from collections import Counter
import hashlib
import json
from pathlib import Path
import re
import sys

ROOT = Path(__file__).resolve().parents[1]
sys.path.insert(0, str(ROOT / "qa/semantics"))
from generate import negative, program, syntax
from model import Action, Expr, interpret
from render import render
sys.path.pop(0)

FAMILIES = {"valid": program, "negative": negative, "parser": syntax}
LITERALS = re.compile(r"(?<![\w.])-?[0-9]+\b")


def features(node):
    if isinstance(node, tuple):
        for member in node:
            yield from features(member)
    elif isinstance(node, Action):
        yield "io." + node.op
        yield from features(node.args)
    elif isinstance(node, Expr):
        yield node.ty + "." + node.op
        yield from features(node.args)


def reconstruct(seed, totals, shards, index, distinct=None):
    """Recompute expectations from the campaign parameters, ignoring reported counters."""
    inputs, ghc = hashlib.sha256(), hashlib.sha256()
    shapes = {"valid": set(), "negative": set()}
    counts, coverage = Counter(), Counter()
    compatible = 0

    def add(kind, i, text):
        fingerprint = hashlib.sha256(text.encode()).digest()
        inputs.update(f"{kind}/{i}/".encode())
        inputs.update(fingerprint)
        if distinct is not None and kind in distinct:
            distinct[kind].add(fingerprint)
        if kind in shapes:
            normalized = LITERALS.sub("N", text)
            shapes[kind].add(hashlib.sha256(normalized.encode()).digest())

    if not index and totals["valid"]:
        add("upstream", 0, (ROOT / "tests/ok/ghc_compat.hs").read_text(encoding="utf-8"))
        coverage["upstream.ghc_compat"] += 1
    for kind, generate in FAMILIES.items():
        for i in range(index, totals[kind], shards):
            case = generate(seed, i)
            counts[kind] += 1
            coverage[kind + "." + case.family] += 1
            add(kind, i, render(case) if kind == "valid" else case.text)
            if kind != "valid":
                continue
            inputs.update(case.stdin.encode())
            coverage.update(set(features(case.body)))
            if case.number in (-(1 << 63), -1, 0, 1, (1 << 63) - 1):
                coverage["input." + str(case.number)] += 1
            if case.family == "strict-trap":
                continue
            result = interpret(case)
            record = [i, case.stdin, result.code, result.stdout, result.stderr]
            ghc.update((json.dumps(record) + "\n").encode())
            compatible += 1
    return {"digest": inputs.hexdigest(), "requested": {k: counts[k] for k in FAMILIES},
            "coverage": dict(coverage), "distinct_shapes": {k: len(v) for k, v in shapes.items()},
            "compatible": compatible, "expected_ghc_sha256": ghc.hexdigest()}


def audit(data, seed, totals, shards, index, distinct=None):
    if (data["seed"], data["totals"], data["shards"], data["shard_index"]) != (seed, totals, shards, index):
        raise ValueError("unexpected corpus parameters")
    expected = reconstruct(seed, totals, shards, index, distinct)
    for key in ("digest", "requested", "coverage", "distinct_shapes"):
        if data[key] != expected[key]:
            raise ValueError("corpus reconstruction mismatch: " + key)
    for kind, n in expected["requested"].items():
        if data[kind] != n:
            raise ValueError("case count mismatch: " + kind)
    if expected["compatible"]:
        ghc = data["ghc"]
        if (ghc["tested"] != expected["compatible"] or
                ghc.get("observations_sha256") != expected["expected_ghc_sha256"]):
            raise ValueError("GHC observations do not match the model")
