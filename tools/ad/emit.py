"""Emit static, first-order FastHs. Only compiler-created identifiers are interpolated."""
from pathlib import Path
import os
import subprocess

from graph import require

ROOT = Path(__file__).resolve().parents[2]
COMPILER = Path(os.environ.get("FHS", ROOT / "bin/fhs")).resolve()
ENV = dict(os.environ, FASTHS_DIR=str(ROOT))
ENV.pop("FASTHS_COMPAT_FLAGS", None)


def compiler(*args, cwd=None):
    return subprocess.run([COMPILER, *args], env=ENV, text=True, cwd=cwd,
                          capture_output=True, timeout=90)


def word(value):
    # Use the complement to avoid the unrepresentable positive magnitude of INT64_MIN.
    return str(value) if value >= 0 else f"(0 - {-(value + 1)} - 1)"


def scratch(program):
    """One tag and one word per scalar, no reuse until the enclosing Region exits."""
    sizes = {node.args for node in program.nodes if node.op == "read"}
    return sum((len(args) + 1) * 8 for args in sizes)


def buffer_declarations(n):
    # A distinct product type per width. Only the full constructor is emitted.
    types = " ".join(["Double"] * n)
    lines = [f"data Row{n} = Empty{n} | Full{n} {types}"]
    for i in range(n):
        pattern = " ".join("x" if j == i else "_" for j in range(n))
        lines.extend([f"at{n}x{i} (Full{n} {pattern}) = x",
                      f"at{n}x{i} _ = f64FromBits 9221120237041090560"])
    return lines


def source(program, driver=None, imports=()):
    """Selector zero returns the loss. Later selectors return its partials or the JVP."""
    require(program.outputs, "no output")
    bindings = []
    buffers = {}
    symbols = {"add": "+", "sub": "-", "mul": "*"}
    for i, node in enumerate(program.nodes):
        args = [f"v{j}" for j in node.args]
        if node.op == "input":
            rhs = f"x{node.payload}"
        elif node.op == "literal":
            rhs = f"f64FromBits {word(node.payload)}"
        elif node.op == "neg":
            rhs = f"negate {args[0]}"
        elif node.op == "read":
            if node.args not in buffers:
                name = f"buf{i}"
                value = f"Full{len(args)} " + " ".join(args)
                bindings.append(f"{name} = {value}")
                buffers[node.args] = name
            rhs = f"at{len(args)}x{node.payload} {buffers[node.args]}"
        else:
            rhs = f"{args[0]} {symbols[node.op]} {args[1]}"
        bindings.append(f"v{i} = {rhs}")
    names = [f"x{i}" for i in range(len(program.inputs))]
    result = "f64FromBits 9221120237041090560"
    for j, index in reversed(list(enumerate(program.outputs))):
        result = f"if slot == {j} then v{index} else {result}"
    if program.checked:
        checks = " && ".join(f"isFiniteLane v{index}" for index in program.checked)
        result = f"if {checks} then ({result}) else f64FromBits 9221120237041090560"
    signature = "Int -> " + " -> ".join(["Double"] * (len(names) + 1))
    abi = " -> ".join(["Int"] * (len(names) + 2))
    args = " ".join(names)
    inputs = " ".join(f"(f64FromBits {name})" for name in names)
    lines = ["module Kernel where", *imports, ""]
    budget = scratch(program)
    if program.checked:
        lines.extend(["isFiniteLane :: Double -> Bool",
                      "isFiniteLane x = andI (f64ToBits x) 9218868437227405312 /= 9218868437227405312"])
    for width in sorted({len(key) for key in buffers}):
        lines.extend(buffer_declarations(width))
    note = [f"{{-# MaxRegion {budget} #-}}"] if budget else []
    lines.extend(["", *note, f"derivative :: {signature}",
                  f"derivative slot {args} =", "  let " + "\n      ".join(bindings),
                  f"  in {result}", "", *note, f"evaluateBits :: {abi}",
                  f"evaluateBits slot {args} = f64ToBits (derivative slot {inputs})"])
    if not budget:
        lines.append(f'foreign export ccall "ad_eval" evaluateBits :: {abi}')
    if driver is None:
        driver = "main :: Effect [] ()\nmain = return ()"
        if budget:
            zeros = " ".join(["0"] * len(names))
            driver = (f"main :: Effect [] ()\nmain = withRegion {budget} $ do\n"
                      f"  value <- return (evaluateBits 0 {zeros})\n  return ()")
    return "\n".join(lines + ["", driver]) + "\n"
