"""Check derivative rules and the actual staged schedules on fixed fixtures.

Real arithmetic verifies local Jacobians. Word operations are deterministic
uninterpreted functions with no algebraic or exceptional-value axioms.
"""
import json
from pathlib import Path
import struct
import sys
import z3 as z

ROOT = Path(__file__).resolve().parents[2]


def interpret(program, arguments, literals, operators):
    values = []
    for node in program.nodes:
        args = [values[j] for j in node.args]
        if node.op == "input":
            value = arguments[node.payload]
        elif node.op == "literal":
            value = literals(node.payload)
        elif node.op == "read":
            value = args[node.payload]
        else:
            value = operators[node.op](*args)
        values.append(value)
    return [values[j] for j in program.outputs], [values[j] for j in program.checked]


def run_all(ledger):
    sys.path.insert(0, str(ROOT / "tools/ad"))
    try:
        from graph import stage
        from derivative_ir import load_ir
    finally:
        sys.path.pop(0)
    name = "AD.staging"
    x, y, b, dx, dy, db, seed = z.Reals("ad_x ad_y ad_b ad_dx ad_dy ad_db ad_seed")
    loss = json.loads((ROOT / "qa/ad/Loss.json").read_text())
    programs = [stage(loss), stage(loss, "jvp"), load_ir((ROOT / "qa/ad/Loss.ir").read_text())]
    real = {"add": lambda a, b: a + b, "sub": lambda a, b: a - b,
            "mul": lambda a, b: a * b, "neg": lambda a: -a}
    primal = (x-b)*(x-b) + (y-b)*(y-b)
    gradient = [2*(x-b), 2*(y-b), -2*(x-b)-2*(y-b)]
    tangent = sum(d*g for d, g in zip((dx, dy, db), gradient))

    def number(bits):
        return z.RealVal(str(struct.unpack("=d", struct.pack("=q", bits))[0]))

    for index, program in enumerate(programs):
        outputs, _ = interpret(program, [x, y, b, dx, dy, db], number, real)
        expected = [primal, tangent] if index == 1 else [primal, *gradient]
        assert len(outputs) == len(expected)
        ledger.prove_valid(name, f"loss_real_{index}",
                           z.And(*[a == b for a, b in zip(outputs, expected)]),
                           logic="QF_NRA", som=True)
    # checkedShapeBytes and addCheckedBytes use signed 64-bit nonnegative
    # quantities. Compare the subtraction guard with an unbounded sum.
    used, extra, limit = z.Ints("tensor_used tensor_extra tensor_limit")
    largest = 2**63 - 1
    bounds = z.And(*[z.And(0 <= n, n <= largest) for n in (used, extra, limit)])
    accepted = z.And(used <= largest - extra, used + extra <= limit)
    ledger.prove_valid("Numeric.TensorAD", "accumulate_within_budget",
                       z.Implies(bounds, accepted == (used + extra <= limit)),
                       logic="QF_LIA")
    # The broadcast operand feeds both residuals. Its adjoint must receive
    # both contributions, including when one component is exactly zero.
    _, forward = interpret(programs[1], [x, y, b, dx, dy, db], number, real)[0]
    _, gx, gy, gb = interpret(programs[2], [x, y, b], number, real)[0]
    ledger.prove_valid("Numeric.TensorAD", "broadcast_adjoint",
                       forward == dx*gx + dy*gy + db*gb, logic="QF_NRA", som=True)
    # lookupNode uses the reverse of the index in the serialized program.
    # Neither new nodes nor invalid forward references may change that map.
    n, ref = z.Ints("deriv_num_nodes deriv_reference")
    reverse_index = n - 1 - ref
    valid_ref = z.And(ref >= 0, ref < n)
    ledger.prove_valid("Numeric.DerivativeIR", "prior_node_reference",
                       z.Implies(z.And(n >= 0, n <= largest),
                                 valid_ref == z.And(reverse_index >= 0, reverse_index < n)),
                       logic="QF_LIA")
    ledger.prove_valid("Numeric.DerivativeIR", "prepend_keeps_identity",
                       z.Implies(z.And(valid_ref, n < largest),
                                 z.And(1 <= reverse_index + 1, reverse_index + 1 <= n,
                                       (n + 1) - 1 - (reverse_index + 1) == ref)),
                       logic="QF_LIA")

    for op, forward, left, right in (("mul", dx*y + x*dy, seed*y, seed*x),
                                    ("add", dx+dy, seed, seed),
                                    ("sub", dx-dy, seed, -seed)):
        ledger.prove_valid(name, "dual_" + op, seed*forward == left*dx + right*dy,
                           logic="QF_NRA", som=True)

    # Equality for arbitrary deterministic bit operations is stricter than
    # equality over reals. Reassociating even one sum invalidates this check.
    word = z.BitVecSort(64)
    operators = {op: z.Function("ad_" + op, word, word, word) for op in ("add", "sub", "mul")}
    operators["neg"] = z.Function("ad_neg", word, word)
    inputs = [z.BitVec(f"ad_bits_{i}", 64) for i in range(6)]

    def observe(plan):
        results, checked = interpret(plan, inputs, lambda w: z.BitVecVal(w, 64), operators)
        valid = z.And(*[z.Extract(62, 52, w) != 2047 for w in checked])
        return [z.If(valid, w, z.BitVecVal(0x7ff8000000000000, 64)) for w in results]

    programs += [stage([["input", [1]], ["reshape", 0, []]]),
                 stage([["input", [0]], ["sum", 0]]),
                 stage([["input", []], ["mul", 0, 0], ["add", 1, 1]])]
    for index, program in enumerate(programs):
        before, after = observe(program), observe(program.optimize())
        assert before and len(before) == len(after)
        ledger.prove_valid(name, f"strict_rewrite_{index}",
                           z.And(*[a == b for a, b in zip(before, after)]), logic="QF_UFBV")
    add = operators["add"]
    a, b, c = inputs[:3]
    ledger.prove_sat(name, "detect_reassociation", add(add(a, b), c) != add(a, add(b, c)),
                     logic="QF_UFBV")
    count = z.Int("ad_element_count")
    ledger.prove_valid(name, "bytes_fit", z.Implies(z.And(count >= 0, count <= (2**63-1)//8),
                                                   z.And(8*count >= 0, 8*count < 2**63)),
                       logic="QF_LIA")
