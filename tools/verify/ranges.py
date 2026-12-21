"""Prove unsigned byte-size intervals for local FastHs SSA expressions.

The mandatory verifier has checked shifts and division guards first. Unknown
inputs, phi nodes, loads and call results are unconstrained, even when a
business contract elsewhere has a precondition. Independent min/max bounds
sacrifice correlations in exchange for context-independent summaries.
"""
from functools import lru_cache

import z3

from effects import Inconclusive
from ir import ASSIGN, BINARY, CAST, COMPARE, SELECT, constant, scalar
from proof import Refused


def intervals(program, proof, evidence):
    @lru_cache(None)
    def definitions(name):
        return {m[1]: (label, m[2]) for label, block in program[name].blocks.items()
                for line in block if (m := ASSIGN.fullmatch(line))}

    @lru_cache(None)
    def bounds(name, value):
        table = definitions(name)
        block = table.get(value, (None, None))[0]

        @lru_cache(None)
        def read(var, bits):
            if not var.startswith("%"):
                return constant(var, bits)
            label, rhs = table.get(var, (None, None))
            if (rhs and label == block and
                    any(op.fullmatch(rhs) for op in (BINARY, CAST, COMPARE, SELECT))):
                return scalar(rhs, read)
            return z3.Bool(var) if bits == 1 else z3.BitVec(var, bits)

        expr = read(value, 64)

        def extreme(maximize):
            solver = z3.Optimize()
            solver.set(timeout=proof.timeout)
            (solver.maximize if maximize else solver.minimize)(expr)
            if solver.check() != z3.sat:
                reason = solver.reason_unknown()
                raise Refused("timeout" if "timeout" in reason else "unknown",
                              "resource range: " + reason, entry=name)
            return solver.model().eval(expr, model_completion=True).as_long()

        high = extreme(True)
        if high >= 1 << 63:
            raise Inconclusive(f"{name}: cannot exclude negative or overflowing size {value}")
        low = extreme(False)
        # The optimizer only proposes candidates. A separate QF_BV UNSAT
        # result must certify both signed bounds before accounting uses them.
        proof.check(f"resource bytes {low} <= {value} <= {high}",
                    z3.Or(expr < low, expr > high), entry=name)
        evidence.append(dict(function=name, value=value, minimum=low, maximum=high))
        return low, high

    return bounds
