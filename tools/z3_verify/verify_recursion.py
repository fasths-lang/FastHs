"""Ranked native recursion: induction, lowering and executable IR obligations."""
import re

import z3

from compiler_bridge import compile_ir
import ir
from ir_safety import parse_module, verify_ir_safety
from proof import Proof, Refused, require
import recursion
from symexec import SymbolicExecutor


PROBE = """module Main where
data Big = Big Int Int Int Int

fib :: Int -> Int
fib n = if n <= 1 then 1 else fib (n - 1) + fib (n - 2)

walk :: Int -> Big
walk n = if n <= 1 then Big 1 1 1 1 else
  case step (n - 1) of
    Big a b c d -> Big (a + n) b c d

step :: Int -> Big
step n = if n <= 1 then Big 1 1 1 1 else walk (n - 1)

letters :: Int -> Str
letters k = if k <= 1 then "a" else strAppend "b" (letters (k-1))

main :: Effect [Console] ()
main = withRegion 4096 $ do
  i <- readInt
  putStrLn (letters i)
  case walk i of
    Big a b c d -> printInt (fib i + a + b + c + d)
"""


def limits(ledger):
    for raw, expected in [("1", True), ("25599", True), ("0", False), ("+1", False),
                          ("01", False), ("25600", False), ("", False), ("1x", False),
                          ("18446744073709551617", False)]:
        try:
            actual = recursion.parse_limit([raw]) == int(raw)
        except Refused:
            actual = False
        require(actual == expected, "verifier CLI mismatch on " + raw)
        try:
            compile_ir(PROBE, flags=("-O0", "--recursion-limit=" + raw))
            accepted = True
        except RuntimeError as exc:
            require("expected --recursion-limit" in str(exc), "unexpected compiler failure " + str(exc))
            accepted = False
        require(accepted == expected, "compiler CLI mismatch on " + raw)
    n = z3.BitVec("cli_number", 64)
    ledger.prove_valid("Main", "recursion_limit_rank_conversion",
                       z3.Implies(z3.And(n >= 1, n <= 25599),
                                  z3.And(z3.ZeroExt(32, z3.Extract(31, 0, n)) == n,
                                         z3.ULT(z3.Extract(31, 0, n), 25600))),
                       detail="Compiler and verifier boundary probes, positive Int to unsigned i32 rank.")


def induction(ledger):
    r = z3.BitVec("rank", 32)
    ledger.prove_valid("Fhs.LLVM", "recursion_guard_descent",
                       z3.Implies(r != 0, z3.And(z3.ULT(r - 1, r), (r - 1 == 0) == (r == 1))))
    # One function activation may make many calls. Returned siblings do
    # not coexist. The proof only assumes the induction hypothesis for the
    # requested child, independently of how that child's frame is laid out.
    rank, limit, base, step, cost, avail = z3.Ints("r limit base step cost available")
    bound = base + rank * step
    child = base + (rank - 1) * step
    ledger.prove_valid("Fhs.LLVM", "recursion_component_induction",
                       z3.Implies(z3.And(1 <= rank, rank <= limit, base > 0, step > 0,
                                         0 <= cost, cost <= step, avail >= bound),
                                  z3.And(child >= base, avail - cost >= child,
                                         bound <= base + limit * step)),
                       logic="QF_NIA", kind="inductive",
                       detail="Applies to all mixed tail/ordinary internal edges, in bytes and live frames.")
    own, exit_peak = z3.Ints("own exit_peak")
    ledger.prove_valid("Fhs.LLVM", "recursion_exits_including_trap",
                       z3.Implies(z3.And(rank >= 0, step > 0, base >= own, base >= cost + exit_peak,
                                         cost >= 0, exit_peak > 0, avail >= bound),
                                  z3.And(avail >= own, avail - cost >= exit_peak)),
                       logic="QF_NIA", kind="inductive",
                       detail="Includes rank zero's own frame and panic, nested SCCs and neutral tail exits.")
    needed, reserve, delta, charge = z3.BitVecs("needed reserve delta charge", 64)
    ledger.prove_valid("Fhs.LLVM", "recursion_certificate_slack",
                       z3.Implies(z3.And(needed >= 0, delta > 0, z3.ULE(charge, delta),
                                         z3.UGE(reserve, needed + delta)),
                                  z3.And(z3.UGE(reserve, needed), z3.UGE(reserve - needed, delta),
                                         z3.UGE(reserve - charge, needed))),
                       detail="Each checked operand is below 2^63. The 64-bit additions and subtractions cannot wrap.")


def project(baseline, guarded, limit):
    """Check every original block, including calls, loop PHIs and aggregate stores."""
    old, new = ir.functions(baseline), ir.functions(guarded)
    edges = recursion.inspect_ir(Proof({}, 5000), new, guarded, limit)
    require(edges and set(new) == set(old) | set(edges), "changed guarded function inventory")
    for name, before in old.items():
        worker = name + ".recur"
        if worker not in edges:
            require(before == new[name], "changed nonrecursive function " + name)
            continue
        require(before.header.replace(" inlinehint ", " ") == new[name].header.replace(" noinline ", " "),
                "changed public call ABI " + name)
        blocks = new[worker].blocks
        mapped = {"entry": blocks["entry"][:-2] + blocks["rec.body"][1:]}
        mapped.update((k, v) for k, v in blocks.items() if k not in ("entry", "rec.body", "rec.stop"))
        for label, lines in mapped.items():
            mapped[label] = [re.sub(rf"@({ir.NAME})\.recur\(i32 %rec.next(?:, )?", r"@\1(",
                                    line.replace("%rec.body", "%entry")) for line in lines]
        require(before.blocks == mapped, "changed original computation " + name)
    return edges


def transfer(ledger, auditor, tag, flags):
    n = 37
    baseline, _ = compile_ir(PROBE, flags=flags)
    guarded, _ = compile_ir(PROBE, flags=(*flags, f"--recursion-limit={n}"))
    for mode, raw in (("plain", baseline), ("guarded", guarded)):
        auditor.record_ir(f"recursion_{tag}_{mode}", raw, verify_ir_safety(raw))
    edges = project(baseline, guarded, n)
    require(any("letters.recur" in k for k in edges), "no aggregate return in guarded probe")
    if tag == "O0":
        require(any(k != child and k in edges[child] for k in edges for child in edges[k]),
                "missing mutual lowering")
    # One-step simulation on *actual emitted instructions*. Supply arbitrary
    # return values at both recursive calls, shared between the two executions.
    # For equal arguments the IH gives the same value on non-exhausting runs.
    x, v0, v1 = z3.BitVecs("x first second", 64)
    rank = z3.BitVec("rank", 32)

    def simulate(raw, limited):
        ex = SymbolicExecutor(parse_module(raw))
        target = ex.find_function("Main_fib" + (".recur" if limited else ""))
        calls = []

        def invoke(args, mem, path):
            calls.append((path, args))
            return z3.BoolVal(True), (v0, v1)[len(calls) - 1], mem

        ex.external_models[target] = invoke
        ok, result, cut, _ = ex.call(target, [rank, x] if limited else [x])
        require(len(calls) == 2, "missing recursive call sites")
        return ok, result, cut, calls

    ok, value, cut, calls = simulate(baseline, False)
    passed, out, truncated, steps = simulate(guarded, True)
    facts = [ok, z3.Not(cut), z3.Not(truncated), passed == (rank != 0),
             z3.Implies(passed, value == out)]
    for (p, args), (q, actual) in zip(calls, steps):
        facts.extend([q == z3.And(rank != 0, p),
                      z3.Implies(q, z3.And(actual[0] == rank - 1, actual[1] == args[0]))])
    ledger.prove_valid("Fhs.LLVM", "recursion_ir_" + tag, z3.And(*facts), kind="translation_validation",
                       detail="LLVM projection plus symbolic simulation of both sibling calls, trap and return.")


def run_all(ledger, auditor):
    limits(ledger)
    induction(ledger)
    transfer(ledger, auditor, "O0", ("-O0", "--mir-passes=none"))
    transfer(ledger, auditor, "O2", ("-O2", "--mir-passes=all"))
