"""Row-inference contracts, real compiler observations and erasure TV.

The transfer function and specialized user program are executed on LLVM.
The skolem checks are a model. The inference matrix covers all closed rows,
but only the listed syntactic forms, not arbitrary source programs.
"""
import os
from pathlib import Path
import re
import subprocess
import tempfile

import z3

from compiler_bridge import FHS, ROOT, compile_ir
from ir_safety import parse_module, verify_ir_safety
from proof import require
from symexec import SymbolicExecutor

LABELS = ("Console", "FileSystem", "Network", "Clock", "Random", "Process",
          "Environment", "Foreign", "State")
PROBE = """module EffectSolver where
import Fhs.Effects

main :: IO ()
main = do
  a <- readInt
  b <- readInt
  printInt (rowRemainder a b)
"""


def transfer(ledger, auditor):
    ir, _ = compile_ir(PROBE, flags=("-O0", "--mir-passes=none"), name="EffectSolver",
                       extra_include=("src",))
    auditor.record_ir("EffectSolver", ir, verify_ir_safety(ir, require_main=True))
    ex = SymbolicExecutor(parse_module(ir))
    a, b, extra = z3.BitVecs("needed granted extension", 64)
    ok, missing, cut, _ = ex.call(ex.find_function("Fhs_Effects_rowRemainder"), [a, b])
    top = 1023

    def valid(x):
        return z3.Or(z3.ULE(x, 511), x == top)

    def subset(x, y):
        return (x & y) == x

    domain = z3.And(valid(a), valid(b))
    ledger.prove_valid("Fhs.Effects", "effect_compiled_closed_subset",
                       z3.Implies(domain, z3.And(ok, z3.Not(cut), valid(missing),
                                                 (missing == 0) == subset(a, b))))
    ledger.prove_valid("Fhs.Effects", "effect_compiled_least_extension",
                       z3.Implies(z3.And(domain, valid(extra)),
                                  z3.And(subset(a, b | missing),
                                         subset(a, b | extra) == subset(missing, extra))),
                       detail="Emitted LLVM. Arbitrary 9-bit sets and the distinct opaque top element.")
    ledger.prove_valid("Fhs.Effects", "effect_compiled_no_io_narrowing",
                       z3.Implies(z3.And(a == top, z3.ULE(b, 511)),
                                  z3.And(ok, z3.Not(cut), missing == top)))
    # For one label, occurrence in an open row is a disjunction of
    # membership bits of its skolems. Repeat pointwise over labels.
    xs, ys = z3.BitVecs("source_tails target_tails", 16)
    x, y = z3.Bools("source_constant target_constant")
    assignments = z3.BitVec("arbitrary_instantiation", 16)

    def sound(w):
        return z3.Implies(z3.Or(x, (xs & w) != 0), z3.Or(y, (ys & w) != 0))

    allowed = z3.Or(y, z3.And(z3.Not(x), (xs & ~ys) == 0))
    witness = z3.If(x, z3.BitVecVal(0, 16), xs & ~ys)
    ledger.prove_valid("Fhs.Effects", "effect_open_rigid_inclusion",
                       z3.And(z3.Implies(allowed, sound(assignments)),
                              z3.Implies(z3.Not(allowed), z3.Not(sound(witness)))),
                       detail="Model. One arbitrary label, up to 16 distinct rigid row variables.")
    p, q, r, s = z3.BitVecs("actual_parameter actual_result formal_parameter formal_result", 10)
    ledger.prove_valid("Fhs.Effects", "effect_arrow_variance",
                       z3.Implies(z3.And(subset(r, p), subset(q, s)),
                                  z3.And(z3.Implies(subset(xs, z3.ZeroExt(6, r)),
                                                   subset(xs, z3.ZeroExt(6, p))),
                                         z3.Implies(subset(ys, z3.ZeroExt(6, q)),
                                                    subset(ys, z3.ZeroExt(6, s))))),
                       detail="Model. Callers may supply any admitted argument and receive only allowed results.")


def closed_rows(ledger):
    # Read the actual generalized signatures, including unused definitions.
    # Build a diamond with one duplicated label at every step.
    lines = ["module Main where", "idle :: Effect [] ()", "idle = return ()",
             "pass :: Effect e a -> Effect e a", "pass t = t", "r0 = pass idle"]
    for bit, label in enumerate(LABELS):
        lines.extend([f"op{bit} :: Effect [{label}] ()", f"op{bit} = return ()"])
    for mask in range(1, 512):
        bit = mask.bit_length() - 1
        low = mask ^ (1 << bit)
        lines.append(f"r{mask} = pass (do {{ op{bit}; r{low}; op{bit} }})")
    lines += ["main :: IO ()", "main = return ()"]
    with tempfile.TemporaryDirectory() as d:
        Path(d, "Main.hs").write_text("\n".join(lines) + "\n")
        p = subprocess.run([FHS, "--repl-browse=Main", "Main.hs"], cwd=d, timeout=60,
                           env=dict(os.environ, FASTHS_DIR=str(ROOT)), capture_output=True, text=True)
        require(p.returncode == 0, p.stderr)
    observed = {}
    for idx, text in re.findall(r"^r(\d+) :: Effect \[([^]]*)\] \(\)$", p.stdout, re.M):
        names = text.split(", ") if text else []
        require(int(idx) not in observed and len(names) == len(set(names)), "duplicate row or member")
        observed[int(idx)] = sum(1 << LABELS.index(label) for label in names)
    require(set(observed) == set(range(512)), "incomplete compiler-inferred effect signatures")
    index = z3.BitVec("inferred_row_index", 9)
    table = z3.BitVecVal(0, 9)
    for i, mask in observed.items():
        table = z3.If(index == i, z3.BitVecVal(mask, 9), table)
    ledger.prove_valid("Fhs.Infer", "effect_all_closed_inferred_unions", table == index,
                       kind="bounded", detail="512 inferred rows from ordinary cross-definition do and open pass.")
    probe = z3.BitVec("display_label", 9)
    rendered = z3.BitVecVal(0, 9)
    for i in range(9):
        rendered |= z3.If((probe & (1 << i)) != 0, z3.BitVecVal(observed[1 << i], 9),
                          z3.BitVecVal(0, 9))
    ledger.prove_valid("Fhs.Repl", "effect_browse_distinct_complete_singletons",
                       rendered == probe, kind="bounded",
                       detail="Decode the actual REPL singleton displays and reconstruct every union.")


def callbacks(ledger):
    """Observe the frontend's restrictions, inferred outputs and local instantiations."""
    def row(mask):
        return "[" + ",".join(label for i, label in enumerate(LABELS) if mask & (1 << i)) + "]"

    def bits(names):
        entries = names.split(", ") if names else []
        require(len(entries) == len(set(entries)), "duplicate inferred callback effect")
        return sum(1 << LABELS.index(s) for s in entries)

    def lookup(key, values):
        require(sorted(values) == list(range(512)), "incomplete callback matrix")
        xs = [z3.BitVecVal(values[i], 9) for i in range(512)]
        for i in range(9):
            xs = [z3.If(z3.Extract(i, i, key) == 1, b, a) for a, b in zip(xs[::2], xs[1::2])]
        return xs[0]

    program = ["module Main where", "main :: IO ()", "main = return ()"]
    for mask in range(512):
        peer = ((mask << 1) & 511) | (mask >> 8)
        t = "Effect " + row(mask) + " ()"
        program.extend([f"bound{mask} :: (Int -> {t}) -> {t}", f"bound{mask} f = f 42",
                        f"join{mask} f = bound{mask} f >> bound{peer} f",
                        f"polymorphic{mask} = do",
                        "  let local t = t >> printInt 1",
                        "  _ <- (local (return ()) :: Effect [Console] ())",
                        f"  local (return () :: {t})"])
    with tempfile.TemporaryDirectory() as d:
        Path(d, "Main.hs").write_text("\n".join(program) + "\n")
        p = subprocess.run([FHS, "--repl-browse=Main", "Main.hs"], cwd=d, timeout=60,
                           env=dict(os.environ, FASTHS_DIR=str(ROOT)), capture_output=True, text=True)
        require(p.returncode == 0, p.stderr)
    args, results, local = {}, {}, {}
    for i, a, b in re.findall(r"^join(\d+) :: \(Int -> Effect \[([^]]*)\] \(\)\) -> Effect \[([^]]*)\] \(\)$",
                              p.stdout, re.M):
        require(int(i) not in args, "duplicate callback declaration")
        args[int(i)], results[int(i)] = bits(a), bits(b)
    for i, names in re.findall(r"^polymorphic(\d+) :: Effect \[([^]]*)\] \(\)$", p.stdout, re.M):
        require(int(i) not in local, "duplicate local declaration")
        local[int(i)] = bits(names)
    x, y, a = z3.BitVecs("callback_mask independent_bound supplied_action", 9)
    peer = z3.RotateLeft(x, 1)
    ledger.prove_valid("Fhs.Effects", "effect_inferred_callback_bounds",
                       z3.And(lookup(x, args) == (x & peer), lookup(x, results) == (x | peer)),
                       kind="bounded", detail="Compiler output for 512 pairs of upper bounds related by bit rotation.")
    ledger.prove_valid("Fhs.Effects", "effect_callback_greatest_permitted_input",
                       ((a & (x & y)) == a) == z3.And((a & x) == a, (a & y) == a),
                       detail="Model. The intersection admits exactly the actions usable at both calls.")
    ledger.prove_valid("Fhs.Effects", "effect_local_lambda_independence",
                       lookup(x, local) == (x | 1), kind="bounded",
                       detail="All 512 actual rows, one local lambda called first under a Console-only bound.")


def boundaries(ledger):
    # Check the frontend on unused declarations, where MIR has no opportunity to intervene.
    symbol = 'foreign import ccall "entry" invoke :: Int -> '
    rows = ["Int", "IO Int", "Effect [Foreign] Int", "Effect [Console] Int", "Effect [Console,Foreign] Int"]
    declarations = ["", 'forward :: Int -> Int\nforward x = x\nforeign export ccall "entry" forward :: Int -> Int\n']
    for row in ("IO Int", "Effect [Console] Int"):
        declarations.append(f'forward :: Int -> {row}\nforward x = printInt x >> return x\n'
                            f'foreign export ccall "entry" forward :: Int -> {row}\n')
    origin, declaration = z3.BitVec("export_kind", 2), z3.BitVec("import_contract", 3)
    accepted = []
    with tempfile.TemporaryDirectory() as d:
        for i, prefix in enumerate(declarations):
            for j, ty in enumerate(rows):
                src = "module Main where\n" + prefix + symbol + ty + "\nmain :: IO ()\nmain = return ()\n"
                Path(d, "Main.hs").write_text(src)
                p = subprocess.run([FHS, "--repl-check", "Main.hs"], cwd=d, timeout=30,
                                   env=dict(os.environ, FASTHS_DIR=str(ROOT)), capture_output=True, text=True)
                if p.returncode == 0:
                    accepted.append(z3.And(origin == i, declaration == j))
                else:
                    require(p.returncode == 1 and any(s in p.stderr for s in
                            ("foreign import requires", "conflicting foreign signatures", "effect mismatch")), p.stderr)
    allowed = z3.Or(z3.And(origin == 0, z3.Or(declaration == 1, declaration == 2, declaration == 4)),
                    z3.And(origin == 1, declaration == 0),
                    z3.And(origin == 2, declaration == 1),
                    z3.And(origin == 3, z3.Or(declaration == 1, declaration == 4)))
    ledger.prove_valid("Fhs.Effects", "effect_foreign_reentry_matrix", z3.Or(*accepted) == allowed,
                       kind="bounded", detail="20 actual static imports. External, pure, opaque and Console exports.")


def dynamic_boundaries(ledger):
    # Do not use the declared FunPtr alone to rule out an export. A cast
    # can retain the address while changing the phantom type.
    rows = ("Int", "Effect [Console] Int", "IO Int")
    calls = ("Effect [Foreign] Int", "Effect [Console,Foreign] Int", "IO Int")
    origin, pointer, action = z3.BitVecs("dynamic_export dynamic_ptr dynamic_call", 2)
    addresses, imports = [], []
    with tempfile.TemporaryDirectory() as d:
        def accepts(decl):
            src = "module Main where\nimport Foreign.Ptr\n" + export + decl + "\nmain :: IO ()\nmain = return ()\n"
            Path(d, "Main.hs").write_text(src)
            p = subprocess.run([FHS, "--repl-check", "Main.hs"], cwd=d, timeout=30,
                               env=dict(os.environ, FASTHS_DIR=str(ROOT)), capture_output=True, text=True)
            if p.returncode:
                require(p.returncode == 1 and any(s in p.stderr for s in
                        ("conflicting foreign signatures", "effect mismatch")), p.stderr)
            return p.returncode == 0

        for i, result in enumerate(rows):
            body = "x" if i == 0 else "printInt x >> return x"
            export = (f"entry :: Int -> {result}\nentry x = {body}\n"
                      f'foreign export ccall "entry" entry :: Int -> {result}\n')
            for j, target in enumerate(rows):
                fp = f"FunPtr (Int -> {target})"
                if accepts(f'foreign import ccall "&entry" address :: {fp}'):
                    addresses.append(z3.And(origin == i, pointer == j))
                for k, ret in enumerate(calls):
                    if accepts(f'foreign import ccall "dynamic" call :: {fp} -> Int -> {ret}'):
                        imports.append(z3.And(origin == i, pointer == j, action == k))
    domain = z3.And(z3.ULT(origin, 3), z3.ULT(pointer, 3))
    address = z3.And(domain, (origin == 0) == (pointer == 0), z3.ULE(origin, pointer))
    dynamic = z3.And(domain, z3.ULT(action, 3), z3.ULE(origin, action), z3.ULE(pointer, action))
    ledger.prove_valid("Fhs.Effects", "effect_dynamic_export_and_callback_matrix",
                       z3.And(z3.Or(*addresses) == address, z3.Or(*imports) == dynamic),
                       kind="bounded", detail="9 address imports and 27 dynamic imports checked by the compiler. "
                                              "Pure, Console, opaque IO. Both local exports and callbacks constrain calls.")


def world_scope(ledger):
    # Vary the operation independently of how its World token is obtained.
    operations = ("primReadInt", "unIO readInt", "primArgCount")
    scopes = (r"probe = IO (\w -> OP w)", r"probe = OP World",
              r"probe w = OP w", r"probe = IO (\w -> \_ -> OP w)",
              r"probe = IO (\w -> let loop n token = if n < 1 then OP token else loop (n-1) token in loop 2 w)")
    op, scope = z3.BitVec("raw_operation", 2), z3.BitVec("world_context", 3)
    allowed = []
    with tempfile.TemporaryDirectory() as d:
        for i, primitive in enumerate(operations):
            for j, form in enumerate(scopes):
                body = form.replace("OP", primitive)
                Path(d, "Main.hs").write_text("module Main where\n" + body + "\nmain :: IO ()\nmain = return ()\n")
                p = subprocess.run([FHS, "--repl-check", "Main.hs"], cwd=d, timeout=30,
                                   env=dict(os.environ, FASTHS_DIR=str(ROOT)), capture_output=True, text=True)
                if p.returncode == 0:
                    allowed.append(z3.And(op == i, scope == j))
                else:
                    require(p.returncode == 1 and "World" in p.stderr, p.stderr)
    ledger.prove_valid("Fhs.Effects", "effect_world_scope_matrix",
                       z3.Or(*allowed) == z3.And(z3.ULT(op, 3), z3.Or(scope == 0, scope == 4)),
                       kind="bounded", detail="Three raw operations, five scopes including tail recursion and capture.")


def erasure(ledger, auditor):
    src = Path(__file__).with_name("EffectAudit.hs").read_text()
    erased, count = re.subn(r"Effect (?:\[[^]]*\]|e)", "IO", src)
    require(count == 6 and erased != src and "Effect " not in erased, "unexpected erasure fixture")
    x, token = z3.BitVec("effect_input", 64), z3.BitVec("world_token", 8)
    expected = z3.If(x < 0, x + 1, x ^ 13)
    for opt, passes in (("-O0", "none"), ("-O2", "all")):
        results = []
        for name, program in (("typed", src), ("legacy", erased)):
            ir, mir = compile_ir(program, name="EffectAudit", flags=(opt, "--mir-passes=" + passes),
                                 dump_mir=True)
            require(mir.strip() and "define i32 @fast_main" in ir, "missing IR")
            auditor.record_ir("EffectAudit_" + passes + "_" + name, ir,
                              verify_ir_safety(ir, require_main=True))
            if results:
                require(mir == previous_mir and ir == previous_ir, "row erasure changed MIR or LLVM")
            previous_ir, previous_mir = ir, mir
            ex = SymbolicExecutor(parse_module(ir))
            ok, result, cut, _ = ex.call(ex.find_function("EffectAudit_step"), [x, token])
            results.append((ok, result, cut))
        (ok1, a, cut1), (ok2, b, cut2) = results
        ledger.prove_valid("Fhs.Spec", "effect_erasure_llvm_" + passes,
                           z3.And(ok1, ok2, z3.Not(cut1), z3.Not(cut2), a == expected, a == b),
                           kind="translation_validation",
                           detail="Whole fixture identical MIR and LLVM. Symbolic step result for all i64 and i8 World inputs.")


def list_map_m(ledger, auditor):
    """Observe callbacks and IO failure in the emitted list worker, before and after optimization."""
    from verify_lib_edges import list_operation

    src = (ROOT / "tools/z3_verify/EffectMap.hs").read_text(encoding="utf-8")
    token = z3.BitVec("map_world", 8)
    inputs = z3.BitVecs("map_x0 map_x1 map_x2 map_x3", 64)
    outputs = z3.BitVecs("map_y0 map_y1 map_y2 map_y3", 64)
    empty = (("ptr", 0, ()), z3.BitVecVal(0, 64))
    checks = []
    for level, passes in (("-O0", "none"), ("-O2", "all")):
        flags = (level, "--mir-passes=" + passes)
        ir, mir = compile_ir(src, name="Main", flags=flags, dump_mir=True)
        legacy = re.sub(r"Effect (?:\[[^]]*\]|e)", "IO", src)
        require((ir, mir) == compile_ir(legacy, name="Main", flags=flags, dump_mir=True),
                "mapM effect erasure changed emitted code")
        auditor.record_ir("EffectMap_" + passes, ir, verify_ir_safety(ir, require_main=True))
        parsed = parse_module(ir)
        step = SymbolicExecutor(parsed).find_function("Main_step")
        workers = [fn for fn in parsed.functions.values()
                   if any(f"@{step}(" in line for block in fn.blocks.values() for line in block)]
        require(len(workers) == 1, "ambiguous mapM worker")
        worker = workers[0]
        # Model only the exact error flag read. No other instruction is removed.
        reads = 0
        for block in worker.blocks.values():
            for pos, line in enumerate(block):
                if line.endswith(" = load i8, ptr @fast_rt_io_err_flag"):
                    block[pos] = line.split(" = ")[0] + " = call i8 @model_map_error()"
                    reads += 1
        require(reads == 1, "expected one IO error check inside mapM")
        for n in range(5):
            for stop in range(n + 1):  # stop == n denotes success
                ex = SymbolicExecutor(parsed, max_loop_iters=5)
                mem, arg, calls, flags_read = {}, empty, [], []

                def callback(args, memory, path):
                    k = len(calls)
                    require(k < n and k == len(flags_read), "extra or unchecked mapM callback")
                    calls.append(z3.And(path, args[0] == inputs[k], args[1] == token))
                    return z3.BoolVal(True), outputs[k], memory

                def flag(args, memory, path):
                    require(not args and len(calls) == len(flags_read) + 1, "misplaced flag check")
                    flags_read.append(path)
                    error = len(calls) - 1 == stop
                    return z3.BoolVal(True), z3.BitVecVal(int(error), 8), memory

                ex.external_models = {step: callback, "model_map_error": flag, "fh_list_reverse": list_operation(ex)}
                for value in reversed(inputs[:n]):
                    ptr = ex._fresh_ptr()
                    mem[ptr[1]] = (value, arg)
                    arg = (ptr, empty[1])
                ok, (ptr, span), cut, out = ex.call(worker.name, [token, arg, empty], mem=mem)
                checks.extend([ok, z3.Not(cut), *calls, *flags_read,
                               len(calls) == len(flags_read) == min(stop + 1, n)])
                for expected in outputs[:n] if stop == n else ():
                    checks.append(span == 0)
                    require(ptr[0] == "ptr" and not ptr[2] and ptr[1] in out, "invalid mapM result cell")
                    value, (ptr, span) = out[ptr[1]]
                    checks.append(value == expected)
                checks.extend([span == 0, ptr == empty[0]])
    ledger.prove_valid("FastPrelude", "effect_mapM_callback_order_and_stop", z3.And(*checks),
                       kind="bounded", detail="Two LLVM workers. Linked lists of 0..4 symbolic Ints, "
                       "every failure position, modeled callbacks, IO flag and reverse, successful allocation.")

    # The accumulator at length n contains exactly the reversed output prefix.
    # Prepending y must preserve every old index and put y last on reversal.
    n, i, y = z3.Ints("map_length map_index map_value")
    old = z3.Array("map_reversed", z3.IntSort(), z3.IntSort())
    after = z3.If(n - i == 0, y, old[n - i - 1])
    ledger.prove_valid("FastPrelude", "effect_mapM_reverse_prefix",
                       z3.Implies(z3.And(0 <= i, i <= n),
                                  z3.And((n - i == 0) == (i == n),
                                         z3.Implies(i < n, z3.And(0 <= n - i - 1, n - i - 1 < n)),
                                         after == z3.If(i == n, y, old[n - 1 - i]))),
                       kind="inductive", logic=None, detail="Induction step on arbitrary mathematical list lengths.")


def run_all(ledger, auditor):
    transfer(ledger, auditor)
    closed_rows(ledger)
    callbacks(ledger)
    boundaries(ledger)
    dynamic_boundaries(ledger)
    world_scope(ledger)
    erasure(ledger, auditor)
    list_map_m(ledger, auditor)
