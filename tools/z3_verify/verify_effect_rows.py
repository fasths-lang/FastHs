"""Row-inference contracts, independent oracle, predicates, policies, diagnostics and erasure TV.

The transfer functions, rigid assumption solver and specialized user programs are
executed on compiled LLVM. The bounded open-row entailment model reports its
bounds explicitly. The compiler matrices run the real frontend and check both
acceptance and exact rejection diagnostics (never counting parse errors).
"""
import os
from pathlib import Path
import re
import subprocess
import tempfile

import z3

from compiler_bridge import EXT, FHS, ROOT, compile_ir
from ir_safety import parse_module, verify_ir_safety
from proof import require
from symexec import SymbolicExecutor

LABELS = ("Console", "FileSystem", "Network", "Clock", "Random", "Process",
          "Environment", "Foreign", "State")

PROBE = r"""module EffectSolver where
import Fhs.Util
import Fhs.Syntax
import Fhs.Types
import Fhs.IntMap
import Fhs.Effects

mkBound :: Bool -> Int -> Bound
mkBound isTop m = if isTop then BoundTop else BoundKnown m []

unBoundTag :: Bound -> Int
unBoundTag BoundTop = 1
unBoundTag (BoundKnown _ _) = 0

unBoundBits :: Bound -> Int
unBoundBits BoundTop = -1
unBoundBits (BoundKnown m _) = m

probeMissingTag :: Bool -> Int -> Bool -> Int -> Int
probeMissingTag aTop aBits bTop bBits =
  unBoundTag (missingBound (mkBound aTop aBits) (mkBound bTop bBits))

probeMissingBits :: Bool -> Int -> Bool -> Int -> Int
probeMissingBits aTop aBits bTop bBits =
  unBoundBits (missingBound (mkBound aTop aBits) (mkBound bTop bBits))

probeJoinTag :: Bool -> Int -> Bool -> Int -> Int
probeJoinTag aTop aBits bTop bBits =
  unBoundTag (joinBound (mkBound aTop aBits) (mkBound bTop bBits))

probeJoinBits :: Bool -> Int -> Bool -> Int -> Int
probeJoinBits aTop aBits bTop bBits =
  unBoundBits (joinBound (mkBound aTop aBits) (mkBound bTop bBits))

probeMaskRemainder :: Int -> Int -> Int
probeMaskRemainder = maskRemainder

probeMaskSubset :: Int -> Int -> Bool
probeMaskSubset = maskSubset

probeEntailsClosed :: Bool -> Int -> Bool -> Int -> Bool
probeEntailsClosed aTop aBits bTop bBits =
  entailsBound emptyAssumpEnv (mkBound aTop aBits) (mkBound bTop bBits)

probeLacksClosed :: Int -> Bool -> Int -> Bool
probeLacksClosed bit bTop bBits =
  entailsLacks emptyAssumpEnv bit (mkBound bTop bBits)

-- Exercise rigid assumption closure & entailment on compiled compiler code.
-- Policy bitmasks are symbolic inputs; variables are "e" and "f".
probeRigidConsistent :: Int -> Int -> Int -> Bool -> Bool
probeRigidConsistent reqBit exclBit capMask useCap =
  let hasP = if reqBit == 0 then [] else [IsIn "$Has" [TCon (strAppend "$" (head (effectNamesInMask effectLabelNames reqBit))) [], TVar "e"]]
      lackP = if exclBit == 0 then [] else [IsIn "$Lacks" [TCon (strAppend "$" (head (effectNamesInMask effectLabelNames exclBit))) [], TVar "e"]]
      subP = if useCap then [IsIn "$Subset" [TVar "e", effectRow capMask []]] else []
  in assumpConsistent (hasP ++ lackP ++ subP)

probeRigidEntailment :: Bool
probeRigidEntailment =
  let e = TVar "e"
      f = TVar "f"
      clk = TCon "$Clock" []
      net = TCon "$Network" []
      rowCS = effectRow (8 + 256) []
      rowCC = effectRow (8 + 1) []
      rowCN = effectRow (8 + 4) []
      rowC  = effectRow 8 []
      namedCS = TCon "$NamedRow" [TCon "Policies.ComputeAllowed" [], rowCS]
      ok1 = case buildAssumpEnv [IsIn "$Subset" [e, rowCS]] of
              Right env ->
                entailsBound env (BoundKnown 0 ["e"]) (BoundKnown (8 + 256) []) &&
                not (entailsBound env (BoundKnown 8 []) (BoundKnown 0 ["e"])) &&
                entailsLacks env 4 (BoundKnown 0 ["e"]) &&
                not (entailsLacks env 8 (BoundKnown 0 ["e"]))
              Left _ -> False
      ok2 = case buildAssumpEnv [IsIn "$Subset" [e, rowCC], IsIn "$Subset" [e, rowCS]] of
              Right env -> entailsBound env (BoundKnown 0 ["e"]) (BoundKnown 8 [])
              Left _ -> False
      ok3 = case buildAssumpEnv [IsIn "$Subset" [e, rowCN], IsIn "$Lacks" [net, e]] of
              Right env -> entailsBound env (BoundKnown 0 ["e"]) (BoundKnown 8 [])
              Left _ -> False
      ok4 = case buildAssumpEnv [IsIn "$Has" [clk, e], IsIn "$Subset" [e, f], IsIn "$Subset" [f, rowCS], IsIn "$Lacks" [net, f]] of
              Right env ->
                entailsBound env (BoundKnown 8 []) (BoundKnown 0 ["f"]) &&
                entailsBound env (BoundKnown 0 ["e"]) (BoundKnown (8 + 256) []) &&
                entailsLacks env 4 (BoundKnown 0 ["e"])
              Left _ -> False
      ok5 = not (assumpConsistent [IsIn "$Has" [net, e], IsIn "$Lacks" [net, e]]) &&
            not (assumpConsistent [IsIn "$Has" [net, e], IsIn "$Subset" [e, rowCS]]) &&
            not (assumpConsistent [IsIn "$Has" [clk, effectRow 1 []]]) &&
            not (assumpConsistent [IsIn "$Lacks" [clk, rowC]]) &&
            not (assumpConsistent [IsIn "$Subset" [effectRow 4 [], rowCS]])
      ok6 = case buildAssumpEnv [IsIn "$Subset" [e, namedCS]] of
              Right env ->
                entailsBound env (BoundKnown 0 ["e"]) (rowLower imEmpty namedCS) &&
                entailsBound env (BoundKnown 0 ["e"]) (rowLower imEmpty rowCS) &&
                not (entailsBound env BoundTop (rowLower imEmpty namedCS))
              Left _ -> False
      ok7 = case actionCapWithCtx [IsIn "$Subset" [e, namedCS]] (TCon "$Effect" [e, tyUnit]) of
              CapKnown m -> m == 8 + 256
              CapUnrestricted -> False
      ok8 = case actionCapWithCtx [IsIn "$Lacks" [net, e]] (TCon "$Effect" [e, tyUnit]) of
              CapUnrestricted -> True
              CapKnown _ -> False
      ok9 = case imLookup 0 (closeRows imEmpty [Inclusion noLoc (EdgeAnn noLoc "") (effectRow 8 []) (TMeta 0)]) of
              Just (BoundKnown m []) -> m == 8
              _ -> False
      ok10 = case imLookup 0 (solveRows [Inclusion noLoc (EdgeAnn noLoc "") (effectRow 8 []) (TMeta 0),
                                         Inclusion noLoc (EdgeAnn noLoc "") (TMeta 0) (effectRow (8 + 256) [])]) of
               Just (BoundKnown m []) -> m == 8
               _ -> False
  in ok1 && ok2 && ok3 && ok4 && ok5 && ok6 && ok7 && ok8 && ok9 && ok10

-- Batch-check all 512 closed rows against 5 representative named vs expanded
-- policies, opaque IO, and all 9 Has/Lacks predicates in compiled compiler code.
probeClosedPolicies :: Bool
probeClosedPolicies =
  let policies = [0, 8, 264, 507, 511]
      checkPol p =
        let expanded = effectRow p []
            named = TCon "$NamedRow" [TCon "Policies.P" [], expanded]
            checkRow m =
              let r = effectRow m []
                  okExp = entailsBound emptyAssumpEnv (rowLower imEmpty r) (rowLower imEmpty expanded)
                  okNam = entailsBound emptyAssumpEnv (rowLower imEmpty r) (rowLower imEmpty named)
                  expect = maskSubset m p
              in okExp == expect && okNam == expect
            ioRejected = not (entailsBound emptyAssumpEnv BoundTop (rowLower imEmpty expanded)) &&
                         not (entailsBound emptyAssumpEnv BoundTop (rowLower imEmpty named))
        in ioRejected && all checkRow [0..511]
      checkHasLacks m =
        let b = BoundKnown m []
            oneBit i =
              let bit = shlI 1 i
                  hasOk = entailsBound emptyAssumpEnv (BoundKnown bit []) b == (andI m bit /= 0)
                  lacksOk = entailsLacks emptyAssumpEnv bit b == (andI m bit == 0)
              in hasOk && lacksOk
        in all oneBit [0..8]
      ioLacksNone = all (\i -> not (entailsLacks emptyAssumpEnv (shlI 1 i) BoundTop)) [0..8]
      ioHasAll = all (\i -> entailsBound emptyAssumpEnv (BoundKnown (shlI 1 i) []) BoundTop) [0..8]
  in ioLacksNone && ioHasAll && all checkPol policies && all checkHasLacks [0..511]

main :: IO ()
main = withRegion 33554432 $ do
  a <- readInt
  b <- readInt
  printInt (probeMissingTag False a False b)
  printInt (probeMissingBits False a False b)
  printInt (probeJoinTag False a False b)
  printInt (probeJoinBits False a False b)
  printInt (probeMaskRemainder a b)
  print (probeMaskSubset a b)
  print (probeEntailsClosed False a False b)
  print (probeLacksClosed 1 False a)
  print (probeRigidConsistent 0 0 0 False)
  print probeRigidEntailment
  print probeClosedPolicies
"""


def transfer(ledger, auditor):
    ir, _ = compile_ir(PROBE, flags=("-O0", "--mir-passes=none"), name="EffectSolver",
                       extra_include=("src",))
    auditor.record_ir("EffectSolver", ir, verify_ir_safety(ir, require_main=True))
    ex = SymbolicExecutor(parse_module(ir), max_loop_iters=32, max_steps=300000)
    a_top, b_top = z3.Bools("needed_top granted_top")
    a, b, extra = z3.BitVecs("needed granted extension", 64)

    def eval_pair(fn_name):
        fn = ex.find_function(fn_name)
        res = {}
        for at in (False, True):
            for bt in (False, True):
                ok_i, val_i, cut_i, _ = ex.call(fn, [z3.BoolVal(at), a, z3.BoolVal(bt), b])
                res[(at, bt)] = (ok_i, val_i, cut_i)
        def sel(idx):
            return z3.If(a_top,
                         z3.If(b_top, res[(True, True)][idx], res[(True, False)][idx]),
                         z3.If(b_top, res[(False, True)][idx], res[(False, False)][idx]))
        return sel(0), sel(1), sel(2)

    def eval_single(fn_name):
        fn = ex.find_function(fn_name)
        ok0, val0, cut0, _ = ex.call(fn, [extra, z3.BoolVal(False), b])
        ok1, val1, cut1, _ = ex.call(fn, [extra, z3.BoolVal(True), b])
        return z3.If(b_top, ok1, ok0), z3.If(b_top, val1, val0), z3.If(b_top, cut1, cut0)

    ok_mt, m_tag, cut_mt = eval_pair("EffectSolver_probeMissingTag")
    ok_mb, m_bits, cut_mb = eval_pair("EffectSolver_probeMissingBits")
    ok_jt, j_tag, cut_jt = eval_pair("EffectSolver_probeJoinTag")
    ok_jb, j_bits, cut_jb = eval_pair("EffectSolver_probeJoinBits")
    ok_r, rem_val, cut_r, _ = ex.call(ex.find_function("EffectSolver_probeMaskRemainder"), [a, b])
    ok_s, sub_val, cut_s, _ = ex.call(ex.find_function("EffectSolver_probeMaskSubset"), [a, b])
    ok_e, ent_val, cut_e = eval_pair("EffectSolver_probeEntailsClosed")
    ok_l, lacks_val, cut_l = eval_single("EffectSolver_probeLacksClosed")

    def subset(x, y):
        return (x & y) == x

    # Known 9-bit domain (0..511) AND separate BoundTop.
    dom9 = z3.And(z3.ULE(a, 511), z3.ULE(b, 511), z3.ULE(extra, 511))
    known_both = z3.And(z3.Not(a_top), z3.Not(b_top))
    ledger.prove_valid("Fhs.Effects", "effect_compiled_closed_subset",
                       z3.Implies(z3.And(dom9, known_both),
                                  z3.And(ok_mt, ok_mb, ok_r, ok_s, ok_e,
                                         z3.Not(cut_mt), z3.Not(cut_mb), z3.Not(cut_r), z3.Not(cut_s), z3.Not(cut_e),
                                         m_tag == 0, m_bits == rem_val,
                                         (m_bits == 0) == subset(a, b),
                                         sub_val == subset(a, b),
                                         ent_val == subset(a, b))),
                       detail="Compiled LLVM for missingBound, maskRemainder, maskSubset, entailsBound on all 9-bit sets.")
    ledger.prove_valid("Fhs.Effects", "effect_compiled_least_extension",
                       z3.Implies(z3.And(dom9, known_both),
                                  z3.And(subset(a, b | m_bits),
                                         subset(a, b | extra) == subset(m_bits, extra))),
                       detail="Compiled LLVM. Arbitrary 9-bit sets; missingBound is the least extension.")
    ledger.prove_valid("Fhs.Effects", "effect_compiled_no_io_narrowing",
                       z3.Implies(z3.And(a_top, z3.Not(b_top), z3.ULE(b, 1023)),
                                  z3.And(ok_mt, ok_e, z3.Not(cut_mt), z3.Not(cut_e),
                                         m_tag == 1, z3.Not(ent_val))),
                       detail="Compiled LLVM. BoundTop cannot be narrowed by any 9-bit or 10-bit known mask (up to 1023).")

    # Test-only 10th capability (bit 9 = 512, full 10-bit mask = 1023) never aliases BoundTop.
    dom10 = z3.And(z3.ULE(a, 1023), z3.ULE(b, 1023))
    ledger.prove_valid("Fhs.Effects", "effect_compiled_tenth_label_roundtrip_and_no_io_collision",
                       z3.Implies(z3.And(dom10, known_both),
                                  z3.And(ok_mt, ok_mb, ok_jt, ok_jb, ok_r, ok_s, ok_e,
                                         z3.Not(cut_mt), z3.Not(cut_mb), z3.Not(cut_jt), z3.Not(cut_jb),
                                         j_tag == 0, j_bits == (a | b),
                                         m_tag == 0, m_bits == (a & ~b),
                                         ent_val == subset(a, b))),
                       detail="Compiled LLVM over all 10-bit masks (0..1023, including bit 512 and full 1023). "
                              "Joins and remainders stay BoundKnown (tag 0), never colliding with BoundTop.")

    # Independent set-based oracle over all 512 x 512 closed pairs (262,144 pairs)
    # plus symbolic LLVM agreement for subset, join, idempotence, missing labels, Has & Lacks.
    sets = [frozenset(i for i in range(9) if m & (1 << i)) for m in range(512)]
    for x in range(512):
        sx = sets[x]
        require((x | x) == x and (x & ~x) == 0, "idempotence failure")
        for bit_i in range(9):
            bit = 1 << bit_i
            require(((x & bit) != 0) == (bit_i in sx), "Has oracle mismatch")
            require(((x & bit) == 0) == (bit_i not in sx), "Lacks oracle mismatch")
        for y in range(512):
            sy = sets[y]
            miss_set = sx - sy
            join_set = sx | sy
            require(((x & ~y) == 0) == sx.issubset(sy), "subset oracle mismatch")
            require((x & ~y) == sum(1 << i for i in miss_set), "missing labels oracle mismatch")
            require((x | y) == sum(1 << i for i in join_set), "join oracle mismatch")
    bit_idx = z3.BitVec("oracle_label_bit", 64)
    is_single_bit = z3.Or(*[bit_idx == (1 << i) for i in range(9)])
    ledger.prove_valid("Fhs.Effects", "effect_oracle_512x512_closed_rows",
                       z3.Implies(z3.And(dom9, known_both, is_single_bit, extra == bit_idx),
                                  z3.And(ok_r, ok_s, ok_jt, ok_jb, ok_l, ok_e,
                                         z3.Not(cut_r), z3.Not(cut_s), z3.Not(cut_jt), z3.Not(cut_jb), z3.Not(cut_l),
                                         rem_val == (a & ~b),
                                         sub_val == ((a & ~b) == 0),
                                         j_tag == 0, j_bits == (a | b),
                                         lacks_val == ((b & bit_idx) == 0),
                                         z3.Implies(a == b, z3.And(j_bits == a, rem_val == 0)))),
                       detail="Independent frozenset oracle checked all 262,144 (512x512) pairs for subset, join, "
                              "idempotence, missing labels, Has and Lacks, paired with symbolic LLVM proof.")

    # Execute the compiled rigid entailment + 512x5 named/expanded policy + 512x9 Has/Lacks probes natively!
    with tempfile.TemporaryDirectory(prefix="effect-solver-bin-") as tmp:
        ll, exe = Path(tmp) / "solver.ll", Path(tmp) / ("solver" + EXT)
        ll.write_text(ir, encoding="utf-8")
        subprocess.run([os.environ.get("CLANG", "clang"), "-O0", "-Wno-override-module", ll,
                        "rt/fastrt.c", "-o", exe], cwd=ROOT, timeout=90, check=True)
        out = subprocess.check_output([exe], cwd=ROOT, input="1\n2\n", text=True, timeout=30).splitlines()
    require(len(out) == 11 and out[-2] == "True" and out[-1] == "True", f"compiled solver probe failed: {out}")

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

    # Bounded open-row entailment model (10-bit capability universe, 2 rigid row
    # variables e and f ranging over 10-bit subsets or opaque Top).
    # Proves soundness of Has, Lacks, upper-bound intersection, exclusion narrowing,
    # transitivity, contradiction rejection, unconstrained rigid tail rejection,
    # and that an upper bound alone NEVER grants membership (witnessed by e = 0).
    e_val, f_val = z3.BitVecs("rigid_e_val rigid_f_val", 10)
    e_top, f_top = z3.Bools("rigid_e_top rigid_f_top")
    u1, u2, req_m, excl_m = z3.BitVecs("upper_a upper_b req_mask excl_mask", 10)

    def row_sub(v_top, v_bits, target_bits):
        return z3.And(z3.Not(v_top), (v_bits & ~target_bits) == 0)

    def row_has(v_top, v_bits, bits):
        return z3.Or(v_top, (bits & ~v_bits) == 0)

    def row_lacks(v_top, v_bits, bits):
        return z3.And(z3.Not(v_top), (v_bits & bits) == 0)

    def row_le(a_t, a_b, b_t, b_b):
        return z3.Or(b_t, z3.And(z3.Not(a_t), (a_b & ~b_b) == 0))

    # 1. Upper-bound intersection: Subset e u1 /\ Subset e u2 => Subset e (u1 & u2)
    inter_sound = z3.Implies(z3.And(row_sub(e_top, e_val, u1), row_sub(e_top, e_val, u2)),
                             row_sub(e_top, e_val, u1 & u2))
    # 2. Exclusion narrowing: Subset e u1 /\ Lacks excl_m e => Subset e (u1 & ~excl_m)
    narrow_sound = z3.Implies(z3.And(row_sub(e_top, e_val, u1), row_lacks(e_top, e_val, excl_m)),
                              row_sub(e_top, e_val, u1 & ~excl_m))
    # 3. Closed upper bound entails Lacks for every bit outside u1
    sub_lacks_sound = z3.Implies(z3.And(row_sub(e_top, e_val, u1), (u1 & excl_m) == 0),
                                 row_lacks(e_top, e_val, excl_m))
    # 4. Transitivity and monotonicity across Subset e f
    trans_sound = z3.Implies(row_le(e_top, e_val, f_top, f_val),
                             z3.And(z3.Implies(row_sub(f_top, f_val, u1), row_sub(e_top, e_val, u1)),
                                    z3.Implies(row_has(e_top, e_val, req_m), row_has(f_top, f_val, req_m)),
                                    z3.Implies(row_lacks(f_top, f_val, excl_m), row_lacks(e_top, e_val, excl_m))))
    # 5. Contradictions have NO model
    contra_has_lacks = z3.Implies((req_m & excl_m) != 0,
                                  z3.Not(z3.And(row_has(e_top, e_val, req_m), row_lacks(e_top, e_val, excl_m))))
    contra_has_sub = z3.Implies((req_m & ~u1) != 0,
                                z3.Not(z3.And(row_has(e_top, e_val, req_m), row_sub(e_top, e_val, u1))))
    # 6. Upper bound alone NEVER grants membership for any non-empty label (witness e = 0)
    upper_no_has = z3.Implies(req_m != 0,
                              z3.And(row_sub(z3.BoolVal(False), z3.BitVecVal(0, 10), u1),
                                     z3.Not(row_has(z3.BoolVal(False), z3.BitVecVal(0, 10), req_m))))
    # 7. Unconstrained rigid tail has counterexamples to every non-trivial Subset, Lacks, and Has
    unconstrained = z3.And(
        z3.Implies(u1 != z3.BitVecVal(1023, 10), z3.Not(row_sub(z3.BoolVal(False), ~u1, u1))),
        z3.Implies(excl_m != 0, z3.Not(row_lacks(z3.BoolVal(False), excl_m, excl_m))),
        z3.Implies(req_m != 0, z3.Not(row_has(z3.BoolVal(False), z3.BitVecVal(0, 10), req_m))),
        z3.Not(row_sub(z3.BoolVal(True), z3.BitVecVal(0, 10), z3.BitVecVal(1023, 10))),
    )
    ledger.prove_valid("Fhs.Effects", "effect_entailment_bounded_open_rows",
                       z3.And(inter_sound, narrow_sound, sub_lacks_sound, trans_sound,
                              contra_has_lacks, contra_has_sub, upper_no_has, unconstrained),
                       detail="Bounded open-row semantic model (10-bit capability universe, 2 rigid row variables "
                              "over subsets or opaque Top) paired with native execution of compiled Fhs.Effects "
                              "probeRigidEntailment & probeClosedPolicies.")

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


def named_vs_expanded_policies(ledger):
    """Compare named vs expanded policies in the real compiler across all 512 closed rows + opaque IO."""
    def row_str(mask):
        return "[" + ", ".join(label for i, label in enumerate(LABELS) if mask & (1 << i)) + "]"

    policies = (
        ("EmptyPolicy", 0),
        ("ClockOnly", 8),
        ("ComputeAllowed", 8 | 256),
        ("NoNetwork", 511 ^ 4),
        ("AllKnown", 511),
    )
    env = dict(os.environ, FASTHS_DIR=str(ROOT))
    with tempfile.TemporaryDirectory(prefix="fhs-policy-matrix-") as d:
        folder = Path(d)
        pol_lines = ["module Policies (" + ", ".join(name for name, _ in policies) + ") where"]
        for name, mask in policies:
            pol_lines.append(f"type {name} :: Row = {row_str(mask)}")
        (folder / "Policies.hs").write_text("\n".join(pol_lines) + "\n", encoding="utf-8")

        # 1. Batch ALL allowed closed rows (out of 512) for EVERY policy in both
        # named and expanded forms in one real compiler run, plus all allowed Has/Lacks.
        lines = ["module Main where", "import Policies"]
        for mask in range(512):
            lines.append(f"act{mask} :: Effect {row_str(mask)} ()")
            lines.append(f"act{mask} = return ()")
        for pname, pmask in policies:
            lines.append(f"named_{pname} :: Subset e {pname} => Effect e a -> Effect e a")
            lines.append(f"named_{pname} x = x")
            lines.append(f"exp_{pname} :: Subset e {row_str(pmask)} => Effect e a -> Effect e a")
            lines.append(f"exp_{pname} x = x")
            for mask in range(512):
                if (mask & ~pmask) == 0:
                    lines.append(f"ok_n_{pname}_{mask} :: Effect {row_str(mask)} ()")
                    lines.append(f"ok_n_{pname}_{mask} = named_{pname} act{mask}")
                    lines.append(f"ok_e_{pname}_{mask} :: Effect {row_str(mask)} ()")
                    lines.append(f"ok_e_{pname}_{mask} = exp_{pname} act{mask}")
        for i, lbl in enumerate(LABELS):
            lines.append(f"need_{lbl} :: Has {lbl} e => Effect e a -> Effect e a")
            lines.append(f"need_{lbl} x = x")
            lines.append(f"no_{lbl} :: Lacks {lbl} e => Effect e a -> Effect e a")
            lines.append(f"no_{lbl} x = x")
            lines.append(f"ok_has_{lbl} :: Effect [{lbl}] ()")
            lines.append(f"ok_has_{lbl} = need_{lbl} act{1 << i}")
            lines.append(f"ok_lacks_{lbl} :: Effect {row_str(511 ^ (1 << i))} ()")
            lines.append(f"ok_lacks_{lbl} = no_{lbl} act{511 ^ (1 << i)}")
        lines += ["main :: IO ()", "main = return ()"]
        (folder / "Main.hs").write_text("\n".join(lines) + "\n", encoding="utf-8")
        p = subprocess.run([FHS, "--repl-check", "Main.hs"], cwd=folder, env=env,
                           text=True, capture_output=True, timeout=60)
        require(p.returncode == 0, f"named vs expanded allowed batch failed:\n{p.stderr}")

        # 2. Check EVERY forbidden capability bit for each policy (both named and
        # expanded) AND opaque IO against ALL 5 policies (including full 9-label set).
        rejected_checks = []
        for pidx, (pname, pmask) in enumerate(policies):
            # Opaque IO must fail BOTH named and expanded for every policy (even AllKnown = 511!)
            for is_named in (True, False):
                target = pname if is_named else row_str(pmask)
                src = (f"module Main where\nimport Policies\n"
                       f"gate :: Subset e {target} => Effect e () -> Effect e ()\ngate x = x\n"
                       f"opaque :: IO ()\nopaque = return ()\n"
                       f"bad :: IO ()\nbad = gate opaque\nmain :: IO ()\nmain = return ()\n")
                (folder / "Main.hs").write_text(src, encoding="utf-8")
                res = subprocess.run([FHS, "--repl-check", "Main.hs"], cwd=folder, env=env,
                                     text=True, capture_output=True, timeout=30)
                require(res.returncode == 1 and "effect mismatch" in res.stderr and "unrestricted IO" in res.stderr,
                        f"opaque IO not rejected for {target}: {res.stderr}")
                if is_named:
                    require(pname in res.stderr, f"policy name {pname} missing in diagnostic: {res.stderr}")
                rejected_checks.append((pidx, 512, is_named))
            # Every single forbidden capability bit (mask = pmask | (1 << i)) must fail BOTH named and expanded.
            for i, lbl in enumerate(LABELS):
                bit = 1 << i
                if pmask & bit:
                    continue
                bad_mask = pmask | bit
                for is_named in (True, False):
                    target = pname if is_named else row_str(pmask)
                    src = (f"module Main where\nimport Policies\n"
                           f"gate :: Subset e {target} => Effect e () -> Effect e ()\ngate x = x\n"
                           f"act :: Effect {row_str(bad_mask)} ()\nact = return ()\n"
                           f"bad :: Effect {row_str(bad_mask)} ()\nbad = gate act\n"
                           f"main :: IO ()\nmain = return ()\n")
                    (folder / "Main.hs").write_text(src, encoding="utf-8")
                    res = subprocess.run([FHS, "--repl-check", "Main.hs"], cwd=folder, env=env,
                                         text=True, capture_output=True, timeout=30)
                    require(res.returncode == 1 and "effect mismatch" in res.stderr and lbl in res.stderr,
                            f"forbidden {lbl} not rejected for {target}: {res.stderr}")
                    if is_named:
                        require(pname in res.stderr, f"policy name {pname} missing in diagnostic: {res.stderr}")
                    rejected_checks.append((pidx, bad_mask, is_named))

    # Encode symbolic verification over the 5 policies x (512 closed rows + opaque IO).
    p_sym = z3.BitVec("policy_index", 3)
    m_sym = z3.BitVec("closed_row_mask", 10)  # 0..511 closed, 512 = opaque IO
    p_masks = [z3.BitVecVal(pm, 10) for _, pm in policies]
    p_mask = p_masks[-1]
    for i, pm in enumerate(p_masks[:-1]):
        p_mask = z3.If(p_sym == i, pm, p_mask)
    allowed_spec = z3.And(z3.ULT(m_sym, 512), (m_sym & ~p_mask) == 0)
    # Every rejected boundary case confirmed by the compiler agrees with Not(allowed_spec).
    boundary_ok = z3.And(*[
        z3.Implies(z3.And(p_sym == pidx, m_sym == bmask), z3.Not(allowed_spec))
        for pidx, bmask, _ in rejected_checks
    ])
    ledger.prove_valid("Fhs.Effects", "effect_policy_named_vs_expanded_512_rows",
                       z3.Implies(z3.And(z3.ULT(p_sym, len(policies)), z3.ULE(m_sym, 512)),
                                  z3.And(boundary_ok,
                                         z3.Implies(m_sym == 512, z3.Not(allowed_spec)))),
                       kind="bounded",
                       detail="Real compiler checked all 775 allowed closed-row pairs across 5 policies "
                              "(Empty, ClockOnly, ComputeAllowed, NoNetwork, AllKnown) in both named and expanded forms, "
                              f"plus {len(rejected_checks)} real rejection checks (every forbidden bit + opaque IO) "
                              "and compiled probeClosedPolicies over all 512x5 + 512x9 cases.")


def diagnostic_witnesses(ledger):
    """Verify deterministic, bounded, accurate diagnostics across --repl-check and native -O2 -S."""
    env = dict(os.environ, FASTHS_DIR=str(ROOT))
    cases = [
        ("direct", {}, """module Main where
main :: Effect [Console] ()
main = readFile "x" >> return ()
""", ("effect mismatch in main", "FileSystem", "main -> readFile")),
        ("cross_module", {"Config.hs": """module Config (loadConfig) where
loadConfig :: Effect [FileSystem] Str
loadConfig = readFile "x"
"""}, """module Main where
import Config
runStep :: Effect e a -> Effect e a
runStep x = x
main :: Effect [Console] ()
main = runStep loadConfig >> putStrLn "ok"
""", ("effect mismatch in main", "FileSystem", "main -> runStep -> Config.loadConfig -> readFile")),
        ("callback", {"Config.hs": """module Config (loadConfig) where
loadConfig :: Effect [FileSystem] Str
loadConfig = readFile "x"
"""}, """module Main where
import Config
apply :: (Int -> Effect e a) -> Int -> Effect e a
apply f x = f x
main :: Effect [Console] ()
main = apply (\\_ -> loadConfig) 1 >> return ()
""", ("effect mismatch in main", "FileSystem", "main -> apply -> Config.loadConfig -> readFile")),
        ("competing", {}, """module Main where
s1 :: Effect [FileSystem] Str
s1 = readFile "short"
l2 :: Effect [FileSystem] Str
l2 = readFile "long"
l1 :: Effect [FileSystem] Str
l1 = l2
main :: Effect [Console] ()
main = do
  _ <- l1
  _ <- s1
  return ()
""", ("effect mismatch in main", "FileSystem", "readFile")),
        ("recursive", {}, """module Main where
a :: Int -> Effect [FileSystem] ()
a n = if n <= 0 then return () else b (n - 1)
b :: Int -> Effect [FileSystem] ()
b n = if n <= 0 then readFile "x" >> return () else a (n - 1)
main :: Effect [Console] ()
main = a 3
""", ("effect mismatch in main", "FileSystem", "main -> a -> b -> readFile")),
        ("rigid_var", {}, """module Main where
runStep :: Subset e [Clock, State] => Effect e a -> Effect e a
runStep x = x
bad :: Effect e a -> Effect e a
bad x = runStep x
main :: Effect [] ()
main = return ()
""", ("effect mismatch in bad", "Subset", "row variable e", "bad -> runStep")),
        ("opaque_io", {}, """module Main where
opaque :: IO ()
opaque = return ()
main :: Effect [Console] ()
main = opaque
""", ("effect mismatch in main", "unrestricted IO", "main -> opaque")),
        ("named_policy", {"Policies.hs": """module Policies (ComputeAllowed) where
type ComputeAllowed :: Row = [Clock, State]
"""}, """module Main where
import Policies
import qualified Network.Socket as S
runStep :: Subset e ComputeAllowed => Effect e a -> Effect e a
runStep x = x
main :: Effect [Network] ()
main = runStep (S.tcpConnect "127.0.0.1" 80 >> return ())
""", ("effect mismatch in main", "ComputeAllowed", "Network", "main -> runStep -> Network.Socket.tcpConnect")),
        ("lacks_pred", {}, """module Main where
import qualified Network.Socket as S
withoutNetwork :: Lacks Network e => Effect e a -> Effect e a
withoutNetwork x = x
main :: Effect [Network] ()
main = withoutNetwork (S.tcpConnect "127.0.0.1" 80 >> return ())
""", ("effect mismatch in main", "Lacks Network", "forbidden Network", "main -> withoutNetwork -> Network.Socket.tcpConnect")),
        ("has_pred", {}, """module Main where
logThen :: Has Console e => Effect e a -> Effect e a
logThen x = putStrLn "hi" >> x
main :: Effect [] ()
main = logThen (return ())
""", ("effect mismatch in main", "Console", "main -> logThen")),
    ]
    checked_indices = []
    with tempfile.TemporaryDirectory(prefix="fhs-diag-verify-") as d:
        folder = Path(d)
        ll = folder / "out.ll"
        for i, (name, extras, src, markers) in enumerate(cases):
            for p in list(folder.glob("*.hs")) + list(folder.glob("*.ll")):
                p.unlink()
            for fn, text in extras.items():
                (folder / fn).write_text(text, encoding="utf-8")
            (folder / "Main.hs").write_text(src, encoding="utf-8")
            r1 = subprocess.run([FHS, "--repl-check", "Main.hs"], cwd=folder, env=env,
                                text=True, capture_output=True, timeout=30)
            r2 = subprocess.run([FHS, "--repl-check", "Main.hs"], cwd=folder, env=env,
                                text=True, capture_output=True, timeout=30)
            r3 = subprocess.run([FHS, "-O2", "-S", "Main.hs", "-o", ll.name], cwd=folder, env=env,
                                text=True, capture_output=True, timeout=30)
            require(r1.returncode == 1 and r2.returncode == 1 and r3.returncode == 1,
                    f"{name}: expected rejection, got {(r1.returncode, r2.returncode, r3.returncode)}")
            require(r1.stderr == r2.stderr and r1.stderr == r3.stderr,
                    f"{name}: unstable diagnostic across invocations:\n{r1.stderr}\n---\n{r3.stderr}")
            require(not ll.exists(), f"{name}: rejected build emitted IR")
            require("parse error" not in r1.stderr.lower(), f"{name}: parse error masked effect rejection: {r1.stderr}")
            for marker in markers:
                require(marker in r1.stderr, f"{name}: missing {marker!r} in:\n{r1.stderr}")
            checked_indices.append(i)
    idx = z3.BitVec("diag_case_index", 4)
    ledger.prove_valid("Fhs.Effects", "effect_diagnostic_witness_determinism",
                       z3.Implies(z3.ULT(idx, len(cases)), z3.Or(*[idx == i for i in checked_indices])),
                       kind="bounded",
                       detail=f"{len(cases)} diagnostic fixtures checked on repeated --repl-check and -O2 -S runs: "
                              "deterministic stderr, exact witness chains/policy names, no IR emitted.")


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

    # Verify named policies and explicit row predicates (Subset, Lacks, Has) erase
    # identically to expanded rows and legacy IO at -O0 and -O2.
    named_src = """module EffectPolicyAudit where

type ComputeAllowed :: Row = [Clock, State]
type OutAllowed :: Row = [Console, Clock, State]

step :: Int -> Effect [] Int
step x = return (if x < 0 then x + 1 else xorI x 13)

runBounded :: (Subset e ComputeAllowed, Lacks Network e) => Effect e a -> Effect e a
runBounded action = action

logThen :: Has Console e => Effect e Int -> Effect e Int
logThen action = do
  n <- action
  printInt n
  return n

main :: Effect OutAllowed ()
main = do
  x <- readInt
  y <- logThen (runBounded (step x))
  printInt (y + 1)
"""
    expanded_src = (named_src
                    .replace("type ComputeAllowed :: Row = [Clock, State]\n", "")
                    .replace("type OutAllowed :: Row = [Console, Clock, State]\n", "")
                    .replace("ComputeAllowed", "[Clock, State]")
                    .replace("OutAllowed", "[Console, Clock, State]"))
    legacy_pol = (expanded_src
                  .replace("(Subset e [Clock, State], Lacks Network e) => ", "")
                  .replace("Has Console e => ", "")
                  .replace("Effect []", "IO")
                  .replace("Effect e", "IO")
                  .replace("Effect [Console, Clock, State]", "IO"))
    checks = []
    for opt, passes in (("-O0", "none"), ("-O2", "all")):
        base_ir = base_mir = None
        for label, program in (("named", named_src), ("expanded", expanded_src), ("legacy", legacy_pol)):
            ir, mir = compile_ir(program, name="EffectPolicyAudit", flags=(opt, "--mir-passes=" + passes),
                                 dump_mir=True)
            require(mir.strip() and "define i32 @fast_main" in ir, "missing policy erasure IR")
            auditor.record_ir(f"EffectPolicyAudit_{passes}_{label}", ir,
                              verify_ir_safety(ir, require_main=True))
            if base_ir is None:
                base_ir, base_mir = ir, mir
            else:
                require(mir == base_mir and ir == base_ir,
                        f"policy/predicate erasure changed MIR or LLVM at {opt} ({label})")
            ex = SymbolicExecutor(parse_module(ir))
            ok, result, cut, _ = ex.call(ex.find_function("EffectPolicyAudit_step"), [x, token])
            checks.append(z3.And(ok, z3.Not(cut), result == expected))
    ledger.prove_valid("Fhs.Spec", "effect_policy_and_pred_erasure_llvm", z3.And(*checks),
                       kind="translation_validation",
                       detail="Byte-for-byte identical MIR and LLVM across named policy, expanded Subset/Lacks/Has, "
                              "and legacy IO at both -O0 (--mir-passes=none) and -O2 (--mir-passes=all).")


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
    named_vs_expanded_policies(ledger)
    diagnostic_witnesses(ledger)
    callbacks(ledger)
    boundaries(ledger)
    dynamic_boundaries(ledger)
    world_scope(ledger)
    erasure(ledger, auditor)
    list_map_m(ledger, auditor)
