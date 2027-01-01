"""Emitted LLVM checks and finite parser, scope and kind acceptance tables."""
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

LABELS = ("Console", "FileSystem", "Network", "Clock", "Random",
          "Process", "Environment", "Foreign", "State")


def compiled(ledger, auditor):
    source = r"""module EffectSyntaxProbe where
import Fhs.Syntax
import Fhs.Types
import Fhs.IntMap
import Fhs.Effects (effectRowIn)

sameKind :: Bool -> Bool -> Int -> Bool
sameKind a b n =
  let left = if a then KStar else KRow
      right = if b then KStar else KRow
  in not (occursKind n left) && kindEq (zonkKind imEmpty left) (applyKindSubst imEmpty right)

labels10 :: [Str]
labels10 =
  ["Console", "FileSystem", "Network", "Clock", "Random", "Process", "Environment", "Foreign", "State", "Probe"]

sameList :: [Str] -> [Str] -> Bool
sameList [] [] = True
sameList (x:xs) (y:ys) = strEq x y && sameList xs ys
sameList _ _ = False

probeTenthTable :: Bool
probeTenthTable =
  sameList labels10 (effectLabelNames ++ ["Probe"]) &&
  validEffectLabels effectLabelNames &&
  effectAllMask == 511 &&
  validEffectLabels labels10 &&
  effectMaskFor labels10 == 1023 &&
  effectLabelBitIn labels10 "Probe" == 512 &&
  not (validEffectLabels []) &&
  not (validEffectLabels ["Console", "Console"]) &&
  not (validEffectLabels ["console"]) &&
  not (validEffectLabels ["$Console"]) &&
  effectMaskFor ["Console", "Console"] == 0 &&
  isRowPredName "$Subset" && isRowPredName "$Has" && isRowPredName "$Lacks" &&
  not (isRowPredName "Eq")

probeTenthLabelBit :: Str -> Int
probeTenthLabelBit = effectLabelBitIn labels10

probeTenthRoundTrip :: Int -> Int
probeTenthRoundTrip mask =
  rowBitsIn labels10 (effectRowIn labels10 mask [])

probeActionCap :: Int -> Int -> Int
probeActionCap mode mask =
  let ty = if mode == 0 then TCon "$Effect" [effectRowIn effectLabelNames mask [], tyUnit]
           else if mode == 1 then TCon "$Effect" [effectRowIn effectLabelNames mask [TVar "e"], tyUnit]
           else if mode == 2 then TCon "FastPrelude.IO" [tyUnit]
           else if mode == 3 then tyInt
           else TVar "a"
  in case actionMask ty of
       CapKnown n -> n
       CapUnrestricted -> -1

main :: IO ()
main = withRegion 67108864 $ do
  printInt (effectLabelBit "Console")
  printInt (probeTenthLabelBit "Probe")
  print (sameKind True False 0)
  print probeTenthTable
  mapM_ (\m -> printInt (probeTenthRoundTrip m)) [0..1023]
  mapM_ (\mode -> mapM_ (\m -> printInt (probeActionCap mode m)) [0..511]) [0..4]
"""
    ir, _ = compile_ir(source, flags=("-O0", "--mir-passes=none"), name="EffectSyntaxProbe",
                       extra_include=("src",))
    auditor.record_ir("EffectSyntaxProbe", ir, verify_ir_safety(ir, require_main=True))
    ex = SymbolicExecutor(parse_module(ir), max_loop_iters=len(LABELS) + 6, max_steps=250000)
    a, b = z3.Bools("kind_left_star kind_right_star")
    meta = z3.BitVec("effect_kind_meta", 64)
    ok, same, truncated, _ = ex.call(ex.find_function("EffectSyntaxProbe_sameKind"), [a, b, meta])
    ledger.prove_valid("Fhs.Types", "effect_ir_ground_kind_distinction",
                       z3.And(ok, z3.Not(truncated), same == (a == b)),
                       detail="Emitted LLVM for occursKind, zonkKind, applyKindSubst and kindEq. "
                              "Both ground kinds and any meta identifier, empty substitution.")

    # Execute the compiled probe natively to exhaustively check table validation,
    # all 1,024 10-bit row round-trips, and all 5 x 512 actionMask cases.
    with tempfile.TemporaryDirectory(prefix="effect-syntax-bin-") as tmp:
        ll, exe = Path(tmp) / "syntax.ll", Path(tmp) / ("syntax" + EXT)
        ll.write_text(ir, encoding="utf-8")
        subprocess.run([os.environ.get("CLANG", "clang"), "-O0", "-Wno-override-module", ll,
                        "rt/fastrt.c", "-o", exe], cwd=ROOT, timeout=90, check=True)
        out = subprocess.check_output([exe], cwd=ROOT, text=True, timeout=30).splitlines()
    require(len(out) == 4 + 1024 + 5 * 512, f"unexpected syntax probe output count: {len(out)}")
    require(out[0] == "1" and out[1] == "512" and out[3] == "True", f"syntax table probe failed: {out[:4]}")
    rt_vals = [int(x) for x in out[4:4 + 1024]]
    cap_vals = [int(x) for x in out[4 + 1024:]]

    def table_lookup(vals, bv, bits, width=64):
        cur = [z3.BitVecVal(v, width) for v in vals]
        for i in range(bits):
            high = z3.Extract(i, i, bv) == 1
            cur = [z3.If(high, hi, lo) for lo, hi in zip(cur[::2], cur[1::2])]
        return cur[0]

    # Exhaustive 10-bit round-trip check across all 1,024 masks (0..1023).
    rt_key = z3.BitVec("tenth_rt_mask", 10)
    ledger.prove_valid("Fhs.Syntax", "effect_ir_tenth_label_roundtrip",
                       table_lookup(rt_vals, rt_key, 10) == z3.ZeroExt(54, rt_key),
                       kind="bounded",
                       detail="Compiled LLVM for effectRowIn / rowBitsIn with a 10th label at bit 512 "
                              "executed exhaustively across all 1,024 10-bit masks (0..1023).")

    # Exhaustive conservative open-row fallback in Types.actionMask across all 5 modes x 512 masks.
    cap_key = z3.BitVec("action_cap_mask", 9)
    mode = z3.BitVec("action_cap_mode", 3)
    mode_res = [table_lookup(cap_vals[m * 512:(m + 1) * 512], cap_key, 9) for m in range(5)]
    obs_cap = mode_res[4]
    for m in range(3, -1, -1):
        obs_cap = z3.If(mode == m, mode_res[m], obs_cap)
    want_cap = z3.If(mode == 0, z3.ZeroExt(55, cap_key),
                     z3.If(mode == 3, z3.BitVecVal(0, 64), z3.BitVecVal(-1, 64)))
    ledger.prove_valid("Fhs.Types", "effect_ir_action_mask_conservative_open",
                       z3.Implies(z3.ULE(mode, 4), obs_cap == want_cap),
                       kind="bounded",
                       detail="Compiled LLVM for Types.actionMask executed across all 512 closed masks and 5 forms: "
                              "closed Effect -> CapKnown m, open Effect / IO / TVar -> CapUnrestricted (-1), pure Int -> 0.")

    # The longest label bounds the bytes inspected on equal-length inputs.
    # The length is symbolic. All longer names must return zero too.
    length = z3.BitVec("effect_label_length", 64)
    limit = max(map(len, LABELS + ("Probe",)))
    prefix = z3.BitVec("effect_label_bytes", 8 * limit)
    ptr = ("ptr", "effect_label_input", ())

    def literal_eq(args, mem, path):
        x, lx, y, ly = args
        require(x[0] == "ptr" and not x[2] and y == ptr, "expected literal and input")
        raw = ex.mod.byte_strings[x[1]]
        require(raw[-1:] == b"\0" and 1 < len(raw) <= limit + 1, "invalid label literal")
        lit = raw[:-1]
        matches = z3.And(ly == len(lit), *[z3.Extract(8*i + 7, 8*i, prefix) == byte
                                          for i, byte in enumerate(lit)])
        valid = z3.And(lx == len(lit), ly == length)
        return valid, z3.If(matches, z3.BitVecVal(1, 8), z3.BitVecVal(0, 8)), mem

    ex.external_models["fast_rt_str_eq"] = literal_eq
    ok, mask, cut, _ = ex.call(ex.find_function("Fhs_Syntax_effectLabelBit"), [(ptr, length)])
    spec = z3.BitVecVal(0, 64)
    for index, label in enumerate(LABELS):
        word = int.from_bytes(label.encode(), "little")
        hit = z3.And(length == len(label), z3.Extract(8*len(label)-1, 0, prefix) == word)
        spec = z3.If(hit, 1 << index, spec)
    ledger.prove_valid("Fhs.Syntax", "effect_ir_exact_label_recognition",
                       z3.And(ok, z3.Not(cut), mask == spec),
                       detail="Emitted label table and lookup LLVM with modeled byte equality. "
                              "All lengths, arbitrary bytes, distinct input storage. Unknown labels map to zero.")

    # Symbolic unbounded check of 10-label table recognition ("Probe" -> 512) + table validator.
    ok10, mask10, cut10, _ = ex.call(ex.find_function("EffectSyntaxProbe_probeTenthLabelBit"), [(ptr, length)])
    probe_word = int.from_bytes(b"Probe", "little")
    spec10 = z3.If(z3.And(length == 5, z3.Extract(39, 0, prefix) == probe_word),
                   z3.BitVecVal(512, 64), spec)
    ledger.prove_valid("Fhs.Syntax", "effect_ir_tenth_label_table_and_width",
                       z3.And(ok10, z3.Not(cut10), mask10 == spec10),
                       detail="Compiled LLVM for validEffectLabels, effectMaskFor, effectAllMask (executed), "
                              "and symbolic unbounded effectLabelBitIn over 10 labels (bit 512 for Probe, 0 otherwise).")


def run(tmp, source, ast=False):
    (tmp / "Main.hs").write_text("module Main where\n" + source + "\nmain :: IO ()\nmain = return ()\n")
    flags = ["--dump-ast"] if ast else ["-S", "-o", "main.ll"]
    result = subprocess.run([FHS, *flags, "Main.hs"], cwd=tmp, timeout=60,
                            env=dict(os.environ, FASTHS_DIR=str(ROOT)), text=True, capture_output=True)
    require(result.returncode in (0, 1), f"effect probe aborted: {result.stderr}")
    return result


def parser(ledger, tmp):
    # Query the real parser on all 2^9 subsets, in reverse order with
    # duplicates and with/without a tail. Encode the *sequence* of output
    # labels by nibbles, so repeats, omissions and permutations all differ.
    n = len(LABELS)
    lines = []
    for index in range(1 << (n + 1)):
        names = [name for bit, name in enumerate(LABELS) if index & (1 << bit)]
        tail = ["r"] if index >> n else []
        row = ", ".join(names[::-1] + names + tail)
        lines.append(f"type R{index} {'r ' if tail else ''}a = Effect [{row}] a")
    dumped = run(tmp, "\n".join(lines), ast=True)
    require(dumped.returncode == 0, dumped.stderr)
    rows = re.findall(r"^  type R(\d+) (?:r )?a = \(Effect (.+) a\)$", dumped.stdout, re.M)
    require(len(rows) == len(lines), "unexpected number of parsed rows")
    observed = []
    width = 4 * (n + 1)
    for index, (number, text) in enumerate(rows):
        require(index == int(number), "missing or reordered test declaration")
        require(text == "r" or (text.startswith("[") and text.endswith("]")), "unknown row syntax")
        tokens = ["r"] if text == "r" else (text[1:-1].split(", ") if text != "[]" else [])
        require(len(tokens) <= n + 1, "noncanonical effect row length")
        packed = 0
        for label in tokens:
            packed = 16*packed + (LABELS + ("r",)).index(label) + 1
        observed.append(z3.BitVecVal(packed, width))

    key = z3.BitVec("effect_syntax_input", n + 1)
    spec = z3.BitVecVal(0, width)
    for bit in range(n + 1):
        take = z3.Extract(bit, bit, key) == 1
        spec = z3.If(take, (spec << 4) | (bit + 1), spec)
        observed = [z3.If(take, hi, lo) for lo, hi in zip(observed[::2], observed[1::2])]
    ledger.prove_valid("Fhs.Parser", "effect_ast_canonical_labels_and_tail", observed[0] == spec,
                       kind="bounded", detail="Actual --dump-ast for all 1024 closed/open row subsets. "
                                              "Each input lists its labels backwards then forwards.")


def kind_and_scope(ledger, tmp):
    # The acceptance predicates come from running fhs. Demand an appropriate
    # diagnostic on every rejection so unrelated failures cannot count.
    def accepted(source, diagnostic):
        result = run(tmp, source)
        require(result.returncode == 0 or diagnostic in result.stderr,
                f"unexpected rejection of {source}: {result.stderr}")
        return result.returncode == 0

    row, declared = z3.Bools("effect_row_position effect_nominal_declared")
    tag = z3.BitVec("effect_syntax_label_index", 4)
    cells = []
    for index, label in enumerate(LABELS):
        for is_row in (True, False):
            for has_type in (True, False):
                body = f"data {label} = {label}\n" if has_type else ""
                t = f"Effect [{label}] ()" if is_row else label
                body += f"same :: {t} -> {t}\nsame x = x"
                if accepted(body, "undefined type: " + label):
                    cells.append(z3.And(tag == index, row == is_row, declared == has_type))
    ledger.prove_valid("Fhs.Rename", "effect_nominal_scope_separation",
                       z3.Implies(z3.ULT(tag, len(LABELS)), z3.Or(*cells) == z3.Or(row, declared)),
                       kind="bounded", detail="36 actual compilations. All 9 labels in a row and as ordinary "
                                              "types, with and without a same-named local data declaration.")
    lhs, rhs = z3.Bools("effect_first_row_use effect_second_row_use")
    forms = ("f :: {a} -> {b} -> ()\nf _ _ = ()",
             "f :: ()\nf = let {{ g :: {a} -> {b} -> (); g _ _ = () }} in ()",
             "type A e = {a}\ntype B e = {b}\nf :: A e -> B e -> ()\nf _ _ = ()",
             "data Test e = Test ({a}) ({b})")
    site = z3.BitVec("effect_kind_annotation_site", 2)
    cells = []
    for index, form in enumerate(forms):
        for l in (True, False):
            for r in (True, False):
                body = form.format(a="Effect [Clock, e] ()" if l else "e",
                                   b="Effect e ()" if r else "[e]")
                diagnostic = ("row parameters on data" if index == 3 and l and r else "kind mismatch")
                if accepted(body, diagnostic):
                    cells.append(z3.And(site == index, lhs == l, rhs == r))
    ledger.prove_valid("Fhs.Classes", "effect_row_kind_cannot_unify_with_value",
                       z3.Or(*cells) == z3.And(lhs == rhs, z3.Or(site != 3, z3.Not(lhs))), kind="bounded",
                       detail="16 actual compilations. Values and rows cannot mix in any of four sites. "
                              "Nominal data parameters additionally cannot have kind Row.")

    # Row predicates and named row aliases: kind errors, definition-site
    # checks, forbidden class/instance/data attachments, and list preservation.
    policy_cases = [
        (True,  "type Allow :: Row = [Clock, State]\nf :: Subset e Allow => Effect e a -> Effect e a\nf x = x", None),
        (True,  "type Empty :: Row = []\nf :: Effect Empty ()\nf = return ()", None),
        (True,  "import System.Clock (Clock, realClock)\ntype Clocks = [Clock]\ntype ClockRow :: Row = [Clock]\n"
                "cs :: Clocks\ncs = [realClock]\nf :: Subset e ClockRow => Effect e Int -> Effect e Int\nf x = x", None),
        (False, "type Bad :: Row = Int", "kind mismatch"),
        (False, "type Bad :: Row = [Bogus]", "unknown effect label"),
        (False, "type A :: Row = B\ntype B :: Row = A", "recursive type synonym"),
        (False, "f :: Subset e [Clock] => e -> ()\nf _ = ()", "kind mismatch"),
        (False, "f :: Has Console e => Int -> Int\nf x = x", "ambiguous constraint variable"),
        (False, "data Subset e [Clock] => Box e a = Box a", "row constraints are not allowed"),
        (False, "class C a where\n  m :: a -> Int\ninstance Subset e [Clock] => C Int where\n  m _ = 0",
                "row constraints are not allowed"),
        (False, "class Subset a where\n  sub :: a -> Int", "reserved row constraint"),
        (False, "instance Subset Int where\n  sub _ = 0", "row constraint cannot have instances"),
    ]
    idx = z3.BitVec("policy_kind_case", 4)
    obs = []
    want = []
    for i, (expect_ok, src, diag) in enumerate(policy_cases):
        ok = accepted(src, diag or "")
        require(ok == expect_ok, f"case {i} expected {expect_ok}, got {ok}")
        if ok:
            obs.append(idx == i)
        if expect_ok:
            want.append(idx == i)
    ledger.prove_valid("Fhs.Classes", "effect_row_pred_and_policy_kind_matrix",
                       z3.Implies(z3.ULT(idx, len(policy_cases)), z3.Or(*obs) == z3.Or(*want)),
                       kind="bounded",
                       detail="12 actual compilations covering named row aliases, ordinary [Clock] preservation, "
                              "definition-site kind/label/cycle errors, ambiguity, and forbidden class/instance/data use.")


def run_all(ledger, auditor):
    compiled(ledger, auditor)
    with tempfile.TemporaryDirectory(prefix="fhs-effect-syntax-") as tmp:
        parser(ledger, Path(tmp))
        kind_and_scope(ledger, Path(tmp))
