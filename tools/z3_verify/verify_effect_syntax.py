"""Emitted LLVM checks and finite parser, scope and kind acceptance tables."""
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

LABELS = ("Console", "FileSystem", "Network", "Clock", "Random",
          "Process", "Environment", "Foreign", "State")


def compiled(ledger, auditor):
    source = """module EffectSyntaxProbe where
import Fhs.Syntax
import Fhs.Types
import Fhs.IntMap

sameKind :: Bool -> Bool -> Int -> Bool
sameKind a b n =
  let left = if a then KStar else KRow
      right = if b then KStar else KRow
  in not (occursKind n left) && kindEq (zonkKind imEmpty left) (applyKindSubst imEmpty right)

main :: IO ()
main = withRegion 65536 $ do
  i <- readInt
  printInt (effectLabelBit "Console")
  print (sameKind (i == 1) (i < 0) i)
"""
    ir, _ = compile_ir(source, flags=("-O0", "--mir-passes=none"), name="EffectSyntaxProbe",
                       extra_include=("src",))
    auditor.record_ir("EffectSyntaxProbe", ir, verify_ir_safety(ir, require_main=True))
    ex = SymbolicExecutor(parse_module(ir), max_loop_iters=len(LABELS) + 1, max_steps=150000)
    a, b = z3.Bools("kind_left_star kind_right_star")
    meta = z3.BitVec("effect_kind_meta", 64)
    ok, same, truncated, _ = ex.call(ex.find_function("EffectSyntaxProbe_sameKind"), [a, b, meta])
    ledger.prove_valid("Fhs.Types", "effect_ir_ground_kind_distinction",
                       z3.And(ok, z3.Not(truncated), same == (a == b)),
                       detail="Emitted LLVM for occursKind, zonkKind, applyKindSubst and kindEq. "
                              "Both ground kinds and any meta identifier, empty substitution.")

    # The longest label bounds the bytes inspected on equal-length inputs.
    # The length is symbolic. All longer names must return zero too.
    length = z3.BitVec("effect_label_length", 64)
    limit = max(map(len, LABELS))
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


def run_all(ledger, auditor):
    compiled(ledger, auditor)
    with tempfile.TemporaryDirectory(prefix="fhs-effect-syntax-") as tmp:
        parser(ledger, Path(tmp))
        kind_and_scope(ledger, Path(tmp))
