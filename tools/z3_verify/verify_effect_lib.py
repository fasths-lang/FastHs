"""Effect refinements of IO actions exported by the trusted library.

Symbolically execute both classifier projections on the compiled LLVM.  Only
equality with literal names is observable here, so each distinct literal gets
one symbol and all other byte strings share an unmatched case.  Length stays
symbolic, including embedded NUL and incorrect length cases.  The separate
reference below starts from the public IO signatures in lib/, not the table
in Fhs.EffectLib.
"""
import re

import z3

from compiler_bridge import ROOT, compile_ir
from ir_safety import parse_module, verify_ir_safety
from proof import require
from symexec import SymbolicExecutor


def public_io(module):
    """The current library has simple module exports and single-line action signatures."""
    src = (ROOT / "lib" / (module.replace(".", "/") + ".hs")).read_text()
    header = re.search(r"^module\s+([\w.]+)\s*(.*?)\s*\bwhere\b", src, re.S | re.M)
    require(header and header[1] == module, "missing module header " + module)
    exports = set(re.findall(r"\b\w+\b", header[2]))
    names = {}
    for name, ty in re.findall(r"^(\w+)\s*::[ \t]*(.*)$", src, re.M):
        if exports and name not in exports:
            continue
        occurrences = len(re.findall(r"\bIO\b", ty))
        if occurrences:
            require(name not in names or names[name] == occurrences, "inconsistent CPP action")
            names[name] = occurrences
    require(names, "no exported IO signatures in " + module)
    return names


def contracts():
    """Reference policy by API domain, with mixed modules and exclusions explicit."""
    domains = {
        0: "Control.Exception System.IO.Error Foreign.Marshal.Error Database.SQL",
        1: "FastPrelude Data.Text.IO Data.Text.Lazy.IO Data.Str.Builder Text.ParserCombinators.Parsec",
        2: ("Data.ByteString.Char8 Data.ByteString.Lazy.Char8 System.FileView "
            "System.Posix System.DurableLog System.IO"),
        4: "Network.Socket Network.HTTP",
        8: "System.Clock System.Time Data.Time.Calendar",
        16: "Crypto.Random Data.UUID",
        32: "System.Exit System.Process System.CPU",
        34: "System.SharedMemory",
        64: "System.Environment",
        128: ("Foreign.C.String Foreign.C.Error Foreign.Marshal.Alloc Foreign.Marshal.Array "
              "Foreign.Marshal.Buffer Foreign.Marshal.Utils Foreign.ForeignPtr Foreign.StablePtr "
              "Foreign.Ptr Foreign.Native"),
        256: ("Control.Concurrent.Atomic Control.Concurrent.SPSC Data.Vector.Mutable Data.Media.Buffer "
              "Data.HashMap.Fixed Data.Queue.Ring Data.Slab System.Config System.Telemetry"),
    }
    # A generic Storable dictionary may execute an arbitrary IO action.
    # Nested callbacks with IO in both variances stay unrestricted too.
    keep_io = {
        "FastPrelude": {"unIO"},
        "Foreign.ForeignPtr": {"finalizeForeignPtr"},
        "Control.Concurrent.SPSC": {"withSPSC"},
        "Foreign.Marshal.Utils": {"new", "with", "maybeWith"},
        "Foreign.Marshal.Alloc": {"finalizerFree"},
        "Foreign.Marshal.Array": {"lengthArray0", "withArray", "withArray0", "withArrayLen",
                                  "withArrayLen0", "newArray", "newArray0", "peekArray",
                                  "peekArray0", "pokeArray", "pokeArray0"},
    }
    specs = {}
    for default, modules in domains.items():
        for module in modules.split():
            for name, action_count in public_io(module).items():
                if name in keep_io.get(module, ()):
                    continue
                mask = default
                if module == "System.Posix" and name in ("watchShutdown", "pollShutdown", "closeShutdown"):
                    mask = 32
                if module == "Data.Media.Buffer" and name == "writeTo":
                    mask = 259
                if module == "FastPrelude":
                    if name in ("withRegion", "catchIOError", "tryIOError", "ioError"):
                        mask = 0
                    elif name in ("newRef", "readRef", "writeRef"):
                        mask = 256
                    elif name in ("getArgs", "getEnv"):
                        mask = 64
                    elif name in ("exitWith", "system"):
                        mask = 32
                    elif name in ("readFile", "writeFile", "openOut", "fileExists"):
                        mask = 2
                if module in ("Data.Text.IO", "Data.Text.Lazy.IO") and name.endswith("File"):
                    mask = 2
                if module == "System.IO" and name in (
                        "getChar", "getLine", "getContents", "isEOF", "interact", "readLn"):
                    mask = 1
                if module in ("System.IO", "FastPrelude", "Data.Str.Builder") and name.startswith("h"):
                    mask = 3
                if module == "Data.UUID" and name == "newV7":
                    mask = 8 | 16
                if module == "Foreign.Native" and name in ("openCell", "closeCell", "handle"):
                    mask = 256
                if (module, name) in {("System.IO", "readIO"), ("Foreign.C.String", "charIsRepresentable"),
                                     ("Foreign.Marshal.Utils", "maybeNew"), ("Foreign.Marshal.Utils", "maybePeek")}:
                    mask = 0
                specs[(module + "." + name).encode()] = (mask, action_count > 1)
    return specs


def run_all(ledger, auditor):
    ir, _ = compile_ir("""module LibraryEffectProbe where
import Fhs.EffectLib
import qualified System.CPU as CPU
import qualified System.Time as Time

probeContractMask :: Int -> Int -> Int
probeContractMask kind m =
  let c = if kind == 0 then LibraryUnclassified
          else if kind == 1 then LibraryFixed m
          else LibraryPolymorphic m
  in contractEffectMask c

probeContractPoly :: Int -> Int -> Bool
probeContractPoly kind m =
  let c = if kind == 0 then LibraryUnclassified
          else if kind == 1 then LibraryFixed m
          else LibraryPolymorphic m
  in contractRowPolymorphic c

main :: IO ()
main = withRegion 65536 $ do
  names <- getArgs
  printInt (libraryEffectMask (head names))
  print (libraryRowPolymorphic (head names))
  printInt (probeContractMask 1 512)
  print (probeContractPoly 1 512)
  CPU.current >>= printInt
  Time.getTime >>= printInt
""", flags=("-O0", "--mir-passes=none"), name="LibraryEffectProbe", extra_include=("src",))
    auditor.record_ir("LibraryEffectProbe", ir, verify_ir_safety(ir, require_main=True))
    ex = SymbolicExecutor(parse_module(ir))
    expected = contracts()
    literals = {v[:-1] for v in ex.mod.byte_strings.values() if v.endswith(b"\0")}
    ids = {name: i for i, name in enumerate(sorted(literals | expected.keys()), 1)}
    require(len(ids) < 65535, "library probe exhausted symbolic name space")
    key = z3.BitVec("effect_lib_name", 16)
    size = z3.BitVec("effect_lib_length", 64)
    ptr = ("ptr", "symbolic_name", ())

    def equality(args, mem, path):
        a, la, b, lb = args
        require(a == ptr and b[0] == "ptr" and not b[2], "expected name-to-literal comparison")
        raw = ex.mod.byte_strings[b[1]]
        require(raw.endswith(b"\0"), "invalid string literal")
        valid = z3.And(la == size, lb == len(raw) - 1, la == lb)
        result = z3.If(key == ids[raw[:-1]], z3.BitVecVal(1, 8), z3.BitVecVal(0, 8))
        return valid, result, mem

    ex.external_models["fast_rt_str_eq"] = equality
    prefix = "Fhs_EffectLib_library"
    ok, mask, cut, _ = ex.call(ex.find_function(prefix + "EffectMask"), [(ptr, size)])
    ok2, extends, cut2, _ = ex.call(ex.find_function(prefix + "RowPolymorphic"), [(ptr, size)])
    known = {n: z3.And(key == ids[n], size == len(n)) for n in expected}
    # Nullable libpq parameters require the same foreign allocation and
    # callback effects as ordinary argv, including a callback that does IO.
    nullable = known[b"Foreign.Native.withNullableArgs"]
    ledger.prove_valid("Fhs.EffectLib", "nullable_args_requires_ffi_and_propagates_callback",
                       z3.simplify(z3.Implies(nullable, z3.And(ok, ok2, z3.Not(cut),
                           z3.Not(cut2), mask == 128, extends))))
    fused = known[b"Data.Media.Buffer.overStraight"]
    ledger.prove_valid("Fhs.EffectLib", "straight_over_requires_only_state",
                       z3.simplify(z3.Implies(fused, z3.And(ok, ok2, z3.Not(cut),
                           z3.Not(cut2), mask == 256, z3.Not(extends)))))
    mask_cases = [z3.Implies(z3.Not(z3.Or(*known.values())), mask == -1)]
    for effect in sorted({m for m, _ in expected.values()}):
        members = [n for n in expected if expected[n][0] == effect]
        mask_cases.append(z3.Implies(z3.Or(*[known[n] for n in members]), mask == effect))
    ledger.prove_valid("Fhs.EffectLib", "library_effect_fixed_masks",
                       z3.simplify(z3.And(ok, z3.Not(cut), *mask_cases)),
                       detail=f"LLVM with exact equality modeled. {len(expected)} public IO actions "
                              "have the specified mask. Every other name keeps unrestricted IO.")
    callbacks = [known[n] for n in expected if expected[n][1]]
    ledger.prove_valid("Fhs.EffectLib", "library_effect_row_arguments",
                       z3.simplify(z3.And(ok2, z3.Not(cut2), extends == z3.Or(*callbacks))),
                       detail=f"LLVM with exact equality modeled. Precisely {len(callbacks)} actions "
                              "propagate their action arguments' row.")

    # Each wrapper must take precisely one sample and preserve every signed
    # return word, including negative errno. The sampled value is unconstrained.
    def check_wrapper(module, wrapper, target, takes_world):
        token = z3.BitVec("world", 8)
        word = z3.BitVec("sample", 64)
        calls = []

        def sample(args, mem, path):
            calls.append(path)
            require(len(args) == int(takes_world), "unexpected sample ABI")
            return (args[0] == token if takes_world else z3.BoolVal(True)), word, mem

        ex.external_models[target] = sample
        symbol = ex.find_function(module.replace(".", "_") + "_" + wrapper)
        ok, result, cut, _ = ex.call(symbol, [token])
        require(len(calls) == 1, "expected one sample in " + wrapper)
        ledger.prove_valid(module, "library_effect_" + wrapper + "_one_sample",
                           z3.And(ok, calls[0], z3.Not(cut), result == word),
                           detail="Compiled wrapper. Preserves one sample from " + target)

    # Prove callback propagation is completely separate from capability mask bits
    # for all 64-bit masks, specifically including bit 9 (512) and 10-bit 1023.
    kind_v, mask_v = z3.BitVecs("lib_contract_kind lib_contract_mask", 64)
    ok_cm, cm_val, cut_cm, _ = ex.call(ex.find_function("LibraryEffectProbe_probeContractMask"), [kind_v, mask_v])
    ok_cp, cp_val, cut_cp, _ = ex.call(ex.find_function("LibraryEffectProbe_probeContractPoly"), [kind_v, mask_v])
    want_cm = z3.If(kind_v == 0, z3.BitVecVal(-1, 64), mask_v)
    want_cp = z3.And(kind_v != 0, kind_v != 1)
    ledger.prove_valid("Fhs.EffectLib", "effect_ir_tenth_capability_not_polymorphic",
                       z3.And(ok_cm, ok_cp, z3.Not(cut_cm), z3.Not(cut_cp),
                              cm_val == want_cm, cp_val == want_cp),
                       detail="Compiled LLVM for LibraryContract projections over all 64-bit masks "
                              "(including bit 9 = 512 and 1023). LibraryFixed never enables callback propagation.")

    check_wrapper("System.CPU", "current", "fhs_cpu_current", False)
    check_wrapper("System.Time", "getTime", ex.find_function("System_Time_getEpochNs"), True)
