"""Compiled predicates and a finite call-graph fixture for the MIR effect gate."""
import os
from pathlib import Path
import re
import subprocess
import tempfile

import z3

from compiler_bridge import EXT, ROOT, compile_ir
from ir_safety import parse_module, verify_ir_safety
from proof import require
from symexec import SymbolicExecutor


# Exercise the row visitor in isolation. This synthetic graph deliberately
# contains a worker that would also be rejected by R11. No represented
# primitive, worker or foreign call is executed.
PROBE = r"""module EffectMirProbe where
import Fhs.Types
import Fhs.Util
import Fhs.StrMap
import Fhs.Mir
import Fhs.MirCheck
import Fhs.Effects (effectRow)
import Fhs.Classes (emptyClassEnv)
import Fhs.Desugar (Tables(..))
import Fhs.Infer (CoreProg(..))
import Fhs.Spec

fixture :: Int -> IO ()
fixture cap = withRegion 1048576 $ do
  let declare n = Scheme [] [] (TCon "$Effect" [effectRow n [], tyUnit])
      signatures = smFromList [("Main.a_b",declare cap), ("Main.a'b",declare (511-cap))]
      sources = smFromList [("System.Time.getTime",(SLoc "lib/System/Time.hs" 1 1,[]))]
      tables = Tables emptyTypeEnv smEmpty sources smEmpty smEmpty smEmpty emptyClassEnv smEmpty smEmpty []
      core = CoreProg tables smEmpty 1 signatures
      insert g name = insertSpec (strAppend "G:" g) (SpecKey False [] (HGlobal g []) []) name
      memo = insert "Main.a_b" "fh1_Main_a_b" (insert "Main.a'b" "fh2_Main_a_b"
               (insert "System.Time.getTime" "clock" emptyMemo))
      plan@(MirRows bounds _) = mirRowPlan "lib/" core memo
      limit name = case smLookup name bounds of { Just b -> b; Nothing -> 511 }
      x = MVar "x" MInt SReg
      fun nm ss = MFun nm [] MInt False (ss ++ [SReturn (OInt 0)])
      call nm = SSet x (RCall nm [])
      prim nm = SSet x (RPrim nm [])
      root = fun "fh1_Main_a_b"
        [ SRegion (OInt 64) x [SLoop [SSwitch (OInt 0) [(1,[SExit (OInt 0)])] [call "back"]]]
        , SSet x (RParallel ParRange "worker" (OInt 1) (OInt 2) [])
        , prim "ffi.call:hs_entry:i64:"
        , call "clock" ]
      back = fun "back" [SIf (OBool False) [prim "fast.readInt"] [call "fh1_Main_a_b"]]
      worker = fun "worker" [call "nested"]
      nested = fun "nested" [prim "fast.readFile"]
      entry = fun "external" [prim "fast.argCount"]
      clock = fun "clock" [prim "ffi.call:clock_gettime:i32s:i32s,ptr"]
      program = MProg [] [root,back,worker,nested,entry,clock] "fh1_Main_a_b"
                  [FExport "hs_entry" "external" "i64" [] True]
      pureAlias = MProg [] [fun "fh1_Main_a_b" [prim "ffi.call:hs_constant:i64:"],fun "constant" []]
                    "fh1_Main_a_b" [FExport "hs_constant" "constant" "i64" [] False]
      dyn = MProg [] [fun "fh1_Main_a_b" [prim "ffi.dyn:i64:"],fun "safe" [],entry]
              "fh1_Main_a_b" [FExport "hs_void" "safe" "i64" [] True,FExport "hs_entry" "external" "i64" [] True]
      result m = case checkMirRows plan m of { Left _ -> 0; Right () -> 1 }
  printInt (limit "fh1_Main_a_b")
  printInt (limit "fh2_Main_a_b")
  printInt (result program)
  printInt (result pureAlias)
  printInt (result dyn)

main :: IO ()
main = withRegion 67108864 (mapM_ fixture [0..511])
"""


def primitive_policy():
    # Compare the emitted classifier with the independently declared runtime
    # vocabulary plus the operations generated exclusively by the compiler.
    keys = {word for base in ("src", "lib") for p in (ROOT / base).rglob("*.hs")
            for word in re.findall(rb'\b_primitive\s+"([^"]+)"', p.read_bytes())}
    keys.update((b"fast.wide.sext", b"fast.wide.zext", b"fast.packedAtKnown", b"fast.packedAtForward",
                 b"fast.strAtKnown", b"fast.selectInt", b"fast.listConcatN",
                 b"fast.tryZipInt", b"fast.tryAffineInt", b"fast.blockRows"))
    result = dict.fromkeys(sorted(keys), 0)
    for mask, group in {
        1: "printInt readInt flush f32.read f32.print f64.read f64.print",
        2: "openMode openOut fileExists readFile fileView fileWindow",
        3: ("putChar putInt putStr close hFlush hGetChar hLookAhead hGetLine hGetContents "
            "hIsEOF hSeek hTell hFileSize hIsSeekable hIsOpen hIsReadable hIsWritable hSetBuf hGetBuf"),
        32: "procReset procArg procRun exit",
        64: "envHas envGet argCount argAt hostPlatform",
        128: ("getErrno setErrno refToAddr addrToRef allocaBytes copyStrToPtr copyPtrToStr "
              "copyMem moveMem fillMem cstrLen peekI8 peekI16 peekI32 peekI64 peekU8 peekU16 "
              "peekU32 peekF32 peekF64 pokeI8 pokeI16 pokeI32 pokeI64 pokeF32 pokeF64"),
        256: ("mediaInto newRef readRef writeRef channelSend channelReceive channelReceived channelBatch "
              "channelLane parChannel atomic.load atomic.acquire atomic.store atomic.release "
              "atomic.add atomic.exchange atomic.new atomic.cas"),
    }.items():
        for suffix in group.split():
            name = b"fast." + suffix.encode()
            require(name in keys, "missing primitive declaration " + suffix)
            result[name] = mask
    return result


def native_policy():
    result = {}
    for mask, modules in {2: ("System/Posix", "System/DurableLog"),
                          4: ("Network/Socket",), 8: ("System/Time",),
                          16: ("Crypto/Random",), 32: ("System/Process", "System/CPU"),
                          34: ("System/SharedMemory",)}.items():
        for module in modules:
            source = (ROOT / "lib" / (module + ".hs")).read_bytes()
            names = re.findall(rb'^foreign import ccall "([^"]+)"', source, re.M)
            require(names, "missing native bindings for " + module)
            for name in names:
                domain = 32 if name in (b"fhs_shutdown_watch", b"fhs_shutdown_poll", b"fhs_shutdown_close") else mask
                result[name] = result.get(name, 0) | domain
    return result


def prove_names(ledger, ex, fn, expected, default):
    # This LLVM uses only literal equality. One ordinal per literal plus
    # an unmatched class exactly partitions its observable byte strings.
    literals = {v[:-1] for v in ex.mod.byte_strings.values() if v.endswith(b"\0")}
    ids = {s: i for i, s in enumerate(sorted(literals | expected.keys()), 1)}
    require(len(ids) < 65535, "primitive symbol domain overflow")
    key = z3.BitVec("mir_effect_key", 16)
    length = z3.BitVec("mir_effect_length", 64)
    ptr = ("ptr", "mir_effect_input", ())

    def equality(args, mem, path):
        a, la, b, lb = args
        require(a == ptr and b[0] == "ptr" and not b[2], "expected operation name and literal")
        raw = ex.mod.byte_strings[b[1]]
        require(raw[-1:] == b"\0", "unterminated operation literal")
        valid = z3.And(la == length, lb == len(raw)-1, la == lb)
        return valid, z3.If(key == ids[raw[:-1]], z3.BitVecVal(1, 8), z3.BitVecVal(0, 8)), mem

    ex.external_models["fast_rt_str_eq"] = equality
    ok, actual, cut, _ = ex.call(ex.find_function("Fhs_EffectPrim_" + fn), [(ptr, length)])
    domain = {s: z3.And(key == ids[s], length == len(s)) for s in expected}
    checks = [z3.Implies(z3.Not(z3.Or(*domain.values())), actual == default)]
    for mask in sorted(set(expected.values())):
        names = [domain[s] for s, n in expected.items() if n == mask]
        checks.append(z3.Implies(z3.Or(*names), actual == mask))
    ledger.prove_valid("Fhs.EffectPrim", "effect_ir_" + fn + "_closed_vocabulary",
                       z3.simplify(z3.And(ok, z3.Not(cut), *checks)),
                       detail=f"Compiled LLVM, literal equality modeled. {len(expected)} known names and all unmatched names.")


def prove_ffi_prefix(ledger, ex):
    length = z3.BitVec("mir_ffi_length", 64)
    prefix = z3.BitVec("mir_ffi_bytes", 96)
    fallback = z3.BitVec("mir_runtime_result", 64)
    ptr = ("ptr", "mir_ffi_input", ())

    def starts(args, mem, path):
        (lit, count), (x, n) = args
        require(x == ptr and lit[0] == "ptr" and not lit[2], "expected literal prefix")
        raw = ex.mod.byte_strings[lit[1]]
        require(raw[-1:] == b"\0" and 1 < len(raw) <= 13, "unexpected primitive prefix")
        valid = z3.And(n == length, count == len(raw)-1)
        match = z3.And(n >= count, *[z3.Extract(i*8+7, i*8, prefix) == b for i, b in enumerate(raw[:-1])])
        return valid, match, mem

    def runtime(args, mem, path):
        (x, n), = args
        require(x == ptr, "wrong fallback operation")
        return n == length, fallback, mem

    def has(value):
        return z3.And(length >= len(value),
                      z3.Extract(8*len(value)-1, 0, prefix) == int.from_bytes(value, "little"))

    ex.external_models[ex.find_function("Fhs_Util_strStartsWith")] = starts
    ex.external_models[ex.find_function("Fhs_EffectPrim_runtimeMask")] = runtime
    ok, actual, cut, _ = ex.call(ex.find_function("Fhs_EffectPrim_primEffectMask"), [(ptr, length)])
    addr = z3.Or(has(b"ffi.addr:"), has(b"ffi.import:&"))
    ffi = z3.Or(has(b"ffi.call:"), has(b"ffi.dyn:"), has(b"ffi.import:"))
    want = z3.If(addr, z3.BitVecVal(0, 64), z3.If(ffi, z3.BitVecVal(128, 64), fallback))
    ledger.prove_valid("Fhs.EffectPrim", "effect_ir_ffi_call_vs_address",
                       z3.And(ok, z3.Not(cut), actual == want),
                       detail="Compiled prefix dispatch. Modeled byte prefix and arbitrary runtime classifier result.")


def prove_physical(ledger, ex, policy):
    # Supply the separately proven classification of each operation. Check
    # the adapter-specific exceptions in actual LLVM, with a dynamic handle.
    key = z3.BitVec("mir_physical_operation", 16)
    active = z3.BitVec("mir_physical_context", 64)
    ptr = ("ptr", "mir_physical_arg", ())
    operations = {**policy, b"ffi.dyn:i64:": 128, b"ffi.addr:func": 0,
                  b"fast.unreviewed": 511}
    ids = {s: i for i, s in enumerate(sorted(operations))}
    require(len(ids) < 65535, "physical operation domain overflow")
    zero = z3.BitVecVal(0, 64)

    def select(value):
        result = zero
        for k in sorted({value(s) for s in ids}):
            result = z3.If(z3.Or(*[key == i for s, i in ids.items() if value(s) == k]),
                           z3.BitVecVal(k, 64), result)
        return result

    raw = z3.BitVec("mir_physical_prim", 64)
    size = z3.BitVec("mir_physical_length", 64)
    runtime = z3.Bool("mir_physical_runtime")

    def equal(args, mem, path):
        x, n, lit, count = args
        require(x == ptr and lit[0] == "ptr" and not lit[2], "unexpected primitive equality")
        s = ex.mod.byte_strings[lit[1]][:-1]
        matches = z3.And(n == count, key == ids.get(s, -1))
        return z3.And(n == size, count == len(s)), z3.If(matches, z3.BitVecVal(1, 8), z3.BitVecVal(0, 8)), mem

    def starts(args, mem, path):
        (lit, count), (x, n) = args
        require(x == ptr and lit[0] == "ptr" and not lit[2], "unexpected primitive prefix")
        s = ex.mod.byte_strings[lit[1]][:-1]
        require(s == b"fast.", "unexpected runtime prefix")
        return z3.And(n == size, count == len(s)), runtime, mem

    def classification(args, mem, path):
        (x, n), = args
        require(x == ptr, "wrong physical operation")
        return n == size, raw, mem

    ex.external_models["fast_rt_str_eq"] = equal
    ex.external_models[ex.find_function("Fhs_Util_strStartsWith")] = starts
    ex.external_models[ex.find_function("Fhs_EffectPrim_primEffectMask")] = classification
    ok, actual, cut, _ = ex.call(ex.find_function("Fhs_MirCheck_mirPhysicalMask"),
                                 [active, (ptr, size), (("ptr", 0, ()), zero)])

    def is_op(names):
        return z3.Or(*[key == ids[b"fast." + name.encode()] for name in names.split()])

    def tags(*ns):
        return z3.Or(*[active == 512 + n for n in ns])

    valid = z3.And(raw == select(operations.__getitem__), size == select(len), z3.ULT(key, len(ids)),
                   runtime == z3.Or(*[key == i for s, i in ids.items() if s.startswith(b"fast.")]),
                   z3.Or(z3.ULT(active, 511), tags(2, 4, 8, 16, 32, 34, 128)))
    tag = active & 511
    handle = z3.And(raw == 3, z3.Or(tag == 1, tag == 2))
    local = z3.And(tags(2, 8, 32, 34, 128), is_op("newRef readRef writeRef"))
    memory = z3.And(active >= 512, raw == 128, z3.Not(is_op("refToAddr addrToRef")), key != ids[b"ffi.dyn:i64:"])
    host = z3.And(tags(4, 8), is_op("hostPlatform"))
    errno = z3.And(tag == 2, is_op("getErrno"))
    expected = z3.If(z3.Or(handle, local, memory, host, errno), tag, raw)
    ledger.prove_valid("Fhs.MirCheck", "effect_ir_native_scratch_isolation",
                       z3.Implies(valid, z3.And(ok, z3.Not(cut), actual == expected)), kind="bounded",
                       detail="Compiled physical-operation policy. All admitted contexts, runtime operations, "
                              "a dynamic import, function address, unknown primitive and dynamic handle.")


def prove_rules(ledger, ex, optimized):
    allowed, need, role, active, symbol, fd = z3.BitVecs(
        "mir_allowed mir_required mir_role mir_context mir_static_ffi mir_handle", 64)
    equivalent = []

    def run(name, *args):
        target = "Fhs_MirCheck_" + name
        ok, val, cut, _ = ex.call(ex.find_function(target), list(args))
        ok2, val2, cut2, _ = optimized.call(optimized.find_function(target), list(args))
        equivalent.append(z3.And(ok, ok2, z3.Not(cut), z3.Not(cut2), val == val2))
        return z3.And(ok, z3.Not(cut)), val

    def subset(mask):
        return z3.And(z3.ULE(allowed, 511), z3.ULT(mask, 511),
                      *[z3.Implies(mask & (1 << i) != 0, allowed & (1 << i) != 0) for i in range(9)])

    ok, permits = run("mirRowAllows", allowed, need)
    ledger.prove_valid("Fhs.MirCheck", "effect_ir_every_permission_bit",
                       z3.And(ok, permits == subset(need)),
                       detail="Compiled 64-bit authorization rejects invalid masks and unknown primitives.")
    complete, next_context = run("mirNextContext", allowed, active, role)
    def valid_context(c):
        tags = z3.Or(*[c == 512 + n for n in (2, 4, 8, 16, 32, 34, 128)])
        return z3.Or(c == 0, z3.And(z3.Or(z3.ULT(c, 511), tags), subset(c & 511)))

    ledger.prove_valid("Fhs.MirCheck", "effect_ir_callback_and_context_induction",
                       z3.And(complete, z3.Implies(role == 0, next_context == 0),
                              z3.Implies(role == -1, next_context == active),
                              z3.Implies(z3.And(valid_context(active), next_context != -1),
                                         valid_context(next_context)),
                              z3.Implies(z3.And(z3.Or(active == 0, role >= 512),
                                                role > 0, z3.Not(subset(role & 511))),
                                         next_context == -1)),
                       kind="inductive", detail="Each accepted call edge preserves or narrows authority.")
    ok, physical = run("mirImportMask", active, symbol)
    tag = active & 511
    same = z3.And(symbol != 0, z3.Or(tag == symbol,
                                  z3.And(symbol == 20, z3.Or(tag == 4, tag == 16))))
    ledger.prove_valid("Fhs.MirCheck", "effect_ir_trusted_import_needs_both_keys",
                       z3.And(ok, physical == z3.If(z3.And(active > 512, active < 1023, same),
                                                   tag, z3.BitVecVal(128, 64))),
                       detail="Only authenticated native contexts with a matching symbol can account for a static import.")
    ok, actual = run("mirHandleMask", active, fd)
    dynamic = z3.If(z3.Or(active == 1, active == 2), active, z3.BitVecVal(3, 64))
    expected = z3.If(fd < 0, dynamic, z3.If(z3.ULT(fd, 3), z3.BitVecVal(1, 64), z3.BitVecVal(2, 64)))
    ledger.prove_valid("Fhs.MirCheck", "effect_ir_descriptor_origins", z3.And(ok, actual == expected))
    returned, other = run("mirRowAllows", allowed, symbol)
    # A union of individually recognized operations can itself be 511.
    ledger.prove_valid("Main", "effect_model_both_mir_snapshots",
                       z3.Implies(z3.And(z3.ULT(need, 511), z3.ULT(symbol, 511)),
                                  z3.And(returned, z3.And(permits, other) == z3.And(z3.ULE(allowed, 511),
                                                                                  (need | symbol) & ~allowed == 0))),
                       detail="Composition model of compiled permission checks on two operations before/after optimization.")
    ledger.prove_valid("Fhs.MirCheck", "effect_permission_llvm_none_vs_all",
                       z3.And(*equivalent), kind="translation_validation",
                       detail="Actual -O0 --mir-passes=none and -O2 --mir-passes=all LLVM. All 64-bit inputs to "
                              "the permission, context transition, static import and file descriptor predicates.")


def run_graph(ir):
    with tempfile.TemporaryDirectory(prefix="mir-effect-") as tmp:
        ll, exe = Path(tmp) / "check.ll", Path(tmp) / ("check" + EXT)
        ll.write_text(ir, encoding="utf-8")
        subprocess.run([os.environ.get("CLANG", "clang"), "-O0", "-Wno-override-module", ll,
                        "rt/fastrt.c", "-o", exe], cwd=ROOT, timeout=90, check=True)
        numbers = subprocess.check_output([exe], cwd=ROOT, timeout=30, text=True).splitlines()
    require(len(numbers) == 512 * 5, "incomplete MIR effect probe")
    data = [int(n) for n in numbers]
    require(all(0 <= n <= 511 for n in data) and set(data[2::5]) == {0, 1}, "invalid MIR result table")
    return data


def prove_graph(ledger, baseline, optimized):
    data, after = run_graph(baseline), run_graph(optimized)
    require(data == after, "MIR effect decisions changed across optimization")
    key = z3.BitVec("mir_graph_bound", 9)

    def lookup(values):
        values = [z3.BitVecVal(n, 9) for n in values]
        for i in range(9):
            high = z3.Extract(i, i, key) == 1
            values = [z3.If(high, b, a) for a, b in zip(values[::2], values[1::2])]
        return values[0]

    ledger.prove_valid("Fhs.Spec", "effect_specialization_exact_provenance",
                       z3.And(lookup(data[::5]) == key, lookup(data[1::5]) == ~key),
                       kind="bounded", detail="Executed SpecKey memo and row plans for 512 masks, two colliding basenames.")
    ledger.prove_valid("Fhs.MirCheck", "effect_dynamic_all_export_targets",
                       (lookup(data[4::5]) == 1) == ((key & 192) == 192),
                       kind="bounded", detail="Compiled MIR visitor on dynamic re-entry to two locals, "
                                              "including Environment. All 512 bounds before and after optimization.")
    required = 1 | 2 | 8 | 32 | 64 | 128
    ledger.prove_valid("Fhs.MirCheck", "effect_graph_all_512_upper_bounds",
                       z3.And((lookup(data[2::5]) == 1) == ((key & required) == required), lookup(data[3::5]) == 1),
                       kind="bounded", detail="Compiled isolated graph visitor, all masks. Region, loop, dead branch, "
                                              "cycle, worker, static clock adapter, IO and pure C re-entry.")


def run_all(ledger, auditor):
    def compile_probe(level, passes):
        text, _ = compile_ir(PROBE, name="EffectMirProbe", flags=(level, "--mir-passes=" + passes),
                             extra_include=("src",))
        auditor.record_ir("EffectMirProbe_" + passes, text, verify_ir_safety(text, require_main=True))
        return text

    ir, optimized = compile_probe("-O0", "none"), compile_probe("-O2", "all")
    ex = SymbolicExecutor(parse_module(ir), max_steps=200000)
    prove_rules(ledger, ex, SymbolicExecutor(parse_module(optimized), max_steps=200000))
    prove_graph(ledger, ir, optimized)
    runtime = primitive_policy()
    prove_names(ledger, ex, "runtimeMask", runtime, 511)
    prove_names(ledger, ex, "adapterSymbolMask", native_policy(), 0)
    prove_ffi_prefix(ledger, ex)
    prove_physical(ledger, ex, runtime)
