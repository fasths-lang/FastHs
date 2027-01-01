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
import Fhs.EffectPrim (PrimEffect(..), primEffect, primIsUnknown, runtimeEffect, adapterSymbolMask)
import Fhs.Effects (effectRow)
import Fhs.Classes (emptyClassEnv)
import Fhs.Desugar (Tables(..))
import Fhs.Infer (CoreProg(..))
import Fhs.Spec

mkCap :: Bool -> Int -> ActionCap
mkCap unres n = if unres then CapUnrestricted else CapKnown n

mkPrim :: Bool -> Int -> PrimEffect
mkPrim unk n = if unk then PrimUnknown else PrimKnown n

unPrim :: PrimEffect -> Int
unPrim (PrimKnown n) = n
unPrim PrimUnknown = -1

mkCtx :: Int -> Int -> MirContext
mkCtx kind tag =
  if kind == 1 then CtxLibrary tag
  else if kind == 2 then CtxNative tag
  else CtxUser

mkRole :: Int -> Int -> MirRole
mkRole kind tag =
  if kind == 0 then RoleUser
  else if kind == 1 then RoleLibrary tag
  else if kind == 2 then RoleNative tag
  else RoleInherit

probeRuntimeEffect :: Str -> Int
probeRuntimeEffect p = unPrim (runtimeEffect p)

probePrimEffect :: Str -> Int
probePrimEffect p = unPrim (primEffect p)

probePrimIsUnknown :: Str -> Bool
probePrimIsUnknown = primIsUnknown

probeRowAllows :: Bool -> Int -> Bool -> Int -> Bool
probeRowAllows unres allowed unk req = mirRowAllows (mkCap unres allowed) (mkPrim unk req)

probeRowAllowsIn :: Int -> Bool -> Int -> Bool -> Int -> Bool
probeRowAllowsIn known unres allowed unk req =
  mirRowAllowsIn known (mkCap unres allowed) (mkPrim unk req)

probeNextContextKind :: Int -> Bool -> Int -> Int -> Int -> Int -> Int -> Int
probeNextContextKind known unres allowed ck ct rk rt =
  case mirNextContextIn known (mkCap unres allowed) (mkCtx ck ct) (mkRole rk rt) of
    StepDenied _ -> -1
    StepOkUser -> 0
    StepOkLibrary _ -> 1
    StepOkNative _ -> 2

probeNextContextTag :: Int -> Bool -> Int -> Int -> Int -> Int -> Int -> Int
probeNextContextTag known unres allowed ck ct rk rt =
  case mirNextContextIn known (mkCap unres allowed) (mkCtx ck ct) (mkRole rk rt) of
    StepDenied _ -> -1
    StepOkUser -> 0
    StepOkLibrary t -> t
    StepOkNative t -> t

probeHandleMask :: Int -> Int -> Int -> Int
probeHandleMask ck ct fd = unPrim (mirHandleMask (mkCtx ck ct) fd)

probeImportMask :: Int -> Int -> Int -> Int
probeImportMask ck ct sym = unPrim (mirImportMask (mkCtx ck ct) sym)

probePhysicalMask :: Int -> Int -> Str -> Int
probePhysicalMask ck ct p = unPrim (mirPhysicalMask (mkCtx ck ct) p [])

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
      limit name = case smLookup name bounds of { Just (CapKnown b) -> b; _ -> 511 }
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
      unkAdapterPlan = MirRows (smFromList [("fh1_Main_a_b", CapUnrestricted)])
                               (smFromList [("clock", RoleNative 8), ("cb", RoleUser)])
      unkInAdapter = MProg [] [fun "fh1_Main_a_b" [call "clock"], fun "clock" [prim "fast.unreviewed"]]
                       "fh1_Main_a_b" []
      unkInCallback = MProg [] [fun "fh1_Main_a_b" [call "clock"],
                                fun "clock" [call "cb"],
                                fun "cb" [prim "fast.unreviewed"]]
                        "fh1_Main_a_b" []
      result p m = case checkMirRows p m of { Left _ -> 0; Right () -> 1 }
  printInt (limit "fh1_Main_a_b")
  printInt (limit "fh2_Main_a_b")
  printInt (result plan program)
  printInt (result plan pureAlias)
  printInt (result plan dyn)
  printInt (result unkAdapterPlan unkInAdapter)
  printInt (result unkAdapterPlan unkInCallback)

main :: IO ()
main = withRegion 67108864 $ do
  a <- readInt
  b <- readInt
  c <- readInt
  d <- readInt
  e <- readInt
  f <- readInt
  g <- readInt
  printInt (probeRuntimeEffect "fast.printInt")
  printInt (probePrimEffect "ffi.call:foo:i64:")
  print (probePrimIsUnknown "fast.unreviewed")
  print (probeRowAllows (a == 0) b (c == 0) d)
  print (probeRowAllowsIn a (b == 0) c (d == 0) e)
  printInt (probeNextContextKind a (b == 0) c d e f g)
  printInt (probeNextContextTag a (b == 0) c d e f g)
  printInt (probeHandleMask a b c)
  printInt (probeImportMask a b c)
  printInt (probePhysicalMask a b "fast.allocaBytes")
  mapM_ fixture [0..511]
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


def prove_names(ledger, ex, target_symbol, prop_name, expected, default):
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
    ok, actual, cut, _ = ex.call(ex.find_function(target_symbol), [(ptr, length)])
    domain = {s: z3.And(key == ids[s], length == len(s)) for s in expected}
    checks = [z3.Implies(z3.Not(z3.Or(*domain.values())), actual == default)]
    for mask in sorted(set(expected.values())):
        names = [domain[s] for s, n in expected.items() if n == mask]
        checks.append(z3.Implies(z3.Or(*names), actual == mask))
    ledger.prove_valid("Fhs.EffectPrim", prop_name,
                       z3.simplify(z3.And(ok, z3.Not(cut), *checks)),
                       detail=f"Compiled LLVM, literal equality modeled. {len(expected)} known names and all unmatched names.")


def prove_ffi_prefix(ledger, ex):
    length = z3.BitVec("mir_ffi_length", 64)
    prefix = z3.BitVec("mir_ffi_bytes", 96)
    fallback_mask = z3.BitVec("mir_runtime_mask", 64)
    fallback_unk = z3.Bool("mir_runtime_unknown")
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
        # PrimKnown tag=0 payload=fallback_mask, PrimUnknown tag=1 payload=0
        tag = z3.If(fallback_unk, z3.BitVecVal(1, 64), z3.BitVecVal(0, 64))
        val = z3.If(fallback_unk, z3.BitVecVal(0, 64), fallback_mask)
        return n == length, (tag, val), mem

    def has(value):
        return z3.And(length >= len(value),
                      z3.Extract(8*len(value)-1, 0, prefix) == int.from_bytes(value, "little"))

    ex.external_models[ex.find_function("Fhs_Util_strStartsWith")] = starts
    ex.external_models[ex.find_function("Fhs_EffectPrim_runtimeEffect")] = runtime
    ok, actual, cut, _ = ex.call(ex.find_function("EffectMirProbe_probePrimEffect"), [(ptr, length)])
    ok_u, is_unk, cut_u, _ = ex.call(ex.find_function("EffectMirProbe_probePrimIsUnknown"), [(ptr, length)])
    addr = z3.Or(has(b"ffi.addr:"), has(b"ffi.import:&"))
    ffi = z3.Or(has(b"ffi.call:"), has(b"ffi.dyn:"), has(b"ffi.import:"))
    fb = z3.If(fallback_unk, z3.BitVecVal(-1, 64), fallback_mask)
    want = z3.If(addr, z3.BitVecVal(0, 64), z3.If(ffi, z3.BitVecVal(128, 64), fb))
    want_unk = z3.And(z3.Not(addr), z3.Not(ffi), fallback_unk)
    ledger.prove_valid("Fhs.EffectPrim", "effect_ir_ffi_call_vs_address",
                       z3.And(ok, ok_u, z3.Not(cut), z3.Not(cut_u), actual == want, is_unk == want_unk),
                       detail="Compiled prefix dispatch for primEffect and primIsUnknown. "
                              "Modeled byte prefix and arbitrary known/unknown runtimeEffect result.")


def prove_physical(ledger, ex, policy):
    # Supply the separately proven classification of each operation. Check
    # the adapter-specific exceptions in actual LLVM, with a dynamic handle,
    # including PrimUnknown and a 10th-capability non-native library context.
    key = z3.BitVec("mir_physical_operation", 16)
    ctx_kind = z3.BitVec("mir_physical_ctx_kind", 64)
    ctx_tag = z3.BitVec("mir_physical_ctx_tag", 64)
    ptr = ("ptr", "mir_physical_arg", ())
    operations = {**policy, b"ffi.dyn:i64:": 128, b"ffi.addr:func": 0,
                  b"fast.unreviewed": -1}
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
        is_unk = raw == z3.BitVecVal(-1, 64)
        tag = z3.If(is_unk, z3.BitVecVal(1, 64), z3.BitVecVal(0, 64))
        val = z3.If(is_unk, z3.BitVecVal(0, 64), raw)
        return n == size, (tag, val), mem

    ex.external_models["fast_rt_str_eq"] = equal
    ex.external_models[ex.find_function("Fhs_Util_strStartsWith")] = starts
    ex.external_models[ex.find_function("Fhs_EffectPrim_primEffect")] = classification
    ok, actual, cut, _ = ex.call(ex.find_function("EffectMirProbe_probePhysicalMask"),
                                 [ctx_kind, ctx_tag, (ptr, size)])

    def is_op(names):
        return z3.Or(*[key == ids[b"fast." + name.encode()] for name in names.split()])

    def native_tags(*ns):
        return z3.And(ctx_kind == 2, z3.Or(*[ctx_tag == n for n in ns]))

    adapter_tags = (2, 4, 8, 16, 32, 34, 128)
    valid = z3.And(
        raw == select(operations.__getitem__),
        size == select(len),
        z3.ULT(key, len(ids)),
        runtime == z3.Or(*[key == i for s, i in ids.items() if s.startswith(b"fast.")]),
        z3.Or(
            z3.And(ctx_kind == 0, ctx_tag == 0),
            z3.And(ctx_kind == 1, z3.ULE(ctx_tag, 1023)),
            native_tags(*adapter_tags),
        ),
    )
    eff_tag = z3.If(ctx_kind == 0, zero, ctx_tag)
    handle = z3.And(raw == 3, z3.Or(eff_tag == 1, eff_tag == 2))
    local = z3.And(native_tags(2, 8, 32, 34, 128), is_op("newRef readRef writeRef"))
    memory = z3.And(ctx_kind == 2, raw == 128, z3.Not(is_op("refToAddr addrToRef")), key != ids[b"ffi.dyn:i64:"])
    host = z3.And(native_tags(4, 8), is_op("hostPlatform"))
    errno = z3.And(eff_tag == 2, is_op("getErrno"))
    is_unknown = raw == z3.BitVecVal(-1, 64)
    expected = z3.If(is_unknown, z3.BitVecVal(-1, 64),
                     z3.If(z3.Or(handle, local, memory, host, errno), eff_tag, raw))
    # Specialize only the finite context discriminants in the complete LLVM
    # obligation. Keep the operation, library mask and all scratch values
    # symbolic. Each native adapter gets its own independently replayable query.
    obligation = z3.Implies(valid, z3.And(ok, z3.Not(cut), actual == expected))
    property_name = "effect_ir_native_scratch_isolation"

    def specialize(kind, tag=None):
        bindings = [(ctx_kind, z3.BitVecVal(kind, 64))]
        if tag is not None:
            bindings.append((ctx_tag, z3.BitVecVal(tag, 64)))
        return z3.simplify(z3.substitute(obligation, *bindings))

    ledger.prove_valid("Fhs.MirCheck", property_name,
                       z3.And(specialize(0), specialize(1)), kind="bounded",
                       detail="User and all ten-bit library contexts. Includes unknown primitives and dynamic handles.")
    for tag in adapter_tags:
        ledger.prove_valid("Fhs.MirCheck", f"{property_name}_adapter_{tag}",
                           specialize(2, tag), kind="bounded",
                           detail=f"Native adapter {tag}. All operations, including imports, addresses and unknowns.")


def prove_rules(ledger, ex, optimized):
    unres, unk = z3.Bools("mir_cap_unrestricted mir_prim_unknown")
    allowed, need, ck, ct, rk, rt, symbol, fd = z3.BitVecs(
        "mir_allowed mir_required mir_ctx_kind mir_ctx_tag mir_role_kind mir_role_tag mir_static_ffi mir_handle", 64)
    equivalent = []

    def run(name, *args):
        target = "EffectMirProbe_" + name
        ok, val, cut, _ = ex.call(ex.find_function(target), list(args))
        ok2, val2, cut2, _ = optimized.call(optimized.find_function(target), list(args))
        equivalent.append(z3.And(ok, ok2, z3.Not(cut), z3.Not(cut2), val == val2))
        return z3.And(ok, z3.Not(cut)), val

    def cap_valid(mask, bits):
        return z3.ULE(mask, (1 << bits) - 1)

    def subset(is_unres, allow_mask, is_unk, req_mask, bits):
        return z3.And(
            z3.Not(is_unk),
            cap_valid(req_mask, bits),
            z3.If(is_unres, z3.BoolVal(True),
                  z3.And(cap_valid(allow_mask, bits),
                         *[z3.Implies(req_mask & (1 << i) != 0, allow_mask & (1 << i) != 0) for i in range(bits)])),
        )

    ok, permits = run("probeRowAllows", unres, allowed, unk, need)
    ledger.prove_valid("Fhs.MirCheck", "effect_ir_every_permission_bit",
                       z3.And(ok, permits == subset(unres, allowed, unk, need, 9)),
                       detail="Compiled 64-bit authorization separates CapUnrestricted and PrimUnknown from valid 9-bit masks.")

    # Parameterized 10-capability test (knownMask = 1023, bit 9 = 512).
    ok10, permits10 = run("probeRowAllowsIn", z3.BitVecVal(1023, 64), unres, allowed, unk, need)
    ok_ck10, nk10 = run("probeNextContextKind", z3.BitVecVal(1023, 64), unres, allowed, ck, ct, rk, rt)
    ok_ct10, nt10 = run("probeNextContextTag", z3.BitVecVal(1023, 64), unres, allowed, ck, ct, rk, rt)
    ok_imp, imp_val = run("probeImportMask", ck, ct, symbol)
    # 10th capability (bit 512): RoleLibrary 512 transitions from CtxUser -> CtxLibrary 512 (NEVER CtxNative!),
    # RoleNative 512 is always denied (-1), and CtxLibrary 512 never unlocks native C imports (always 128).
    lib512_from_user = z3.And(ck == 0, ct == 0, rk == 1, rt == 512)
    native512 = z3.And(rk == 2, rt == 512)
    ctx_lib512 = z3.And(ck == 1, ct == 512)
    ledger.prove_valid("Fhs.MirCheck", "effect_ir_tenth_capability_mir_isolation",
                       z3.And(
                           ok10, ok_ck10, ok_ct10, ok_imp,
                           permits10 == subset(unres, allowed, unk, need, 10),
                           z3.Implies(z3.And(lib512_from_user, subset(unres, allowed, z3.BoolVal(False), z3.BitVecVal(512, 64), 10)),
                                      z3.And(nk10 == 1, nt10 == 512)),
                           z3.Implies(native512, nk10 == -1),
                           z3.Implies(ctx_lib512, imp_val == 128),
                       ),
                       detail="Compiled 10-capability MIR authorization, role transition and import policy. "
                              "Bit 512 is allowed cleanly under 10-bit CapKnown/CapUnrestricted, stays CtxLibrary (never CtxNative), "
                              "cannot claim RoleNative 512, and never unlocks native C imports.")

    # Standard 9-capability context induction.
    ok_ck, nk = run("probeNextContextKind", z3.BitVecVal(511, 64), unres, allowed, ck, ct, rk, rt)
    ok_ct, nt = run("probeNextContextTag", z3.BitVecVal(511, 64), unres, allowed, ck, ct, rk, rt)
    native_ok = z3.Or(*[ct == n for n in (2, 4, 8, 16, 32, 34, 128)])
    next_native_ok = z3.Or(*[nt == n for n in (2, 4, 8, 16, 32, 34, 128)])

    def valid_ctx(k, t, n_ok):
        return z3.Or(
            z3.And(k == 0, t == 0),
            z3.And(k == 1, t > 0, subset(unres, allowed, z3.BoolVal(False), t, 9)),
            z3.And(k == 2, n_ok, subset(unres, allowed, z3.BoolVal(False), t, 9)),
        )

    ledger.prove_valid("Fhs.MirCheck", "effect_ir_callback_and_context_induction",
                       z3.And(
                           ok_ck, ok_ct,
                           # RoleUser (0) always drops privileges to CtxUser (0, 0)
                           z3.Implies(rk == 0, z3.And(nk == 0, nt == 0)),
                           # RoleInherit (-1) preserves caller context
                           z3.Implies(z3.And(rk == -1, z3.Or(ck == 0, ck == 1, ck == 2)),
                                      z3.And(nk == ck, nt == z3.If(ck == 0, z3.BitVecVal(0, 64), ct))),
                           # Every accepted call edge preserves valid_ctx
                           z3.Implies(z3.And(valid_ctx(ck, ct, native_ok), nk != -1),
                                      valid_ctx(nk, nt, next_native_ok)),
                           # Entering RoleLibrary from CtxUser or RoleNative from anywhere requires allowed subset
                           z3.Implies(z3.And(z3.Or(z3.And(ck == 0, rk == 1), rk == 2),
                                             z3.Not(subset(unres, allowed, z3.BoolVal(False), rt, 9))),
                                      nk == -1),
                       ),
                       kind="inductive", detail="Each accepted MIR call edge preserves or narrows authority; "
                                                "RoleUser resets trust on callback entry.")

    same = z3.And(symbol != 0, z3.Or(ct == symbol,
                                     z3.And(symbol == 20, z3.Or(ct == 4, ct == 16))))
    ledger.prove_valid("Fhs.MirCheck", "effect_ir_trusted_import_needs_both_keys",
                       z3.And(ok_imp, imp_val == z3.If(z3.And(ck == 2, native_ok, same),
                                                       ct, z3.BitVecVal(128, 64))),
                       detail="Only authenticated CtxNative contexts with a matching symbol can account for a static import.")

    ok_h, actual_h = run("probeHandleMask", ck, ct, fd)
    dyn_h = z3.If(z3.And(z3.Or(ck == 1, ck == 2), z3.Or(ct == 1, ct == 2)), ct, z3.BitVecVal(3, 64))
    exp_h = z3.If(fd < 0, dyn_h, z3.If(z3.ULT(fd, 3), z3.BitVecVal(1, 64), z3.BitVecVal(2, 64)))
    ledger.prove_valid("Fhs.MirCheck", "effect_ir_descriptor_origins", z3.And(ok_h, actual_h == exp_h))

    returned, other = run("probeRowAllows", unres, allowed, z3.BoolVal(False), symbol)
    ledger.prove_valid("Main", "effect_model_both_mir_snapshots",
                       z3.Implies(z3.And(z3.Not(unk), z3.ULE(need, 511), z3.ULE(symbol, 511)),
                                  z3.And(returned, z3.And(permits, other) ==
                                         z3.If(unres, z3.BoolVal(True),
                                               z3.And(z3.ULE(allowed, 511), ((need | symbol) & ~allowed) == 0)))),
                       detail="Composition model of compiled permission checks on two operations before/after optimization.")

    ledger.prove_valid("Fhs.MirCheck", "effect_permission_llvm_none_vs_all",
                       z3.And(*equivalent), kind="translation_validation",
                       detail="Actual -O0 --mir-passes=none and -O2 --mir-passes=all LLVM. All 64-bit inputs to "
                              "the permission (9-bit and 10-bit), context transition, static import and file descriptor predicates.")


def run_graph(ir):
    with tempfile.TemporaryDirectory(prefix="mir-effect-") as tmp:
        ll, exe = Path(tmp) / "check.ll", Path(tmp) / ("check" + EXT)
        ll.write_text(ir, encoding="utf-8")
        subprocess.run([os.environ.get("CLANG", "clang"), "-O0", "-Wno-override-module", ll,
                        "rt/fastrt.c", "-o", exe], cwd=ROOT, timeout=90, check=True)
        lines = subprocess.check_output([exe], cwd=ROOT, input="0\n1\n2\n3\n4\n5\n6\n", timeout=30, text=True).splitlines()
    # Skip the 10 probe header lines printed before mapM_ fixture [0..511].
    numbers = lines[10:]
    require(len(numbers) == 512 * 7, f"incomplete MIR effect probe: {len(numbers)}")
    data = [int(n) for n in numbers]
    require(all(0 <= n <= 511 for n in data) and set(data[2::7]) == {0, 1}, "invalid MIR result table")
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
                       z3.And(lookup(data[::7]) == key, lookup(data[1::7]) == ~key),
                       kind="bounded", detail="Executed SpecKey memo and row plans for 512 masks, two colliding basenames.")
    ledger.prove_valid("Fhs.MirCheck", "effect_dynamic_all_export_targets",
                       (lookup(data[4::7]) == 1) == ((key & 192) == 192),
                       kind="bounded", detail="Compiled MIR visitor on dynamic re-entry to two locals, "
                                              "including Environment. All 512 bounds before and after optimization.")
    required = 1 | 2 | 8 | 32 | 64 | 128
    ledger.prove_valid("Fhs.MirCheck", "effect_graph_all_512_upper_bounds",
                       z3.And((lookup(data[2::7]) == 1) == ((key & required) == required), lookup(data[3::7]) == 1),
                       kind="bounded", detail="Compiled isolated graph visitor, all masks. Region, loop, dead branch, "
                                              "cycle, worker, static clock adapter, IO and pure C re-entry.")
    ledger.prove_valid("Fhs.MirCheck", "effect_ir_unknown_primitive_fails_in_adapter_and_callback",
                       z3.And(lookup(data[5::7]) == 0, lookup(data[6::7]) == 0),
                       kind="bounded", detail="Compiled MIR visitor before and after optimization: unclassified "
                                              "primitive fails closed inside both a trusted RoleNative adapter and a RoleUser callback.")


def run_all(ledger, auditor):
    def compile_probe(level, passes):
        text, _ = compile_ir(PROBE, name="EffectMirProbe", flags=(level, "--mir-passes=" + passes),
                             extra_include=("src",))
        auditor.record_ir("EffectMirProbe_" + passes, text, verify_ir_safety(text, require_main=True))
        return text

    ir, optimized = compile_probe("-O0", "none"), compile_probe("-O2", "all")
    ex = SymbolicExecutor(parse_module(ir), max_steps=250000)
    prove_rules(ledger, ex, SymbolicExecutor(parse_module(optimized), max_steps=250000))
    prove_graph(ledger, ir, optimized)
    runtime = primitive_policy()
    prove_names(ledger, ex, "EffectMirProbe_probeRuntimeEffect",
                "effect_ir_runtimeMask_closed_vocabulary", runtime, -1)
    prove_names(ledger, ex, "Fhs_EffectPrim_adapterSymbolMask",
                "effect_ir_adapterSymbolMask_closed_vocabulary", native_policy(), 0)
    prove_ffi_prefix(ledger, ex)
    prove_physical(ledger, ex, runtime)
