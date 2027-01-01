"""Run the same compiler, runtime and code generation checks on every host."""
import json
import os
from pathlib import Path
import re
import shutil
import subprocess
import sys
import tempfile
import threading

from reference import fixture

TESTS = Path(__file__).resolve().parent
ROOT = Path(os.environ.get("FASTHS_DIR", TESTS.parent)).resolve()
WIN = os.name == "nt"
MAC = sys.platform == "darwin"
STACK_SUITE_TIMEOUT = 300
EXT = ".exe" if WIN else ""
FHS = Path(os.environ.get("FHS", ROOT / "bin" / ("fhs" + EXT))).resolve()
RT = Path(os.environ.get("RT_C", ROOT / "rt/fastrt.c")).resolve()
CLANG = os.environ.get("CLANG", "clang")
ENV = dict(os.environ, FASTHS_DIR=str(ROOT), FASTHS_TEST_ENV="hello_env",
           FASTHS_COMPAT_FLAGS="--allow-io --legacy-regions")
ENV.pop("FASTHS_TEST_UNSET_999", None)
passed = failed = 0


def check(label, condition, detail=""):
    global passed, failed
    if condition:
        passed += 1
        print("PASS", label)
    else:
        failed += 1
        print("FAIL", label, detail, sep="\n  ")


def run(cmd, *, env=ENV, cwd=TESTS, data=b"", timeout=None):
    return subprocess.run(cmd, cwd=cwd, env=env, input=data, capture_output=True, timeout=timeout)


def checked(cmd, **kwargs):
    proc = run(cmd, **kwargs)
    if proc.returncode:
        raise RuntimeError(f"{cmd[0]} exited {proc.returncode}\n{(proc.stderr + proc.stdout).decode(errors='replace')}")
    return proc.stdout


def ir_checks(base, ir):
    if base == "fused_range_chain":
        check("total scalar pipeline streams the mapped range",
              "FastPrelude_foldlMapFilterMapRangeInt" in ir and
              "FastPrelude_mapRangeInt" not in ir)
    if base == "file_view":
        check("scoped windows use per-range scratch and positioned reads",
              "%scratch = alloca [61440 x i8], align 64" in ir and
              "call ptr @fast_rt_window_data(" in ir and "call void @fast_rt_file_window(" in ir)
    if base == "bytescan":
        check("checked byte mask and bit operations lower to LLVM",
              all(op in ir for op in ("load <32 x i8>", "icmp eq <32 x i8>", "call i64 @llvm.ctpop.i64(",
                                      "call i64 @llvm.cttz.i64(", "call i64 @llvm.ctlz.i64("))
              and "fast_rt_file_view" not in ir)
    if base == "parallel":
        check("parallel range uses direct specialized calls",
              "call void @fast_rt_parallel(" in ir and "define internal void @range.worker_" in ir and
              "call fastcc i64 @worker_" in ir and "call fastcc void @worker_" in ir)
    if base == "class":
        count = len(re.findall(r"^define .*@fh[0-9]+_ClassSupport_API_score_inst_Int\(", ir, re.M))
        check("class specialization shares reachable methods", count == 1 and
              not re.search(r"unusedMethod|score_inst_Str|unused (default|Int) method", ir))
    if base == "deriving":
        count = len(re.findall(r"^define .*@fh[0-9]+_FastPrelude____inst__DerivingSupport_Models_Tree_a_\(", ir, re.M))
        check("derived specialization and erased newtypes", count == 1 and
              not re.search(r"Dormant|HiddenConstructor|show(Prec)?_inst_Deriving_Singleton", ir) and
              re.search(r"^define internal i64 @fh[0-9]+_FastPrelude_maxBound_inst_DerivingSupport_Models_Age\(\)", ir, re.M))
    if base == "float":
        check("native float operations and compile-time literals",
              all(op in ir for op in ("fdiv float ", "fadd double ", "fcmp une double ")) and
              not re.search(r"call .*@fast_rt_(f(32|64)_parse|decimal_bits)\(", ir))


def mir_pass_checks(tmp):
    src = Path("ok/mir_passes.hs")
    data = (TESTS / src.with_suffix(".in")).read_bytes()
    expected = (TESTS / src.with_suffix(".out")).read_bytes()
    dumps, llvm = {}, {}
    for mode in ("none", "const", "sccp", "sroa", "sroa,dce", "cse", "gvn", "inline", "dce", "ssa",
                 "licm", "mask", "loops", "merge", "mutual", "range", "bounds", "all"):
        exe = tmp / ("pass-" + mode.replace(",", "-") + EXT)
        dumps[mode] = checked([FHS, "-O0", "--mir-passes=" + mode, "--dump-mir", src, "-o", exe])
        llvm[mode] = exe.with_suffix(".ll").read_bytes()
        check("MIR pass " + mode, checked([exe], data=data, timeout=10) == expected)
    base = dumps["none"]
    check("constant constructor and argument at a unique call site",
          b"55555" in base and b"55555" not in dumps["all"] and
          dumps["const"].count(b"switch ") < base.count(b"switch ") and
          b"switch " in dumps["all"])  # mixed receives different constructors
    check("SCCP merges equal constants at join", b"49153" in base and b"49153" not in dumps["sccp"])
    check("SROA replaces fields of both a tuple and a sum",
          dumps["sroa"].count(b"field(") < base.count(b"field(") and
          llvm["sroa,dce"].count(b" = alloca ") < llvm["dce"].count(b" = alloca "))
    check("CSE is local, GVN reuses a dominating expression",
          base.count(b"prim[*]") > dumps["cse"].count(b"prim[*]") > dumps["gvn"].count(b"prim[*]"))
    check("total leaf inlined", re.search(rb"call \w+_leaf\(", base) and
          not re.search(rb"call \w+_leaf\(", dumps["inline"]))
    check("unused arithmetic removed, possible divergence retained",
          b"777" in base and b"777" not in dumps["dce"] and
          re.search(rb"call \w+_mayLoop\(", dumps["all"]))
    check("SSA diamond avoids slots", llvm["ssa"].count(b" = phi i64 ") > llvm["none"].count(b" = phi i64 ")
          and llvm["ssa"].count(b" = alloca ") < llvm["none"].count(b" = alloca "))
    target = tmp / ("serial-arith" + EXT)
    dump = checked([FHS, "-O2", "--mir-passes=licm,mask,loops", "--dump-mir",
                    "ok/serial_loops.hs", "-o", target])
    ir = target.with_suffix(".ll").read_bytes()
    check("invariant product hoisted above the loop",
          re.search(rb"prim\[\*\]\(lp_arg_\d+, lp_arg_\d+\)\s+loop \{", dump))
    check("serial loop and filter guidance", b"prim[fast.selectInt]" in dump and
          b"llvm.loop.interleave.count" in ir and b"@fast_rt_parallel(" not in ir)
    check("sum and signed extrema use packed reductions", ir.count(b"call i64 @fast_rt_reduce_int(") >= 3)
    for cap in ("baseline", "avx2"):
        result = checked([target], env=dict(ENV, FASTHS_SIMD=cap), timeout=10)
        check("serial reductions " + cap, result == (TESTS / "ok/serial_loops.out").read_bytes())
    for budget, driver in ((128, False), (65536, True)):
        exe = tmp / ("group" + str(budget) + EXT)
        mir = checked([FHS, "-O0", "--mir-passes=merge,mutual", "--max-frame="+str(budget),
                       "--dump-mir", "ok/recursion_group.hs", "-o", exe])
        check("mutual recursion frame budget " + str(budget), (b"fn mutual_" in mir) == driver)
        check("duplicate specialization " + str(budget),
              len(re.findall(rb"fn \w+_project\(", mir)) == 1 and b"_other(" in mir and
              checked([exe], data=b"1001\n") == (TESTS/"ok/recursion_group.out").read_bytes())
    for mode in ("range,bounds", "all"):
        exe = tmp / ("range-" + mode.replace(",", "-") + EXT)
        mir = checked([FHS, "--mir-passes="+mode, "-O2", "--dump-mir", "ok/ranges.hs", "-o", exe])
        check("proven bounds " + mode,
              mir.count(b"prim[fast.strAtKnown]") == 3 and mir.count(b"prim[fast.packedAtKnown]") == 2
              and mir.count(b"prim[fast.packedAt]") == 3)
        for n in (-2**63, -1, 0, 3, 4, 6, 2**63-1):
            expected_values = [ord("abcd"[n & 3])+102, 87 if n < 4 else 90,
                               95+n if 0 <= n < 4 else -3, 2*(100-(n & 31)), 62]
            actual = checked([exe], data=f"{n}\n".encode(), timeout=10)
            check(f"range {mode} {n}", list(map(int, actual.split())) == expected_values)
        checked([FHS, "--mir-passes="+mode, "-O2", "rt/range_wrap.hs", "-o", exe])
        failure = run([exe], timeout=10)
        check("index wraps " + mode, failure.returncode == 1 and b"index out of bounds" in failure.stderr)
    for flag in ("--mir-passes=dce", "--mir-passes=all"):
        exe = tmp / ("unused" + EXT)
        checked([FHS, flag, "rt/mir_unused.hs", "-o", exe])
        failed_run = run([exe], data=b"0\n", timeout=10)
        check(flag + " preserves unused partial call",
              failed_run.returncode == 1 and b"divide by zero" in failed_run.stderr)
    for flags in (["--mir-passes=typo"], ["--mir-passes="], ["--mir-passes=all", "--mir-passes=none"]):
        proc = run([FHS, *flags, "-S", src, "-o", tmp / "invalid.ll"])
        check("MIR rejects " + " ".join(flags), proc.returncode != 0 and b"--mir-passes" in proc.stderr)


def memory_checks(tmp):
    exe = tmp/("memory" + EXT)
    # Both private and shared boxes have read-only users. The aliased
    # case still has an escaping box, and the dynamic scope has no fit proof.
    for flags, checks, allocs in (([], 2, 2), (["--mir-passes=none"], 0, 7),
                                   (["--mir-passes=regions"], 0, 7)):
        checked([FHS, "-O2", *flags, "-S", "ok/memory.hs", "-o", tmp/"scope.ll"])
        ir = (tmp/"scope.ll").read_bytes()
        check("region placement " + str(flags or ["default"]),
              ir.count(b"call void @fast_rt_region_check(i64 64)") == checks
              and ir.count(b"call void @fast_rt_region_enter(i64 64)") == 3-checks
              and ir.count(b"call ptr @fh_alloc") == allocs)
    # A promoted scope still checks its original capacity against its parent.
    checked([FHS, "-O2", "--pool=63", "ok/memory.hs", "-o", exe])
    short = run([exe], data=b"11\n", timeout=10)
    check("promoted region still requires 64 bytes",
          short.returncode == 1 and b"region capacity exceeded" in short.stderr)
    for flags, budget, slots, allocs, stores in (
            ("stack", 65536, 0, 7, 7),
            ("escape,stack", 96, 0, 7, 7),
            ("escape,stack", 65536, 5, 2, 7),
            ("escape,stack,reuse", 65536, 4, 2, 7),
            ("escape,stack,update,regions", 65536, 4, 2, 6),
            ("all", 65536, 4, 2, 6)):
        checked([FHS, "--mir-passes="+flags, "--max-frame="+str(budget), "-O0",
                 "ok/memory.hs", "-o", exe])
        ir = exe.with_suffix(".ll").read_bytes()
        check(f"box lifetime {flags} {budget}",
              ir.count(b" = alloca [32 x i8]") == slots and ir.count(b"call ptr @fh_alloc") == allocs
              and ir.count(b"store i64 1,") == stores and ir.count(b"store i64 3,") == stores-1
              and checked([exe], data=b"11\n") == (TESTS/"ok/memory.out").read_bytes())
        if flags == "all":
            check("aligned nested reservation and empty scope guard",
                  b"region peak <= 25, extra depth <= 1" in ir and
                  ir.count(b"call void @fast_rt_region_check(i64 9)") == 1)
    for case in ("memory_short", "empty_nest", "empty_depth", "empty_negative", "list_region"):
        exe.unlink(missing_ok=True)
        limits = ["--recursion-limit=1024"] if case == "empty_depth" else []
        checked([FHS, "--mir-passes=all", "-O2", *limits, f"rt/{case}.hs", "-o", exe])
        failure = run([exe], timeout=10)
        check("preserve region failure " + case, failure.returncode == 1 and
              (TESTS/f"rt/{case}.err").read_bytes().strip() in failure.stderr)
    for flags in ("tags", "all"):
        checked([FHS, "--mir-passes="+flags, "-O2", "ok/layouts.hs", "-o", exe])
        ir = exe.with_suffix(".ll").read_bytes()
        check("narrow enum and single payload, retain union layout " + flags,
              b"type { i8 } ; Main.Hue" in ir and re.search(rb"type { i8, %L\d+, i1 } ; Main.Paint", ir)
              and b"= type { i64, [" in ir
              and checked([exe]) == (TESTS/"ok/layouts.out").read_bytes())


def incremental_checks(tmp):
    project = tmp/"session"
    first = project/"first"
    second = project/"second"
    first.mkdir(parents=True)
    second.mkdir()
    root = project/"Main.hs"
    root.write_text("module Main where\nimport Lib\nmain :: IO ()\nmain = printInt result\n")
    (project/"Lib.hs").write_text("module Lib where\nimport Value\nresult :: Int\nresult = x+1\n")
    (second/"Value.hs").write_text('module Value where\n#include "outer.inc"\nx :: Int\nx = NUMBER\n')
    (second/"outer.inc").write_text('#include "inner.inc"\n')
    leaf = second/"inner.inc"
    leaf.write_text("#define NUMBER 11\n")
    flags = ["-S", "-O2", "--safe", "-i"+str(first), "-i"+str(second), root]
    output, clean = project/"session.ll", project/"fresh.ll"
    with subprocess.Popen([FHS, "--incremental", *flags, "-o", output], cwd=TESTS, env=ENV,
                          stdin=subprocess.PIPE, stdout=subprocess.PIPE, stderr=subprocess.PIPE) as proc:
        deadline = threading.Timer(60, proc.kill)
        deadline.start()

        def build(reused, hot, label):
            proc.stdin.write(b"build\n")
            proc.stdin.flush()
            msg = proc.stdout.readline().strip()
            if not msg:
                raise RuntimeError(proc.stderr.read().decode(errors="replace"))
            checked([FHS, *flags, "-o", clean], timeout=15)
            expected = f"built modules=4 reused={reused} mir={'hit' if hot else 'miss'}".encode()
            check("incremental "+label, msg == expected and output.read_bytes() == clean.read_bytes(), msg)
            return output.read_bytes()

        try:
            initial = build(0, False, "first compile")
            output.write_text("damaged output")
            build(4, True, "re-emit from checked MIR")
            stat = leaf.stat()
            leaf.write_text("#define NUMBER 18\n")
            os.utime(leaf, ns=(stat.st_atime_ns, stat.st_mtime_ns))
            changed = build(3, False, "nested CPP same size and mtime")
            shadow = first/"Value.lhs"
            shadow.write_text("> module Value where\n> x :: Int\n> x = 23\n")
            higher = build(3, False, "new higher priority module")
            shadow.unlink()
            check("shadow removal restores dependency", build(3, False, "shadow removed") == changed)
            check("dependent code invalidated", len({initial, changed, higher}) == 3)
            root.write_text(root.read_text().replace("printInt result", "printInt (result * 2)"))
            build(3, False, "root changed")
            build(4, True, "repeated revision")
            (project/"Lib.hs").write_text("module Lib where\nresult :: Int\nresult = _primitive \"fast.readInt\"\n")
            proc.stdin.write(b"build\n")
            proc.stdin.flush()
            check("incremental safe mode rejects changed dependency", proc.wait(timeout=15) != 0 and
                  b"--safe forbids primitive" in proc.stderr.read())
        finally:
            deadline.cancel()
            if proc.poll() is None:
                proc.kill()
    proc = run([FHS, "--incremental", "-S", "ok/memory.hs", "-o", output], data=b"build\n", timeout=15)
    check("incremental EOF", proc.returncode == 0 and proc.stdout.count(b"built modules=") == 1)


def opt_ir_checks(tmp):
    src = tmp / "opt_ir_guard.hs"
    src.write_text(
        "module Main where\n"
        "main :: IO ()\n"
        "main = withRegion (4 * 1024 * 1024) $ do\n"
        "  let s1 =\n"
        "        let xs = [1..1000]\n"
        "            ys = map (\\x -> x * 3 + 1) xs\n"
        "            zs = filter (\\x -> rem x 2 == 0) ys\n"
        "            ws = map (\\x -> quot x 2) zs\n"
        "        in sum ws\n"
        "      s2 =\n"
        "        let rs = reverse (map (\\x -> x + 5) [1..500])\n"
        "        in foldl (\\a b -> a + b) 0 rs\n"
        "  printInt (s1 + s2)\n",
        encoding="utf-8",
    )
    ll = tmp / "opt_ir_guard.ll"
    checked([FHS, "-O2", "-S", src, "-o", ll], cwd=tmp)
    ir = ll.read_text(encoding="utf-8")
    no_list_alloc = not re.search(r"fh_list_alloc|fast_rt_list_", ir)
    direct_divrem = ("srem i64 " in ir) and ("sdiv i64 " in ir)
    has_fastcc = ("define internal fastcc " in ir) and (" nounwind {" in ir)
    check("LLVM IR optimization guards (zero-alloc let fusion, direct sdiv/srem, fastcc)",
          no_list_alloc and direct_divrem and has_fastcc,
          f"no_list_alloc={no_list_alloc} direct_divrem={direct_divrem} has_fastcc={has_fastcc}")


# Fixtures with recursive data structures, parsers or unlowered continuations.
# Require a verified native image, even at -O0. The unoptimized channel loop
# retains three continuation calls for each of its 4,000 batches.
RECURSIVE_FIXTURES = set("""
    dependent_chain dependent_projection dependent_scc avl_map buffered_io builtin_libs channel_batch class deriving extensions file_view fun
    ghc_compat ghc_concurrent hackage_compat haskell2010 hkt_monad large_digits large_digits_zero
    list_comprehension map_bulk match_many new_libs numeric_read props_verify radix records
    ad_batch reverse_ad ad_function quasi_newton tensor_stats fourier differential factorization
    images graphics image_files audio plot media_buffer flow_matrix
    stats_distribution stats_sample stats_inference stats_plot stats_exact stats_list stats_glm
    advanced_finance precision advanced_matrix calculus science finance simd slice_parsers stdlib_modules strict_h2010 vectors empty_depth z3_regressions integer_shift_min
""".split())


def program(src, opt, tmp, all_mir=False):
    base = src.stem
    prefix = tmp / f"{src.parent.name}_{base}_{opt}"
    exe = Path(str(prefix) + EXT)
    label = f"{src.relative_to(TESTS)} (-{opt})"
    env = ENV.copy()
    flags = ["--mir-passes=all"] if all_mir else []
    audit_map = WIN and base == "lambda" and opt == "O2"
    if audit_map:
        flags.append("--json")
    if base in RECURSIVE_FIXTURES or WIN and opt == "O0" and base in ("args_env", "refs"):
        flags.append("--recursion-limit=16384" if base == "channel_batch" else "--recursion-limit=1024")
    report = checked([FHS, "-" + opt, *flags, src.relative_to(TESTS), "-o", exe if opt == "O2" else prefix], env=env)
    if audit_map:
        linked = json.loads(report)["native_stack"]["linked_functions"]
        (tmp / "lambda.map").write_text("\n".join(linked))
    ir = prefix.with_suffix(".ll").read_text(encoding="utf-8")
    bad = [s for s in ir.splitlines() if s.startswith("declare ") and not re.search(r"@(fast_rt_|llvm\.)", s)]
    if bad:
        check(label + " declarations", False, bad)
        return
    if opt == "O0" and not all_mir:
        ir_checks(base, ir)
    args = src.with_suffix(".args")
    stdin = src.with_suffix(".in")
    proc = run([exe] + (args.read_text().split() if args.exists() else []),
               data=stdin.read_bytes() if stdin.exists() else b"", timeout=45)
    if src.parent.name == "rt":
        expected = src.with_suffix(".err").read_bytes().strip()
        if base == "parallel_trap":
            check(label + " one panic reporter", proc.stdout == b"buffered" and proc.stderr == expected + b"\n",
                  (proc.stdout, proc.stderr))
        check(label, proc.returncode == 1 and expected in proc.stderr,
              f"exit {proc.returncode}, expected {expected!r}, stderr {proc.stderr!r}")
    else:
        expected = src.with_suffix(".out").read_bytes()
        check(label, proc.returncode == 0 and proc.stdout == expected,
              f"exit {proc.returncode}, expected {expected!r}, stdout {proc.stdout!r}, stderr {proc.stderr!r}")


def symbol_tool(name):
    # Official Windows LLVM installs its inspection tools alongside clang.
    cc = Path(shutil.which(CLANG) or CLANG).resolve()
    sibling = cc.with_name(name + EXT)
    return str(sibling) if sibling.is_file() else name


def audit(tmp):
    exe = tmp / ("ok_lambda_O2" + EXT)
    nm = symbol_tool("llvm-nm" if WIN else "nm")
    if WIN:
        imports = checked([symbol_tool("llvm-readobj"), "--coff-imports", exe]).decode()
        symbols = re.findall(r"^\s*Symbol: (\S+)", imports, re.M)
        linked = (tmp / "lambda.map").read_bytes()
    else:
        flags = ["-u"] if MAC else ["-D", "--undefined-only"]
        symbols = [s.split()[-1] for s in checked([nm, *flags, exe]).decode().splitlines() if s.strip()]
        if MAC:
            symbols = [s[1:] if s.startswith("_") else s for s in symbols]
        linked = checked([nm, exe])
    alloc = re.compile(r"^(malloc|calloc|realloc|free|mmap|sbrk|brk|memalign|posix_memalign|aligned_alloc|valloc)(@|$)|^_Zn")
    bad = [s for s in symbols if alloc.search(s)]
    check("allocator imports in lambda executable", symbols and not bad, bad)
    if sys.platform.startswith("linux"):
        check("stdio-only executable omits file positioning",
              not any(re.match(r"lseek(64)?(@|$)", name) for name in symbols))
    check("integer-only executable omits float runtime",
          not re.search(rb"fast_rt_(f32_|f64_|decimal_bits)", linked))

    check("serial executable omits thread pool", b"fast_rt_parallel" not in linked)
    parallel = tmp / ("ok_parallel_O2" + EXT)
    if WIN:
        par_imports = checked([symbol_tool("llvm-readobj"), "--coff-imports", parallel]).decode()
        par_symbols = re.findall(r"^\s*Symbol: (\S+)", par_imports, re.M)
    else:
        par_symbols = [line.split()[-1] for line in checked([nm, *flags, parallel]).decode().splitlines()
                       if line.strip()]
        if MAC:
            par_symbols = [s.removeprefix("_") for s in par_symbols]
    bad = [s for s in par_symbols if alloc.search(s)]
    check("allocator imports in parallel executable", par_symbols and not bad, bad)

    obj = tmp / "fastrt.o"
    flags = ["-fms-runtime-lib=dll"] if WIN else []
    checked([CLANG, "-O2", "-fno-stack-protector", "-fno-builtin", *flags, "-c", RT, "-o", obj])
    imports = {s.split()[-1] for s in checked([nm, "-u", obj]).decode().splitlines() if s.strip()}
    if WIN:
        imports = {s.removeprefix("__imp_") for s in imports}
        allowed = """fast_main _fltused _errno _exit _read _write _wsopen_s _close _lseeki64 _setmode
                     MultiByteToWideChar WideCharToMultiByte CompareStringOrdinal VirtualAlloc
                     CreateProcessW CloseHandle WaitForSingleObject GetExitCodeProcess"""
    else:
        if MAC:
            imports = {s[1:] if s.startswith("_") else s for s in imports}
        allowed = "fast_main write read open close lseek _exit fork execve waitpid"
        allowed += " __error _NSGetEnviron" if MAC else " __errno_location environ"
    check("runtime object imports", imports and not imports.difference(allowed.split()),
          sorted(imports.difference(allowed.split())))


def ffi_test(tmp):
    c_src = tmp / "ffi_helper.c"
    c_src.write_text(
        "#include <stdint.h>\n"
        "#include <errno.h>\n"
        "int32_t c_counter = 100;\n"
        "int32_t c_finalizer_sum = 0;\n"
        "int32_t c_add(int32_t a, int32_t b) { return a + b; }\n"
        "double c_fma(double a, double b, double c) { return a * b + c; }\n"
        "int32_t c_sum_arr(const int32_t *p, int32_t n) {\n"
        "  int32_t s = 0; for (int32_t i = 0; i < n; i++) s += p[i]; return s;\n"
        "}\n"
        "void c_finalizer(void *p) { c_finalizer_sum += *(int32_t *)p; }\n"
        "typedef int32_t (*cb_t)(int32_t);\n"
        "extern int32_t hs_triple(int32_t x);\n"
        "int32_t c_call_hs_triple(int32_t x) { return hs_triple(x) + 5; }\n"
        "int32_t c_apply_cb(cb_t f, int32_t x) { return f(x) + 1; }\n"
        "cb_t c_get_cb(void) { return (cb_t)&c_call_hs_triple; }\n"
        "int32_t c_fail_enoent(void) { errno = ENOENT; return -1; }\n",
        encoding="utf-8",
    )
    hs_src = tmp / "FfiMain.hs"
    hs_src.write_text(
        "module Main where\n"
        "import Prelude\n"
        "import Foreign\n"
        "import Foreign.C\n"
        "import System.IO.Error\n"
        'foreign import ccall "c_add" cAdd :: CInt -> CInt -> Effect [Foreign] CInt\n'
        'foreign import ccall "c_fma" cFma :: CDouble -> CDouble -> CDouble -> IO CDouble\n'
        'foreign import ccall "c_sum_arr" cSumArr :: Ptr CInt -> CInt -> IO CInt\n'
        'foreign import ccall "&c_counter" pCounter :: Ptr CInt\n'
        'foreign import ccall "&c_finalizer_sum" pFinSum :: Ptr CInt\n'
        'foreign import ccall "&c_finalizer" pFinalizer :: FinalizerPtr CInt\n'
        'foreign import ccall "c_call_hs_triple" cCallHs :: CInt -> IO CInt\n'
        'foreign import ccall "c_apply_cb" cApplyCb :: FunPtr (CInt -> CInt) -> CInt -> IO CInt\n'
        'foreign import ccall "c_get_cb" cGetCb :: IO (FunPtr (CInt -> IO CInt))\n'
        'foreign import ccall "dynamic" mkDyn :: FunPtr (CInt -> IO CInt) -> CInt -> IO CInt\n'
        'foreign import ccall "c_fail_enoent" cFailEnoent :: IO CInt\n'
        "hsTriple :: CInt -> CInt\n"
        "hsTriple x = x * 3\n"
        'foreign export ccall "hs_triple" hsTriple :: CInt -> CInt\n'
        'foreign import ccall "&hs_triple" pHsTriple :: FunPtr (CInt -> CInt)\n'
        "main :: IO ()\n"
        "main = withRegion 8388608 $ do\n"
        "  add <- cAdd 19 23\n"
        "  fma <- cFma 2.5 4.0 1.25\n"
        "  print (add, fma)\n"
        "  v0 <- peek pCounter\n"
        "  poke pCounter (v0 + 7)\n"
        "  v1 <- peek pCounter\n"
        "  s <- withArray ([10, 20, 30, 40] :: [CInt]) (\\p -> cSumArr p 4)\n"
        "  r1 <- cCallHs 10\n"
        "  r2 <- cApplyCb pHsTriple 10\n"
        "  fp <- cGetCb\n"
        "  r3 <- mkDyn fp 7\n"
        "  pBox <- new (55 :: CInt)\n"
        "  fptr <- newForeignPtr pFinalizer pBox\n"
        "  finalizeForeignPtr fptr\n"
        "  fs <- peek pFinSum\n"
        "  resetErrno\n"
        '  er <- tryIOError (throwErrnoIfMinus1 "c_fail_enoent" cFailEnoent)\n'
        "  let dne = case er of { Left e -> isDoesNotExistError e; Right _ -> False }\n"
        "  print (v0, v1, s, r1, r2, r3, fs, dne)\n",
        encoding="utf-8",
    )
    expected = b"(42,11.25)\n(100,107,100,35,31,26,55,True)\n"
    for opt in ("O0", "O2"):
        exe = tmp / f"ffi_test_{opt}{EXT}"
        try:
            compiled = run([FHS, "-" + opt, hs_src, c_src, "-o", exe], cwd=tmp)
            checked([CLANG, *(["-fms-runtime-lib=dll"] if WIN else []), "-c", c_src, "-o", tmp / "ffi.o"])
            command = fixture(compiled, exe, "-" + opt, objects=[tmp / "ffi.o"],
                              reasons=(b"indirect or unresolved control transfer",))
            proc = run(command, cwd=tmp)
            check(f"FFI C interop (-{opt})", proc.returncode == 0 and proc.stdout == expected,
                  f"exit {proc.returncode}, stdout {proc.stdout!r}, stderr {proc.stderr!r}")
        except (OSError, RuntimeError) as e:
            check(f"FFI C interop (-{opt})", False, e)


def fhsi_test(tmp):
    fhsi = Path(os.environ.get("FHSI", FHS.with_name("fhsi" + EXT))).resolve()
    if not fhsi.is_file():
        check("fhsi interactive REPL", False, f"missing executable: {fhsi}")
        return
    env = dict(ENV, FHS=str(FHS), TMPDIR=str(tmp), TEMP=str(tmp))
    demo = tmp / "ReplDemo.hs"
    demo.write_text(
        "module ReplDemo where\n"
        "square :: Int -> Int\n"
        "square n = n * n\n",
        encoding="utf-8",
    )
    script = (
        "1 + 2\n"
        "it * 10\n"
        "let x = 10\n"
        "let f y = y + x\n"
        "let x = x + 5\n"
        "(f 1, x)\n"
        "let z = 6 in z * 7\n"
        "double n = n * 2\n"
        "double 21\n"
        ":{\n"
        "fact :: Integer -> Integer\n"
        "fact 0 = 1\n"
        "fact n = n * fact (n - 1)\n"
        ":}\n"
        "fact 10\n"
        ":{\n"
        "prod :: Int -> Int -> Int\n"
        "prod 0 a = a\n"
        "prod n a = prod (n - 1) (n * a)\n"
        ":}\n"
        "prod 10 1\n"
        "data Box = Box Int deriving (Show, Eq)\n"
        "Box 7 == Box 7\n"
        "putStrLn \"repl_io_ok\"\n"
        "return 99\n"
        "1 + True\n"
        "let bad = 1 + \"nope\"\n"
        "(+ 1)\n"
        "(f 1, x)\n"
        ":t map\n"
        ":t (>>=)\n"
        ":t fmap\n"
        ":t foldr\n"
        ":k Either Int\n"
        ":k Monad\n"
        ":i (+)\n"
        ":i Maybe\n"
        "import Data.List\n"
        "sort [3, 1, 4, 1, 5]\n"
        "foldl' (+) 0 [3, 1, 4, 1, 5]\n"
        f":load {demo}\n"
        "square 9\n"
        ":t square\n"
        ":b\n"
        ":q\n"
    ).encode("utf-8")
    proc = run([fhsi, "-q"], env=env, cwd=tmp, data=script)
    out = proc.stdout.decode(errors="replace")
    err = proc.stderr.decode(errors="replace")
    needed = [
        "3",
        "30",
        "(11,15)",
        "42",
        "3628800",
        "True",
        "repl_io_ok",
        "99",
        "map :: (a -> b) -> [a] -> [b]",
        "(>>=) :: Monad m => m a -> (a -> m b) -> m b",
        "fmap :: Functor f => (a -> b) -> f a -> f b",
        "foldr :: Foldable t => (a -> b -> b) -> b -> t a -> b",
        "Either Int :: * -> *",
        "Monad :: (* -> *) -> Constraint",
        "infixl 6 +",
        "data Maybe a = Nothing | Just a",
        "14",
        "Loaded: ReplDemo",
        "81",
        "square :: Int -> Int",
    ]
    missing = [s for s in needed if s not in out]
    check("fhsi refuses growing recursive calls and keeps the session alive",
          err.count("recursive native call grows the stack") == 2 and "square :: Int -> Int" in out, err)
    check("fhsi interactive REPL session",
          proc.returncode == 0 and not missing and "No instance for (Show" in err,
          f"rc={proc.returncode}, missing={missing}, err={err[:200]!r}")
    oneshot = run([fhsi, "-e", "sum [1..100 :: Int]", "-e", ":t Just"], env=env, cwd=tmp)
    os_out = oneshot.stdout.decode(errors="replace")
    check("fhsi -e one-shot evaluation",
          oneshot.returncode == 0 and "5050" in os_out and "Just :: a -> Maybe a" in os_out,
          f"rc={oneshot.returncode}, out={os_out!r}, err={oneshot.stderr.decode(errors='replace')!r}")
    if not WIN:
        import pty, select, time
        hist = tmp / "fhsi_pty_history"
        penv = dict(env, FHSI_HISTFILE=str(hist))

        def read_until(fd, needle, timeout=8.0):
            buf = b""
            end = time.time() + timeout
            while time.time() < end:
                r, _, _ = select.select([fd], [], [], 0.1)
                if r:
                    try:
                        chunk = os.read(fd, 4096)
                        if not chunk:
                            break
                        buf += chunk
                        if needle in buf:
                            return buf
                    except OSError:
                        break
            return buf

        m, s = pty.openpty()
        p = subprocess.Popen([str(fhsi), "-q"], stdin=s, stdout=s, stderr=s, env=penv, cwd=tmp, close_fds=True)
        os.close(s)
        try:
            read_until(m, b"fhsi> ")
            os.write(m, b"10 + 5\r")
            o1 = read_until(m, b"15\r\n\rfhsi> ")
            os.write(m, b"\x1b[A\x7f7\r")
            o2 = read_until(m, b"17\r\n\rfhsi> ")
            os.write(m, b"\x1b[A\x1b[A\x1b[H100 + \r")
            o3 = read_until(m, b"115\r\n\rfhsi> ")
            os.write(m, b"99\x1b[A\x1b[B + 1\r")
            o4 = read_until(m, b"100\r\n\rfhsi> ")
            os.write(m, b":ty\tmap\r")
            o5 = read_until(m, b"map :: (a -> b) -> [a] -> [b]\r\n\rfhsi> ")
            os.write(m, b"import Con\t")
            o5m = read_until(m, b"\r\n\rfhsi> import Control.")
            os.write(m, b"Ap\t\r")
            o5m2 = read_until(m, b"\r\n\rfhsi> ")
            os.write(m, b"let myReplFn x = x + 1\r")
            read_until(m, b"\r\n\rfhsi> ")
            os.write(m, b"myRe\t 41\r")
            o5s = read_until(m, b"42\r\n\rfhsi> ")
            os.write(m, b"\x12myRepl\r")
            o5r = read_until(m, b"42\r\n\rfhsi> ")
            os.write(m, b"\x1b[A\x03")
            o6 = read_until(m, b"^C\r\n\rfhsi> ")
            os.write(m, b"\x04")
            read_until(m, b"\r\n", timeout=2.0)
            p.wait(timeout=5)
        finally:
            os.close(m)
        ok1 = (
            p.returncode == 0
            and b"15\r\n\rfhsi> " in o1
            and b"17\r\n\rfhsi> " in o2
            and b"115\r\n\rfhsi> " in o3
            and b"100\r\n\rfhsi> " in o4
            and b"map :: (a -> b) -> [a] -> [b]" in o5
            and b"Control.Monad" in o5m
            and b"Control.Applicative" in o5m
            and b"import Control.Applicative" in o5m2
            and b"42\r\n\rfhsi> " in o5s
            and b"42\r\n\rfhsi> " in o5r
            and b"^C\r\n\rfhsi> " in o6
        )
        m2, s2 = pty.openpty()
        p2 = subprocess.Popen([str(fhsi), "-q"], stdin=s2, stdout=s2, stderr=s2, env=penv, cwd=tmp, close_fds=True)
        os.close(s2)
        try:
            read_until(m2, b"fhsi> ")
            os.write(m2, b"\x1b[A\x1b[A\x1b[A\x1b[A\x1b[A\r")
            o7 = read_until(m2, b"100\r\n\rfhsi> ")
            os.write(m2, b"\x04")
            read_until(m2, b"\r\n", timeout=2.0)
            p2.wait(timeout=5)
        finally:
            os.close(m2)
        ok2 = p2.returncode == 0 and b"100\r\n\rfhsi> " in o7
        check("fhsi PTY arrow-key editing, tab completion, Ctrl+R & persistent history",
              ok1 and ok2, f"ok1={ok1} rc1={p.returncode} ok2={ok2} rc2={p2.returncode}")
    else:
        win_conpty_fhsi_test(fhsi, env, tmp)


def win_conpty_fhsi_test(fhsi, env, tmp):
    import ctypes, ctypes.wintypes as wt, threading, time
    k32 = ctypes.WinDLL("kernel32", use_last_error=True)
    if not hasattr(k32, "CreatePseudoConsole"):
        return

    class COORD(ctypes.Structure):
        _fields_ = [("X", ctypes.c_short), ("Y", ctypes.c_short)]

    class STARTUPINFOW(ctypes.Structure):
        _fields_ = [
            ("cb", wt.DWORD), ("lpReserved", wt.LPWSTR), ("lpDesktop", wt.LPWSTR),
            ("lpTitle", wt.LPWSTR), ("dwX", wt.DWORD), ("dwY", wt.DWORD),
            ("dwXSize", wt.DWORD), ("dwYSize", wt.DWORD), ("dwXCountChars", wt.DWORD),
            ("dwYCountChars", wt.DWORD), ("dwFillAttribute", wt.DWORD), ("dwFlags", wt.DWORD),
            ("wShowWindow", wt.WORD), ("cbReserved2", wt.WORD), ("lpReserved2", ctypes.c_void_p),
            ("hStdInput", wt.HANDLE), ("hStdOutput", wt.HANDLE), ("hStdError", wt.HANDLE),
        ]

    class STARTUPINFOEXW(ctypes.Structure):
        _fields_ = [("StartupInfo", STARTUPINFOW), ("lpAttributeList", ctypes.c_void_p)]

    class PROCESS_INFORMATION(ctypes.Structure):
        _fields_ = [
            ("hProcess", wt.HANDLE), ("hThread", wt.HANDLE),
            ("dwProcessId", wt.DWORD), ("dwThreadId", wt.DWORD),
        ]

    k32.CreatePipe.argtypes = [ctypes.POINTER(wt.HANDLE), ctypes.POINTER(wt.HANDLE), ctypes.c_void_p, wt.DWORD]
    k32.CreatePseudoConsole.argtypes = [COORD, wt.HANDLE, wt.HANDLE, wt.DWORD, ctypes.POINTER(ctypes.c_void_p)]
    k32.CreatePseudoConsole.restype = ctypes.c_long
    k32.ClosePseudoConsole.argtypes = [ctypes.c_void_p]
    k32.InitializeProcThreadAttributeList.argtypes = [ctypes.c_void_p, wt.DWORD, wt.DWORD, ctypes.POINTER(ctypes.c_size_t)]
    k32.UpdateProcThreadAttribute.argtypes = [ctypes.c_void_p, wt.DWORD, ctypes.c_size_t, ctypes.c_void_p, ctypes.c_size_t, ctypes.c_void_p, ctypes.c_void_p]
    k32.DeleteProcThreadAttributeList.argtypes = [ctypes.c_void_p]
    k32.CreateProcessW.argtypes = [wt.LPCWSTR, wt.LPWSTR, ctypes.c_void_p, ctypes.c_void_p, wt.BOOL, wt.DWORD, ctypes.c_void_p, wt.LPCWSTR, ctypes.c_void_p, ctypes.POINTER(PROCESS_INFORMATION)]
    k32.ReadFile.argtypes = [wt.HANDLE, ctypes.c_void_p, wt.DWORD, ctypes.POINTER(wt.DWORD), ctypes.c_void_p]
    k32.WriteFile.argtypes = [wt.HANDLE, ctypes.c_void_p, wt.DWORD, ctypes.POINTER(wt.DWORD), ctypes.c_void_p]
    k32.WaitForSingleObject.argtypes = [wt.HANDLE, wt.DWORD]
    k32.GetExitCodeProcess.argtypes = [wt.HANDLE, ctypes.POINTER(wt.DWORD)]
    k32.CloseHandle.argtypes = [wt.HANDLE]
    k32.TerminateProcess.argtypes = [wt.HANDLE, wt.UINT]

    ansi_re = re.compile(rb"\x1b\[[0-9;?]*[A-Za-z]|\x1b\][^\x07\x1b]*(?:\x07|\x1b\\)")

    def run_conpty_session(penv, steps):
        in_r, in_w, out_r, out_w = wt.HANDLE(), wt.HANDLE(), wt.HANDLE(), wt.HANDLE()
        assert k32.CreatePipe(ctypes.byref(in_r), ctypes.byref(in_w), None, 0)
        assert k32.CreatePipe(ctypes.byref(out_r), ctypes.byref(out_w), None, 0)
        hpc = ctypes.c_void_p()
        hr = k32.CreatePseudoConsole(COORD(120, 40), in_r, out_w, 0, ctypes.byref(hpc))
        k32.CloseHandle(in_r)
        k32.CloseHandle(out_w)
        assert hr == 0, f"CreatePseudoConsole hr={hr:#x}"

        attr_sz = ctypes.c_size_t(0)
        k32.InitializeProcThreadAttributeList(None, 1, 0, ctypes.byref(attr_sz))
        attr_buf = ctypes.create_string_buffer(attr_sz.value)
        assert k32.InitializeProcThreadAttributeList(attr_buf, 1, 0, ctypes.byref(attr_sz))
        PROC_THREAD_ATTRIBUTE_PSEUDOCONSOLE = 0x00020016
        assert k32.UpdateProcThreadAttribute(attr_buf, 0, PROC_THREAD_ATTRIBUTE_PSEUDOCONSOLE, hpc, ctypes.sizeof(ctypes.c_void_p), None, None)

        si = STARTUPINFOEXW()
        si.StartupInfo.cb = ctypes.sizeof(STARTUPINFOEXW)
        si.StartupInfo.dwFlags = 0x00000100  # STARTF_USESTDHANDLES with NULL handles -> attach to ConPTY
        si.lpAttributeList = ctypes.addressof(attr_buf)
        pi = PROCESS_INFORMATION()

        env_block = "\0".join(f"{k}={v}" for k, v in penv.items()) + "\0\0"
        env_buf = ctypes.create_unicode_buffer(env_block)
        cmd = ctypes.create_unicode_buffer(f'"{fhsi}" -q')
        EXTENDED_STARTUPINFO_PRESENT = 0x00080000
        CREATE_UNICODE_ENVIRONMENT = 0x00000400
        ok = k32.CreateProcessW(None, cmd, None, None, False,
                                EXTENDED_STARTUPINFO_PRESENT | CREATE_UNICODE_ENVIRONMENT,
                                env_buf, str(tmp), ctypes.byref(si), ctypes.byref(pi))
        k32.DeleteProcThreadAttributeList(attr_buf)
        assert ok, f"CreateProcessW err={ctypes.get_last_error()}"

        chunks = []
        lock = threading.Lock()
        def reader():
            rb = ctypes.create_string_buffer(4096)
            got = wt.DWORD(0)
            while k32.ReadFile(out_r, rb, 4096, ctypes.byref(got), None) and got.value > 0:
                with lock:
                    chunks.append(rb.raw[:got.value])
        th = threading.Thread(target=reader, daemon=True)
        th.start()

        def plain_output():
            with lock:
                raw = b"".join(chunks)
            return ansi_re.sub(b"", raw)

        def wait_for(needle, pos_from, timeout=12.0):
            end = time.time() + timeout
            while time.time() < end:
                txt = plain_output()
                idx = txt.find(needle, pos_from)
                if idx >= 0:
                    return txt, idx + len(needle)
                time.sleep(0.03)
            return plain_output(), pos_from

        def send_bytes(data):
            wr = wt.DWORD(0)
            k32.WriteFile(in_w, data, len(data), ctypes.byref(wr), None)

        results = []
        cursor = 0
        try:
            txt, cursor = wait_for(b"fhsi>", 0)
            for payload, expect, wait_next_prompt in steps:
                send_bytes(payload)
                if expect is not None:
                    txt, new_c = wait_for(expect, cursor)
                    ok_step = expect in txt[cursor:]
                    if ok_step and wait_next_prompt:
                        txt, new_c = wait_for(b"fhsi>", new_c)
                        ok_step = b"fhsi>" in txt[cursor:]
                    results.append((ok_step, txt[cursor:]))
                    cursor = new_c
            k32.WaitForSingleObject(pi.hProcess, 5000)
            ec = wt.DWORD(99)
            k32.GetExitCodeProcess(pi.hProcess, ctypes.byref(ec))
            rc = ec.value
        finally:
            if k32.WaitForSingleObject(pi.hProcess, 100) != 0:
                k32.TerminateProcess(pi.hProcess, 1)
            k32.ClosePseudoConsole(hpc)
            k32.CloseHandle(in_w)
            k32.CloseHandle(out_r)
            k32.CloseHandle(pi.hProcess)
            k32.CloseHandle(pi.hThread)
            th.join(timeout=2.0)
        return rc, results

    hist = tmp / "fhsi_conpty_history"
    penv = dict(env, FHSI_HISTFILE=str(hist))
    rc1, res1 = run_conpty_session(penv, [
        (b"10 + 5\r", b"15", True),
        (b"\x1b[A\x7f7\r", b"17", True),
        (b"\x1b[A\x1b[A\x1b[H100 + \r", b"115", True),
        (b"99\x1b[A\x1b[B + 1\r", b"100", True),
        (b":ty\tmap\r", b"map :: (a -> b) -> [a] -> [b]", True),
        (b"import Con\t", b"Control.Applicative", True),
        (b"Ap\t\r", b"fhsi>", False),
        (b"let myWinFn x = x + 1\r", b"fhsi>", False),
        (b"myWi\t 41\r", b"42", True),
        (b"\x12myWinFn\r", b"42", True),
        (b"\x1b[A\x03", b"^C", True),
        (b"\x04", None, False),
    ])
    rc2, res2 = run_conpty_session(penv, [
        (b"\x1b[A\x1b[A\x1b[A\x1b[A\x1b[A\r", b"100", True),
        (b"\x04", None, False),
    ])
    ok1 = rc1 == 0 and all(ok for ok, _ in res1)
    ok2 = rc2 == 0 and all(ok for ok, _ in res2)
    check("fhsi Windows ConPTY arrow-key editing, tab completion, Ctrl+R & persistent history",
          ok1 and ok2,
          f"rc1={rc1} flags1={[ok for ok, _ in res1]} rc2={rc2} flags2={[ok for ok, _ in res2]}")


def zlib_interop_test(tmp):
    checked([sys.executable, TESTS / "zlib_reference.py"], env=dict(ENV, FHS=str(FHS)), timeout=120)
    check("inflate handles large stored, fixed, dynamic and many-block streams", True)
    import zlib as py_zlib, gzip as py_gzip
    src = tmp / "ZlibInterop.hs"
    src.write_text(
        "module Main where\n"
        "import qualified Codec.Compression.Zlib as Z\n"
        "import qualified Data.Hex as H\n"
        "main :: IO ()\n"
        "main = withRegion (16 * 1024 * 1024) $ do\n"
        "  args <- getArgs\n"
        "  case args of\n"
        "    [mode, hexIn] ->\n"
        "      case H.decodeHex (strToChars hexIn) of\n"
        "        Left err -> panic (strFromChars err)\n"
        "        Right bs ->\n"
        "          if strEq mode \"cz\" then putStrLn (strFromChars (H.encodeHex (Z.compressZlib bs)))\n"
        "          else if strEq mode \"cg\" then putStrLn (strFromChars (H.encodeHex (Z.compressGzip bs)))\n"
        "          else if strEq mode \"dz\" then\n"
        "            case Z.decompressZlib bs of\n"
        "              Right out -> putStrLn (strFromChars (H.encodeHex out))\n"
        "              Left err  -> panic (strFromChars err)\n"
        "          else\n"
        "            case Z.decompressGzip bs of\n"
        "              Right out -> putStrLn (strFromChars (H.encodeHex out))\n"
        "              Left err  -> panic (strFromChars err)\n"
        "    _ -> panic \"usage\"\n",
        encoding="utf-8",
    )
    exe = tmp / ("zlib_interop" + EXT)
    try:
        checked([FHS, "-O2", "--recursion-limit=4096", src, "-o", exe], cwd=tmp)
        command = [exe]
        payload = (
            b'{"project":"FastHs","features":["zero-malloc","zero-gc","strict-h2010","native-windows"],'
            b'"numbers":[0,1,2,3,4,5,6,7,8,9]}' * 12 + bytes(range(256))
        )
        # 1. FastHs compress -> Python decompress (both Zlib and Gzip)
        fz = bytes.fromhex(checked([*command, "cz", payload.hex()], cwd=tmp).decode().strip())
        fg = bytes.fromhex(checked([*command, "cg", payload.hex()], cwd=tmp).decode().strip())
        ok_f2p = (py_zlib.decompress(fz) == payload and py_gzip.decompress(fg) == payload
                  and len(fz) < len(payload) // 2 and len(fg) < len(payload) // 2)
        # 2. Python compress (dynamic Huffman!) -> FastHs decompress (both Zlib and Gzip)
        pz = py_zlib.compress(payload, level=9)
        pg = py_gzip.compress(payload, compresslevel=9)
        oz = bytes.fromhex(checked([*command, "dz", pz.hex()], cwd=tmp).decode().strip())
        og = bytes.fromhex(checked([*command, "dg", pg.hex()], cwd=tmp).decode().strip())
        ok_p2f = (oz == payload and og == payload)
        check("Codec.Compression.Zlib two-way interop with Python zlib & gzip (dynamic Huffman)",
              ok_f2p and ok_p2f,
              f"f2p={ok_f2p} (len {len(payload)}->{len(fz)}/{len(fg)}), p2f={ok_p2f}")
    except (OSError, RuntimeError) as e:
        check("Codec.Compression.Zlib two-way interop with Python zlib & gzip (dynamic Huffman)", False, e)


def sys_net_libs_test(tmp):
    srv_src = tmp / "HttpSrvTest.hs"
    srv_src.write_text(
        "module Main where\n"
        "import qualified Network.Socket as Sock\n"
        "import qualified Network.HTTP as HTTP\n"
        "import qualified Data.Aeson as A\n"
        "import Data.Aeson ((.=), (.:))\n"
        "import qualified Crypto.Random as Rng\n"
        "import qualified System.Time as Tm\n"
        "main :: IO ()\n"
        "main = withRegion (32 * 1024 * 1024) $ do\n"
        "  args <- getArgs\n"
        "  case args of\n"
        "    [mode, portStr] ->\n"
        "      let port = foldl (\\a c -> a * 10 + (ord c - ord '0')) 0 (strToChars portStr)\n"
        "      in if strEq mode \"server\" then do\n"
        "           eSrv <- Sock.tcpListen \"127.0.0.1\" port 8\n"
        "           case eSrv of\n"
        "             Left err -> panic (strFromChars err)\n"
        "             Right srv -> do\n"
        "               putStrLn \"READY\"\n"
        "               IO (\\w -> primHFlush 1 w)\n"
        "               _ <- HTTP.httpServeOnce srv (\\req ->\n"
        "                 case A.decodeValue (HTTP.reqBody req) of\n"
        "                   Right (A.Object o) ->\n"
        "                     case A.parseEither (\\obj -> obj .: \"name\") o :: Either String String of\n"
        "                       Right nm -> return (HTTP.jsonResponse (A.encode (A.object [\"greeting\" .= (\"hello \" ++ nm), \"path\" .= HTTP.reqPath req])))\n"
        "                       Left err -> return (HTTP.notFoundResponse err)\n"
        "                   _ -> return (HTTP.notFoundResponse \"bad json\"))\n"
        "               Sock.sockClose srv\n"
        "         else do\n"
        "           r1 <- Rng.getRandomBytes 32\n"
        "           r2 <- Rng.getRandomBytes 32\n"
        "           ep <- Tm.getEpochSeconds\n"
        "           (tOk, ms) <- Tm.timeAction (do { t0 <- Tm.getMonotonicNs; t1 <- Tm.getMonotonicNs; return (t1 >= t0) })\n"
        "           eResp <- HTTP.httpPost \"127.0.0.1\" port \"/greet\" \"application/json\" (A.encode (A.object [\"name\" .= \"FastHs\"]))\n"
        "           let httpOk = case eResp of\n"
        "                          Right resp -> HTTP.respStatus resp == 200 &&\n"
        "                                        HTTP.respBody resp == \"{\\\"greeting\\\":\\\"hello FastHs\\\",\\\"path\\\":\\\"/greet\\\"}\"\n"
        "                          Left _ -> False\n"
        "           print (length r1 == 32 && r1 /= r2, ep > 1700000000 && tOk && ms >= 0.0, httpOk)\n"
        "    _ -> panic \"usage\"\n",
        encoding="utf-8",
    )
    exe = tmp / ("http_srv_test" + EXT)
    try:
        checked([FHS, "-O2", "--recursion-limit=1024", srv_src, "-o", exe], cwd=tmp)
        command = [exe]
        import socket
        with socket.socket(socket.AF_INET, socket.SOCK_STREAM) as s:
            s.bind(("127.0.0.1", 0))
            port = s.getsockname()[1]
        srv = subprocess.Popen([*command, "server", str(port)], stdout=subprocess.PIPE, stderr=subprocess.PIPE, env=ENV, cwd=tmp)
        try:
            ready = srv.stdout.readline().decode(errors="replace").strip()
            cli = run([*command, "client", str(port)], cwd=tmp)
            srv.wait(timeout=5)
            out = cli.stdout.decode(errors="replace").strip()
            check("built-in Crypto.Random, System.Time & live TCP Network.HTTP JSON",
                  ready == "READY" and cli.returncode == 0 and srv.returncode == 0 and out == "(True,True,True)",
                  f"ready={ready!r} cli_rc={cli.returncode} srv_rc={srv.returncode} out={out!r} err={cli.stderr.decode(errors='replace')!r}")
        finally:
            if srv.poll() is None:
                srv.kill()
    except (OSError, RuntimeError) as e:
        check("built-in Crypto.Random, System.Time & live TCP Network.HTTP JSON", False, e)


def fhsfmt_test(tmp):
    fhsfmt = Path(os.environ.get("FHSFMT", FHS.with_name("fhsfmt" + EXT))).resolve()
    if not fhsfmt.is_file():
        check("fhsfmt built-in formatter", False, f"missing executable: {fhsfmt}")
        return
    # 1. Stdin formatting of messy Haskell (imports, spacing, operators, comments, CPP, data reflow)
    messy = (
        "{-# LANGUAGE CPP #-}\n"
        "module   FmtDemo(main,Tree(..),compute)where\n"
        "import   Data.List\n"
        "import qualified  Data.Map  as   M\n"
        "import   Control.Monad\n"
        "\n\n\n"
        "-- Top-level comment {- nested {- block -} -}\n"
        "data   Tree  a=Leaf !a|Branch (Tree a) (Tree a)|EmptyTreeNode deriving(Eq,Show)\n"
        "data Rec=Rec{rVal::Int,rTag::String} deriving(Eq,Show)\n"
        "compute::Int->Int->Int\n"
        "compute x y=let a=x+1\n"
        "                b=y*2-1\n"
        "            in if a>b then a+b else b-a\n"
        "helper::[Int]->Int\n"
        "helper xs@(h:_) = sum (map (+1) (filter (>0) [1..h])) + (10 `div` 2) + (-1)\n"
        "helper [] = 0\n"
        "main::IO ()\n"
        "main=withRegion (1024*1024) $ do\n"
        "    let r=Rec{rVal=0x10,rTag=\"ok\\n\"}\n"
        "        m=M.fromList [(1,compute 5 3),(2,helper [3,4])]\n"
        "    print (rVal r,M.lookup 1 m,M.lookup 2 m,id @Int 7)\n"
    ).encode("utf-8")
    p1 = run([fhsfmt, "-"], cwd=tmp, data=messy)
    out1 = p1.stdout.decode("utf-8", errors="replace")
    p2 = run([fhsfmt, "-"], cwd=tmp, data=p1.stdout)
    out2 = p2.stdout.decode("utf-8", errors="replace")
    fmt_ok = (
        p1.returncode == 0
        and p2.returncode == 0
        and out1 == out2
        and "module FmtDemo (main, Tree(..), compute) where\n\nimport Control.Monad\nimport Data.List\nimport qualified Data.Map as M\n" in out1
        and "data Tree a\n  = Leaf !a\n  | Branch (Tree a) (Tree a)\n  | EmptyTreeNode\n  deriving (Eq, Show)\n" in out1
        and "compute x y = let a = x + 1\n                  b = y * 2 - 1\n              in if a > b then a + b else b - a\n" in out1
        and "helper xs@(h : _) = sum (map (+ 1) (filter (> 0) [1..h])) + (10 `div` 2) + (-1)\n" in out1
        and "main = withRegion (1024 * 1024) $ do\n  let r = Rec { rVal = 0x10, rTag = \"ok\\n\" }\n" in out1
        and "id @Int 7" in out1
        and "\n\n\n" not in out1
    )
    check("fhsfmt stdin formatting and idempotence", fmt_ok, f"rc={p1.returncode}\n{out1}")
    # Verify formatted code compiles and produces expected runtime output
    fmt_hs = tmp / "FmtDemo.hs"
    fmt_hs.write_text(out1, encoding="utf-8")
    fmt_exe = tmp / ("fmt_demo" + EXT)
    try:
        checked([FHS, "-O2", "--recursion-limit=1024", fmt_hs, "-o", fmt_exe], cwd=tmp)
        r_demo = checked([fmt_exe], cwd=tmp).decode("utf-8", errors="replace").strip()
        check("fhsfmt output compiles and runs identically",
              r_demo == "(16,Just 11,Just 13,7)", f"got {r_demo!r}")
    except (OSError, RuntimeError) as e:
        check("fhsfmt output compiles and runs identically", False, e)

    # 2. One-command recursive project formatting, --check, --diff, .fhsfmtignore, --indent, broken-file safety
    proj = tmp / "fmt_proj"
    (proj / "src").mkdir(parents=True)
    (proj / "build").mkdir()
    (proj / "ignored_dir").mkdir()
    (proj / ".fhsfmtignore").write_text("# ignore test dir\nignored_dir\n", encoding="utf-8")
    (proj / "src" / "Util.hs").write_text("module Util where\naddOne::Int->Int\naddOne x=x+1\n", encoding="utf-8")
    (proj / "src" / "Main.hs").write_text("module Main where\nimport Util\nmain::IO ()\nmain=do\n    print (addOne 41)\n", encoding="utf-8")
    untouched = "module Ignore where\nx=1+2\n"
    (proj / "build" / "Gen.hs").write_text(untouched, encoding="utf-8")
    (proj / "ignored_dir" / "Skip.hs").write_text(untouched, encoding="utf-8")

    chk1 = run([fhsfmt, "--check"], cwd=proj)
    diff1 = run([fhsfmt, "--diff"], cwd=proj)
    fmt_all = run([fhsfmt], cwd=proj)
    chk2 = run([fhsfmt, "--check"], cwd=proj)
    proj_ok = (
        chk1.returncode == 1
        and b"Would reformat: src/Main.hs" in chk1.stdout
        and b"Would reformat: src/Util.hs" in chk1.stdout
        and b"Gen.hs" not in chk1.stdout
        and b"Skip.hs" not in chk1.stdout
        and diff1.returncode == 0
        and b"--- src/Main.hs" in diff1.stdout
        and fmt_all.returncode == 0
        and b"Formatted 2 of 2 files." in fmt_all.stdout
        and chk2.returncode == 0
        and b"All 2 files are properly formatted." in chk2.stdout
        and (proj / "build" / "Gen.hs").read_text(encoding="utf-8") == untouched
        and (proj / "ignored_dir" / "Skip.hs").read_text(encoding="utf-8") == untouched
    )
    check("fhsfmt one-command project format, --check, --diff, and .fhsfmtignore", proj_ok,
          f"chk1={chk1.returncode} fmt={fmt_all.stdout!r} chk2={chk2.returncode}")

    # Options: --indent 4, --no-sort-imports, broken-file preservation
    opt_src = "module M where\nimport Data.List\nimport Control.Monad\nf = do\n  return 1\n".encode("utf-8")
    p_opt = run([fhsfmt, "--indent", "4", "--no-sort-imports", "-"], cwd=tmp, data=opt_src)
    opt_out = p_opt.stdout.decode("utf-8", errors="replace")
    broken_file = tmp / "broken_fmt.hs"
    broken_orig = "module Bad where\ns = \"unclosed\n"
    broken_file.write_text(broken_orig, encoding="utf-8")
    p_bad = run([fhsfmt, broken_file], cwd=tmp)
    check("fhsfmt --indent, --no-sort-imports, and broken-file safety",
          p_opt.returncode == 0
          and "import Data.List\nimport Control.Monad\n" in opt_out
          and "f = do\n    return 1\n" in opt_out
          and p_bad.returncode != 0
          and broken_file.read_text(encoding="utf-8") == broken_orig,
          f"opt_rc={p_opt.returncode} opt_out={opt_out!r} bad_rc={p_bad.returncode}")

    # 3. Layout-preservation AST round-trip on tests/layout/cases.hs and lib/Data/Aeson.hs
    lay_copy = tmp / "layout_cases_copy.hs"
    shutil.copy(TESTS / "layout" / "cases.hs", lay_copy)
    aeson_copy = tmp / "AesonCopy.hs"
    shutil.copy(ROOT / "lib" / "Data" / "Aeson.hs", aeson_copy)
    r_rt1 = run([fhsfmt, lay_copy, aeson_copy], cwd=tmp)
    r_rt2 = run([fhsfmt, "--check", lay_copy, aeson_copy], cwd=tmp)
    ast_orig = checked([FHS, "--dump-ast", TESTS / "layout" / "cases.hs"], cwd=tmp)
    ast_fmt = checked([FHS, "--dump-ast", lay_copy], cwd=tmp)
    check("fhsfmt preserves layout AST and idempotence on real modules",
          r_rt1.returncode == 0 and r_rt2.returncode == 0 and ast_orig == ast_fmt,
          f"rt1={r_rt1.returncode} rt2={r_rt2.returncode} ast_eq={ast_orig == ast_fmt}")


def fhsls_test(tmp):
    fhsls = Path(os.environ.get("FHSLS", FHS.with_name("fhsls" + EXT))).resolve()
    if not fhsls.is_file():
        check("fhsls language server", False, f"missing executable: {fhsls}")
        return

    ws = tmp / "lsp_proj"
    ws.mkdir()
    math_hs = ws / "MathUtil.hs"
    app_hs = ws / "App.hs"
    math_src = (
        "module MathUtil\n"
        "  ( Shape(..)\n"
        "  , Area(..)\n"
        "  , compute\n"
        "  ) where\n"
        "\n"
        "-- Geometric shapes supported by MathUtil.\n"
        "data Shape\n"
        "  = Circle Int\n"
        "  | Rect { rW :: Int, rH :: Int }\n"
        "  deriving (Eq, Show)\n"
        "\n"
        "class Area a where\n"
        "  area :: a -> Int\n"
        "\n"
        "instance Area Shape where\n"
        "  area (Circle r) = r * r * 3\n"
        "  area (Rect w h) = w * h\n"
        "\n"
        "-- Compute scaled sum using a local helper.\n"
        "compute :: Int -> Int -> Int\n"
        "compute 0 y = helper y\n"
        "  where\n"
        "    helper v = v + 1\n"
        "compute x y = x + helper y\n"
        "  where\n"
        "    helper v = v * 2\n"
    )
    app_src = (
        "module App where\n"
        "\n"
        "import qualified Data.Map as M\n"
        "import qualified MathUtil as MU\n"
        "\n"
        "-- Note: compute inside a comment and \"compute\" string must not count as refs.\n"
        "runApp :: M.Map String Int -> Int\n"
        "runApp m =\n"
        "  let s = \"compute\"\n"
        "      a = MU.compute 3 4\n"
        "      b = case M.lookup s m of\n"
        "            Just v -> v\n"
        "            Nothing -> 0\n"
        "  in a + b\n"
    )
    math_hs.write_text(math_src, encoding="utf-8")
    app_hs.write_text(app_src, encoding="utf-8")

    env = dict(ENV, FASTHS_DIR=str(ROOT))
    proc = subprocess.Popen(
        [str(fhsls), "--stdio"],
        stdin=subprocess.PIPE,
        stdout=subprocess.PIPE,
        stderr=subprocess.PIPE,
        cwd=ws,
        env=env,
    )
    try:
        def send(msg):
            body = json.dumps(msg).encode("utf-8")
            proc.stdin.write(f"Content-Length: {len(body)}\r\n\r\n".encode("ascii") + body)
            proc.stdin.flush()

        def recv():
            cl = 0
            while True:
                line = proc.stdout.readline()
                if not line:
                    return None
                s = line.decode("ascii").strip()
                if not s:
                    break
                if s.lower().startswith("content-length:"):
                    cl = int(s.split(":", 1)[1].strip())
            return json.loads(proc.stdout.read(cl).decode("utf-8"))

        def recv_id(expected_id):
            notifs = []
            while True:
                m = recv()
                if m is None:
                    return None, notifs
                if "id" in m and m["id"] == expected_id:
                    return m, notifs
                notifs.append(m)

        root_uri = ws.as_uri()
        math_uri = math_hs.as_uri()
        app_uri = app_hs.as_uri()

        # 1. initialize + initialized
        # JSON-RPC ids are opaque. Exercise integer preservation beyond binary64.
        init_id = 9007199254740993
        send({"jsonrpc": "2.0", "id": init_id, "method": "initialize",
              "params": {"rootUri": root_uri, "capabilities": {}}})
        r_init, _ = recv_id(init_id)
        caps = (r_init or {}).get("result", {}).get("capabilities", {})
        init_ok = (
            caps.get("documentSymbolProvider") is True
            and caps.get("workspaceSymbolProvider") is True
            and caps.get("definitionProvider") is True
            and caps.get("referencesProvider") is True
            and caps.get("hoverProvider") is True
            and caps.get("documentFormattingProvider") is True
            and bool(caps.get("completionProvider"))
            and bool(caps.get("renameProvider"))
        )
        check("fhsls initialize and LSP 3.17 capabilities", init_ok, str(r_init))
        send({"jsonrpc": "2.0", "method": "initialized", "params": {}})

        # 2. Hierarchical documentSymbol + strict selectionRange <= range invariant (Serena / VS Code)
        send({"jsonrpc": "2.0", "id": 2, "method": "textDocument/documentSymbol",
              "params": {"textDocument": {"uri": math_uri}}})
        r_ds, _ = recv_id(2)
        ds = (r_ds or {}).get("result", [])
        by_name = {s["name"]: s for s in ds}

        def valid_sym_tree(syms):
            for s in syms:
                r, sr = s["range"], s["selectionRange"]
                rs = (r["start"]["line"], r["start"]["character"])
                re_ = (r["end"]["line"], r["end"]["character"])
                srs = (sr["start"]["line"], sr["start"]["character"])
                sre = (sr["end"]["line"], sr["end"]["character"])
                if not (rs <= srs <= sre <= re_):
                    return False
                if not valid_sym_tree(s.get("children", [])):
                    return False
            return True

        shape_ch = [c["name"] for c in by_name.get("Shape", {}).get("children", [])]
        rect_fields = [
            f["name"]
            for c in by_name.get("Shape", {}).get("children", []) if c["name"] == "Rect"
            for f in c.get("children", [])
        ]
        comp_sym = by_name.get("compute", {})
        comp_ch = [c["name"] for c in comp_sym.get("children", [])]
        ds_ok = (
            valid_sym_tree(ds)
            and set(["Shape", "Area", "Area Shape", "compute"]).issubset(by_name.keys())
            and shape_ch == ["Circle", "Rect"]
            and rect_fields == ["rW", "rH"]
            and "helper" in comp_ch
            and comp_sym.get("range", {}).get("start", {}).get("line") == 20
            and comp_sym.get("range", {}).get("end", {}).get("line") == 26
        )
        check("fhsls hierarchical documentSymbol and full-body ranges", ds_ok, str(ds))

        # 3. workspace/symbol
        send({"jsonrpc": "2.0", "id": 3, "method": "workspace/symbol", "params": {"query": "comp"}})
        r_ws, _ = recv_id(3)
        ws_syms = (r_ws or {}).get("result", [])
        check("fhsls workspace/symbol search",
              any(s["name"] == "compute" and s["containerName"] == "MathUtil" for s in ws_syms),
              str(ws_syms))

        # 4. Go-to-Definition: module import, qualified MU.compute, local where helper, stdlib M.lookup
        send({"jsonrpc": "2.0", "id": 4, "method": "textDocument/definition",
              "params": {"textDocument": {"uri": app_uri}, "position": {"line": 3, "character": 18}}})
        r_def_mod, _ = recv_id(4)
        send({"jsonrpc": "2.0", "id": 5, "method": "textDocument/definition",
              "params": {"textDocument": {"uri": app_uri}, "position": {"line": 9, "character": 14}}})
        r_def_q, _ = recv_id(5)
        send({"jsonrpc": "2.0", "id": 6, "method": "textDocument/definition",
              "params": {"textDocument": {"uri": app_uri}, "position": {"line": 10, "character": 18}}})
        r_def_lib, _ = recv_id(6)
        send({"jsonrpc": "2.0", "id": 7, "method": "textDocument/definition",
              "params": {"textDocument": {"uri": math_uri}, "position": {"line": 21, "character": 16}}})
        r_def_loc, _ = recv_id(7)
        def_ok = (
            bool(r_def_mod["result"]) and r_def_mod["result"][0]["uri"].endswith("/MathUtil.hs")
            and bool(r_def_q["result"]) and r_def_q["result"][0]["uri"].endswith("/MathUtil.hs")
            and r_def_q["result"][0]["range"]["start"]["line"] == 20
            and bool(r_def_lib["result"]) and r_def_lib["result"][0]["uri"].endswith("/lib/Data/Map.hs")
            and bool(r_def_loc["result"]) and r_def_loc["result"][0]["range"]["start"]["line"] == 23
        )
        check("fhsls definition (import, qualified, local where, built-in stdlib)", def_ok,
              f"mod={r_def_mod} q={r_def_q} lib={r_def_lib} loc={r_def_loc}")

        # 5. Cross-file references (skipping comments/strings) + includeDeclaration=False + hover
        send({"jsonrpc": "2.0", "id": 8, "method": "textDocument/references",
              "params": {"textDocument": {"uri": app_uri}, "position": {"line": 9, "character": 14},
                         "context": {"includeDeclaration": True}}})
        r_ref_all, _ = recv_id(8)
        send({"jsonrpc": "2.0", "id": 9, "method": "textDocument/references",
              "params": {"textDocument": {"uri": app_uri}, "position": {"line": 9, "character": 14},
                         "context": {"includeDeclaration": False}}})
        r_ref_no, _ = recv_id(9)
        send({"jsonrpc": "2.0", "id": 10, "method": "textDocument/hover",
              "params": {"textDocument": {"uri": app_uri}, "position": {"line": 9, "character": 14}}})
        r_hov, _ = recv_id(10)
        hov_val = ((r_hov or {}).get("result") or {}).get("contents", {}).get("value", "")
        ref_uris = [x["uri"] for x in (r_ref_all or {}).get("result", [])]
        ref_ok = (
            len(ref_uris) == 5  # export list + sig + 2 eqns in MathUtil.hs + MU.compute in App.hs (NOT comment/string!)
            and sum(1 for u in ref_uris if u.endswith("/App.hs")) == 1
            and len((r_ref_no or {}).get("result", [])) == 4
            and "compute :: Int -> Int -> Int" in hov_val
            and "MathUtil" in hov_val
            and "Compute scaled sum" in hov_val
        )
        check("fhsls cross-file references and markdown hover", ref_ok,
              f"all={r_ref_all} no={r_ref_no} hov={hov_val!r}")

        # 6. Completion (qualified MU. + import module) + Rename + Formatting + Live Diagnostics
        comp_uri = (ws / "Scratch.hs").as_uri()
        scratch_src = "module Scratch where\nimport Data.\nimport qualified MathUtil as MU\nf = MU.\n"
        send({"jsonrpc": "2.0", "method": "textDocument/didOpen",
              "params": {"textDocument": {"uri": comp_uri, "languageId": "fasths", "version": 1, "text": scratch_src}}})
        send({"jsonrpc": "2.0", "id": 11, "method": "textDocument/completion",
              "params": {"textDocument": {"uri": comp_uri}, "position": {"line": 1, "character": 12}}})
        r_c1, _ = recv_id(11)
        send({"jsonrpc": "2.0", "id": 12, "method": "textDocument/completion",
              "params": {"textDocument": {"uri": comp_uri}, "position": {"line": 3, "character": 7}}})
        r_c2, _ = recv_id(12)
        c1_lbls = [i["label"] for i in (r_c1 or {}).get("result", {}).get("items", [])]
        c2_lbls = [i["label"] for i in (r_c2 or {}).get("result", {}).get("items", [])]

        send({"jsonrpc": "2.0", "id": 13, "method": "textDocument/rename",
              "params": {"textDocument": {"uri": app_uri}, "position": {"line": 9, "character": 14}, "newName": "calcTotal"}})
        r_ren, _ = recv_id(13)
        ren_changes = ((r_ren or {}).get("result") or {}).get("changes", {})
        app_edits = [v for k, v in ren_changes.items() if k.endswith("/App.hs")]
        # Verify MU.compute edit starts at col 13 (after "MU."), NOT col 10!
        ren_ok = (
            len(ren_changes) == 2
            and len(app_edits) == 1
            and app_edits[0][0]["range"]["start"]["character"] == 13
            and app_edits[0][0]["newText"] == "calcTotal"
        )

        # Formatting & diagnostics on broken -> fixed buffer
        diag_uri = (ws / "Live.hs").as_uri()
        send({"jsonrpc": "2.0", "method": "textDocument/didOpen",
              "params": {"textDocument": {"uri": diag_uri, "languageId": "fasths", "version": 1,
                                          "text": "module Live where\nx=(1+2]\n"}}})
        send({"jsonrpc": "2.0", "id": 14, "method": "textDocument/formatting",
              "params": {"textDocument": {"uri": diag_uri}, "options": {"tabSize": 2, "insertSpaces": True}}})
        r_fmt, notifs1 = recv_id(14)
        send({"jsonrpc": "2.0", "method": "textDocument/didChange",
              "params": {"textDocument": {"uri": diag_uri, "version": 2},
                         "contentChanges": [{"text": "module Live where\nx=(1+2)\n"}]}})
        send({"jsonrpc": "2.0", "id": 15, "method": "textDocument/formatting",
              "params": {"textDocument": {"uri": diag_uri}, "options": {"tabSize": 2, "insertSpaces": True}}})
        r_fmt2, notifs2 = recv_id(15)
        diag_err = any(
            n.get("method") == "textDocument/publishDiagnostics" and len(n.get("params", {}).get("diagnostics", [])) > 0
            for n in notifs1
        )
        diag_clr = any(
            n.get("method") == "textDocument/publishDiagnostics" and len(n.get("params", {}).get("diagnostics", [])) == 0
            for n in notifs2
        )
        fmt_edits = (r_fmt2 or {}).get("result", [])
        fmt_ok = bool(fmt_edits) and "x = (1 + 2)\n" in fmt_edits[0].get("newText", "")

        send({"jsonrpc": "2.0", "id": 16, "method": "unknown/method", "params": {}})
        r_unk, _ = recv_id(16)

        check("fhsls completion, workspace rename, formatting, and live diagnostics",
              "Data.Map" in c1_lbls and "compute" in c2_lbls and ren_ok and diag_err and diag_clr and fmt_ok
              and (r_unk or {}).get("error", {}).get("code") == -32601,
              f"c1={c1_lbls[:5]} c2={c2_lbls[:5]} ren_ok={ren_ok} diag=({diag_err},{diag_clr}) fmt={fmt_edits} unk={r_unk}")

        # 7. Clean shutdown & exit
        send({"jsonrpc": "2.0", "id": 99, "method": "shutdown", "params": None})
        r_shut, _ = recv_id(99)
        send({"jsonrpc": "2.0", "method": "exit", "params": None})
        rc = proc.wait(timeout=5)
        check("fhsls clean shutdown and exit", r_shut is not None and r_shut.get("result") is None and rc == 0,
              f"r_shut={r_shut} rc={rc}")
    finally:
        if proc.poll() is None:
            proc.kill()


def parallel_runtime_test(tmp):
    exe = tmp / ("parallel_runtime" + EXT)
    flags = ["-fms-runtime-lib=dll", "-Wl,/nodefaultlib:libcmt"] if WIN else ["-pthread"]
    checked([CLANG, "-O2", *flags, TESTS / "parallel_runtime.c", "-o", exe])
    env = ENV.copy()
    for key in ("FASTHS_HW", "FASTHS_AFFINITY", "FASTHS_WAIT", "FASTHS_STEAL", "FASTHS_SIMD"):
        env.pop(key, None)
    explicit = dict(FASTHS_AFFINITY="spread", FASTHS_WAIT="umwait", FASTHS_STEAL="rtm")
    for settings, policy in (
        ({}, "spread umwait rtm 8"),
        (explicit, "spread umwait rtm 8"),
        (dict(FASTHS_AFFINITY="compact"), "compact umwait rtm 8"),
        (dict(FASTHS_AFFINITY="off"), "off umwait rtm 8"),
        (dict(FASTHS_SCHED="fixed", FASTHS_NUMA="local"), "spread umwait rtm 8"),
        (dict(FASTHS_WAIT="off"), "spread off rtm 8"),
        (dict(FASTHS_STEAL="off"), "spread umwait off 8"),
        (dict(FASTHS_AFFINITY="0", FASTHS_WAIT="false", FASTHS_STEAL="off"), "off off off 8"),
        (dict(explicit, FASTHS_HW="off", FASTHS_SIMD="avx2"), "off off off 2"),
    ):
        out = checked([exe, "--policy"], env={**env, **settings}, timeout=45)
        check(f"native worker overlap, coverage, FIFO and wrap with {settings or 'defaults'}",
              out.splitlines() == [policy.encode(), b"parallel runtime OK"], out)


def simd_test(tmp):
    scan = tmp / "scan.hs"
    scan.write_text(
        "module Main where\nimport Data.ByteScan\nimport Data.Bits (popCount)\n"
        'main :: IO ()\nmain = printInt (popCount (mask32 "0123456789ABCDEF0123456789abcdef" 0 65 223))\n',
        encoding="utf-8")
    scan_exe = tmp / ("scan" + EXT)
    checked([FHS, "-O2", "--safe", scan, "-o", scan_exe])
    check("safe masked scan and Int popCount", checked([scan_exe]) == b"2\n")
    src = TESTS / "ok" / "parallel_simd.hs"
    exe = tmp / ("ok_parallel_simd_O2" + EXT)
    expected = src.with_suffix(".out").read_bytes()
    ir = exe.with_suffix(".ll").read_text(encoding="utf-8")
    check("packed Int/Float/Double SIMD and scalar tails",
          " = fmul <" in ir and " x float> " in ir and " x double> " in ir and
          " = mul <" in ir and "label %tail" in ir)
    check("guarded sum fusion and bounded-degree reduction",
          "call i64 @fast_rt_sum(" in ir and "call i64 @fast_rt_series(" in ir and
          "call i64 @fast_rt_quartic(" in ir and
          "call i64 @llvm.vector.reduce.add." in ir)
    check("certified arithmetic chooses worker count", "call i64 @fast_rt_plan_workers(" in ir)
    channel_ir = (tmp / "ok_channel_batch_O2.ll").read_text(encoding="utf-8")
    check("batch channels always retain both endpoints", "call i64 @fast_rt_plan_workers(" not in channel_ir)
    actual = checked([exe], env=dict(ENV, FASTHS_SCHED="fixed"), timeout=45)
    check("fixed-grain scheduler control", actual == expected, actual)
    for cap in ("baseline", "avx2"):
        actual = checked([exe], env=dict(ENV, FASTHS_SIMD=cap), timeout=45)
        check(f"SIMD capability ceiling {cap}", actual == expected, actual)
    actual = checked([exe], env=dict(ENV, FASTHS_HW="off"), timeout=45)
    check("generated parallel kernels with hardware options disabled", actual == expected, actual)
    for flag in ("-march=invalid", "-march=native -march=x86-64"):
        proc = run([FHS, *flag.split(), "-S", src, "-o", tmp / "bad.ll"])
        check(f"reject {flag}", proc.returncode != 0 and b"CPU target" in proc.stderr)
    # Compile for all supported ISAs but never run an unsupported binary.
    native = tmp / ("native_simd" + EXT)
    checked([FHS, "-O2", "-march=native", src, "-o", native])
    check("native CPU SIMD", checked([native], timeout=45) == expected)
    guard = tmp / "packed.hs"
    guard.write_text(
        "module Main where\nimport Control.Concurrent\n"
        "main :: IO ()\nmain = withRegion 65536 $ do\n"
        "  n <- readInt\n  let xs = parGenerate 1 n (\\i -> i+1)\n"
        "  printInt (sum (parMap 3 (\\x -> x*x+3) xs))\n", encoding="utf-8")
    path = tmp / "packed.ll"
    checked([FHS, "-O2", "-S", guard, "-o", path])
    code = path.read_text(encoding="utf-8")
    check("packed fusion borrows input and eliminates map allocation and element checks",
          code.count("call %fast.list @fh_list_alloc(") == 1 and
          "call ptr @fh_packed_at(" not in code and "call i64 @fast_rt_sum(" in code and
          "call i64 @fast_rt_series(" not in code)
    if "call ptr @fast_rt_select" in ir:
        check("portable dispatch covers v3/v4", "+avx2" in ir and "+avx512dq" in ir)
        for arch in ("x86-64", "x86-64-v3", "x86-64-v4"):
            app = tmp / (arch + EXT)
            checked([FHS, "-O2", f"-march={arch}", guard, "-o", app])
            check(f"static {arch} compiles with no dispatcher",
                  "call ptr @fast_rt_select" not in app.with_suffix(".ll").read_text(encoding="utf-8"))


def suite(tmp):
    ENV["TMPDIR"] = str(tmp)
    child = tmp / ("process child" + EXT)
    ENV["FASTHS_TEST_CHILD"] = str(child)
    ENV["PATH"] = str(tmp) + os.pathsep + ENV.get("PATH", "")
    checked([FHS, "process_child.hs", "-o", child])
    all_mir = "--all-mir" in sys.argv[1:]
    if all_mir:
        program_checks(tmp, True)
        return
    msg = checked([FHS, "--selftest-mircheck"])
    check("MirCheck self-test", b"mircheck selftest: 44/44 rejected as expected" in msg, msg)
    for effects in ("effect_library", "effect_adversarial", "effect_regression"):
        checked([sys.executable, TESTS / (effects + ".py")], env=dict(ENV, FHS=str(FHS)), timeout=180)
        check(effects.replace("_", " "), True)
    checked([sys.executable, TESTS / "verify_gate.py"], env=dict(ENV, FHS=str(FHS)), timeout=180)
    check("mandatory Z3 verification and contract controls", True)
    checked([sys.executable, TESTS / "resource_gate.py"], env=dict(ENV, FHS=str(FHS)), timeout=180)
    check("static resource contract controls", True)
    if sys.platform == "linux" and os.uname().machine == "x86_64":
        checked([sys.executable, "-B", ROOT / "qa/ad/test_stage.py"],
                env=dict(ENV, FHS=str(FHS)), timeout=420)
        check("derivative staging and native resource bounds", True)
    checked([sys.executable, TESTS / "taut.py"], env=dict(ENV, FHS=str(FHS)), timeout=90)
    check("Turner truth tables and pure check3 budget", True)
    checked([sys.executable, TESTS / "native_targets.py"], timeout=60)
    checked([sys.executable, TESTS / "ordered_float.py"], env=dict(ENV, FHS=str(FHS)), timeout=120)
    check("ordered floating-point reductions on supported targets", True)
    checked([sys.executable, TESTS / "stack_gate.py"], env=dict(ENV, FHS=str(FHS)),
            timeout=STACK_SUITE_TIMEOUT)
    check("mandatory native stack, call depth and publication controls", True)
    if WIN or sys.platform.startswith("linux"):
        checked([sys.executable, TESTS / "paired_bench.py"], timeout=60)
        check("paired benchmark certificates, outputs and sampling", True)
    if sys.platform.startswith("linux"):
        checked([sys.executable, TESTS / "decimal_checks.py"], env=dict(ENV, FHS=str(FHS)), timeout=180)
        check("NUMERIC(38,12) differential arithmetic and rounding", True)
    checked([sys.executable, TESTS / "algebra.py"], env=dict(ENV, FHS=str(FHS)), timeout=180)
    check("Z3 algebraic reduction checks and differential cases", True)
    checked([sys.executable, TESTS / "sink.py"], env=dict(ENV, FHS=str(FHS)), timeout=180)
    checked([sys.executable, TESTS / "systems.py"], env=dict(ENV, FHS=str(FHS)), timeout=180)
    checked([sys.executable, TESTS / "binary_ops.py"], env=dict(ENV, FHS=str(FHS)), timeout=180)
    check("MIR sinking, SHA-2, binary records, wide arithmetic and atomic queues", True)
    mir_pass_checks(tmp)
    memory_checks(tmp)
    incremental_checks(tmp)
    opt_ir_checks(tmp)
    parallel_runtime_test(tmp)
    program_checks(tmp, False)
    simd_test(tmp)
    ffi_test(tmp)
    fhsi_test(tmp)
    fhsfmt_test(tmp)
    fhsls_test(tmp)
    sys_net_libs_test(tmp)
    zlib_interop_test(tmp)
    for src in sorted((TESTS / "err").glob("*.hs")):
        first = src.read_text(encoding="utf-8").splitlines()[0]
        flags = first[len("-- FLAGS:"):].split() if first.startswith("-- FLAGS:") else []
        if src.stem.startswith("parallel_"):
            proc = run([FHS, "-O0", "-S", src.relative_to(TESTS), "-o", tmp / "err.ll"])
            check(f"{src.relative_to(TESTS)} (-O0)", proc.returncode != 0 and
                  src.with_suffix(".err").read_bytes().strip() in proc.stderr, proc.stderr)
        proc = run([FHS, *flags, src.relative_to(TESTS), "-o", tmp / "err"])
        expected = src.with_suffix(".err").read_bytes().strip()
        check(str(src.relative_to(TESTS)), proc.returncode != 0 and expected in proc.stderr,
              f"exit {proc.returncode}, expected {expected!r}, stderr {proc.stderr!r}")
    # A sibling import through an absolute, native source path; omit -o.
    source = tmp / "main test.hs"
    source.write_text("module Main where\nimport Helper\nmain = printInt answer\n", encoding="utf-8")
    (tmp / "Helper.hs").write_text("module Helper where\nanswer = 42\n", encoding="utf-8")
    checked([FHS, source], cwd=tmp)
    binary = tmp / ("a.exe" if WIN else "a.out")
    check("default output and sibling import in a Unicode path", checked([binary]) == b"42\n")
    if WIN:
        # Native zero-config Windows linking without vcvars64.bat (LIB/INCLUDE stripped).
        bare_env = {k: v for k, v in ENV.items() if k.upper() not in ("LIB", "INCLUDE")}
        bare_exe = tmp / "bare_win_link.exe"
        bproc = run([FHS, "-O2", source, "-o", bare_exe], env=bare_env, cwd=tmp)
        bout = run([bare_exe], env=bare_env, cwd=tmp) if bproc.returncode == 0 else None
        check("Windows zero-config MSVC LIB/INCLUDE auto-discovery",
              bproc.returncode == 0 and bout is not None and bout.returncode == 0 and bout.stdout == b"42\n",
              f"rc={bproc.returncode} err={bproc.stderr.decode(errors='replace')[:240]!r}")
    # -Wall reports non-exhaustive and redundant pattern matches without blocking compilation.
    warn_src = tmp / "warn_pat.hs"
    warn_src.write_text(
        "module WarnPat where\n"
        "f :: Maybe Bool -> Int\n"
        "f (Just True) = 1\n"
        "f Nothing = 0\n"
        "g :: Bool -> Int\n"
        "g True = 1\n"
        "g False = 0\n"
        "g _ = 2\n"
        "main :: IO ()\n"
        "main = printInt (f Nothing + g True)\n",
        encoding="utf-8",
    )
    wproc = run([FHS, "-Wall", "-S", warn_src, "-o", tmp / "warn_pat.ll"], cwd=tmp)
    werr = wproc.stderr.decode(errors="replace")
    check("-Wall pattern exhaustiveness and redundancy warnings",
          wproc.returncode == 0
          and "non-exhaustive pattern match in function f (missing: (Just False))" in werr
          and "overlapping/redundant pattern in function g" in werr,
          f"exit {wproc.returncode}, stderr {werr!r}")
    audit(tmp)


def program_checks(tmp, all_mir):
    for group in ("ok", "rt"):
        srcs = sorted(list((TESTS / group).glob("*.hs")) + list((TESTS / group).glob("*.lhs")))
        for src in srcs:
            for opt in (("O0", "O1", "O2") if src.stem == "taut" else ("O0", "O2")):
                try:
                    program(src, opt, tmp, all_mir)
                except (OSError, RuntimeError, subprocess.TimeoutExpired) as e:
                    check(f"{src.name} (-{opt})", False, e)


if __name__ == "__main__":
    if sys.stdout.encoding and hasattr(sys.stdout, "reconfigure"):
        sys.stdout.reconfigure(errors="backslashreplace")
    with tempfile.TemporaryDirectory(prefix="FastHs tests ") as directory:
        tmp = Path(directory) / "路径"
        tmp.mkdir()
        suite(tmp)
    print(f"\nSummary: {passed} passed, {failed} failed")
    sys.exit(bool(failed))
