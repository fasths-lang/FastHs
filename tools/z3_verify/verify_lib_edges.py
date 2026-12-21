"""Selected edge contracts for actual FastHs output and separate mathematical models."""

from pathlib import Path
import re
import z3

from compiler_bridge import compile_file_ir
from ir_safety import parse_module, verify_ir_safety
from proof import require
from symexec import SymbolicExecutor

LIB = Path(__file__).resolve().parents[2] / "lib"


def list_operation(ex, append=False):
    """Abstract list reverse/append for the two fixed-shape, value-only probes.

    Rebuild linked nodes instead of modeling the C packed layout. This
    abstraction only applies to head/tail observations on lists of Int.
    """
    def model(args, mem, path):
        (ptr, span), stride = args[0], args[-1]
        require(stride == ("sizeof", "i64"), "reverse expects Int elements")
        result = (("ptr", 0, ()), z3.BitVecVal(0, 64))
        heads = []
        for _ in range(9):
            require(ptr[0] == "ptr" and not ptr[2] and z3.is_true(z3.simplify(span == 0)),
                    "reverse expects linked cells")
            if ptr[1] == 0:
                if append:
                    heads.reverse()
                    result = args[1]
                for value in heads:
                    cell = ex._fresh_ptr()
                    mem[cell[1]] = (value, result)
                    result = (cell, z3.BitVecVal(0, 64))
                return z3.BoolVal(True), result, mem
            head, (ptr, span) = mem[ptr[1]]
            require(z3.is_bv(head) and head.size() == 64, "expected Int head")
            heads.append(head)
        raise AssertionError("unexpected list length or cycle in reverse")
    return model


def compiled_contracts(ledger, auditor):
    x, y, z = z3.BitVecs("edge_x edge_y edge_z", 64)
    a, b, c = z3.Bools("present_a present_b present_c")
    world = z3.BitVecVal(0, 8)
    cases = {
        "zipM": ("Control.Monad.Zip", [a, b, x, y], z3.If(z3.And(a, b), x - y, 17)),
        "biTrav": ("Data.Bitraversable", [x, y], x + 2 - y * 3),
        "eqMaybe": ("Data.Functor.Classes", [x, y], x == y),
        "catchM": ("Control.Monad.Error.Class", [a, x], z3.If(a, x - 3, 42)),
        "rot": ("Data.Bits", [x, y], z3.RotateLeft(x, y)),
        "unwrap": ("Control.Monad.IO.Class", [x, world], x),
        "liftState": ("Control.Monad.Trans.Class", [x, y], x - y),
        "path": ("System.FilePath", [x], z3.Or(x == 47, x == 92)),
        "stable": ("Foreign.StablePtr", [x], x),
        "charOk": ("Foreign.C.String", [x, world], z3.And(0 <= x, x <= 0x10ffff)),
        "traced": ("Debug.Trace", [x], x),
        "stdHandle": ("System.IO", [a], z3.If(a, z3.BitVecVal(1, 64), z3.BitVecVal(2, 64))),
        "errType": ("System.IO.Error", [a], a),
        "fallback": ("Data.Aeson", [a, x, y], z3.If(a, x, y)),
        "contra": ("Data.Functor.Contravariant", [x], (x + 3) * 2 > 5),
        "app": ("Control.Applicative", [a, b, c, x, y, z],
                z3.If(z3.And(a, b, c), 17 * (x + 1) - 7 * y + z, -1)),
        "readLift": ("Text.Read", [x], x),
        "accL": ("Data.Traversable", [x, y, z], True),
        "accR": ("Data.Traversable", [x, y, z], True),
        "dlist": ("Data.DList", [x, y, z], True),
        "many": ("Foreign.Marshal.Utils", [x, y, z], True),
    }
    for opt, passes in (("O0", "none"), ("O2", "all")):
        ir, _ = compile_file_ir(Path(__file__).with_name("LibraryTV.hs"),
                                flags=("-" + opt, "--mir-passes=" + passes))
        label = "LibraryTV_" + opt
        auditor.record_ir(label, ir, verify_ir_safety(ir, require_main=True))
        ex = SymbolicExecutor(parse_module(ir), max_loop_iters=12)
        for width in (8, 16, 32, 64, 128):
            args = [x, y] if width == 128 else [x]
            ex.external_models.clear()
            ok, result, tr, _ = ex.call(ex.find_function(f"LibraryTV_mod{width}"), args)
            valid = (z3.And(x >= -(1 << (width - 1)), x < (1 << (width - 1)))
                     if width < 64 else z3.BoolVal(True))
            ledger.prove_valid("Data.Wide" if width == 128 else "Data.Int",
                               f"{label}_mod_Int{width}_neg1",
                               z3.And(z3.Not(tr), ok == valid, z3.Implies(valid, result)),
                               detail="Every representable value, including minBound; narrow toEnum rejects overflow")
        if opt == "O0":
            runtime_boundaries(ex, ledger, x, world)
        for name, (module, args, spec) in cases.items():
            # The all-pass pipeline removes traceShowId and uses an opaque
            # packed representation for Maybe in the parser specialization.
            if opt == "O2" and name in {"traced", "fallback"}:
                continue
            detail = label + "." + name + " value contract, assuming successful allocation"
            ex.external_models.clear()
            if name in {"dlist", "many"}:
                ex.external_models["fh_list_reverse"] = list_operation(ex)
                ex.external_models["fh_list_append"] = list_operation(ex, append=True)
                detail += ", abstract Int list reverse/append"
            ok, value, trunc, _ = ex.call(ex.find_function("LibraryTV_" + name), args)
            fixed = name in {"accL", "accR", "dlist", "many", "readLift"}
            ledger.prove_valid(module, label + "_" + name,
                               z3.And(ok, z3.Not(trunc), value == spec),
                               kind="bounded" if fixed else "unbounded", detail=detail)


def integer_shift(ledger):
    base = int(re.search(r"^limbBase = (\d+)$", (LIB / "FastPrelude.hs").read_text(), re.M)[1])
    bits = (LIB / "Data/Bits.hs").read_text()
    width = int(re.search(r"quot i (\d+) >= length limbs", bits)[1])
    prefix, digit, bound, i, n = z3.Ints("prefix digit bound shift_count limbs")
    # A normalized n-limb magnitude is strictly below 2^(width*n).
    ledger.prove_valid("Data.Bits", "integer_limb_bound_step",
                       z3.Implies(z3.And(0 <= prefix, prefix < bound, 0 <= digit, digit < base),
                                  prefix * base + digit < bound * (1 << width)),
                       kind="inductive", logic=None, detail="Base case 0 < 2^0. Append one radix limb.")
    ledger.prove_valid("Data.Bits", "integer_right_shift_cutoff",
                       z3.Implies(z3.And(i >= 0, n >= 0),
                                  (i / width >= n) == (i >= width * n)), logic=None)
    ledger.prove_valid("Data.Bits", "integer_sign_extension",
                       z3.Implies(z3.And(0 < prefix, prefix < bound),
                                  z3.And(prefix / bound == 0, (-prefix) / bound == -1)),
                       logic=None, detail="Euclidean quotient for positive divisor exceeding magnitude")


def runtime_boundaries(ex, ledger, x, world):
    """Inspect arguments reaching the FFI; no OS calls are executed."""
    true = z3.BoolVal(True)
    zero = z3.BitVecVal(0, 64)
    null = ("ptr", 0, ())

    def call(name, args, **models):
        ex.external_models = models
        return ex.call(ex.find_function("LibraryTV_" + name), args)[:3]

    ok, _, tr = call("badFix", [x])
    ledger.prove_valid("Control.Monad.Fix", "compiled_mfix_maybe_rejects_recursion",
                       z3.And(z3.Not(ok), z3.Not(tr)), detail="Maybe Int, strict error path")
    ok, value, tr = call("cInt", [x])
    ledger.prove_valid("Foreign.C.Types", "compiled_enum_cint_int32_range",
                       z3.And(z3.Not(tr), ok == (z3.SignExt(32, z3.Extract(31, 0, x)) == x),
                              z3.Implies(ok, value == x)))
    for name, module in (("lazyText", "Data.Text.Lazy"), ("lazyBS", "Data.ByteString.Lazy.Char8")):
        ok, value, tr = call(name, [x])
        ledger.prove_valid(module, "compiled_uncons_one_byte_view",
                           z3.Implies(z3.Or(x == 0, x == 1),
                                      z3.And(ok, z3.Not(tr), value == x - 1)), kind="bounded")

    for name, module in (("textOut", "Data.Text.IO"), ("lazyOut", "Data.Text.Lazy.IO")):
        writes = []

        def put_str(args, mem, path):
            fd, ptr, size = args
            [literal] = [key for key, data in ex.mod.byte_strings.items() if data == b"abcd\x00"]
            correct = ex._ptr_eq(ptr, ("ptr", literal, (1,)))
            writes.append((path, fd, size, correct))
            return true, None, mem

        ok, _, tr = call(name, [x, world], fast_rt_put_str=put_str)
        [(path, fd, size, correct)] = writes
        ledger.prove_valid(module, "compiled_putStr_slice_guard_and_args",
                           z3.And(z3.Not(tr), ok == z3.ULE(x, 3), path == ok,
                                  z3.Implies(ok, z3.And(correct, fd == 1, size == x))),
                           detail="stdout slice of abcd at offset one, all signed lengths")

    accesses = []

    def arg_at(args, mem, path):
        dest, index = args
        accesses.append((path, index))
        ex._mem_write(mem, dest, (null, zero))
        return true, None, mem

    def empty_string(args, mem, path):
        ex._mem_write(mem, args[0], (null, zero))
        return true, None, mem

    ok, _, tr = call("prog", [world], fast_rt_arg_count=lambda args, mem, path: (true, x, mem),
                     fast_rt_arg_at=arg_at, fast_rt_str_to_chars=empty_string)
    [(path, index)] = accesses
    ledger.prove_valid("System.Environment", "compiled_getProgName_checks_argc",
                       z3.And(ok, z3.Not(tr), path == (x > 0), index == 0),
                       detail="Access control only, stubbed empty argument and conversion")

    errors = []

    def io_raise(args, mem, path):
        errors.append(path)
        return true, None, mem

    ok, value, tr = call("negative", [x, world], fast_rt_str_from_chars=empty_string,
                         fast_rt_io_raise=io_raise)
    require(errors, "throwIfNeg never calls io_raise")
    ledger.prove_valid("Foreign.Marshal.Error", "compiled_throwIfNeg_error_path",
                       z3.And(z3.Not(tr), z3.Or(*errors) == (x < 0),
                              z3.Implies(x >= 0, z3.And(ok, value == x))),
                       detail="Observe runtime error signal; message conversion stubbed")


def declaration_checks(auditor):
    """Check signatures and empty types without manufacturing solver queries."""
    data = (LIB / "Data/Data.hs").read_text()
    types = (LIB / "Data/Typeable.hs").read_text()
    require("class Typeable a => Data a\n" in data and "class Typeable a\n" in types,
            "marker class declarations changed")
    heads = [row.rsplit("Data ", 1)[1] for row in data.splitlines() if row.startswith("instance ")]
    available = re.findall(r"^instance Typeable (.*)$", types, re.M)
    require(len(heads) == len(set(heads)) == 12 and len(available) == len(set(available)) == 15
            and set(heads) <= set(available), "Data instance without matching Typeable instance")
    auditor.declarations["Data.Data"] = {"superclass": "Typeable", "instances": heads}
    auditor.declarations["Data.Typeable"] = {"instances": available}
    cont = " ".join((LIB / "Control/Monad/Cont/Class.hs").read_text().split())
    signature = "class Monad m => MonadCont m where callCC :: ((a -> m b) -> m a) -> m a"
    require(cont.endswith(signature), "MonadCont declaration changed")
    auditor.declarations["Control.Monad.Cont.Class"] = signature
    void = (LIB / "Data/Void.hs").read_text()
    require(re.search(r"^data Void\s+instance Eq Void where", void, re.M)
            and "absurd x = case x of {}" in void, "Void is no longer an empty type")
    auditor.declarations["Data.Void"] = "no constructor, absurd uses empty case"


def library_models(ledger):
    """Local arithmetic and sequence invariants, not proofs of the full implementations."""
    n, off, length, i = z3.Ints("total offset length index")
    domain = z3.And(n <= (1 << 63) - 1, off >= 0, length >= 0, off + length < n)
    ledger.prove_valid("Data.String", "unlines_copy_and_newline_fit",
                       z3.Implies(domain, z3.And(off + length + 1 <= n,
                                  z3.Implies(z3.And(0 <= i, i < length), off + i < n - 1))),
                       logic=None, detail="One copyChars step, assuming a representable total size")
    # quoteEnd/plainEnd inspect 32 bytes only if n - i >= 32.
    hits = z3.BitVec("csv_hits", 32)
    trailing = z3.IntVal(32)
    for k in range(31, -1, -1):
        trailing = z3.If(z3.Extract(k, k, hits) == 1, k, trailing)
    ledger.prove_valid("Data.CSV", "mask32_cursor_within_row",
                       z3.Implies(z3.And(0 <= i, n - i >= 32, n < 1 << 63),
                                  z3.And(i + trailing <= n, (trailing == 32) == (hits == 0),
                                         z3.Implies(hits != 0, i + trailing < n))),
                       logic=None, detail="32-bit delimiter mask model, zero mask advances 32 bytes")
    radix = int(re.search(r"acc \* (\d+) \+ v\)", (LIB / "Data/TOML.hs").read_text())[1])
    acc, digit = z3.Ints("hex_prefix hex_digit")
    ledger.prove_valid("Data.TOML", "eight_hex_digits_fit_word32",
                       z3.Implies(z3.And(acc >= 0, acc < (1 << 28), digit >= 0, digit < 16),
                                  z3.And(acc * radix + digit < (1 << 32),
                                         (acc * radix + digit) / 16 == acc)),
                       logic=None, detail="parseHexN last step, at most seven prior hex digits")
    alloc = (LIB / "Foreign/Marshal/Alloc.hs").read_text()
    align = int(re.search(r"mallocBytes n = allocAligned n (\d+)", alloc)[1])
    payload = z3.If(n == 0, 8, n)
    limit = (1 << 63) - 1
    raw = z3.Int("raw")
    p = ((raw + 8 + align - 1) / align) * align
    ledger.prove_valid("Foreign.Marshal.Alloc", "mallocBytes_header_and_payload_fit",
                       z3.Implies(z3.And(n >= 0, payload <= limit - align, raw >= 0, raw % 8 == 0,
                                         raw + payload + align <= limit),
                                  z3.And(p % 8 == 0, p - 8 >= raw, p + n <= raw + payload + align,
                                         payload + align <= limit)), logic=None,
                       detail="Successful region allocation, raw address aligned to 8 bytes")
    # Extract write and read offsets separately to catch drift in the finalizer ABI.
    ptr = (LIB / "Foreign/ForeignPtr.hs").read_text()
    sizes = list(map(int, re.findall(r"node <- mallocBytes (\d+)", ptr)))
    stores = list(map(int, re.findall(r"primPokeI64 \(base \+ (\d+)\)", ptr)))
    reads = list(map(int, re.findall(r"primPeekI64 \(addr \+ (\d+)\)", ptr)))
    require(len(sizes) == 2 and len(stores) == 6 and len(reads) == 3, "unexpected finalizer layout")
    fields = z3.Ints("fn env has_env prev")
    for variant, size in enumerate(sizes):
        mem = z3.Array("node", z3.IntSort(), z3.IntSort())
        offsets = [0] + stores[variant*3:variant*3+3]
        for offset, value in zip(offsets, fields):
            mem = z3.Store(mem, offset, value)
        ledger.prove_valid("Foreign.ForeignPtr", f"finalizer_node_round_trip_{variant}",
                           z3.And(*[z3.Select(mem, offset) == field
                                    for offset, field in zip([0] + reads, fields)],
                                  *[0 <= k <= size - 8 and k % 8 == 0 for k in offsets]),
                           logic=None, detail="Aligned 64-bit fields for function, environment, tag and next")
    seq = z3.SeqSort(z3.IntSort())
    first, rest = z3.Consts("non_options rest", seq)
    joined = z3.Concat(first, rest)
    ledger.prove_valid("System.Console.GetOpt", "double_dash_preserves_suffix",
                       z3.And(z3.Length(joined) == z3.Length(first) + z3.Length(rest),
                              z3.SubSeq(joined, z3.Length(first), z3.Length(rest)) == rest),
                       logic=None, detail="Model of -- branch, first is the restored non-option prefix")
    time = (LIB / "System/Time.hs").read_text().split("#else")[0]
    epoch = int(re.search(r"ft - (\d+)", time)[1])
    seconds, millis = map(int, re.findall(r"return \(t .quot. (\d+)\)", time))
    ticks = n - epoch
    def trunc(divisor):
        return z3.If(ticks < 0, -((-ticks) / divisor), ticks / divisor)
    ledger.prove_valid("System.Time", "windows_filetime_units",
                       z3.Implies(z3.And(n >= 0, n <= limit),
                                  z3.And((ticks == 0) == (n == 116444736000000000),
                                         -1000 < trunc(millis) - 1000 * trunc(seconds),
                                         trunc(millis) - 1000 * trunc(seconds) < 1000,
                                         trunc(seconds) * 10000000 - 10000000 < ticks,
                                         ticks < trunc(seconds) * 10000000 + 10000000)),
                       logic=None, detail="FILETIME epoch and truncation toward zero, signed nonnegative input")


def run_all(ledger, auditor):
    declaration_checks(auditor)
    library_models(ledger)
    integer_shift(ledger)
    compiled_contracts(ledger, auditor)
