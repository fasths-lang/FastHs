"""Host-independent checks of linked native stack evidence."""
from pathlib import Path
import struct
import sys
import unittest

ROOT = Path(__file__).resolve().parents[1]
sys.path[:0] = [str(ROOT / "tools/verify"), str(ROOT / "build/verify-python")]

import native
import native_image as images
from effects import Inconclusive
from proof import Proof, Refused
import stack


def macho(arm=True, reserve=1 << 28):
    # A minimal __TEXT,__text with one return, plus LC_MAIN.
    code = bytes.fromhex("c0035fd6" if arm else "c3")
    size = 32+152+24
    image = bytearray(size) + code
    struct.pack_into("<8I", image, 0, 0xfeedfacf, 0x100000c if arm else 0x1000007,
                     0 if arm else 0x80000003, 2, 2, size-32, 0, 0)
    struct.pack_into("<II16s4Q4I", image, 32, 0x19, 152, b"__TEXT", 0, len(image), 0,
                     len(image), 5, 5, 1, 0)
    struct.pack_into("<16s16sQQI", image, 104, b"__text", b"__TEXT", size, len(code), size)
    struct.pack_into("<IIQQ", image, size-24, 0x80000028, 24, size, reserve)
    return image


def pe(reserve=1 << 28):
    image = bytearray(512)
    image[:2] = b"MZ"
    struct.pack_into("<I", image, 60, 64)
    struct.pack_into("<4sHH12xHH", image, 64, b"PE\0\0", 0x8664, 1, 240, 2)
    struct.pack_into("<H", image, 88, 0x20b)
    struct.pack_into("<Q", image, 112, 0x140000000)
    struct.pack_into("<II8xQQ", image, 144, 0x3000, 512, reserve, 4096)
    struct.pack_into("<8sIIII12xI", image, 328, b".text", 7, 4096, 7, 512, 0x60000020)
    return image + bytes.fromhex("ff15fa0f0000c3")


class LinkedTargets(unittest.TestCase):
    def test_x86_signed_immediates_and_frame_alignment(self):
        def trace(*instructions):
            code = {"f": list(enumerate(instructions, 1))}
            return native.trace(code, {"f": 0}, "f", kind=images.LINUX)["frames"]["f"]["observed_sp_delta"]

        for mask in ("-0x20", "0xffffffffffffffe0"):
            with self.subTest(mask=mask):
                self.assertEqual(trace("push rbp", "mov rbp,rsp", "and rsp," + mask,
                                       "sub rsp,0x20", "push -0x1", "add rsp,0x8",
                                       "mov rsp,rbp", "pop rbp", "ret"), 8 + 31 + 32 + 8)
        self.assertEqual(trace("push -0x80000000", "pop rdi", "ret"), 8)
        for bad in ("-0x80000001", "-0x", "-0x1,rsp", "-0x1 0x2"):
            with self.subTest(bad=bad), self.assertRaises(Inconclusive):
                native.delta("push", bad)
        for body in (["and rsp,-0x20", "ret"],
                     ["push rbp", "mov rbp,rsp", "and rsp,-0x30", "mov rsp,rbp", "pop rbp", "ret"],
                     ["push rbp", "mov rbp,rsp", "and rsp,-0x20", "mov ebp,0x0",
                      "mov rsp,rbp", "pop rbp", "ret"],
                     ["push rbp", "mov rbp,rsp", "and rsp,-0x20", "add rsp,0x27", "ret"]):
            with self.subTest(body=body), self.assertRaises(Inconclusive):
                trace(*body)

    def test_x86_sse_operand_checks(self):
        for op in ("pcmpeqq", "addsubpd", "haddpd", "pmuldq", "psadbw", "cmpunordpd",
                   "packusdw", "packsswb", "packssdw"):
            for operands in ("xmm0,xmm0", "xmm0,xmm3", "xmm11,XMMWORD PTR [rip+0x5ae2]"):
                with self.subTest(op=op, operands=operands):
                    self.assertEqual(native.delta(op, operands), 0)
            for operands in ("rsp,xmm0", "xmm16,xmm1", "xmm3,ymm5", "xmm0,DWORD PTR [rsp]"):
                with self.subTest(op=op, operands=operands), self.assertRaises(Inconclusive):
                    native.delta(op, operands)
        for op, operands, invalid in (
                ("blendpd", "xmm0,xmm1,0x2", ("xmm1,xmm0,0x4", "xmm1,rsp,0x1")),
                ("pextrb", "eax,xmm1,0xa", ("esp,xmm1,0x4", "eax,xmm2,0x10")),
                ("pinsrd", "xmm3,edx,0x1", ("xmm4,rdi,0x3", "xmm4,ecx,0x4"))):
            with self.subTest(op=op):
                self.assertEqual(native.delta(op, operands), 0)
                for bad in invalid:
                    with self.assertRaises(Inconclusive):
                        native.delta(op, bad)

    def test_arm64_queue_release_store_requires_unscaled_address_without_writeback(self):
        def trace(args):
            code = ["sub sp, sp, #0x20", "stlur " + args, "add sp, sp, #0x20", "ret"]
            return native.trace({"f": list(enumerate(code, 1))}, {"f": 0}, "f",
                                kind=images.MAC_ARM)["frames"]["f"]["observed_sp_delta"]
        for args in ("x13, [x0, #0x8]", "xzr, [x0, #32]", "x8, [x1, #136]", "w0, [sp]",
                     "wzr, [sp, #-0x100]", "x1, [x29, #0xff]"):
            with self.subTest(args=args):
                self.assertEqual(trace(args), 32)
        for args in ("x1, [sp], #16", "x2, [x29, #8]!", "x1, [sp, x0]",
                     "sp, [x2]", "w31, [x3]", "x8, [x2, #256]", "x0, [x2, #-257]"):
            with self.subTest(args=args), self.assertRaises(Inconclusive):
                trace(args)

    def test_arm64_layout_and_search_reductions(self):
        # LLVM's Mach-O printer can render UDOT without the vector operands.
        for op in ("uaddw.2d v16, v16, v22", "uaddw2.2d v5, v5, v23",
                   "udot", "udot.4s v1, v4, v0"):
            with self.subTest(op=op):
                body = ["sub sp, sp, #0x10", op, "add sp, sp, #0x10", "ret"]
                report = native.trace({"f": list(enumerate(body, 1))}, {"f": 0}, "f",
                                      kind=images.MAC_ARM)
                self.assertEqual(report["frames"]["f"]["observed_sp_delta"], 16)
        for op in ("uaddw.2d sp, v0, v1", "uaddw2.2d wsp, v0, v1", "udot.4s sp, v1, v2"):
            with self.subTest(op=op), self.assertRaises(Inconclusive):
                native.trace({"f": [(1, op), (2, "ret")]}, {"f": 0}, "f", kind=images.MAC_ARM)

    def test_x86_cwde_uses_only_the_accumulator(self):
        self.assertEqual(native.delta("cwde", ""), 0)
        self.assertEqual(native.delta("vpmovsxbq", "zmm0,QWORD PTR [rip+0xc21c]"), 0)
        for args in ("rsp,xmm0", "zmm32,xmm0", "esp,xmm0", "zmm1"):
            with self.assertRaises(Inconclusive):
                native.delta("vpmovsxbq", args)
        for args in ("rsp", "esp", "eax,ax"):
            with self.assertRaises(Inconclusive):
                native.delta("cwde", args)
        report = native.trace({"inc": [(1, "cwde"), (2, "ret")]}, {"inc": 0}, "inc")
        self.assertEqual(report["external_calls"], [])

    def test_x86_scalar_min_and_max_leave_sp_unchanged(self):
        for op in ("minss", "minsd", "maxss", "maxsd"):
            self.assertEqual(native.delta(op, "xmm1,QWORD PTR [rip+0x123]"), 0)
            with self.assertRaises(Inconclusive):
                native.delta(op, "rsp,xmm1")

    def test_linux_clock_and_file_imports_are_external_only_in_the_open_profile(self):
        def trace(symbol, **options):
            fn = {"f": [(1, f"call 20 <{symbol}>"), (2, "ret")]}
            return native.trace(fn, {"f": 8}, "f", **options)

        for name in ("memfd_create", "ftruncate", "flock", "fcntl", "msync", "clock_gettime", "geteuid"):
            symbol = name + "@plt"
            self.assertEqual(trace(symbol)["external_calls"], [symbol])
            with self.assertRaises(Inconclusive):
                trace(name)
            with self.assertRaises(Inconclusive):
                trace(symbol, allowed={"f"})
            with self.assertRaises(Inconclusive):
                trace(name, kind=images.MAC_ARM)
            if name == "clock_gettime":
                self.assertEqual(trace(symbol, kind=images.MAC_ARM)["external_calls"], [symbol])
            else:
                with self.assertRaises(Inconclusive):
                    trace(symbol, kind=images.MAC_ARM)
            with self.assertRaises(Inconclusive):
                trace(symbol, kind=images.WINDOWS)
        with self.assertRaises(Inconclusive):
            trace("qsort@plt")
        for unreviewed in ("getegid@plt", "geteuid_extra@plt", "my_geteuid@plt"):
            with self.assertRaises(Inconclusive):
                trace(unreviewed)

    def test_hosts_and_retention(self):
        for system, arch, triple, prefix in (
                ("Linux", "x86_64", "x86_64-pc-linux-gnu", "-Wl,-u,"),
                ("Darwin", "arm64", "arm64-apple-darwin24.0.0", "-Wl,-u,_"),
                ("Windows", "AMD64", "x86_64-pc-windows-msvc19.44.0", "-Wl,/include:")):
            kind = images.host(system, arch)
            self.assertRegex(triple, "^" + images.TRIPLES[kind] + "$")
            self.assertIn(prefix+"api", images.link_options(kind, {"api", "fast_main"}))
        with self.assertRaises(Inconclusive):
            images.host("Windows", "arm64")

    def test_reject_intel_mac_before_build_and_verification(self):
        import runpy
        from unittest.mock import patch
        with self.assertRaisesRegex(Inconclusive, "unsupported native host"):
            images.host("Darwin", "x86_64")
        self.assertNotRegex("x86_64-apple-darwin23.3.0", images.TRIPLES[images.MAC_ARM])
        with self.assertRaisesRegex(Inconclusive, "arm64"):
            images.mach(macho(arm=False), images.MAC_ARM)
        with self.assertRaisesRegex(Inconclusive, "arm64"):
            images.mach(macho(arm=False), "macos-x64")
        with self.assertRaises(Inconclusive):
            images.decode("macos-x64", "d0 <_f>:\nd0: c3 ret", "", (208, b"\xc3"), {"f": 0})

        bootstrap = runpy.run_path(str(ROOT / "bootstrap/host.py"))
        with patch("sys.platform", "darwin"), patch("platform.machine", return_value="x86_64"), \
                patch("subprocess.run") as run:
            with self.assertRaisesRegex(SystemExit, "Apple Silicon"):
                bootstrap["build"]("fhs0", 1 << 32)
            run.assert_not_called()

    def test_macho_cpu_and_text(self):
        buf = macho()
        segments, reserve, text = images.mach(buf, images.MAC_ARM)
        self.assertEqual((segments["bytes"], reserve), (len(buf), 1 << 28))
        listing = "00000000000000d0 <_f>:\nd0: d65f03c0  ret"
        code = images.decode(images.MAC_ARM, listing, "", text, {"f": 0})
        self.assertEqual(code, {"f": [(208, "ret")]})
        with self.assertRaises(Inconclusive):
            images.mach(buf[:-1], images.MAC_ARM)
        with self.assertRaises(Inconclusive):
            images.decode(images.MAC_ARM, listing.replace("d65f03c0", "00"), "", text, {"f": 0})

    def test_missing_launch_stack_blocks_publication(self):
        for kind, reserve in ((images.MAC_ARM, images.mach(macho(reserve=0), images.MAC_ARM)[1]),
                              (images.WINDOWS, images.pe(pe(1 << 20))[1])):
            report = dict(scope=[])
            with self.assertRaisesRegex(Refused, "insufficient linked"):
                stack.check(Proof(report, 5000), report, {"f"}, {"f": [(1, "ret")]},
                            ["app:f\t0\tstatic", ""], {}, b"", False, {}, kind, reserve)
            self.assertNotEqual(report["native_stack"]["status"], "proven")

    def test_pe_map_and_import_slots(self):
        data = pe()
        segments, reserve, text = images.pe(data)
        self.assertEqual((segments["bytes"], reserve), (0x3000, 1 << 28))
        symbols = (" 0001:00000000  f   0000000140001000  app.o\n"
                   " 0002:00000000  __imp__write   0000000140002000  crt:ucrtbase.dll\n")
        listing = ("140001000: ff 15 fa 0f 00 00   call qword ptr [rip + 0xffa]\n"
                   "140001006: c3    ret")
        def decode(table):
            return images.decode(images.WINDOWS, listing, table, text, {"f": 32})
        result = native.trace(decode(symbols), {"f": 32}, "f", kind=images.WINDOWS)
        self.assertEqual(result["external_calls"], ["_write@plt"])
        for name, provider in images.WIN_PROVIDERS.items():
            table = symbols.replace("_write", name).replace("crt:ucrtbase.dll", "lib:" + provider.upper())
            graph = decode(table)
            self.assertEqual(native.trace(graph, {"f": 32}, "f", kind=images.WINDOWS)["external_calls"],
                             [name + "@plt"])
            for invalid in (table.replace(provider.upper(), "other.dll"), table.replace(name, name + "X"),
                            table.replace("2000", "2008"), table + symbols.splitlines(True)[1]):
                with self.assertRaises(Inconclusive):
                    native.trace(decode(invalid), {"f": 32}, "f", kind=images.WINDOWS)
            with self.assertRaises(Inconclusive):
                native.trace(graph, {"f": 32}, "f", allowed={"f"}, kind=images.WINDOWS)
            if name in ("socket", "connect", "bind", "listen", "accept", "send", "recv", "shutdown",
                        "setsockopt", "getaddrinfo", "freeaddrinfo"):
                self.assertEqual(native.trace(graph, {"f": 32}, "f", kind=images.LINUX)["external_calls"],
                                 [name + "@plt"])
            else:
                with self.assertRaises(Inconclusive):
                    native.trace(graph, {"f": 32}, "f", kind=images.LINUX)
        for table in ("", symbols.replace("2000", "2008"), symbols.replace(".dll", ".o")):
            with self.assertRaises(Inconclusive):
                native.trace(decode(table), {"f": 32}, "f", kind=images.WINDOWS)
        with self.assertRaises(Inconclusive):
            native.trace(decode(symbols.replace("_write", "unknown")), {"f": 32}, "f", kind=images.WINDOWS)
        with self.assertRaises(Inconclusive):
            images.pe(data[:-1])
        data[68] ^= 1
        with self.assertRaises(Inconclusive):
            images.pe(data)

    def test_missing_frame_cannot_hide_a_linked_callback(self):
        for kind, listing, table in (
                (images.MAC_ARM, "100 <_f>:\n108 <_sha2_arm>:", ""),
                (images.WINDOWS, "", " 0001:0000 f 0000000000000100 app.o\n"
                                      " 0001:0008 worker_main 0000000000000108 parallel.o")):
            with self.assertRaisesRegex(Inconclusive, "missing linked callback frame"):
                images.symbols(kind, listing, table, 256, 300, {"f": 16})
        with self.assertRaisesRegex(Inconclusive, "overrides Win64 stack probe"):
            images.symbols(images.WINDOWS, "", "", 0, 1, {"__chkstk": 32})

    def test_constant_windows_probe(self):
        code = [(1, "mov eax,0x2400"), (6, "call 100 <__chkstk>"), (11, "sub rsp,rax"),
                (14, "add rsp,0x2400"), (21, "ret")]
        def check(body):
            return native.trace({"f": body}, {"f": 0x2400}, "f", kind=images.WINDOWS)
        self.assertEqual(check(code)["frames"]["f"]["observed_sp_delta"], 0x2400)
        for broken in (code[1:], [(0, "je b <f+10>"), *code], [(1, "mov eax,0x2500"), *code[1:]]):
            with self.assertRaises(Inconclusive):
                check(broken)

    def test_arm64_calls_and_stack_mutations(self):
        def check(body):
            return native.trace({"f": list(enumerate(body, 1)), "g": [(256, "ret")]},
                                {"f": 16, "g": 0}, "f", kind=images.MAC_ARM)
        alloc = "stp x29, x30, [sp, #-0x10]!"
        free = "ldp x29, x30, [sp], #0x10"
        body = [alloc, "sub sp, sp, #0x2, lsl #12", "call 100 <g>",
                "add sp, sp, #0x2, lsl #12", free, "ret"]
        graph = check(body)
        self.assertEqual(graph["frames"]["f"]["observed_sp_delta"], 8208)
        self.assertEqual(native.summarize(graph, "f")["call_depth"], 2)
        for body in ([alloc, "jmp 100 <g>"], ["sub sp, sp, x1", "ret"], ["mov sp, x29", "ret"],
                     [alloc, "jne 1 <f>", free, "ret"], ["call x9", "ret"], ["jmp x10"],
                     ["ldr x1, [sp], x4", "ret"], ["unknown"], ["sub sp, sp, #0x8", "ret"]):
            with self.assertRaises(Inconclusive, msg=body):
                check(body)

    def test_arm64_neon_kernels_preserve_the_frame(self):
        def observed(op):
            body = ["sub sp, sp, #0x20", op, "add sp, sp, #0x20", "ret"]
            graph = native.trace({"f": list(enumerate(body, 1))}, {"f": 32}, "f",
                                 kind=images.MAC_ARM)
            return graph["frames"]["f"]["observed_sp_delta"]

        for op in ("ld1r.2d { v4 }, [x26], #8", "ld1r { v4.2d }, [sp]",
                   "mvni.4s v4, #0x10, msl #16", "mvni v4.4s, #0x10, msl #16",
                   "facge.2d v4, v0, v3", "faddp.2d d1, v22", "fcmeq.2d v7, v7, v16",
                   "fcmge.2d v1, v2, v1", "fcmgt.2d v3, v2, v0", "fcmlt.2d v7, v5, #0.0",
                   "fmaxnm d2, d1, d3", "mls.2s v31, v8, v7", "ngcs xzr, x3",
                   "shrn.2s v8, v3, #0x20", "sli.2s v3, v3, #0x10",
                   "sshll.2d v8, v3, #0", "sshll2.2d v20, v6, #0", "trn1.4s v3, v3, v6",
                   "umlal.2d v25, v9, v8", "umlal2.2d v20, v9, v8",
                   "umull2.2d v20, v3, v6", "usra.2d v3, v3, #0x3f"):
            with self.subTest(instruction=op):
                self.assertEqual(observed(op), 32)
        for op in ("ld1r.2d { v4 }, [sp], #8", "ld1r.2d { v4 }, [sp], x8",
                   "ld1r.2d { v4 }, [x29], #8", "ld1r.2d { v4 }, [fp], x9",
                   "mvni.4s sp, #0x10, msl #16", "ld1rx.2d { v4 }, [x26], #8"):
            with self.subTest(instruction=op), self.assertRaises(Inconclusive):
                observed(op)

    def test_overaligned_frames_require_an_exact_restore(self):
        win = ["push rbp", "sub rsp,0x118", "lea rbp,[rsp+0x80]", "and rsp,-0x40",
               "lea rsp,[rbp+0x98]", "pop rbp", "ret"]
        arm = ["stp x29, x30, [sp, #-0x10]!", "add x29, sp, #0x0",
               "sub x9, sp, #0x1, lsl #12", "sub x9, x9, #0x60", "and sp, x9, #0xffffffffffffffc0",
               "sub sp, x29, #0x0", "ldp x29, x30, [sp], #0x10", "ret"]
        def check(kind, body):
            code = {"f": list(enumerate(body, 1))}
            return native.trace(code, {"f": 0}, "f", kind=kind)["frames"]["f"]["observed_sp_delta"]
        self.assertEqual(check(images.WINDOWS, win), 8+0x118+63)
        self.assertEqual(check(images.MAC_ARM, arm), 16+4096+96+48)
        for kind, bad in ((images.WINDOWS, win[:4]+["mov ebp,0x0"]+win[4:]),
                          (images.MAC_ARM, arm[:2]+["jne 5 <f+4>"]+arm[3:]),
                          (images.MAC_ARM, arm[:2]+["jne 6 <f+5>"]+arm[2:]),
                          (images.MAC_ARM, arm[:5]+["mov x29, x2"]+arm[5:])):
            with self.assertRaises(Inconclusive):
                check(kind, bad)

    def test_arm64_terminal_call_before_macho_zero_fill(self):
        # Model the optimized stack_stdlib.hs path through a local panic wrapper.
        listing = """100 <_fast_main>:
100: 94000003 bl 0x10c <_wrapper>
104: 00000000 udf #0x0
108: 00000000 udf #0
10c <_wrapper>:
10c: 94000001 bl 0x110 <_fast_rt_panic_str>
110 <_fast_rt_panic_str>:
110: d4200020 brk #0x1"""
        text = (0x100, bytes.fromhex("03000094 00000000 00000000 01000094 200020d4"))
        sizes = {"fast_main": 16, "wrapper": 16, "fast_rt_panic_str": 0}
        code = images.decode(images.MAC_ARM, listing, "", text, sizes)
        graph = native.trace(code, sizes, "fast_main", kind=images.MAC_ARM)
        self.assertEqual(graph["calls"]["fast_main"], ["wrapper"])
        summary = native.summarize(graph, "fast_main")
        self.assertEqual(summary["call_depth"], 3)
        proof = Proof({}, 5000)
        stack.certify(proof, "fast_main", summary,
                      dict(max_stack=native.MAX_STACK, max_call_depth=native.MAX_CALL_DEPTH))
        self.assertEqual([q["result"] for q in proof.queries], ["unsat", "unsat"])

    def test_arm64_zero_fill_requires_zero_encoding(self):
        listing = "100 <_f>:\n100: 00000001 udf #0x0"
        text = (0x100, bytes.fromhex("01000000"))
        with self.assertRaisesRegex(Inconclusive, "nonzero encoding"):
            images.decode(images.MAC_ARM, listing, "", text, {"f": 0})

    def test_arm64_zero_fill_requires_nonreturning_tail_closure(self):
        code = {"f": [(0, "call 10 <g>"), (4, "udf #0x0")],
                "g": [(16, "jmp 20 <h>")], "h": [(32, "brk #0x1")]}
        sizes = dict.fromkeys(code, 0)
        self.assertEqual(native.trace(code, sizes, "f", kind=images.MAC_ARM)["calls"]["f"], ["g"])
        for callee in ("g", "h"):
            returning = {**code, callee: [(code[callee][0][0], "ret")]}
            with self.subTest(callee=callee), self.assertRaisesRegex(Inconclusive, "fallthrough"):
                native.trace(returning, sizes, "f", kind=images.MAC_ARM)

    def test_arm64_udf_must_remain_unreachable(self):
        call, zero = "call 20 <g>", "udf #0x0"
        for body in ([zero], ["jne 8 <?>", call, zero], ["jne c <?>", call, zero, zero],
                     [call, zero, "ret"], [call, "udf #0x1"], [call, zero, "udf #0x1"]):
            code = {"f": [(4*i, ins) for i, ins in enumerate(body)], "g": [(32, "brk #0x1")]}
            with self.subTest(body=body), self.assertRaisesRegex(Inconclusive, "udf"):
                native.trace(code, {"f": 0, "g": 0}, "f", kind=images.MAC_ARM)

    def test_linux_terminal_call_padding_preserves_return_check(self):
        call = (0x10, "call   40 <leaf>")
        suffix = [(0x15, "cs nop WORD PTR [rax+rax*1+0x0]"),
                  (0x1f, "nop    DWORD PTR [rax]")]
        for padding in ([], suffix, [suffix[0], (0x1f, "xchg   ax,ax")], [(0x15, "nop")],
                        [(0x15, "data16 cs nop WORD PTR [rax+0x0]")]):
            for tail in (False, True):
                with self.subTest(padding=padding, tail=tail):
                    code = {"f": [call] + padding, "leaf": [(0x40, "ud2")]}
                    if tail:
                        code.update(leaf=[(0x40, "jmp 50 <end>")], end=[(0x50, "ud2")])
                    sizes = dict.fromkeys(code, 0)
                    graph = native.trace(code, sizes, "f", kind=images.LINUX)
                    self.assertEqual(graph["calls"]["f"], ["leaf"])
                    if tail:
                        code["end"] = [(0x50, "ret")]
                    else:
                        code["leaf"] = [(0x40, "ret")]
                    with self.assertRaisesRegex(Inconclusive, "returning call"):
                        native.trace(code, sizes, "f", kind=images.LINUX)

    def test_linux_padding_is_never_a_control_flow_escape(self):
        call = (0x10, "call 40 <leaf>")
        suffix = [(0x15, "nop"), (0x16, "nop")]
        for body in ([(0xe, "jne 15 <f+5>"), call] + suffix,
                     [(0xe, "jne 16 <f+6>"), call] + suffix,
                     [(0xf, "pop rax"), call] + suffix, [call, (0x15, "mov rax,rax")],
                     [(0x10, "call rax")] + suffix, [(0x10, "call 41 <leaf>")] + suffix,
                     [call, (0x15, "xchg ax,bx")], [call, (0x15, "nopx")], suffix):
            with self.subTest(body=body), self.assertRaises(Inconclusive):
                native.trace({"f": body, "leaf": [(0x40, "ud2")]},
                             {"f": 0, "leaf": 0}, "f", kind=images.LINUX)
        with self.assertRaises(Inconclusive):
            native.trace({"f": [call] + suffix, "leaf": [(0x40, "ud2")]},
                         {"f": 0, "leaf": 0}, "f", kind=images.WINDOWS)

    def test_x86_alignment_padding_cannot_be_executed(self):
        listing = """0000000000000010 <_f>:
10: c3      ret
11: 00 55 48     add byte ptr [rbp+0x48], dl
0000000000000012 <_g>:
12: 55    push rbp
13: 48 89 e5    mov rbp, rsp
16: 5d   pop rbp
17: c3   ret"""
        text = (16, bytes.fromhex("c300554889e55dc3"))
        sizes = {"f": 0, "g": 8}
        symbols = (" 0001:00000000 f 0000000000000010 app.o\n"
                   " 0001:00000002 g 0000000000000012 app.o\n")
        code = images.decode(images.WINDOWS, listing, symbols, text, sizes)
        for entry in sizes:
            native.trace(code, sizes, entry, kind=images.WINDOWS)
        code["f"][0] = 16, "nop"
        with self.assertRaises(Inconclusive):
            native.trace(code, sizes, "f", kind=images.WINDOWS)

    def test_arm64_sha_dispatch_must_have_a_reviewed_target(self):
        code = {"sha2_update": [(1, "call x8"), (2, "ret")], "sha2_arm": [(4, "ret")]}
        sizes = dict.fromkeys(code, 0)
        data = native.trace(code, sizes, "sha2_update", runtime=sizes, kind=images.MAC_ARM)
        self.assertEqual(data["calls"]["sha2_update"], ["sha2_arm"])
        del code["sha2_arm"]
        with self.assertRaises(Inconclusive):
            native.trace(code, sizes, "sha2_update", runtime=sizes, kind=images.MAC_ARM)

    def test_macos_time_and_network_need_a_resolved_stub_and_an_open_profile(self):
        listing = ("0000000100000000 <_f>:\n100000000: 94000008 bl "
                   "0x100000020 <_clock_gettime>\n100000004: d65f03c0 ret")
        text = (0x100000000, bytes.fromhex("08000094c0035fd6"))

        def trace(table, **options):
            fn = images.decode(images.MAC_ARM, listing, table, text, {"f": 16})
            return native.trace(fn, {"f": 16}, "f", kind=images.MAC_ARM, **options)

        for name in ("clock_gettime", "socket", "connect", "bind", "listen", "accept",
                     "send", "recv", "setsockopt", "shutdown", "getaddrinfo", "freeaddrinfo"):
            stub = f"Indirect symbols for (__TEXT,__stubs) 1 entries\n0x100000020  4  _{name}"
            with self.subTest(name=name):
                self.assertEqual(trace(stub)["external_calls"], [name + "@plt"])
                with self.assertRaises(Inconclusive):
                    trace(stub, allowed={"f"})
                for invalid in ("", stub + "_other", stub.replace("020 ", "024 "),
                                stub.replace("__stubs", "__const"),
                                stub + "\n0x100000020  5  _write",
                                stub + "\n0x100000000  5  _write"):
                    with self.assertRaises(Inconclusive):
                        trace(invalid)

    def test_arm64_stub_resolution_and_conditional_targets(self):
        stub = "Indirect symbols for (__TEXT,__stubs) 1 entries\n0x100000020  4  _write"
        listing = """0000000100000000 <_f>:
100000000: b4000040 cbz x0, 0x100000008 <_f+0x8>
100000004: 94000007 bl  0x100000020 <misleading>
100000008: d65f03c0 ret"""
        text = (0x100000000, bytes.fromhex("400000b407000094c0035fd6"))
        fn = images.decode(images.MAC_ARM, listing, stub, text, {"f": 16})
        self.assertEqual(native.trace(fn, {"f": 16}, "f", kind=images.MAC_ARM)["external_calls"],
                         ["write@plt"])
        with self.assertRaises(Inconclusive):
            fn = images.decode(images.MAC_ARM, listing, "", text, {"f": 16})
            native.trace(fn, {"f": 16}, "f", kind=images.MAC_ARM)


if __name__ == "__main__":
    unittest.main()
