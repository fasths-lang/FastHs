from pathlib import Path
import unittest
from unittest.mock import patch

import parallel


class ParallelGate(unittest.TestCase):
    def test_recovered_diagnostics_and_timeouts_are_failures(self):
        for case, expected in parallel.OUTPUTS.items():
            parallel.check_case(0, expected, case)
            for code, log in [(0, b""), (124, expected), (0, expected * 2),
                              (0, expected + b"runtime error: overflow\n"),
                              (0, b"WARNING: ThreadSanitizer: data race\n" + expected)]:
                with self.subTest(code=code, log=log), self.assertRaises(ValueError):
                    parallel.check_case(code, log, case)

    def test_control_requires_a_specific_real_diagnostic(self):
        race = (b"WARNING: ThreadSanitizer: data race\n"
                b"Write of size 4 at 0x1010 by main thread:\nPrevious write of size 4 at 0x1010 by thread T1:\n"
                b"SUMMARY: ThreadSanitizer: data race\n")
        parallel.check_control(86, race)
        for code, log in [(0, race), (86, b""), (86, race * 2), (86, race + b"ERROR: extra"),
                          (86, b"FATAL: ThreadSanitizer: unexpected memory mapping"),
                          (86, race.replace(b"thread T1", b"main thread")),
                          (86, race.replace(b"T1:", b"T10:")),
                          (86, race.replace(b"0x1010", b"0x2020", 1)), (0, b"")]:
            with self.subTest(code=code), self.assertRaises(ValueError):
                parallel.check_control(code, log)

    def test_suppression_and_exit_overrides_do_not_propagate(self):
        with patch.dict("os.environ", {"ASAN_OPTIONS": "detect_leaks=0:log_path=other",
                                       "UBSAN_OPTIONS": "suppressions=file",
                                       "TSAN_OPTIONS": "report_bugs=0:exitcode=0:log_path=other"}):
            env = parallel.environment(Path("out"))
        self.assertEqual(env["ASAN_OPTIONS"], "halt_on_error=1:detect_leaks=0")
        self.assertEqual(env["UBSAN_OPTIONS"], "halt_on_error=1")
        self.assertIn("halt_on_error=1:exitcode=86", env["TSAN_OPTIONS"])
        self.assertNotIn("report_bugs", env["TSAN_OPTIONS"])

    def test_missing_or_overridden_instrumentation_flags(self):
        folder = Path("tmp")
        argv = ["clang", *parallel.flags("thread"), "tests/parallel_runtime.c", "-o", "tmp/thread-runtime"]
        parallel.check_command(argv, "clang", folder, "thread", "runtime")
        for changed in (argv + ["-fno-sanitize=all"], argv[:2] + argv[3:],
                        [x for x in argv if x != "-fsanitize=thread"]):
            with self.assertRaises(ValueError):
                parallel.check_command(changed, "clang", folder, "thread", "runtime")

    def test_partial_generated_coverage_rejected(self):
        ir = "define void @range.worker() {\n}\ndefine void @f() {\n}\n"
        full = ir.replace(" {", " sanitize_thread {")
        parallel.check_ir(ir, full, "thread")
        for changed in (ir, full.replace("sanitize_thread ", "", 1), full.replace("thread", "address")):
            with self.assertRaises(ValueError):
                parallel.check_ir(ir, changed, "thread")

    def test_sanitizer_runtime_linked_without_access_checks(self):
        body = b"0000 <execute>:\n  1: call 8 <__tsan_read8>\n  2: call 9 <__tsan_write8>\n"
        simulator = body.replace(b"execute", b"range.worker")
        self.assertEqual(parallel.check_instrumentation(body, "thread", "runtime"), ["scheduler"])
        parallel.check_instrumentation(body + simulator, "thread", "program")
        for image in (body, simulator, body + simulator.replace(b"__tsan_write8", b"__tsan_func_entry"),
                      body.replace(b"execute", b"unrelated") + simulator):
            with self.assertRaises(ValueError):
                parallel.check_instrumentation(image, "thread", "program")
