"""Build trusted examples or edit a local program without an HTTP service."""

import argparse
import base64
import hashlib
import json
import os
from pathlib import Path
import re
import subprocess
import tempfile

ROOT = Path(__file__).resolve().parents[1]
SITE = ROOT / "site"
DATA = SITE / "playground-data.js"
FHS = ROOT / "bin" / "fhs"
CLANG = os.environ.get("CLANG", "clang")
WASM_LD = os.environ.get("WASM_LD", "wasm-ld")
PROFILES = {
    "optimized": ["-O2"],
    "plain": ["-O0"],
    "bounded": ["-O0", "--recursion-limit=64"],
    "guard": ["-O0", "--recursion-limit=4"],
}
# Only these scalar examples use the tiny browser ABI. Bound even the
# exponential case so no slider position needs an unbounded computation.
EXAMPLES = {
    "fib": ("Fibonacci", 20, 30, ["optimized", "plain", "bounded", "guard"], "bench/fasths/fib.hs"),
    "effects": ("Effect rows", 12, 100000, ["optimized", "plain"], "examples/effects/Rows.hs"),
    "loop": ("Weighted sum", 100, 100000, ["optimized", "plain"], "bench/fasths/loop.hs"),
    "adt": ("Collatz maximum", 1000, 10000, ["optimized", "plain"], "bench/fasths/adt.hs"),
}
IMPORTS = ("fast_rt_init", "fast_rt_read_int", "fast_rt_print_int",
           "fast_rt_flush", "fast_rt_panic")


def digest(data):
    return hashlib.sha256(data).hexdigest()


def command(args, directory, **options):
    return subprocess.run(args, cwd=directory,
                          env=dict(os.environ, FASTHS_DIR=str(ROOT), LC_ALL="C"),
                          capture_output=True, text=True, timeout=45, **options)


def output(args, directory):
    result = command(args, directory)
    if result.returncode:
        raise RuntimeError(f"{args[0]} failed: {result.stderr or result.stdout}")
    return result.stdout.strip()


def module(ir):
    # Never expose a general import resolver. Anything beyond the integer
    # I/O and panic shims must fail at link time.
    path = ir.parent
    allowed = path / "imports.txt"
    allowed.write_text("\n".join(IMPORTS) + "\n", encoding="ascii")
    output([CLANG, "--target=wasm32-unknown-unknown", "-Wno-override-module",
            "-O2", "-c", ir.name, "-o", "sample.o"], path)
    output([WASM_LD, "--no-entry", "--export=fast_main", "--strip-all",
            "--allow-undefined-file=imports.txt", "sample.o", "-o", "sample.wasm"], path)
    return base64.b64encode((path / "sample.wasm").read_bytes()).decode("ascii")


def assembly(path):
    listing = output(["objdump", "-d", "-M", "intel", "--no-show-raw-insn", path.name],
                     path.parent)
    blocks = [block for block in listing.split("\n\n")
              if re.match(r"^[a-f0-9]+ <(?:fast_main|fh[0-9]+_.*)>:", block)]
    if not any("<fast_main>:" in block for block in blocks):
        raise ValueError("fast_main missing from the linked image")
    return "\n\n".join(blocks)


def checked_build(source, profile, directory):
    """The proof and the disassembly belong solely to the linked Linux binary."""
    filename = source.name
    program = directory / "sample"
    ir = directory / "sample.ll"
    if source.parent != directory:
        (directory / filename).write_bytes(source.read_bytes())
    flags = PROFILES[profile]
    result = command([FHS, "--json", *flags, filename, "-o", program.name], directory)
    if result.returncode not in (0, 2) or not result.stdout.startswith("{"):
        raise RuntimeError(result.stderr or result.stdout)
    report = json.loads(result.stdout)
    stack = report["native_stack"]
    if (stack["platform"] != "linux-x64" or report["source_sha256"] != digest(source.read_bytes())
            or report["ir_sha256"] != digest(ir.read_bytes())):
        raise ValueError("expected a Linux x86-64 report for the recorded source and IR")
    # Preserve the native report apart from the temporary absolute output path.
    report.pop("output", None)
    record = {"flags": flags, "report": report, "ir": ir.read_text(encoding="utf-8")}
    if result.returncode:
        if (report["status"] != "unsupported" or report.get("property") != "native_stack"
                or report["binary_written"] or program.exists()
                or "recursive native call grows the stack" not in report["reason"]):
            raise ValueError(report.get("reason", "unexpected verification failure"))
        return record
    if (not report["binary_written"] or report["status"] != "proven"
            or stack["status"] != "proven" or stack["entries"]["fast_main"]["status"] != "proven"
            or report["binary_sha256"] != stack["candidate_sha256"]
            or digest(program.read_bytes()) != report["binary_sha256"]):
        raise ValueError("native stack report did not match the published image")
    record["assembly"] = assembly(program)
    record["wasm"] = module(ir)
    return record


def missing_console(source):
    """Record a type error for the same program with an empty effect row."""
    text = source.read_text(encoding="utf-8")
    signature = "main :: Effect [Console] ()"
    if text.count(signature) != 1:
        raise ValueError(f"expected one console entry point in {source.name}")
    with tempfile.TemporaryDirectory() as tmp:
        path = Path(tmp) / source.name
        path.write_text(text.replace(signature, "main :: Effect [] ()"), encoding="utf-8")
        result = command([FHS, "-O2", "-S", path.name, "-o", "rejected.ll"], path.parent)
        error = result.stderr.strip()
        if (result.returncode != 1 or (path.parent / "rejected.ll").exists()
                or not error.startswith(path.name + ":")
                or "effect mismatch: Effect [Console] is not a subset of Effect []" not in error):
            raise ValueError(f"expected a missing Console diagnostic for {source.name}: {error}")
        return error


def build():
    cases = {}
    for name, (title, initial, maximum, profiles, path) in EXAMPLES.items():
        source = ROOT / path
        builds = {}
        for profile in profiles:
            with tempfile.TemporaryDirectory() as tmp:
                builds[profile] = checked_build(source, profile, Path(tmp))
                expected_refusal = (name, profile) == ("fib", "plain")
                if ("wasm" not in builds[profile]) != expected_refusal:
                    raise ValueError(f"unexpected verifier decision for {name} {profile}")
        cases[name] = dict(title=title, initial=initial, maximum=maximum, builds=builds,
                           path=path, source=source.read_text(encoding="utf-8"),
                           missingConsole=missing_console(source))
    return dict(compiler=output([FHS, "--version"], ROOT),
                linker=output([WASM_LD, "--version"], ROOT).splitlines()[0], cases=cases)


def javascript(bundle):
    # Also safe when embedded in the single-file version.
    data = json.dumps(bundle, ensure_ascii=True, indent=2).replace("<", "\\u003c")
    return "// Generated by tools/playground.py\nconst PLAYGROUND = " + data + ";\n"


def standalone(destination):
    page = (SITE / "playground.html").read_text(encoding="utf-8")
    page = re.sub(r'((?:href|src)="playground(?:-data)?\.(?:css|js))\?v=\d+"', r'\1"', page)
    # A single-file export has no adjacent homepage.
    page = page.replace('href="index.html"', 'href="https://fasths-lang.github.io/FastHs/"')
    css = (SITE / "playground.css").read_text(encoding="utf-8")
    page = page.replace('<link rel="stylesheet" href="playground.css">', f"<style>{css}</style>")
    logo = base64.b64encode((SITE / "mark.svg").read_bytes()).decode("ascii")
    page = page.replace('"mark.svg"', f'"data:image/svg+xml;base64,{logo}"')
    for script in (DATA, SITE / "playground.js"):
        js = script.read_text(encoding="utf-8")
        if "</script" in js.lower():
            raise ValueError("unsafe script for inline use")
        page = page.replace(f'<script src="{script.name}"></script>', f"<script>{js}</script>")
    destination.write_text(page, encoding="utf-8")


def local_build(text, profile):
    """For the developer's own trusted source only. Never run a submitted ELF."""
    if profile not in PROFILES or not isinstance(text, str) or len(text.encode()) > 16384:
        raise ValueError("Choose a supported build and a source file up to 16 KiB.")
    if re.search(r"\b(import|foreign|primitive)\b|#|\{-|[\x00]", text):
        raise ValueError("Use a single integer program without imports, directives or FFI.")
    with tempfile.TemporaryDirectory() as tmp:
        path = Path(tmp)
        source = path / "Example.hs"
        source.write_text(text, encoding="utf-8")
        return checked_build(source, profile, path)


def attach_editor(page):
    # Use a private browser pipe. Only the bundled local main frame can
    # request a build. A linked document must never inherit compiler access.
    url = (SITE / "playground.html").as_uri()

    def compile_request(sender, text, profile):
        if (sender["frame"] != page.main_frame or page.url.split("#")[0] != url):
            return {"error": "Only the local playground can compile."}
        try:
            return {"build": local_build(text, profile)}
        except (KeyError, ValueError, OSError, RuntimeError, subprocess.TimeoutExpired) as exc:
            return {"error": str(exc)[:2000]}

    page.expose_binding("compileLocalExample", compile_request)
    page.goto(url)


def editor():
    from playwright.sync_api import sync_playwright
    with sync_playwright() as driver:
        browser = driver.chromium.launch(headless=False, executable_path=os.environ.get("CHROME"))
        page = browser.new_page()
        attach_editor(page)
        print("Local editor ready. Close the window to exit.")
        page.wait_for_event("close", timeout=0)
        browser.close()


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    mode = parser.add_mutually_exclusive_group()
    mode.add_argument("--check", action="store_true", help="compare a fresh build byte for byte")
    mode.add_argument("--standalone", type=Path, help="pack the existing site into one offline HTML file")
    mode.add_argument("--edit", action="store_true", help="open a local editor for trusted source")
    args = parser.parse_args()
    if args.edit:
        editor()
    elif args.standalone:
        standalone(args.standalone)
    else:
        content = javascript(build())
        if args.check:
            if DATA.read_text(encoding="utf-8") != content:
                raise SystemExit("snapshot differs, compare toolchain versions and rebuild")
        else:
            DATA.write_text(content, encoding="utf-8")
