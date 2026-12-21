"""Bridge to invoke the FastHs compiler for IR generation, and MIR dumps."""

import os
from pathlib import Path
import subprocess
import tempfile

ROOT = Path(__file__).resolve().parents[2]
EXT = ".exe" if os.name == "nt" else ""
FHS = Path(os.environ.get("FHS", ROOT / "bin" / ("fhs" + EXT))).resolve()


def compile_ir(source_text: str, *, flags=("-O0",), name="Module", extra_include=None,
               dump_mir=False, timeout=120):
    """Compile each input afresh. Modification times cannot identify a dependency closure."""
    with tempfile.TemporaryDirectory(prefix="fhs-z3-") as tmp:
        src_path = Path(tmp) / f"{name}.hs"
        src_path.write_text(source_text, encoding="utf-8")
        # FastHs embeds source paths in pattern failure messages. Pass a
        # stable file name while retaining an isolated directory for each run.
        includes = [ROOT / inc for inc in (extra_include or ())]
        return compile_file_ir(Path(src_path.name), flags=flags, extra_include=includes,
                               dump_mir=dump_mir, timeout=timeout, cwd=tmp)


def compile_file_ir(src_path: Path, *, flags=("-O0",), extra_include=None,
                    dump_mir=False, timeout=180, cwd=ROOT):
    """Compile an existing FastHs file with -S to LLVM IR."""
    flag_list = list(flags)
    if extra_include:
        for inc in extra_include:
            flag_list.append(f"-i{inc}")
    if dump_mir and "--dump-mir" not in flag_list:
        flag_list.append("--dump-mir")
    with tempfile.TemporaryDirectory(prefix="fhs-z3-file-") as tmp:
        ll_path = Path(tmp) / (src_path.stem + ".ll")
        cmd = [str(FHS), "-S", *flag_list, str(src_path), "-o", str(ll_path)]
        env = dict(os.environ, FASTHS_DIR=str(ROOT))
        proc = subprocess.run(cmd, env=env, cwd=cwd, capture_output=True, timeout=timeout)
        if proc.returncode != 0:
            err = proc.stderr.decode("utf-8", errors="replace")
            raise RuntimeError(f"fhs compile {src_path} failed (rc={proc.returncode}):\n{err}")
        ir_text = ll_path.read_text(encoding="utf-8")
        mir_text = proc.stdout.decode("utf-8", errors="replace") if dump_mir else ""
        return ir_text, mir_text
