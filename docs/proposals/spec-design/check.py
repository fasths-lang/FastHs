"""Reproduce the proposal's observations with a local FastHs compiler."""

import os
from pathlib import Path
import subprocess
import tempfile


HERE = Path(__file__).resolve().parent
ROOT = HERE.parents[2]
FHS = ROOT / "bin" / ("fhs.exe" if os.name == "nt" else "fhs")
INTERFACE = (HERE / "Render.hs").read_text(encoding="utf-8")
FLOW = (HERE / "Delivery.hs").read_text(encoding="utf-8")


def replace_one(text, old, new):
    if text.count(old) != 1:
        raise ValueError(f"Expected one occurrence of {old!r}")
    return text.replace(old, new)


def experiment(directory):
    def check(name, file, option="--repl-check", error=None, contains=()):
        result = subprocess.run(
            [str(FHS), option, file], cwd=directory,
            env=dict(os.environ, FASTHS_DIR=str(ROOT)), timeout=30,
            stdout=subprocess.PIPE, stderr=subprocess.STDOUT, encoding="utf-8",
            errors="replace",
        )
        expected = 0 if error is None else 1
        needles = contains if error is None else (*contains, error)
        if result.returncode != expected or any(s not in result.stdout for s in needles):
            raise AssertionError(f"{name} returned {result.returncode}\n{result.stdout}")
        print(f"PASS  {name}  ({'accepted' if error is None else 'rejected'})")

    def write(file, text):
        (directory / file).write_text(text, encoding="utf-8")

    bypass = replace_one(FLOW, "toneMap clean", "toneMap raw")
    wrong = replace_one(FLOW, "toneMap clean", "toneMap aux")
    write("Render.hs", INTERFACE)
    write("Delivery.hs", FLOW)
    check("signatures only", "Render.hs")
    check("cross-module wiring", "Delivery.hs")
    check("public interface", "Delivery.hs", "--repl-browse=Render",
          contains=("trace :: Render.Scene -> Render.Camera -> Render.Linear",
                    "guides :: Render.Scene -> Render.Guides",
                    "denoise :: Render.Linear -> Render.Guides -> Render.Linear",
                    "toneMap :: Render.Linear -> Render.Frame"))
    write("Delivery.hs", bypass)
    check("same-type bypass", "Delivery.hs")
    write("Delivery.hs", wrong)
    check("wrong image input", "Delivery.hs", error="type inference failed",
          contains=("Render.Linear", "Render.Guides"))

    # A domain distinction can turn a review decision into a type error.
    staged = INTERFACE.replace("Linear", "Raw")
    staged = replace_one(staged, "Scene, Camera, Raw,", "Scene, Camera, Raw, Clean,")
    staged = replace_one(staged, "data Raw", "data Raw\ndata Clean")
    staged = replace_one(staged, "Raw -> Guides -> Raw", "Raw -> Guides -> Clean")
    staged = replace_one(staged, "Raw -> Frame", "Clean -> Frame")
    write("Render.hs", staged)
    write("Delivery.hs", FLOW)
    check("distinct stages", "Delivery.hs")
    write("Delivery.hs", bypass)
    check("raw where clean is required", "Delivery.hs", error="type inference failed",
          contains=("Render.Raw", "Render.Clean"))

    # A valid constructor is no evidence that an algorithm improved the image.
    identity = replace_one(staged, "data Raw", "data Raw = Raw Int")
    identity = replace_one(identity, "data Clean", "data Clean = Clean Int")
    write("Render.hs", identity + "\ndenoise (Raw x) _ = Clean x\n")
    write("Delivery.hs", FLOW)
    check("type-correct no-op denoiser", "Delivery.hs")

    output = """module Output where
import Render
save :: Frame -> Effect [FileSystem] ()
deliver :: Frame -> Effect [FileSystem] ()
deliver frame = save frame
"""
    write("Output.hs", output)
    check("declared file effect", "Output.hs")
    write("Output.hs", replace_one(output, "deliver :: Frame -> Effect [FileSystem]",
                                   "deliver :: Frame -> Effect [Console]"))
    check("file effect outside budget", "Output.hs", error="effect mismatch",
          contains=("FileSystem", "Console"))

    write("Main.hs", """module Main where
render :: Int -> Int
main :: IO ()
main = printInt (render 2)
""")
    check("entry with a missing body", "Main.hs")
    check("IR needs a reachable body", "Main.hs", "-S",
          error="missing definition for global: Main.render")


if __name__ == "__main__":
    with tempfile.TemporaryDirectory(prefix="fhs-design-") as folder:
        experiment(Path(folder))
