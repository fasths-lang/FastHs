"""Test a private package repository and the FastHs/R transport, without network."""
import argparse
import os
from pathlib import Path
import subprocess
import sys
import tempfile
import xml.etree.ElementTree as ET

ROOT = Path(__file__).resolve().parents[1]
CLI = ROOT/"tools/cran/cran.py"

# Build two tiny, pure-R source packages in a temporary file:// repository.
REPO = """
args <- commandArgs(TRUE)
folder <- args[1]
bundle <- function(name, version, imports, code) {
    dir.create(file.path(name, "R"), recursive = TRUE, showWarnings = FALSE)
    writeLines(c(paste("Package:", name), paste("Version:", version), "Title: Local Test",
                 "Description: Local installation test.", "Author: Test Author",
                 "Maintainer: Test Author <test@example.org>", "License: MIT", imports),
               file.path(name, "DESCRIPTION"))
    writeLines("export(value)", file.path(name, "NAMESPACE"))
    writeLines(code, file.path(name, "R", "value.R"))
    tar(file.path(folder, paste0(name, "_", version, ".tar.gz")), name,
        compression = "gzip", tar = "internal")
}
bundle("fhsDep", "1.0", character(), "value <- function() 41")
bundle("fhsTest", args[2], "Imports: fhsDep", "value <- function() fhsDep::value()+1")
tools::write_PACKAGES(folder, type="source")
"""


def main():
    ap = argparse.ArgumentParser()
    ap.add_argument("--rscript", default="Rscript")
    ap.add_argument("--ggplot2", action="store_true", help="also run the CRAN plotting example")
    ap.add_argument("--lib", type=Path, default=ROOT/"build/cran-library",
                    help="R library containing jsonlite (run tools/cran/cran.py init once)")
    args = ap.parse_args()
    r = str(Path(args.rscript).resolve()) if Path(args.rscript).is_file() else args.rscript
    with tempfile.TemporaryDirectory() as temp:
        tmp = Path(temp)
        repo = tmp/"repo"
        folder = repo/"src/contrib"
        folder.mkdir(parents=True)
        setup = tmp/"setup.R"
        setup.write_text(REPO, encoding="ascii")
        script = tmp/"use.R"
        script.write_text("stopifnot(fhsTest::value()==42,commandArgs(TRUE)[1]=='arg')\n", encoding="ascii")

        def make(version):
            subprocess.run([r, "--vanilla", setup, folder, version], cwd=tmp, check=True)

        def cli(*commands, lib="lib one", fail=False, repository=repo.as_uri()):
            p = subprocess.run([sys.executable, CLI, "--rscript", r, "--lib", lib,
                                "--type", "source", "--repo", repository, *commands],
                               cwd=tmp, capture_output=True, timeout=120)
            if bool(p.returncode) != fail:
                raise AssertionError((commands, p.returncode, p.stdout, p.stderr))
            return p

        make("1.0")
        assert b"fhsTest\t1.0" in cli("search", "FHStest").stdout
        assert b"fhsDep" in cli("deps", "fhsTest").stdout
        cli("install", "fhsTest")
        assert b"fhsDep\t1.0" in cli("installed").stdout
        cli("script", script, "arg")
        cli("lock", "packages.lock")
        cli("snapshot", "mirror")
        cli("snapshot", "mirror", fail=True)
        cli("check", "packages.lock", lib="copy", fail=True)
        cli("restore", "packages.lock", lib="copy")
        cli("check", "packages.lock", lib="copy")
        cli("script", script, "arg", lib="copy")
        cli("update")
        make("2.0")
        cli("update")
        assert b"fhsTest\t2.0" in cli("installed").stdout
        cli("check", "packages.lock", fail=True)
        cli("restore", "packages.lock", lib="empty", fail=True)
        cli("restore", "mirror/packages.lock", lib="empty", repository="mirror")
        cli("check", "packages.lock", lib="empty")
        cli("script", script, "arg", lib="empty")
        cli("install", "missingPackage", fail=True)
        print("dependency installation, script, lock, restore, version drift and update passed")

        exe = tmp/("probe.exe" if os.name == "nt" else "probe")
        for opt in ["-O0", "-O2"]:
            subprocess.run([ROOT/"bin/fhs", opt, "--recursion-limit=4096",
                            ROOT/"tests/stats_cran.hs", "-o", exe], cwd=ROOT, check=True,
                           env=dict(os.environ, FASTHS_DIR=str(ROOT)))
            svg = tmp/"cran.svg"
            svg.unlink(missing_ok=True)
            p = cli("run", "--", exe, lib=args.lib.resolve())
            assert p.stdout.split() == [b"1"]*6 and b"package diagnostic" in p.stderr, p
            doc = ET.parse(svg).getroot()
            assert doc.tag.endswith("}svg") and doc.findall(".//{*}path")
            print(opt, "FastHs CRAN client, UTF-8, model, handles, errors and plot passed")
        if args.ggplot2:
            subprocess.run([ROOT/"bin/fhs", "-O2", "--recursion-limit=4096",
                            ROOT/"examples/numeric/CRAN.hs", "-o", exe], cwd=ROOT, check=True,
                           env=dict(os.environ, FASTHS_DIR=str(ROOT)))
            p = cli("run", "--", exe, lib=args.lib.resolve())
            assert p.stdout.split() == [b"7.4", b"poisson.svg"], p
            doc = ET.parse(tmp/"poisson.svg").getroot()
            paths = doc.findall(".//{*}path")
            # Check both layers, since axes and titles alone also make valid SVG.
            def painted(node, color):
                return color in " ".join(node.attrib.values()).replace(" ", "")

            points = [t for t in paths if painted(t, "rgb(10.5882")]
            lines = [t for t in paths if painted(t, "rgb(85.098")]
            assert len(points) == 10 and len(lines) == 1
            assert lines[0].attrib["d"].count("L") == 9
            print("matrixStats, RColorBrewer, ggplot2 points and GLM line passed")


if __name__ == "__main__":
    main()
