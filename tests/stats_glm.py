"""Check weighted GLMs and ordinary normal lists against R stats."""
import argparse
import math
import os
from pathlib import Path
import random
import subprocess
import tempfile

ROOT = Path(__file__).resolve().parents[1]
FAMILIES = ["gaussian", "binomial", "poisson", "Gamma", "inverse.gaussian",
            "quasibinomial", "quasipoisson"]
LINKS = ["identity", "log", "logit", "probit", "cloglog", "cauchit", "inverse", "1/mu^2", "sqrt"]
COMBINATIONS = [[0, 1, 6], [1, 2, 3, 4, 5], [0, 1, 8], [0, 1, 6], [0, 1, 6, 7],
                [1, 2, 3, 4, 5], [0, 1, 8]]

ORACLE = """
emit <- function(x) cat(sprintf("%.17g\\n",x),sep="")
check <- function(family, a, b, y, w, off, fixed) {
  g <- glm(y ~ a+b+offset(off), weights=w, family=family,
           control=glm.control(epsilon=1e-12,maxit=80))
  stopifnot(g$converged, g$rank==3)
  new <- data.frame(a=c(-.2,.35),b=c(.5,-.75),off=c(-.01,.03))
  phi <- if (fixed) 1 else sum(residuals(g,"pearson")^2)/df.residual(g)
  emit(c(coef(g),sqrt(diag(vcov(g, dispersion=phi))),deviance(g),df.residual(g),phi,
         fitted(g),g$linear.predictors,predict(g,new,type="response"),predict(g,new)))
}
"""


def cases():
    rng = random.Random(921)
    cases, labels, source = [], [], [ORACLE]
    for i, links in enumerate(COMBINATIONS):
        for j in links:
            for n in [37, 127]:
                a, b = [[rng.uniform(-1, 1) for _ in range(n)] for _ in range(2)]
                off = [rng.uniform(-0.03, 0.03) for _ in a]
                w = [rng.randrange(1, 5) for _ in a]
                w[3] = 0
                if i in [1, 5]:
                    y = [rng.randrange(1, 7)/8 for _ in a]
                    w = [8*t for t in w]
                    if j != 1:
                        y[:2] = [0, 1]
                elif i in [2, 6]:
                    y = [rng.randrange(7) for _ in a]
                else:
                    y = [2+0.21*u-0.14*v+rng.uniform(-.3, .3) for u, v in zip(a, b)]
                args = [a, b, y, w, off]
                cases.append([i, j, n]+sum(args, []))
                vec = ",".join("c("+",".join(map(str, xs))+")" for xs in args)
                name = f'{FAMILIES[i]}("{LINKS[j]}")'
                source.append(f"check({name},{vec},{str(i in [1, 2]).upper()})")
                labels.extend((name, n, k) for k in range(13+2*n))
    source.append("x <- (-4608:4608)/512; emit(c(dnorm(x),pnorm(x)))")
    labels.extend((op, i/512) for op in ["dnorm", "pnorm"] for i in range(-4608, 4609))
    data = "\n".join(map(str, [len(cases)]+sum(cases, [])))+"\n"
    return "\n".join(source), data, labels


def main():
    ap = argparse.ArgumentParser()
    ap.add_argument("--rscript", default="Rscript")
    args = ap.parse_args()
    src, data, labels = cases()
    with tempfile.TemporaryDirectory() as tmp:
        script = Path(tmp)/"check.R"
        script.write_text(src, encoding="ascii")
        reference = subprocess.check_output([args.rscript, "--vanilla", script], text=True,
                                            env=dict(os.environ, LC_ALL="C"))
        want = list(map(float, reference.split()))
        exe = Path(tmp)/("glm.exe" if os.name == "nt" else "glm")
        for opt in ("-O0", "-O2"):
            subprocess.run([ROOT/"bin/fhs", opt, "--recursion-limit=4096",
                            ROOT/"tests/stats_glm.hs", "-o", exe], cwd=ROOT, check=True,
                           env=dict(os.environ, FASTHS_DIR=str(ROOT)))
            result = subprocess.run([exe], input=data, text=True, capture_output=True, timeout=90)
            got = list(map(float, result.stdout.split()))
            if result.returncode or len(want) != len(labels) or len(got) != len(labels):
                raise AssertionError((len(want), len(got), labels[len(got):len(got)+2], result.stderr))
            errors = []
            for key, x, y in zip(labels, want, got):
                rel, ab = (3e-14, 0) if len(key) == 2 else (3e-8, 2e-9)
                if not math.isclose(x, y, rel_tol=rel, abs_tol=ab):
                    errors.append((key, x, y))
            if errors:
                raise AssertionError((len(errors), errors[:8]))
            print(opt, len(labels), "comparisons passed across",
                  sum(map(len, COMBINATIONS))*2, "GLMs and two normal lists")


if __name__ == "__main__":
    main()
