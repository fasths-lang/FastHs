"""Differential oracle against an independent installation of R (stats + grDevices)."""
import argparse
from pathlib import Path
import math
import os
import random
import subprocess
import tempfile

ROOT = Path(__file__).resolve().parents[1]
FAMILIES = [
    ("norm", [(-1, 2), (0, 1), (100, 1.5)]), ("lnorm", [(0, 0.75), (-2, 2.25)]), ("unif", [(-2, 5)]),
    ("exp", [(0.3,)]), ("logis", [(2, 0.5)]), ("cauchy", [(1, 2)]),
    ("weibull", [(0.4, 3), (2, 1)]), ("gamma", [(0.35, 2), (12, 1.5), (0.05, 0.1), (100, 2)]),
    ("chisq", [(1,), (12,), (300,)]), ("beta", [(0.7, 4), (2, 3), (18, 0.4), (0.1, 0.1), (135, 245)]),
    ("t", [(1,), (8.5,), (130,), (0.5,), (3000,)]), ("f", [(2, 5), (7, 3), (60, 100)]),
    ("pois", [(0,), (2.7,), (70,), (1000,), (410,)]),
    ("binom", [(20, 0.35), (8, 0.5), (3, 1), (1000, .1), (3, .5), (1, .9)]),
    ("geom", [(0.2,), (0.5,)]), ("nbinom", [(3.5, 0.35), (1.5, .01)]),
    ("hyper", [(12, 18, 11), (150, 120, 100)])]
OPS = ["density", "logDensity", "cdf", "survival", "quantile", "upperQuantile"]
R_SAMPLE = """
sample_check <- function(x,y) {
  ps <- c(0,.01,.1,.15,.25,.3,.5,.75,.875,.9,1)
  test <- function(t) c(t$statistic,t$parameter,t$p.value,t$stderr,t$conf.int)
  fit <- lm(y ~ x)
  info <- summary(fit)
  emit(c(unlist(lapply(1:9,function(i) quantile(x,ps,type=i))),
         boxplot.stats(x)$stats,rank(x),ecdf(x)(y),
         sapply(0:2,function(u) mean(dnorm(u,x,.7))),
         mean(x),var(x),mad(x),IQR(x),cov(x,y),cor(x,y),cor(x,y,method="spearman"),
         coef(fit),info$sigma,info$r.squared,
         info$coefficients[2,3],fit$df.residual,info$coefficients[2,4],
         info$coefficients[2,2],confint(fit)[2,],
         test(t.test(x)),test(t.test(x,y,paired=TRUE,alternative="less",mu=1,conf.level=.9)),
         test(t.test(x,y,alternative="greater")),test(t.test(x,y,var.equal=TRUE,conf.level=.99)),
         unlist(lapply(c("bonferroni","holm","hochberg","BH","BY"),function(m) p.adjust(ps,m)))))
}
"""


def vec(xs):
    return "c(" + ",".join(map(str, xs)) + ")"


def cases():
    rng = random.Random(67263)
    rows, samples, labels = [], [], []
    lines = ['emit <- function(x) cat(sprintf("%.17g\\n",x),sep="")', R_SAMPLE]
    for i, (name, params) in enumerate(FAMILIES):
        for args in params:
            values = [-3, -0.1, 0, 1e-9, 0.2, 0.5, 0.99, 1, 2, 4, 8, 10, 30, 70]
            values.extend(rng.uniform(-1, 3) if i < 12 else rng.randrange(40) for _ in range(12))
            ps = [1e-15, 1e-9, 1e-5, 0.01, 0.1, 0.25, 0.5, 0.75, 0.9, 0.999, 1-1e-10]
            ps.extend(rng.random() for _ in range(len(values)-len(ps)))
            if i >= 12:
                values = list(map(math.floor, values))
            for x, p in zip(values, ps):
                rows.append([i, *args, *([0]*(3-len(args))), x, p])
                labels.extend((name, args, op, x, p) for op in OPS)
            a = ",".join(map(str, args))
            # Evaluate Student quantiles on the smaller tail and reflect.
            # qt() for df < 1 can lose digits on the right via subtraction.
            q = f"q{name}(u,{a}),q{name}(u,{a},lower.tail=FALSE)"
            if name == "t":
                lower = f"sign(0.5-u)*qt(pmin(u,1-u),{a})"
                q = f"{lower},-({lower})"
            lines += [f"x <- {vec(values)}; u <- {vec(ps)}",
                      f"emit(rbind(d{name}(x,{a}),d{name}(x,{a},log=TRUE),"
                      f"p{name}(x,{a}),p{name}(x,{a},lower.tail=FALSE),"
                      f"{q}))"]
    sizes = [5, 6, 7, 8, 10, 16, 20, 33, 127, 128, 129, 513]
    for n in sizes:
        x = [rng.randrange(-25, 26) / 4 for _ in range(n)]
        y = [rng.gauss(0, 2) + t*0.4 for t in x]
        lines.append(f"sample_check({vec(x)},{vec(y)})")
        samples += [n, *x, *y]
        labels.extend(("sample", n, j) for j in range(99+5+2*n+3+7+4+30+55))
    data = [len(rows), len(sizes)]
    data.extend(x for row in rows for x in row)
    return "\n".join(lines), "\n".join(map(str, data+samples))+"\n", labels


def compare(labels, want, got):
    if len(want) != len(labels) or len(got) != len(labels):
        raise AssertionError((len(labels), len(want), len(got)))
    failures = []
    for label, a, b in zip(labels, want, got):
        if label[0] == "hyper" and label[2] in OPS[4:]:
            # Exact integer CDF jumps avoid R's discrete quantile fuzz
            # swallowing very small upper tails.
            m, n, k = label[1]
            num, den = label[4].as_integer_ratio()
            total = math.comb(m+n, k)
            cut = (num if label[2] == "quantile" else den-num)*total
            count = 0
            for j in range(max(0, k-n), min(m, k)+1):
                count += math.comb(m, j)*math.comb(n, k-j)
                if count*den >= cut:
                    a = j
                    break
        if label[0] == "f" and label[1][0] == 2 and label[2] in OPS[4:]:
            # Invert S(x) = (1+2*x/n)^(-n/2) directly. Some R qf versions
            # lose digits through subtraction near zero. Check both results.
            n, p = label[1][1], label[4]
            log_s = math.log1p(-p) if label[2] == "quantile" else math.log(p)
            exact = n/2*math.expm1(-2*log_s/n)
            if not math.isclose(a, exact, rel_tol=2e-9, abs_tol=3e-16):
                raise AssertionError(("R qf", a, exact))
            a = exact
        # Do not let an absolute epsilon mask relative errors in small tails.
        tol = 2e-11 if label[0] == "sample" or label[2] == "logDensity" else 1e-300
        if not math.isclose(a, b, rel_tol=2e-9, abs_tol=tol):
            failures.append((label, a, b))
    if failures:
        raise AssertionError((len(failures), failures[:20]))


def main():
    ap = argparse.ArgumentParser()
    ap.add_argument("--rscript", default="Rscript")
    ap.add_argument("--opt", choices=["0", "2", "both"], default="both")
    args = ap.parse_args()
    src, data, labels = cases()
    with tempfile.TemporaryDirectory() as temp:
        script = Path(temp)/"reference.R"
        script.write_text(src, encoding="ascii")
        result = subprocess.check_output([args.rscript, "--vanilla", script], text=True,
                                         env=dict(os.environ, LC_ALL="C"))
        want = list(map(float, result.split()))
        exe = Path(temp)/("stats.exe" if os.name == "nt" else "stats")
        for opt in ("0", "2") if args.opt == "both" else [args.opt]:
            subprocess.run([ROOT/"bin/fhs", "-O"+opt, "--recursion-limit=4096",
                            ROOT/"tests/stats_reference.hs", "-o", exe], check=True,
                           cwd=ROOT, env=dict(os.environ, FASTHS_DIR=str(ROOT)))
            run = subprocess.run([exe], input=data, text=True, timeout=90, stdout=subprocess.PIPE)
            values = list(map(float, run.stdout.split()))
            if run.returncode:
                raise RuntimeError((len(values), labels[len(values):len(values)+2]))
            compare(labels, want, values)
            print(f"-O{opt}: {len(labels)} comparisons with R passed")


if __name__ == "__main__":
    main()
