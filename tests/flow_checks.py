"""Independent deterministic numerical checks for Numeric.Schur and Numeric.Sparse."""
import os
from pathlib import Path
import subprocess
import tempfile

import numpy as np
from scipy import linalg, sparse
from scipy.optimize import linear_sum_assignment
from scipy.sparse.linalg import spsolve

ROOT = Path(__file__).resolve().parents[1]


def matrices(rng):
    for n in (1, 2, 3, 4, 6, 9, 12, 16, 24, 32):
        for _ in range(6):
            yield rng.normal(size=(n, n))
        a = rng.normal(size=(n, n))
        yield a + a.T
        yield np.triu(a)
        yield np.roll(np.eye(n), 1, axis=0)
    for scale in (1e-200, 1e200):
        yield scale * rng.normal(size=(8, 8))
        yield scale * np.array([[1., 5.], [-1., -1.]])
    yield np.zeros((4, 4))
    yield np.array([[1., 1.], [-1e-20, 1.]])
    yield np.array([[0., 1.], [1e-24, 0.]])
    yield np.array([[1., 0.], [2., 1.]])
    yield linalg.block_diag(rng.normal(size=(6, 6)), [[1., 1.], [-4., 1.]], rng.normal(size=(4, 4)))
    # Odd tails and larger dense matrices with a separate seed, so the
    # original regression corpus stays unchanged.
    extra = np.random.default_rng(702463)
    for n in (5, 11, 17, 23, 33, 47, 64, 81, 96):
        yield extra.normal(size=(n, n))
        yield np.triu(extra.normal(size=(n, n)), -1)


def check_dense(a, data):
    n = len(a)
    u, h, q, t = data[:4*n*n].reshape(4, n, n)
    z = data[4*n*n:].reshape(n, 2)
    vals = z[:, 0] + 1j*z[:, 1]
    scale = np.max(np.abs(a)) or 1.
    worst = 0.
    for vectors, form in ((u, h), (q, t)):
        assert np.count_nonzero(np.tril(form, -2)) == 0
        orth = np.max(np.abs(vectors.T @ vectors - np.eye(n)))
        error = np.max(np.abs(a/scale - vectors @ (form/scale) @ vectors.T))
        worst = max(worst, orth, error)
        assert worst < 3e-12, (n, orth, error)
    sub = np.diag(t, -1)
    assert not np.any((sub[1:] != 0) & (sub[:-1] != 0))
    for i in np.flatnonzero(sub):
        assert t[i, i] == t[i+1, i+1] and np.sign(t[i, i+1]) != np.sign(sub[i])
    ref = linalg.eigvals(a/scale)
    dist = np.abs(vals[:, None]/scale-ref)
    match = linear_sum_assignment(dist)
    assert np.max(dist[match]) < 2e-10, (n, vals/scale, ref)
    # The spectrum-only API and the full Schur path have distinct
    # implementations. Verify both, allowing arbitrary ordering.
    delta = np.abs(linalg.eigvals(t/scale)[:, None]-ref)
    schur_err = np.max(delta[linear_sum_assignment(delta)])
    assert schur_err < 2e-10, (n, schur_err)
    if n == 2 and a[1, 0] == -1e-20:
        np.testing.assert_allclose(abs(vals.imag), 1e-10, rtol=1e-13)
    if n == 2 and a[1, 0] == 1e-24:
        np.testing.assert_allclose(abs(vals.real), 1e-12, rtol=1e-13)
    return worst, max(schur_err, np.max(dist[match]))


def systems(rng):
    for n in (2, 3, 31, 128):
        diag = 3+rng.random(n)
        lower = rng.uniform(-1, 1, n-1)
        for mode in (0, 1):
            upper = lower if not mode else rng.uniform(-1, 1, n-1)
            yield mode, sparse.diags((lower, diag, upper), (-1, 0, 1), format="csr"), rng.normal(size=n)
    for n in (1, 2, 4, 7, 13, 25, 48, 80, 128):
        for d in (.025, .095, .25):
            v = sparse.random(n, n, density=d, format="csr", random_state=rng,
                              data_rvs=rng.standard_normal)
            for mode, a in enumerate((v+v.T, v)):
                a = a + sparse.diags(1.5+abs(a).toarray().sum(axis=1))
                a.sort_indices()
                yield mode, a, rng.normal(size=n)
    for w in (3, 5, 8, 11, 15):
        row = sparse.diags((-1., 2.5, -1.), (-1, 0, 1), shape=(w, w))
        a = sparse.kronsum(row, row, format="csr")
        # Permuting the grid destroys regular bands and can disconnect a prefix.
        for p in (np.arange(w*w), rng.permutation(w*w)):
            permuted = a[p, :][:, p].tocsr()
            permuted.sort_indices()
            yield 0, permuted, rng.normal(size=w*w)


def fill(a):
    # Independent graph elimination, adding cliques in natural order.
    g = a.toarray() != 0
    count = len(g)
    for i in range(len(g)):
        adj = np.flatnonzero(g[i, i+1:])+i+1
        count += len(adj)
        g[np.ix_(adj, adj)] = True
    return count


def check(exe, opt):
    rng = np.random.default_rng(64027)
    dense = list(matrices(rng))
    fields = [len(dense)]
    for a in dense:
        fields.extend([len(a), *a.flat])
    cases = list(systems(rng))
    fields.append(len(cases))
    for mode, a, b in cases:
        fields.extend([mode, len(b), a.nnz, *a.indptr, *a.indices, *a.data, *b])
    result = subprocess.run([exe], input=" ".join(map(str, fields))+"\n",
                            text=True, stdout=subprocess.PIPE, check=True, timeout=120)
    data = np.fromstring(result.stdout, sep="\n")
    assert np.isfinite(data).all()
    errs = []
    for a in dense:
        need = 4*a.size + 2*len(a)
        errs.append(check_dense(a, data[:need]))
        data = data[need:]
    residuals = []
    for mode, a, b in cases:
        if mode == 0:
            assert data[0] == fill(a), (len(b), data[0], fill(a))
            data = data[1:]
        for rhs in ([b] if mode else [b, b[::-1], b, b]):
            sol = data[:len(b)]
            np.testing.assert_allclose(sol, spsolve(a, rhs), rtol=2e-10, atol=1e-10)
            residuals.append(np.linalg.norm(a@sol-rhs))
            data = data[len(b):]
    assert not data.size and max(residuals) < 1.01e-10
    print(f"{opt} {len(cases)} sparse cases, {len(residuals)} solves, max residual {max(residuals):.3g}")
    backward, eig = np.max(errs, axis=0)
    print(f"{opt} {len(dense)} real Schur/Hessenberg cases, max scaled reconstruction "
          f"or orthogonality {backward:.3g}, matched spectrum {eig:.3g}", flush=True)


def audio(directory, opt):
    binary = directory/"mix"
    subprocess.run([ROOT/"bin/fhs", opt, "--recursion-limit=1024", ROOT/"examples/flow/Mix.hs",
                    "-o", binary], cwd=ROOT, check=True, timeout=90)
    first, second = directory/"a.pcm", directory/"b.pcm"
    rng = np.random.default_rng(377)
    for count in (0, 1, 32767, 32768, 32769, 65536, 32*32768+17):
        x, y = rng.integers(-32768, 32768, size=(2, count), dtype="<i2")
        first.write_bytes(x.tobytes())
        second.write_bytes(y.tobytes())
        expect = np.clip(x.astype(np.int32)+y, -32768, 32767).astype("<i2").tobytes()
        assert subprocess.check_output([binary, first, second], timeout=15) == expect
    for a, b in ((b"x", b"y"), (b"aa", b"bbbb")):
        first.write_bytes(a)
        second.write_bytes(b)
        run = subprocess.run([binary, first, second], capture_output=True, timeout=15)
        assert run.returncode == 1 and not run.stdout and b"equal, even" in run.stderr
    print(f"{opt} streamed PCM16LE, 7 byte comparisons and 2 rejected inputs")


if __name__ == "__main__":
    with tempfile.TemporaryDirectory() as d:
        for level in ("-O0", "-O2"):
            binary = Path(d)/"ref"
            subprocess.run([ROOT/"bin/fhs", level, "--recursion-limit=2048",
                            ROOT/"tests/flow_reference.hs", "-o", binary], cwd=ROOT,
                           check=True, timeout=120)
            check(binary, level)
            # Exercise the portable algorithms on exactly the same inputs.
            # This additional test image uses the verified program IR and
            # a runtime built without the SIMD entry points.
            scalar = Path(d)/("scalar.exe" if os.name == "nt" else "scalar")
            link = (["-fms-runtime-lib=dll", "-Wl,/nodefaultlib:libcmt", "-Wl,/STACK:268435456"]
                    if os.name == "nt" else ["-lm"])
            subprocess.run([os.getenv("CLANG", "clang"), level, "-Wno-override-module",
                            "-fno-builtin", "-DFASTHS_SIMD_SCALAR", "-DFASTHS_SHA2_SCALAR",
                            binary.with_suffix(".ll"), ROOT/"rt/fastrt.c", *link, "-o", scalar],
                           cwd=ROOT, check=True, timeout=90)
            check(scalar, level + " portable")
            audio(Path(d), level)
