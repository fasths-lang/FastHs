"""Linux independent numerical and media checks. See docs/STUDIO.md."""
import math
import os
from pathlib import Path
import shutil
import subprocess
import tempfile
import wave

import numpy as np
from PIL import Image
from scipy import interpolate, linalg, signal, special

ROOT = Path(__file__).resolve().parents[1]


def compile_program(src, exe, opt):
    subprocess.run([ROOT/"bin/fhs", opt, "--recursion-limit=1024", ROOT/src, "-o", exe],
                   cwd=ROOT, check=True, timeout=120)


def analytic(x, y, a, b):
    s, c = math.sin(x*y), math.cos(x*y)
    z = math.exp(x)/(1+y*y)
    dy = -2*y/(1+y*y)
    dyy = (6*y*y-2)/(1+y*y)**2
    h = np.array([[z-s*y*y, c-s*x*y+dy*z],
                  [c-s*x*y+dy*z, dyy*z-s*x*x]])
    ad = [s+z, y*c+z, x*c+dy*z, *(h @ [a, b]), *h.flat]
    return [*ad, *ad, math.sin(x), math.cos(x),
            special.gammaln(a), special.betaln(a, b), special.gammainc(a, b),
            special.gammaincc(a, b), special.erf(x), special.erfc(y), special.erfinv(x/4)]


def numeric(temp):
    rng = np.random.default_rng(617)
    samples = np.column_stack([rng.uniform(-3, 3, (128, 2)),
                               np.exp(rng.uniform(-4, 6, (128, 2)))])
    fields = [len(samples), *samples.flat]
    expected = [analytic(*row) for row in samples]
    sizes = [2, 3, 4, 5, 7, 8, 13, 25, 32, 63, 64, 97, 256, 509]
    fields.append(len(sizes))
    for n in sizes:
        x = np.cumsum(rng.uniform(.05, 2, n))
        y = rng.normal(size=n)
        u = rng.uniform(x[0], x[-1])
        fields.extend([n, *x, *y, u])
        p = interpolate.PchipInterpolator(x, y)
        s = interpolate.CubicSpline(x, y, bc_type="natural")
        f = np.fft.fft(x+1j*y)
        audio = signal.lfilter(*signal.butter(2, .3), y)
        expected.append([p(u), p(u, 1), s(u), s(u, 1), *audio, *f.real, *f.imag])
    matrices = [rng.normal(size=(n, n)) for n in (1, 2, 3, 4, 5, 8, 10, 16)]
    fields.append(len(matrices))
    for a in matrices:
        fields.extend([len(a), *a.flat])
    data = "\n".join(str(x) for x in fields)+"\n"
    for opt in ("-O0", "-O2"):
        optimizer = temp/"optimize"
        compile_program("examples/studio/Optimize.hs", optimizer, opt)
        values = subprocess.check_output([optimizer], cwd=temp, text=True, timeout=30).split()
        start, gx, gy, x, y, final = map(float, values)
        np.testing.assert_allclose([start, gx, gy], [24.2, -215.6, -88], rtol=1e-13)
        np.testing.assert_allclose([x, y], [1, 1], rtol=1e-6)
        assert 0 <= final < 1e-12
        print(opt, "Rosenbrock objective", start, "->", final)
        exe = temp/"reference"
        compile_program("tests/studio_reference.hs", exe, opt)
        run = subprocess.run([exe], cwd=temp, text=True, input=data, capture_output=True, timeout=120)
        if run.returncode:
            raise RuntimeError((opt, run.stderr, len(run.stdout.split())))
        stream = iter(map(float, run.stdout.split()))

        def take(n):
            return np.array([next(stream) for _ in range(n)])

        def close(got, want):
            assert np.all(np.isfinite(got)) and np.all(np.isfinite(want))
            np.testing.assert_allclose(got, want, rtol=2e-10, atol=2e-10)

        for row in expected:
            close(take(len(row)), row)
        for a in matrices:
            n = len(a)

            def square():
                return take(n*n).reshape(n, n)

            perm = take(n)
            close(np.sort(perm), np.arange(n))
            l, u, q, r = square(), square(), square(), square()
            close(l@u, a[perm.astype(int)])
            close(l, np.tril(l))
            close(np.diag(l), np.ones(n))
            close(u, np.triu(u))
            close(q@r, a)
            close(q.T@q, np.eye(n))
            close(r, np.triu(r))
            w = take(n)
            v = square()
            close(w, np.linalg.eigvalsh(a+a.T))
            close(v.T@v, np.eye(n))
            close(v*w, (a+a.T)@v)
            close(square(), np.linalg.pinv(a))
            close(square(), linalg.expm(a))
        assert next(stream, None) is None
        print(opt, "128 explicit and traced AD, ODE and special-function cases,"
              " 14 FFT/filter/spline sizes, 8 matrices OK")


def media(temp):
    exe = temp/"studio"
    compile_program("examples/studio/Studio.hs", exe, "-O2")
    subprocess.run([exe], cwd=temp, check=True, timeout=90)
    for name in ("wave.png", "derivative.png"):
        with Image.open(temp/name) as im:
            im.verify()
    with Image.open(temp/"derivative.png") as png, Image.open(temp/"derivative.bmp") as bmp:
        assert png.mode == "RGBA" and bmp.mode == "RGB" and png.size == bmp.size == (801, 401)
        np.testing.assert_array_equal(np.asarray(png)[:, :, :3], np.asarray(bmp))
    with wave.open(str(temp/"chord.wav"), "rb") as sound:
        assert sound.getparams()[:4] == (1, 2, 48000, 96000)
        pcm = np.frombuffer(sound.readframes(96000), dtype="<i2")
        idx = np.arange(96000)
        target = sum(np.rint(32767*.25*np.sin(2*np.pi*hz*idx/48000)) for hz in (330, 495))
        target = np.rint(target*np.minimum(1, np.minimum(idx, 95999-idx)/2400))
        np.testing.assert_allclose(pcm, target, rtol=0, atol=1)
    movie = temp/"wave.y4m"
    with movie.open("rb") as f:
        assert f.readline() == b"YUV4MPEG2 W480 H320 F24:1 Ip A1:1 C444 XCOLORRANGE=LIMITED\n"
        assert f.readline() == b"FRAME\n"
        frame = np.frombuffer(f.read(480*320*3), dtype=np.uint8).reshape(3, 320, 480)
    with Image.open(temp/"wave.png") as im:
        r, g, b = np.asarray(im, dtype=np.int32)[:, :, :3].transpose(2, 0, 1)
        want = [16+(66*r+129*g+25*b+128)//256, 128+(-38*r-74*g+112*b+128)//256,
                128+(112*r-94*g-18*b+128)//256]
        np.testing.assert_array_equal(frame, want)
    ffmpeg = os.environ.get("FFMPEG") or shutil.which("ffmpeg")
    if not ffmpeg:
        import imageio_ffmpeg
        ffmpeg = imageio_ffmpeg.get_ffmpeg_exe()
    hashes = subprocess.check_output([ffmpeg, "-nostdin", "-v", "error", "-i", movie, "-f", "framemd5", "-"],
                                     text=True, timeout=45)
    frames = [line.split(",")[-1].strip() for line in hashes.splitlines() if not line.startswith("#")]
    assert len(frames) == len(set(frames)) == 48
    print("PNG CRC, PNG/BMP pixel equality, 96000 PCM16 samples, YUV planes and 48 FFmpeg frames OK")


if __name__ == "__main__":
    if os.name != "nt":
        import resource
        resource.setrlimit(resource.RLIMIT_STACK, (resource.RLIM_INFINITY, resource.RLIM_INFINITY))
    with tempfile.TemporaryDirectory() as directory:
        numeric(Path(directory))
        media(Path(directory))
