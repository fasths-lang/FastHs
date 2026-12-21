"""Independent pixel-centre reference and shared-edge/clip tests."""
import ctypes as ct
import math
import random
import struct


def check(path):
    raster = ct.CDLL(str(path)).hs3_raster
    raster.argtypes, raster.restype = [ct.c_int64]*7, ct.c_int64
    w, h, f = 48, 40, 32
    Pixel = ct.c_uint32
    def word(k):
        return struct.unpack("=d", struct.pack("=Q", k))[0]

    def run(tris, near=.5, far=8, focal=f, valid=True):
        n = w*h
        data = (ct.c_double*max(1, 10*len(tris)))()
        for i, (points, k) in enumerate(tris):
            data[10*i:10*i+10] = [*[v for p in points for v in p], word(k)]
        cfg = (ct.c_double*4)(focal, near, far, word(0))
        z = (ct.c_double*(n+2))()
        pix = (Pixel*(n+4))()
        z[0] = z[-1] = pix[0] = pix[1] = pix[-2] = pix[-1] = 991
        ok = raster(ct.addressof(data), len(tris), ct.addressof(cfg), ct.addressof(z)+8,
                    ct.addressof(pix)+8, w, h)
        assert bool(ok) == valid
        assert z[0] == z[-1] == pix[0] == pix[1] == pix[-2] == pix[-1] == 991
        return pix[2:-2], z[1:-1]

    def p(x, y, z=1):
        return ((x-w/2)*z/f, (h/2-y)*z/f, z)

    a, b, c, d = p(0, 0), p(w, 0), p(w, h), p(0, h)
    pair = [([a, b, c], 5), ([a, c, d], 7)]
    assert run(pair) == run(pair[::-1]) == run([(tri[::-1], k) for tri, k in pair])
    assert set(run(pair)[0]) == {5, 7}
    assert not any(run([([a, b, b], 5)])[0])
    assert not any(run([([p(5, 5, 9), p(20, 5, 10), p(5, 20, 20)], 7)])[0])
    run(pair, near=0, valid=False)
    run(pair, far=math.nan, valid=False)
    run(pair, focal=math.inf, valid=False)
    run([([(math.inf, 0, 1), b, c], 7)], valid=False)
    # Test interpolation and clipping using a ray-plane intersection in
    # camera space, independent of the renderer's polygon clipping algorithm.
    rng = random.Random(314159)
    tested = 0
    def sub(a, b):
        return [x-y for x, y in zip(a, b)]
    def cross(a, b):
        return [a[i-2]*b[i-1]-a[i-1]*b[i-2] for i in range(3)]
    def dot(a, b):
        return sum(x*y for x, y in zip(a, b))
    for _ in range(40):
        tri = [(rng.uniform(-4, 4), rng.uniform(-3, 3), rng.uniform(-1, 10)) for i in range(3)]
        a, b, c = tri
        u, v = sub(b, a), sub(c, a)
        pix, zbuf = run([(tri, 0xFFA12E21)])
        for j in range(0, h, 2):
            for i in range(0, w, 2):
                ray = p(i+.5, j+.5)
                s = [-x for x in a]
                det = dot(u, cross(ray, v))
                if abs(det) < .1:
                    continue
                x = dot(s, cross(ray, v))/det
                y = dot(ray, cross(s, u))/det
                depth = dot(v, cross(s, u))/det
                # Skip the small ambiguity band at pixel-centre boundaries.
                if min(abs(x), abs(y), abs(1-x-y), abs(depth-.5), abs(depth-8)) < .002:
                    continue
                hit = min(x, y, 1-x-y) > 0 and .5 < depth < 8
                k = j*w+i
                assert bool(pix[k]) == hit, (i, j, tri, x, y, depth)
                if hit:
                    assert abs(zbuf[k]*depth-1) < 1e-8
                    tested += 1
    assert tested > 1000
    print(tested, "independent ray hits, coverage, depth, six-plane clipping and canaries passed")
