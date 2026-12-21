"""Reference checks for the packed native and WebAssembly rigid-body ABI."""
import ctypes as ct
import math
import random

I = ct.c_int64
Row = ct.c_double * 20


def record(x=0, y=0, z=0, half=None, r=.5, angle=0, v=(0, 0, 0), spin=(0, 0, 0),
           mass=1, friction=.6, restitution=0):
    return [int(half is not None), x, y, z, *(half or (r, r, r)), 0, 0,
            math.sin(angle/2), math.cos(angle/2), *v, *spin, mass, friction, restitution]


class World:
    def __init__(self, dll, rows):
        self.dll = dll
        self.n = len(rows)
        self.size = dll.hs3_size(self.n)
        self.memory = ct.create_string_buffer(self.size+16)
        self.ptr = ct.addressof(self.memory)+8
        self.memory[0] = self.memory[-1] = b'X'
        assert not dll.hs3_init(self.ptr, self.size-1, self.n)
        assert dll.hs3_init(self.ptr, self.size, self.n)
        for i, data in enumerate(rows):
            assert self.put(i, data)

    def put(self, i, data):
        row = Row(*data)
        return self.dll.hs3_put(self.ptr, i, ct.addressof(row))

    def read(self):
        rows = (Row*self.n)()
        assert self.dll.hs3_read(self.ptr, 0, self.n, ct.addressof(rows))
        assert self.memory[0] == self.memory[-1] == b'X'
        return [list(x) for x in rows]

    def advance(self, count, gravity=-9810):
        for _ in range(count):
            hits = self.dll.hs3_step(self.ptr, 120, 10, gravity)
            assert 0 <= hits <= self.dll.hs3_candidates(self.ptr)
        return self.read()


def load(path):
    d = ct.CDLL(str(path))
    for name, arity in {'size': 1, 'init': 3, 'put': 3, 'read': 4, 'step': 4,
                        'candidates': 1, 'contact': 3, 'ccd': 4, 'impacts': 1,
                        'joint': 3, 'clear_joints': 1}.items():
        fn = getattr(d, 'hs3_'+name)
        fn.argtypes, fn.restype = [I]*arity, I
    return d


def compare_fixed(d, reference):
    # A ceiling reverses which side of the sorted pair is immovable. Check
    # signed impulses and all output lanes against the two-body implementation.
    rng = random.Random(918)
    sides = set()
    for side in (-1, 1):
        plane = record(y=side*.5, half=(5, .5, 5), mass=0)
        for half in (None, (.5, .5, .5), (.35, .52, .46)):
            for k in range(32):
                v = (rng.uniform(-3, 3), side*rng.uniform(.1, 4), rng.uniform(-3, 3))
                body = record(y=-side*.45, half=half, angle=rng.uniform(-.4, .4), v=v,
                              spin=tuple(rng.uniform(-2, 2) for _ in range(3)),
                              mass=rng.uniform(.2, 5), friction=(0, .25, 1, 2)[k%4],
                              restitution=(k%3)/2)
                def solve(lib):
                    world = World(lib, [plane, body])
                    assert lib.hs3_step(world.ptr, 120, (1, 10, 64)[k%3], 0) == 1
                    hit = Row()
                    assert lib.hs3_contact(world.ptr, 0, ct.addressof(hit))
                    sides.add((hit[0], hit[1]))
                    fixed, state = world.read()
                    assert fixed == plane
                    return state + list(hit[:7])
                got, expected = solve(d), solve(reference)
                assert all(math.isclose(x, y, abs_tol=1e-9, rel_tol=1e-9)
                           for x, y in zip(got, expected)), (side, half, k, got, expected)
    assert sides == {(0, 1), (1, 0)}
    print("192 fixed-contact comparisons passed, including both normal directions")


def dynamics(d):
    # The bar is horizontal at both ends of this half-turn. Only the arc
    # intersects the obstacle. Exercise the rounded and the 15-axis queries.
    for sign in (1, -1):
        rod=record(half=(2,.025,.08), spin=(0,0,sign*math.pi*120), restitution=.1)
        for shape in (None,(.065,.065,.065)):
            peg=record(y=1.53,r=.065,half=shape,mass=0)
            w=World(d,[rod,peg])
            assert d.hs3_ccd(w.ptr,120,10,0)>0 and d.hs3_impacts(w.ptr)>0
            assert abs(w.read()[0][16])<math.pi*120
        w=World(d,[rod,record(y=2.2,r=.08,mass=0)])
        assert d.hs3_ccd(w.ptr,120,10,0)==0
        assert abs(abs(w.read()[0][9])-1)<1e-10
    print("Rotating thin bar, both directions, two shape types and full-arc near miss passed")
    # The first tick used lo for correction scratch. A translated scene
    # must still see the wall when the second tick starts below the origin.
    for first in (d.hs3_step, d.hs3_ccd):
        for y in (-45, 0, 45):
            w = World(d, [record(x=-7, y=y, r=.1, v=(600, 0, 0), restitution=1),
                          record(y=y, half=(.01, 1, 1), mass=0)])
            assert first(w.ptr, 120, 10, 0) == 0
            assert d.hs3_ccd(w.ptr, 120, 10, 0) == 1 and d.hs3_impacts(w.ptr) == 1
            assert abs(w.read()[0][1]+3.22) < 1e-9
    plane = record(half=(.01, 1, 1), mass=0)
    for half in (None, (.1, .1, .1)):
        bullet = record(x=-2, r=.1, half=half, v=(600, 0, 0), restitution=1)
        assert World(d, [bullet, plane]).advance(1, 0)[0][1] > 2.99
        w = World(d, [bullet, plane])
        assert d.hs3_ccd(w.ptr, 120, 10, 0) == 1 and d.hs3_impacts(w.ptr) == 1
        b = w.read()[0]
        assert abs(b[1]+3.22) < 1e-9 and abs(b[11]+600) < 1e-9
        hit = Row()
        assert d.hs3_contact(w.ptr, 0, ct.addressof(hit)) and abs(hit[6]-1200) < 1e-6
    for yz, count in [(1.08, 0), (1.06, 1)]:
        w = World(d, [plane, record(-2, yz, yz, r=.1, v=(600, 0, 0), restitution=1)])
        assert d.hs3_ccd(w.ptr, 120, 10, 0) >= 0 and d.hs3_impacts(w.ptr) == count
    w = World(d, [record(x=-2, r=.1, v=(600, 0, 0), restitution=1),
                  record(x=2, r=.1, v=(-600, 0, 0))])
    assert d.hs3_ccd(w.ptr, 120, 10, 0) == 1
    assert w.read()[0][11] < -599 and w.read()[1][11] > 599
    walls = [record(x=x, half=(.01, 2, 2), mass=0) for x in (-1, 1)]
    w = World(d, [*walls, record(r=.1, v=(600, 0, 0), restitution=1)])
    assert d.hs3_ccd(w.ptr, 120, 10, 0) == 3 and abs(w.read()[2][1]-.34) < 1e-8
    w = World(d, [*walls, record(r=.1, v=(100000, 0, 0), restitution=1)])
    before = w.read()
    assert d.hs3_ccd(w.ptr, 120, 10, 0) == -3 and w.read() == before and not d.hs3_impacts(w.ptr)
    for length in (0, 1.5):
        w = World(d, [record(y=3, r=.05, mass=0), record(x=1, y=1, half=(.2, .5, .2), v=(3, 0, 0))])
        link = Row(0, 1, 0, -.2, 0, 0, .5, 0, length)
        assert d.hs3_joint(w.ptr, 0, ct.addressof(link))
        for i, value in [(0, 1), (1, 2), (1, .5), (2, math.inf), (8, -1)]:
            bad = Row(*link)
            bad[i] = value
            assert not d.hs3_joint(w.ptr, 0, ct.addressof(bad))
        for _ in range(120):
            b = w.advance(1)[1]
            x, y, z, q = b[7:11]
            anchor = (b[1]+x*y-z*q, b[2]+.5-x*x-z*z, b[3]+y*z+x*q)
            assert abs(math.dist(anchor, (0, 2.8, 0))-length) < 1e-8
        assert d.hs3_clear_joints(w.ptr)
        assert w.advance(120)[1][2] < 0
    print("Swept sphere/OBB, edge, repeated impacts, rollback and local anchors passed")

def check(path, reference=None):
    d = load(path)
    dynamics(d)
    if reference:
        compare_fixed(d, load(reference))
    assert not d.hs3_size(0) and not d.hs3_size(16385)
    ball = record(y=8)
    w = World(d, [ball])
    for i in range(20):
        invalid = ball.copy()
        invalid[i] = math.nan
        assert not w.put(0, invalid)
    for i, v in [(0, 3), (4, 0), (10, 0), (17, -1), (18, -1), (19, 1.1)]:
        invalid = ball.copy()
        invalid[i] = v
        assert not w.put(0, invalid)
    assert not w.put(1, ball) and not w.put(-1, ball)
    for hz, it in [(0, 1), (2001, 1), (120, 65), (120, 0)]:
        assert d.hs3_step(w.ptr, hz, it, -9810) == -2
    assert w.read() == [ball]
    falling = w.advance(120)[0]
    assert abs(falling[2]-(8-9.81*121/240)) < 1e-10 and abs(falling[12]+9.81) < 1e-10

    # Exact elastic 1D impact with unequal masses.
    a = record(x=-.5, v=(2, 0, 0), restitution=1)
    b = record(x=.5, mass=3, restitution=1)
    left, right = World(d, [a, b]).advance(1, 0)
    assert abs(left[11]+1) < 1e-10 and abs(right[11]-1) < 1e-10
    # Sphere inside a rotated box exits by its nearest face.
    wall = record(half=(2, .3, 2), angle=.4, mass=0)
    out, fixed = World(d, [record(y=.15), wall]).advance(30, 0)
    assert math.hypot(*out[1:3]) > .78 and fixed[1:4] == [0]*3
    # A rotated thin box with AABB overlap but no SAT intersection.
    w = World(d, [record(half=(2, .1, 1), angle=.6, mass=0),
                  record(y=.7, half=(2, .1, 1), angle=.6)])
    assert d.hs3_step(w.ptr, 120, 8, 0) == 0 and d.hs3_candidates(w.ptr) == 1
    ground = record(y=-.5, half=(20, .5, 20), mass=0)
    for body in [record(y=2), record(y=2, half=(.5, .5, .5))]:
        fixed, item = World(d, [ground, body]).advance(480)
        assert fixed == ground and abs(item[2]-.5) < .005 and abs(item[12]) < .005
    # Off-centre impacts must spin the struck box, quaternion must remain unit.
    block = record(half=(.5, .5, .5))
    shot = record(x=-1.5, y=.37, r=.2, v=(10, 0, 0))
    target = World(d, [block, shot]).advance(60, 0)[0]
    assert abs(target[16]) > .2 and abs(math.hypot(*target[7:11])-1) < 1e-11
    slide = record(y=.5, half=(.5, .5, .5), v=(2, 0, 0))
    assert abs(World(d, [ground, slide]).advance(180)[1][11]) < .05
    stack = [record(x=2, y=.31+.61*i, half=(.3, .3, .3)) for i in range(4)]
    pile = World(d, [ground, *stack]).advance(240)
    for i, item in enumerate(pile[1:]):
        assert abs(item[2]-(.3+.6*i)) < .002, item[2]
        assert abs(item[1]-2) < 1e-7 and abs(item[16]) < 1e-7
    # A box overhanging the support must tip despite approaching vertically.
    ledge = record(y=-.2, half=(.4, .2, 2), mass=0)
    offset = record(x=.55, y=.55, half=(.35, .45, .4))
    assert abs(World(d, [ledge, offset]).advance(30)[1][16]) > .1
    # Saturation must be visible, leaving all body states intact.
    w = World(d, [record() for _ in range(30)])
    before = w.read()
    assert d.hs3_step(w.ptr, 120, 8, 0) == -1 and w.read() == before
    rng = random.Random(319)
    for _ in range(30):
        bodies = [record(*[rng.uniform(-2, 2) for _ in range(3)], r=rng.uniform(.1, .6))
                  for i in range(48)]
        expected = sum(math.dist(a[1:4], b[1:4]) <= a[4]+b[4]
                       for i, a in enumerate(bodies) for b in bodies[:i])
        w = World(d, bodies)
        assert d.hs3_step(w.ptr, 120, 1, 0) == expected
    print("Rigid contact, inertia, friction, saturation and 33,840 all-pairs comparisons passed")
    bodies = [ground, record(y=2, x=-1, half=(.55, .55, .55), angle=.25),
              record(x=1, y=3, v=(-.5, 0, 0), restitution=.65)]
    return dict(bodies=bodies, expected=World(d, bodies).advance(180))
