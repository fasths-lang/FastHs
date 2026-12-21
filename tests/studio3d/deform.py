"""Check the soft-body and skeletal public ABI against independent values."""
import ctypes as ct
import math
import sys

lib = ct.CDLL(sys.argv[1])
for name, n in (("skin", 4), ("soft", 6), ("subdiv", 5), ("ik",4), ("couple",6), ("surface",6), ("mesh_step",6)):
    f = getattr(lib, "hs3_"+name)
    f.argtypes = [ct.c_int64]*n
    f.restype = ct.c_int64


def values(*rows):
    a = sum(rows, [])
    return (ct.c_double*len(a))(*a)


def bone(parent, x, angle):
    return [parent, x, 0, 0, 0, 0, math.sin(angle/2), math.cos(angle/2)]+[0]*8


# Rotate 90 degrees at the origin, then 90 degrees at x=1 in parent space.
p = values(bone(-1, 0, math.pi/2), bone(0, 1, math.pi/2),
           [2, 0, 0, 0, 1, 0, 0, 1, 3, 0, 0, 0, 0, 0])
assert not lib.hs3_skin(ct.addressof(p), len(p)-1, 2, 1)
assert lib.hs3_skin(ct.addressof(p), len(p), 2, 1)
assert math.dist(p[-3:], [-.75, 1.25, 0]) < 1e-12
for i, value in [(0, 1), (16, 1), (36, 2), (39, -1), (40, math.nan)]:
    saved, p[i] = p[i], value
    assert not lib.hs3_skin(ct.addressof(p), len(p), 2, 1)
    p[i] = saved

cfg = [0, 1, -2, 0, 0, 0, 0]
pin = [0]*7
v = values(cfg, [0, 0, 0]+pin, [1, 0, 0]+pin, [0, 1, 0]+pin,
           [0, 0, .4, 0, 0, 0, 1, 0, 0, 0], [0, 1, 2, 3, 1/6, 0, 0])
assert not lib.hs3_soft(ct.addressof(v), len(v)-1, 4, 1, 120, 8)
assert lib.hs3_soft(ct.addressof(v), len(v), 4, 1, 120, 8)
assert abs(v[39]-1) < 1e-12 and v[7:10] == [0, 0, 0]
for i, x in [(47, -1), (50, 4), (48, 2), (52, -1), (43, math.nan)]:
    saved, v[i] = v[i], x
    before = v[37:43]
    assert not lib.hs3_soft(ct.addressof(v), len(v), 4, 1, 120, 8)
    assert v[37:43] == before
    v[i] = saved
for y, floor, r, expected in [(-2, 0, 0, 0), (0, -1, .6, .6), (1, -1, 0, 1)]:
    a = values([0, 1, floor, 0, 0, 0, r], [0, y, 0, 0, 0, 0, 1, 0, 0, 0])
    assert lib.hs3_soft(ct.addressof(a), len(a), 1, 0, 120, 3)
    assert abs(a[8]-expected) < 1e-12
print("Parented skinning, normalized weights, tetrahedron, pin and collision checks passed")

# Non-manifold rejection, shared midpoints and the open boundary rule.
def subdivide(faces, curved=1, size_delta=0):
    n, m = 6, len(faces)//4
    a = (ct.c_double*(11*n+55*m+1))()
    a[-1] = 777
    a[:18] = [v for j in range(2) for i in range(3) for v in (i,j,0)]
    a[18:18+4*m] = faces
    got = lib.hs3_subdiv(ct.addressof(a), len(a)-1+size_delta, n, m, curved)
    assert a[-1] == 777
    return got, a[18+4*m:]


mesh = [0,1,4,3, 1,2,5,4]
n, out = subdivide(mesh)
assert n == 15 and out[:6] == [.125,.125,0,1,0,0]
assert subdivide(mesh, 0)[1][:3] == [0,0,0]
assert not subdivide(mesh, size_delta=-1)[0]
assert not subdivide([0,1,2,6])[0] and not subdivide([0,1,1,3])[0]
assert not subdivide(mesh+[1,4,0,2])[0]
print("Indexed quad subdivision and boundary checks passed")

for target in ([1,1,0],[0,1,0],[0,5,0],[1,0,1]):
    x = values(target,*[[0,y,0,0,0,0,0] for y in range(3)])
    assert not lib.hs3_ik(ct.addressof(x),len(x)-1,3,64)
    assert lib.hs3_ik(ct.addressof(x),len(x),3,64)
    pts=[x[7+7*i:10+7*i] for i in range(3)]
    assert pts[0]==[0,0,0]
    assert all(abs(math.dist(a,b)-1)<1e-9 for a,b in zip(pts,pts[1:]))
    assert math.dist(pts[-1],target if target[1]!=5 else [0,2,0])<1e-6

# Negative coordinates exercise floor-based indexing across the cell origin.
for offset in (-1.01,-.01,.001,4):
    buf=values([0,1,-10,0,.2,0,0],[offset,0,0,0,0,0,1,0,0,0],
               [offset+.04,0,0,0,0,0,.5,0,0,0],[0]*12)
    assert not lib.hs3_couple(ct.addressof(buf),len(buf)-1,2,0,120,2)
    assert lib.hs3_couple(ct.addressof(buf),len(buf),2,0,120,2)
    assert abs(buf[17]-buf[7]-.2)<1e-10 and abs(buf[10]+2*buf[20])<1e-10
buf=values([0,1,-10,1,0,0,0],[0,0,0,0,0,0,1,0,0,0],[.4,0,0,0,0,0,.5,.5,0,0,0],[0]*6)
assert lib.hs3_couple(ct.addressof(buf),len(buf),1,0,120,3)
assert abs(buf[17]-buf[7]-.5)<1e-10 and buf[10]<0 and abs(buf[10]+2*buf[20])<1e-10
print("IK, self contact, two-way momentum and buffer lengths passed")

def surface(points, faces=(), boxes=(), size=.05, valid=True):
    layout = [0, 1, -20, 0, size, len(faces), len(boxes)]
    rows = [list(p)+[0]*3 for p in points]
    block = values(layout, *rows, *[b+[0]*10 for b in boxes], *faces,
                   [0]*(7*len(faces)+6*len(rows)), [739])
    args = (len(rows), 0, 120, 4)
    assert not lib.hs3_surface(ct.addressof(block), len(block)-2, *args)
    ok = lib.hs3_surface(ct.addressof(block), len(block)-1, *args)
    assert bool(ok) == valid and block[-1] == 739
    return block


# No corners come within a metre. Crossing occurs inside the triangle.
triangles = [[0, 1, 2], [3, 4, 5]]
floor = [[-2, 0, -2], [2, 0, -2], [0, 0, 2]]
for side in (-1, 1):
    pinned = [p+[0]*4 for p in floor]
    falling = [[0, side*.5, 0, 0, -side*120, 0, 1],
               [-.1, side*2, 0, 0, 0, 0, 0], [.1, side*2, 0, 0, 0, 0, 0]]
    assert surface(pinned+falling)[38]*side < -.49
    assert abs(surface(pinned+falling, triangles)[38]*side-.05) < 1e-8
surface(pinned+falling, [[0, 1, 6]], valid=False)
surface(pinned+falling, [[0, 0, 1]], valid=False)
# Two narrow strips cross at the interiors of their edges.
edges = [[-2, 0, 0], [2, 0, 0], [2, 0, -.05], [0, .5, -2], [0, .5, 2], [.05, .5, 2]]
out = surface([p+[0, -120 if i>=3 else 0, 0, int(i>=3)]
               for i, p in enumerate(edges)], triangles)
assert (out[38]+out[48])/2 >= .04999

# The plane at y=0 sweeps z=t*t-t+3/16. It crosses twice even
# though both endpoints are on the same side and outside the thickness.
moving = [[x, y, .1875, 0, -120, 120*(y-1), 1] for x,y in [(-5,-2),(5,-2),(0,2)]]
for fixed in ([[0,0,0],[0,0,-2],[.1,0,-2]], [[-7,0,0],[7,0,0],[7,-.01,0]]):
    points = [p+[0]*4 for p in fixed] + moving
    no_contact = surface(points)
    result = surface(points, triangles)
    assert max(abs(result[7+10*i+2]-no_contact[7+10*i+2]) for i in (3,4,5)) > .01

obb = [0]*6+[.5, 1, .5, .25, 0, 0, 0, 1, 0, 0, 0]
for x in (0, .6):
    out = surface([[x, .45, 0, 0, 0, 0, 1]], boxes=[obb], size=0)
    assert out[8] > .45 and out[18] < 0 and abs(out[11]+2*out[21]) < 1e-10
    assert abs(math.hypot(*out[27:31])-1) < 1e-12
    assert out[33] < 0 if x else out[33] == 0
obb[12:14] = [math.sqrt(.5)]*2
out = surface([[.45, .2, 0, 0, 0, 0, 1]], boxes=[obb], size=0)
assert out[7] > .45 and out[17] < 0
obb[12:14] = [0, 0]
surface([[0]*7], boxes=[obb], valid=False)
print("Swept vertex/triangle, edge crossing, OBB rotation and recoil passed")


def mesh_sweep(x, inv=0, vx=0, mu=0, *, prior=0, velocity=-240, valid=True, override=None):
    # A square frame, with no triangles inside the central opening.
    faces=[]
    for l,r,f,t in [(-2,-.5,-2,2),(.5,2,-2,2),(-.5,.5,-2,-.5),(-.5,.5,.5,2)]:
        faces += [[l,0,f,r,0,f,r,0,t],[l,0,f,r,0,t,l,0,t]]
    rigid=[0]*6+[inv,2,.1,2,0,0,0,1,0,0,0]+[0]*10
    meta=[len(faces),0,prior,0,0,0,0,1,mu]
    if override:
        meta[override[0]]=override[1]
    a=values([0,1,-20,0,.1,0,1],[x,1,0,vx,velocity,0,1,0,0,0],
             rigid,[0]*6,meta,*faces,[0]*(17*len(faces)),[307])
    addr=ct.addressof(a)
    assert not lib.hs3_mesh_step(addr,len(a)-2,1,0,120,1)
    assert bool(lib.hs3_mesh_step(addr,len(a)-1,1,0,120,1))==valid
    assert a[-1]==307
    return a


assert mesh_sweep(0)[8]==-1                     # opening
assert abs(mesh_sweep(.8)[8]-.05)<1e-8          # face
assert mesh_sweep(.48)[8]>-.3                  # thickness dilates an edge
assert mesh_sweep(.43)[8]==-1
assert mesh_sweep(1,prior=2,velocity=0)[8]<0   # moving rigid frame
moving=mesh_sweep(1,.5)
assert moving[18]<0 and moving[33]<0 and abs(moving[11]+2*moving[21]+240)<1e-8
assert mesh_sweep(1,vx=5,mu=.4)[10] < mesh_sweep(1,vx=5)[10]
for invalid in [(0,8.5),(0,9),(0,-1),(7,0),(8,math.nan),(8,-1)]:
    mesh_sweep(.7,valid=False,override=invalid)
print("Multi-crossing CCD, swept mesh holes, rims, moving frames, torque and friction passed")
