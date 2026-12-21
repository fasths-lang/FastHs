"""Check energy, BVH traversal, shadow rays and sample reproducibility."""
import ctypes as c
import math
import sys

lib=c.CDLL(sys.argv[1])
for fn,n in [(lib.hs3_trace,5),(lib.hs3_tone,4),(lib.hs3_graph,6),
             (lib.hs3_prepare,7),(lib.hs3_filter,5),(lib.hs3_frame,7)]:
    fn.argtypes,fn.restype=[c.c_int64]*n,c.c_int64
w,h=39,23
sphere=[1,0,0,0,1,0,0,0,0,0,1,.12,.06,1,0]
floor=[0,-8,-1,-8,0,-1,10,8,-1,-8,.5,.5,.5,1,0]


def render(shapes, first=0, rows=h, sky=.35, power=5, depth=3, passes=(4,)):
    offset=28+34*len(shapes)
    total=offset+3*w*rows
    a=(c.c_double*(total+1))()
    a[-1]=413
    a[:28]=[0,0,3, .9,0,0, 0,.54,0, 0,0,-1, 0,sky,
            0,4,2, 2, 1,1,1, power, 0,1,depth,first,rows,319]
    a[28:28+15*len(shapes)]=sum(shapes,[])
    start=0
    for count in passes:
        a[22]=start
        a[23]=count
        assert not lib.hs3_trace(c.addressof(a),total-1,len(shapes),w,h)
        assert lib.hs3_trace(c.addressof(a),total,len(shapes),w,h)
        start+=count
        assert a[-1]==413
    rgba=(c.c_ubyte*(w*rows*4+1))()
    rgba[-1]=9
    assert lib.hs3_tone(c.addressof(a)+8*offset,w*rows,start,c.addressof(rgba))
    assert rgba[-1]==9 and set(rgba[3:-1:4])=={255}
    return a[offset:-1]


main=[sphere,floor]
full=render(main)
assert full==render(main,passes=(1,1,2))
assert full==render(main,0,9)+render(main,9,h-9)
far=[[1,i+50,0,0]+sphere[4:] for i in range(70)]
assert full==render(main+far)
assert max(render(main,sky=0,power=0))==0
assert sum(render(main,power=0,depth=3))>sum(render(main,power=0,depth=1))
center=3*((h//2)*w+w//2)
emitter=sphere.copy()
emitter[14]=2
assert render([emitter],sky=0,power=0,passes=(1,))[center]==2
blocked=[1,0,2,1.5,1]+sphere[5:]
assert render([sphere],sky=0,depth=1)[center]>0
assert render([sphere,blocked],sky=0,depth=1)[center]==0
print('Path trace bands, BVH, occlusion, emission, indirect light and accumulation passed')

# A forward edge or missing terminator must fail without reading past
# the valid program. This also tests interpolation of authored UV seams.
def graph(program, u, valid=True):
    ops=len(program)
    base=28+34+7+8*ops
    buf=(c.c_double*(base+8))()
    buf[:28]=[0,0,3,.05,0,0,0,.05,0,0,0,-1,0,0,0,3,1,2,1,1,1,0,0,1,1,0,1,319]
    buf[28:43]=[0,-2,-2,0,2,-2,0,0,2,0,1,1,1,1,1]
    buf[62:69]=[0,u,.25,u,.25,u,.25]
    buf[69:base]=sum(program,[])
    buf[-1]=193
    ptr=c.addressof(buf)
    assert not lib.hs3_graph(ptr,base+2,1,1,1,ops)
    result=lib.hs3_graph(ptr,base+3,1,1,1,ops)
    assert bool(result)==valid and buf[-1]==193
    if valid:
        rgb=buf[base:base+3]
        assert not lib.hs3_prepare(ptr,base+6,1,1,1,ops,1)
        assert lib.hs3_prepare(ptr,base+7,1,1,1,ops,1)
        # The centre-ray Fresnel term differs from the jittered sample.
        assert buf[base:base+4]==[0,0,1,3] and math.dist(buf[base+4:base+7],rgb)<1e-12
        return rgb


red=[1,0,0,0,1,0,0,0]
blue=[1,0,0,0,0,0,1,0]
end=[0,2,-1,-1,-1,0,0,0]
checker=[2,0,1,0,0,0,0,2]
assert graph([red,blue,checker,end],.1)==[0,0,1]
assert graph([red,blue,checker,end],.7)==[1,0,0]
graph([red,blue,checker],.2,False)
graph([red,blue,[2,0,2,0,0,0,0,2],end],.2,False)
graph([red]*17+[end],.2,False)
for op in (3,5,6,7,8,9,10):
    assert all(0<=v<=1 for v in graph([red,blue,[op,0,1,0,0,0,0,.5],end],.2))
mixed=graph([red,blue,[9,0,0,0,0,0,0,.25],[4,0,1,2,0,0,0,0],[0,3,2,2,-1,0,0,0]],.7)
assert mixed==[.75,0,.25]
for ior in (-1,.99,3.1):
    graph([red,[0,0,-1,-1,-1,ior,0,0]],.2,False)


def glass(z, index, tint):
    # From inside a unit sphere, horizontal incidence at height z has sin(theta)=z.
    buf=(c.c_double*88)()
    buf[:28]=[0,0,z,0,0,.00001,0,.00001,0,1,0,0,0,1,0,4,0,1,1,1,1,0,0,8,5,0,1,319]
    buf[28:43]=sphere
    buf[62:69]=[0]*7
    buf[69:85]=tint+[0,0,-1,-1,-1,index,0,0]
    assert lib.hs3_graph(c.addressof(buf),len(buf),1,1,1,2)
    return buf[85:88]


assert glass(.9,1.5,red)==[0,0,0]
assert min(glass(.9,1,red))>0
assert min(glass(.1,1.5,blue))>0


def denoise(linear, guides, width, height, levels):
    pixels=width*height
    b=(c.c_double*(13*pixels+1))()
    b[:10*pixels]=linear+guides
    b[-1]=911
    assert not lib.hs3_filter(c.addressof(b),len(b)-2,width,height,levels)
    assert lib.hs3_filter(c.addressof(b),len(b)-1,width,height,levels)
    assert b[-1]==911 and b[3*pixels:10*pixels]==guides
    return b[:3*pixels]


sample=[.4+(-1)**i*.2 for i in range(32)]
image=[k for v in sample for k in (v,v,v)]+[0]*96
guides=[0,0,1,3,1,1,1]*32+[0]*224
for level in (1,2,3,4):
    filtered=denoise(image,guides,8,8,level)
    assert max(filtered[96:])==0
    assert sum((c-.4)**2 for c in filtered[:96]) < .08*96*.04
assert denoise([.5]*3,[0]*7,1,1,3)==[.5]*3
# A one-pass native frame must match separately sampled RGB and guides.
offset=28+34*len(main)
pixels=w*h
total=offset+13*pixels
frame=(c.c_double*(total+1))()
frame[:28]=[0,0,3,.9,0,0,0,.54,0,0,0,-1,0,.35,0,4,2,2,1,1,1,5,0,4,3,0,h,319]
frame[28:58]=sphere+floor
frame[-1]=121
addr=c.addressof(frame)
assert lib.hs3_prepare(addr,total,2,w,h,0,1)
guides=frame[offset:offset+7*pixels]
assert not lib.hs3_frame(addr,total-1,2,w,h,0,2)
for level in (-1,5):
    assert not lib.hs3_frame(addr,total,2,w,h,0,level)
for level in (1,2):
    assert lib.hs3_frame(addr,total,2,w,h,0,level)
    assert frame[offset:offset+3*pixels]==denoise([v/4 for v in full],guides,w,h,level)
    assert frame[-1]==121
frame[22]=1
assert not lib.hs3_frame(addr,total,2,w,h,0,1)
print("Material graph validation, procedural UVs, guides, noise reduction and hard edges passed")
