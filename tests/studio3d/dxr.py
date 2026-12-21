"""Optional Windows hardware test. Requires a real DXR 1.1 adapter."""
from array import array
import ctypes as ct
import math
from pathlib import Path
import sys

sys.path.insert(0,str(Path(__file__).resolve().parents[2]/"tools"))
from studio3d_dxr import Frame, load, png
from studio3d_orbit import orbit


def reject(fn):
    try:
        fn()
    except ValueError:
        return
    raise AssertionError("Invalid frame accepted")


def compare(frame,spp,levels=0):
    gpu=frame.rgba(spp,levels)
    cpu=frame.rgba(spp,levels,True)
    assert set(gpu[3::4])=={255} and len(gpu)==4*frame.width*frame.height
    assert gpu==frame.rgba(spp,levels)
    mae=sum(abs(a-b) for a,b in zip(cpu,gpu))/(frame.width*frame.height*3)
    print(frame.device,frame.count,"primitives",round(mae,5),"mean absolute RGB8 error")
    assert mae<3
    assert png(frame.width,frame.height,gpu).startswith(b"\x89PNG")
    return gpu


w,h=97,57
header=[0,0,3,.9,0,0,0,.9*h/w,0,0,0,-1,0,.4,0,4,2,2,1,1,1,6,0,1,4,0,h,319]
assert math.dist(orbit(header,(1,0),math.tau),header[:12])<1e-12
turned=orbit(header,(1,0),math.pi/2)
assert math.dist(turned[:3],[4,0,1])<1e-12 and math.dist(turned[9:],[-1,0,0])<1e-12
sphere=[1,0,0,0,1,0,0,0,0,0,.8,.12,.05,.7,0]
floor=[0,-9,-1,-7,0,-1,10,9,-1,-7,.5,.5,.5,1,0]
tri=[0,-2,-2,0,2,-2,0,0,2,0,.3,.8,.2,1,.5]
for shapes in ([sphere],[tri],[sphere,floor]):
    data=array("d",header+sum(shapes,[]))
    with Frame(w,h,len(shapes),0,data) as renderer:
        assert not renderer.lib.hs3_dxr_render(renderer.handle,1,319,
            renderer.output.buffer_info()[0],16*w*h-1,None)
        reject(lambda:renderer.render(0))
        straight=compare(renderer,18)
        assert max(straight[::4])>60
        renderer.data[0]=.65
        assert compare(renderer,18)!=straight
        renderer.data[0]=0
        assert renderer.rgba(18,0)==straight
        assert renderer.render(1,319).tobytes()!=renderer.render(1,320).tobytes()
    reject(lambda:renderer.render(1))
    reject(lambda:Frame(w,h,len(shapes),0,data[:-1]))
    data[10]=math.nan
    reject(lambda:Frame(w,h,len(shapes),0,data))
metadata=[0,0,0,0,0,0,0,-1,0,0,0,0,0,0]
ops=[1,0,0,0,.5,.8,1,0,0,0,-1,-1,-1,1.5,0,0]
data=array("d",header+sphere+floor+metadata+ops)
with Frame(w,h,2,2,data) as frame:
    compare(frame,12,2)
data[-7]=2
reject(lambda:Frame(w,h,2,2,data))
for arg in sys.argv[1:]:
    frame,samples,levels=load(arg)
    with frame:
        compare(frame,min(samples,8),levels)
