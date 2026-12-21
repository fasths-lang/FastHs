"""Render an exported Studio frame through Windows DXR. Python 3, no packages."""
from array import array
import argparse
import ctypes as ct
from pathlib import Path
import struct
import time
import zlib

HERE = Path(__file__).resolve().parent
DLL = HERE/"studio_dxr.dll"
if not DLL.exists():
    DLL = HERE.parent/"build/studio3d/studio_dxr.dll"


def bindings():
    lib = ct.CDLL(str(DLL))
    num, ptr = ct.c_int64, ct.c_void_p
    signatures = {
        "dxr_open": (ptr, [ptr]+[num]*5),
        "dxr_close": (None, [ptr]),
        "dxr_name": (ct.c_char_p, [ptr]),
        "dxr_error": (ct.c_char_p, []),
        "dxr_render": (ct.c_int, [ptr, num, num, ptr, num, ptr]),
        "graph": (num, [ptr]+[num]*5),
        "prepare": (num, [ptr]+[num]*6),
        "tone": (num, [ptr, num, num, ptr]),
        "filter": (num, [ptr]+[num]*4),
    }
    for name, (result, args) in signatures.items():
        fn = getattr(lib, "hs3_"+name)
        fn.argtypes, fn.restype = args, result
    return lib


class Frame:
    """A persistent scene. Consecutive render calls reuse geometry and the BVH."""
    def __init__(self, width, height, count, ops, data):
        self.width, self.height, self.count, self.ops = width, height, count, ops
        self.data = data
        self.lib = bindings()
        if data.typecode != "d":
            raise ValueError("Expected packed doubles")
        self.handle = self.lib.hs3_dxr_open(*data.buffer_info(), count, width, height, ops)
        if not self.handle:
            raise ValueError(self.lib.hs3_dxr_error().decode())
        self.device = self.lib.hs3_dxr_name(self.handle).decode()
        self.output = array("f", [0])*(4*width*height)

    def close(self):
        if self.handle:
            self.lib.hs3_dxr_close(self.handle)
            self.handle = None

    def __enter__(self):
        return self

    def __exit__(self, *args):
        self.close()

    def render(self, samples, seed=319):
        if len(self.data)<12:
            raise ValueError("Missing lens")
        if not self.lib.hs3_dxr_render(self.handle, samples, seed, self.output.buffer_info()[0],
                                       4*len(self.output),self.data.buffer_info()[0]):
            raise ValueError(self.lib.hs3_dxr_error().decode())
        return self.output

    def rgba(self, samples, levels, reference=False):
        # Keep linear sums until optional guided postprocessing. The reference
        # path is also used by the hardware tests to check the shader.
        n, pixels = self.count, self.width*self.height
        base = len(self.data)+19*n
        rgb = array("d",[0])*(base+(13 if levels else 3)*pixels)
        split = 28+15*n
        rgb[:split] = self.data[:split]
        rgb[split+19*n:base] = self.data[split:]
        rgb[22:24] = array("d", [0,samples])
        addr = rgb.buffer_info()[0]
        args = (addr,len(rgb),n,self.width,self.height,self.ops)
        output = addr+base*8
        if levels:
            if not self.lib.hs3_prepare(*args,1):
                raise ValueError("Cannot construct guides")
            ct.memmove(output+24*pixels,output,56*pixels)
        if reference:
            if not self.lib.hs3_graph(*args):
                raise ValueError("Reference render failed")
        else:
            source = self.render(samples, int(rgb[27]))
            if any(v != 1 for v in source[3::4]):
                raise ValueError("Incomplete GPU frame")
            for lane in range(3):
                rgb[base+lane:base+3*pixels:3] = array("d",source[lane::4])
        if levels:
            for i in range(base,base+3*pixels):
                rgb[i] /= samples
            if not self.lib.hs3_filter(output,13*pixels,self.width,self.height,levels):
                raise ValueError("Filter failed")
        result = ct.create_string_buffer(pixels*4)
        if not self.lib.hs3_tone(output,pixels,1 if levels else samples,ct.addressof(result)):
            raise ValueError("Tone mapping failed")
        return result.raw


def load(path):
    raw = Path(path).read_bytes()
    magic, w, h, n, ops, samples, levels = struct.unpack_from("<8s6I",raw)
    if magic != b"FHS3DXR1" or not (1<=samples<=4096 and levels<=4):
        raise ValueError("Bad Studio DXR frame")
    data = array("d")
    data.frombytes(raw[32:])
    if len(data)<28 or data[25]!=0 or data[26]!=h:
        raise ValueError("Expected a full frame")
    return Frame(w,h,n,ops,data),samples,levels


def png(width, height, pixels):
    def chunk(tag,b):
        return struct.pack(">I",len(b))+tag+b+struct.pack(">I",zlib.crc32(tag+b))
    header = struct.pack(">2I5B",width,height,8,6,0,0,0)
    rows = b"".join(b"\0"+pixels[i:i+4*width] for i in range(0,len(pixels),4*width))
    return (b"\x89PNG\r\n\x1a\n"+chunk(b"IHDR",header)+chunk(b"IDAT",zlib.compress(rows))+
            chunk(b"IEND",b""))


if __name__ == "__main__":
    parser=argparse.ArgumentParser(description=__doc__)
    parser.add_argument("frame",type=Path)
    parser.add_argument("--out",type=Path)
    args=parser.parse_args()
    start=time.perf_counter()
    scene,samples,levels=load(args.frame)
    with scene:
        image=scene.rgba(samples,levels)
        output=args.out or args.frame.with_suffix(".png")
        output.write_bytes(png(scene.width,scene.height,image))
        print(scene.device,scene.width,scene.height,samples,"spp",round(time.perf_counter()-start,3),"s",output)
