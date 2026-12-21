"""Independent byte contracts for FastHs media encoders and decoders."""
from argparse import ArgumentParser
from hashlib import sha256
from io import BytesIO
import json
import os
from pathlib import Path
import struct
import subprocess
import wave
import zlib

from budget import Q, from_bits, require
from check_numbers import ROOT,HERE,EXT,digest


def native(binary,directory,request):
    p=subprocess.run([binary],input=request.encode(),cwd=directory,timeout=40,capture_output=True)
    require(p.returncode==0 and not p.stderr,repr(p.stderr))
    return list(map(int,p.stdout.split()))


def pixels(w,h):
    return bytes(t&255 for y in range(h) for x in range(w)
                 for t in (19*x+3*y,x-17*y,201+7*x+9*y,x+11*y))


def yuv(buf):
    planes=[bytearray() for _ in range(3)]
    for r,g,b,a in struct.iter_unpack("4B",buf):
        for row,base,coeff in zip(planes,(16,128,128),((66,129,25),(-38,-74,112),(112,-94,-18))):
            v=sum(c*x for c,x in zip(coeff,(r,g,b)))
            row.append(base+(v+128)//256)
    return b"".join(planes)


def check_png(data,w,h,rgba):
    require(data[:8]==b"\x89PNG\r\n\x1a\n","signature")
    p=8
    kinds=[]
    stream=bytearray()
    while p<len(data):
        require(p+12<=len(data),"short chunk")
        n,kind=struct.unpack_from(">I4s",data,p)
        end=p+n+8
        require(end+4<=len(data) and zlib.crc32(data[p+4:end])==int.from_bytes(data[end:end+4],"big"),
                "chunk extent or CRC")
        payload=data[p+8:end]
        if kind==b"IHDR":
            require(payload==struct.pack(">IIBBBBB",w,h,8,6,0,0,0),"dimensions")
        elif kind==b"IDAT":
            stream.extend(payload)
        elif kind==b"IEND":
            require(not payload,"end payload")
        kinds.append(kind)
        p=end+4
    require(len(kinds)>=3 and kinds==[b"IHDR"]+[b"IDAT"]*(len(kinds)-2)+[b"IEND"],"chunk order")
    reader=zlib.decompressobj()
    unpacked=reader.decompress(stream)+reader.flush()
    require(reader.eof and not reader.unused_data and not reader.unconsumed_tail,"non-exact stream")
    require(unpacked==b"".join(b"\0"+rgba[i:i+w*4] for i in range(0,len(rgba),w*4)),"scanline mismatch")
    return len(unpacked)


def decode_video(video):
    # A parent shell may be reading its own script from stdin. FFmpeg's
    # interactive commands can consume that script or wait for a command.
    return subprocess.check_output(["ffmpeg","-nostdin","-v","error","-i",video,
                                    "-pix_fmt","yuv444p","-f","rawvideo","-"],timeout=30)


def check_image(binary,d,w,h):
    from PIL import Image
    d.mkdir()
    require(native(binary,d,f"1 {w} {h}\n")==[],"unexpected encoder output")
    rgba=pixels(w,h)
    rgb=bytes(t for i,t in enumerate(rgba) if i%4!=3)
    length=check_png((d/"image.png").read_bytes(),w,h,rgba)
    for name,reference in (("image.png",rgba),("image.bmp",rgb)):
        with Image.open(d/name) as image:
            require(image.size==(w,h) and image.tobytes()==reference,"external pixels "+name)
    stride=(3*w+3)//4*4
    data=(d/"image.bmp").read_bytes()
    require(len(data)==54+stride*h and data[:2]==b"BM","BMP length")
    for j in range(h):
        p=54+j*stride+3*w
        require(not any(data[p:54+(j+1)*stride]),"nonzero row padding")
    video=d/"video.y4m"
    planes=yuv(rgba)
    header=f"YUV4MPEG2 W{w} H{h} F30000:1001 Ip A1:1 C444 XCOLORRANGE=LIMITED\nFRAME\n".encode()
    require(video.read_bytes()==header+planes,"4:4:4 output bytes")
    decoded=decode_video(video)
    require(decoded==planes,"external plane mismatch")
    return dict(width=w,height=h,scanline_bytes=length,rgba=sha256(rgba).hexdigest(),
                yuv=sha256(planes).hexdigest(),padding=stride-3*w)


def wave_bytes(values,channels,rate):
    out=BytesIO()
    with wave.open(out,"wb") as wave_file:
        wave_file.setparams((channels,2,rate,0,"NONE","not compressed"))
        wave_file.writeframes(struct.pack("<"+"h"*len(values),*values))
    return out.getvalue()


def check_audio(binary,d):
    rms,=native(binary,d,"0\n")
    full=list(range(-32768,32768))
    # Integer nearest-even reference, including the right endpoint hold.
    half=[round(Q(x,2)) for x in full]
    faster=[min(32767,round(Q(2*i,3)-32768)) for i in range(98304)]
    stereo=[max(-32768,min(32767,(i-128)*gain)) for i in range(257) for gain in (333,-500)]
    reports={}
    for name,values,ch,rate in (("full",full,1,65536),("half",half,1,65536),
                               ("faster",faster,1,98304),("stereo",stereo,2,44100)):
        data=(d/(name+".wav")).read_bytes()
        expected=wave_bytes(values,ch,rate)
        require(data==expected,"RIFF/PCM bytes "+name)
        reports[name]=dict(samples=len(values),sha256=sha256(data).hexdigest())
    energy=Q(sum(x*x for x in full),65536*32768**2)
    result=from_bits(rms)
    # Exact dyadic sum and mean in this case. Validate square root against both midpoints.
    lower=(Q(from_bits(rms-1))+Q(result))/2
    upper=(Q(from_bits(rms+1))+Q(result))/2
    require(result>0 and lower**2<energy<upper**2,"incorrectly rounded RMS")
    return dict(files=reports,rms_bits=rms)


def check_decoders(binary,d):
    from PIL import Image
    pcm=[-32768,32767,-1,0,2,-3]
    wav=wave_bytes(pcm,2,48000)
    odd=b"JUNK\x03\0\0\0abc\0"
    padded=wav[:4]+struct.pack("<I",len(wav)+len(odd)-8)+wav[8:12]+odd+wav[12:]
    rgb=bytes(range(3*5*4))
    file=BytesIO()
    Image.frombytes("RGB",(5,4),rgb).save(file,format="BMP")
    bmp=file.getvalue()
    top=bmp[:22]+struct.pack("<i",-4)+bmp[26:54]+b"".join(bmp[i:i+16] for i in range(102,53,-16))
    expected=b"".join(rgb[i:i+3]+b"\xff" for i in range(0,len(rgb),3))
    cases=[(2,b,[48000,2],wav[44:]) for b in (wav,padded)]+[(3,b,[5,4],expected) for b in (bmp,top)]
    invalid=[(2,b) for b in (wav[:-1],wav+b"x",b"",b"RIFF",padded[:23]+padded[24:])]
    invalid += [(2,wav[:i]+replacement+wav[i+len(replacement):]) for i,replacement in
                ((0,b"RIFX"),(16,b"\xff"*4),(20,b"\x03"),(22,b"\x03"),(24,b"\0"*4),
                 (28,b"\xff"*4),(32,b"\0"),(34,b"\x18"),(40,b"\xff"*4))]
    invalid += [(3,b) for b in (bmp[:-1],bmp+b"x",b"",b"BM")]
    invalid += [(3,bmp[:i]+replacement+bmp[i+len(replacement):]) for i,replacement in
                ((0,b"ZZ"),(10,b"\xff"*4),(10,b"\x02"),(14,b"\x39"),(18,b"\xff"*4),
                 (22,b"\0\0\0\x80"),(26,b"\x02"),(28,b"\x20"),(30,b"\x01"))]
    cases += [(job,b,[0],None) for job,b in invalid]
    results=[]
    for i,(job,data,metadata,payload) in enumerate(cases):
        trial=d/("decode-"+str(i))
        trial.mkdir()
        (trial/"input.bin").write_bytes(data)
        got=native(binary,trial,str(job)+"\n")
        output=trial/"decoded.bin"
        require(got==metadata and (output.read_bytes() if output.exists() else None)==payload,
                "decoder disagreement "+str(i))
        results.append(dict(input=sha256(data).hexdigest(),metadata=got,
                            decoded=digest(output) if output.exists() else None))
    return results


def run(out):
    out.mkdir(parents=True)
    fhs=ROOT/"bin"/("fhs"+EXT)
    src=HERE/"Formats.hs"
    report=dict(compiler=digest(fhs),source=digest(src),levels={})
    for level in ("O0","O1","O2"):
        d=out/level
        d.mkdir()
        binary=d/("program"+EXT)
        proc=subprocess.run([fhs,"-"+level,"--json","--recursion-limit=4096",src,"-o",binary],
                            capture_output=True,env=dict(os.environ,FASTHS_DIR=str(ROOT)),timeout=120)
        (d/"artifact.json").write_bytes(proc.stdout)
        require(proc.returncode==0,"build failed "+repr(proc.stderr))
        receipt=json.loads(proc.stdout)
        require(receipt["status"]=="proven" and receipt["binary_sha256"]==digest(binary),"artifact mismatch")
        audio=check_audio(binary,d)
        images=[check_image(binary,d/f"{w}x{h}",w,h) for w,h in
                ((1,1),(2,3),(3,2),(4,5),(54,302),(64,255),(16384,1),(257,257))]
        decoders=check_decoders(binary,d)
        report["levels"][level]=dict(binary=digest(binary),audio=audio,images=images,decoders=decoders)
        print(level,len(images),"images",sum(r["samples"] for r in audio["files"].values()),
              "PCM16 samples",len(decoders),"decoder cases",flush=True)
    path=out/"formats.json"
    path.write_text(json.dumps(report,indent=2)+"\n",encoding="utf-8")
    print(digest(path))


if __name__=="__main__":
    parser=ArgumentParser(description=__doc__)
    parser.add_argument("--out",type=Path,required=True)
    run(parser.parse_args().out.resolve())
