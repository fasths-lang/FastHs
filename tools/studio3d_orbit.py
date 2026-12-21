"""Render a turntable movie with one persistent DXR acceleration structure."""
import argparse
from array import array
import math
from pathlib import Path
import shutil
import subprocess
import time

from studio3d_dxr import load


def orbit(original, pivot, angle):
    """Rotate the eye about the world Y axis and rotate all three basis vectors."""
    c,s = math.cos(angle),math.sin(angle)
    pose = array("d",original[:12])
    for i in (0,3,6,9):
        ox,oz = (pivot[0],pivot[1]) if i==0 else (0.,0.)
        x,z = pose[i]-ox,pose[i+2]-oz
        pose[i] = ox+c*x+s*z
        pose[i+2] = oz+c*z-s*x
    return pose


def movie(source, output, frames, rate, pivot, samples=None):
    if not (1<=frames<=100000 and 1<=rate<=240 and (samples is None or 1<=samples<=4096)):
        raise ValueError("Invalid frame, sample or rate setting")
    encoder = shutil.which("ffmpeg")
    if not encoder:
        raise RuntimeError("FFmpeg is required for MP4 export")
    if output.exists():
        raise FileExistsError(output)
    scene,default_samples,levels = load(source)
    start = time.perf_counter()
    with scene:
        size = f"{scene.width}x{scene.height}"
        cmd = [encoder,"-v","error","-nostdin","-n","-f","rawvideo","-pix_fmt","rgba",
               "-s",size,"-framerate",str(rate),"-i","pipe:0","-an","-vf","pad=ceil(iw/2)*2:ceil(ih/2)*2",
               "-c:v","libx264","-crf","15","-pix_fmt","yuv420p","-movflags","+faststart",str(output)]
        original = scene.data[:12]
        with subprocess.Popen(cmd,stdin=subprocess.PIPE) as pipe:
            for i in range(frames):
                scene.data[:12] = orbit(original,pivot,math.tau*i/frames)
                pipe.stdin.write(scene.rgba(samples or default_samples,levels))
            pipe.stdin.close()
            if pipe.wait():
                raise RuntimeError("FFmpeg encoding failed")
        print(scene.device, frames, "frames", size, round(time.perf_counter()-start,3), "s", output)


if __name__=="__main__":
    cli = argparse.ArgumentParser(description=__doc__)
    cli.add_argument("frame",type=Path)
    cli.add_argument("movie",type=Path)
    cli.add_argument("--frames",type=int,default=180)
    cli.add_argument("--fps",type=int,default=30)
    cli.add_argument("--samples",type=int)
    cli.add_argument("--pivot",type=float,nargs=2,metavar=("X","Z"),default=[0.,0.])
    args = cli.parse_args()
    movie(args.frame,args.movie,args.frames,args.fps,args.pivot,args.samples)
