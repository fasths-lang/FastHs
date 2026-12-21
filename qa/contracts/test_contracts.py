"""Controls for the rational bounds, table and independent format checks."""
from fractions import Fraction as Q
from io import BytesIO
import math
from pathlib import Path
import sys
import unittest
from unittest.mock import patch
import wave
import zlib
import struct

sys.path.insert(0,str(Path(__file__).resolve().parent))
import budget as b
import check_numbers as numeric
import check_formats as formats


class Roundoff(unittest.TestCase):
    def test_adjacent_binades_and_subnormals(self):
        tiny=Q(1,1<<1075)
        self.assertEqual(b.local(tiny,0.),tiny)
        self.assertEqual(b.local(-tiny,-0.),tiny)
        self.assertEqual(b.local(Q(1)-Q(1,1<<54),1.),Q(1,1<<54))
        self.assertEqual(b.local(Q(1)+Q(1,1<<53),1.),Q(1,1<<53))
        for ideal,got in [(tiny,math.ulp(0.)),(Q(1)-Q(1,1<<53),1.),
                          (Q(1)+Q(1,1<<53),1.+math.ulp(1.)),(Q(0),math.inf)]:
            with self.assertRaises(ValueError):
                b.local(ideal,got)
        self.assertEqual(numeric.fraction(tiny),["0x1",hex(1<<1075)])

    def test_roundoff_and_approximation_are_separate(self):
        approx,tail=b.expm1(-.5)
        further=sum((Q(-1,2)**i/math.factorial(i) for i in range(1,60)),Q(0))
        self.assertLess(abs(further-approx.ideal),tail)
        self.assertLessEqual(abs(Q(approx.fp)-further),approx.radius+tail)
        with self.assertRaises(ValueError):
            b.expm1(math.nextafter(.5,1))
        with self.assertRaises(ValueError):
            approx.check(b.bits(approx.fp)^1)
        nodes=numeric.nodes()
        for degree in range(1,16,2):
            v,extra=b.panel(degree,nodes)
            self.assertEqual((v.ideal,extra),(0,0))
        with self.assertRaises(ValueError):
            b.panel(0,[(.3,nodes[0][1]),*nodes[1:]])
        with self.assertRaises(ValueError):
            b.Bound(1.,Q(0),Q(0))
        with self.assertRaises(ValueError):
            b.ONE.divide(0)

    def test_exact_moment_and_cancellation(self):
        xs=[1e16,1.,-1e16]
        cs=b.compensated(map(b.Bound.given,xs))
        self.assertEqual((cs.fp,cs.radius),(1.,0))
        with self.assertRaises(ValueError):
            cs.check(b.bits(0.))
        for n in (127,128,129,255,256,257):
            a=[1e12+i%3 for i in range(n)]
            m,v,path=b.sample(a)
            self.assertEqual(path,"centered")
            self.assertEqual(v.ideal,b.sample([x-1e12 for x in a])[1].ideal)
            self.assertEqual(m.ideal,sum(map(Q,a),Q(0))/n)
        # Exactly q = raw/4 still takes the centered branch (strict >).
        self.assertEqual(b.sample([1.,1.,1.,3.]*32)[2],"centered")
        self.assertEqual(b.sample([1.,1.,1.,4.]*32)[2],"raw")
        with self.assertRaises(ValueError):
            b.sample([1.])
        numeric.hypot(3.,4.,b.bits(5.))
        with self.assertRaises(ValueError):
            numeric.hypot(3.,4.,b.bits(5.)+5)


class Media(unittest.TestCase):
    def test_ffmpeg_leaves_caller_input_alone(self):
        with patch.object(formats.subprocess,"check_output",return_value=b"abc") as call:
            self.assertEqual(formats.decode_video("input.y4m"),b"abc")
        args=call.call_args.args[0]
        self.assertLess(args.index("-nostdin"),args.index("-i"))

    def test_pcm_wire(self):
        encoded=formats.wave_bytes([-32768,32767,-1,0],2,48000)
        with wave.open(BytesIO(encoded)) as s:
            self.assertEqual((s.getnframes(),s.getsampwidth(),s.getnchannels(),s.getframerate()),(2,2,2,48000))
            self.assertEqual(s.readframes(2),bytes.fromhex("0080ff7fffff0000"))

    def test_planes_ignore_alpha(self):
        rgba=bytes.fromhex("00000000ffffffff")
        self.assertEqual(formats.yuv(rgba),bytes([16,235,128,128,128,128]))
        self.assertEqual(formats.yuv(rgba),formats.yuv(bytes.fromhex("000000ffffffffff")))

    def test_png_corruption(self):
        def chunk(kind,data):
            return struct.pack(">I",len(data))+kind+data+struct.pack(">I",zlib.crc32(kind+data))
        head=b"\x89PNG\r\n\x1a\n"+chunk(b"IHDR",struct.pack(">IIBBBBB",1,1,8,6,0,0,0))
        rgba=formats.pixels(1,1)
        compressed=zlib.compress(b"\0"+rgba)
        end=chunk(b"IEND",b"")
        png=head+chunk(b"IDAT",compressed)+end
        self.assertEqual(formats.check_png(png,1,1,rgba),5)
        for bad in (png[:-1],png+b"x",png[:-1]+b"1",png[:12]+b"ABCD"+png[16:],
                    head+chunk(b"IDAT",compressed+b"x")+end,head+end,
                    head+chunk(b"IDAT",zlib.compress(b"\0"+bytes(4)))+end):
            with self.assertRaises(ValueError):
                formats.check_png(bad,1,1,rgba)


if __name__=="__main__":
    unittest.main()
