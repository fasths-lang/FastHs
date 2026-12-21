"""Check whole-program contracts and actual operand, branch and ABI mutations."""
from argparse import Namespace
from dataclasses import replace
import json
from pathlib import Path
import platform
import shutil
import sys
import tempfile
import unittest

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0,str(ROOT/"qa"))
import symbolic_program as sym
from symbolic_program import z3, word, OutsideModel, Trace
import verify_program as verifier
from target_x64 import X64, Image
from proof import Refused


def result(violation):
    s=z3.Solver()
    s.set(timeout=5000)
    s.add(violation)
    return str(s.check())


class Semantics(unittest.TestCase):
    def test_guard_and_order(self):
        x=z3.BitVec("x",64)
        for raw in ("int(x)","x//2","x & True","x < x < 2","(1,2)","a","18446744073709551615"):
            with self.assertRaises(OutsideModel):
                sym.expression(raw,x)
        with self.assertRaises(OutsideModel):
            sym.specification([dict(when="x",print="1")],x)
        cases=sym.specification([dict(when="True",print="x+1")],x)
        yes=z3.BoolVal(True)
        t=Trace([(yes,"init",None),(yes,"read",None),(yes,"print",x+1),(yes,"flush",None)],
                yes,word(0,32),[])
        self.assertEqual(result(z3.Not(sym.valid(t,cases))),"unsat")
        for events in (t.events[:-1],t.events*2,list(reversed(t.events)),t.events[:2]+t.events[1:]):
            self.assertEqual(result(z3.Not(sym.valid(replace(t,events=events),cases))),"sat")
        for c in ([dict(when="x>0",print="1")],
                  [dict(when="x>=0",print="1"),dict(when="x<=0",print="2")]):
            guards=sym.specification(c,x)
            self.assertEqual(result(z3.Not(z3.PbEq([(cond,1) for cond,_,_ in guards],1))),"sat")

    def test_private_slot_initialization_and_escape(self):
        from types import SimpleNamespace
        header=["%a = alloca i64","br i1 %c, label %left, label %right"]
        store="store i64 3, ptr %a"
        def blocks(branch):
            return SimpleNamespace(start="entry",blocks=dict(entry=header,left=[store,"br label %done"],
                     right=branch+["br label %done"],done=["%v = load i64, ptr %a","ret i64 %v"]))
        sym.check_slots(blocks([store]))
        for bad in ([],["call void @capture(ptr %a)",store],["store i64 0, ptr %b"]):
            with self.assertRaises(OutsideModel):
                sym.check_slots(blocks(bad))

    def test_elf_header(self):
        for data in (b"",b"\x7fELF"+bytes(60),b"\x7fELF\x02\x01\x01"+bytes(57)):
            with self.assertRaises(OutsideModel):
                Image(data)


@unittest.skipUnless(sys.platform.startswith("linux") and platform.machine()=="x86_64" and
                     shutil.which("lli") and shutil.which("opt") and
                     "avx2" in Path("/proc/cpuinfo").read_text(encoding="ascii"),
                     "Linux x86-64-v3 and LLVM tools required")
class Linked(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.tmp=tempfile.TemporaryDirectory(prefix="FastHs-symbolic-")
        cls.addClassCleanup(cls.tmp.cleanup)
        cls.root=Path(cls.tmp.name)
        cls.sample=json.loads(verifier.SUITE.read_bytes())[0]
        cls.src=cls.root/"Example.hs"
        cls.src.write_text(cls.sample["source"],encoding="utf-8")
        cls.contract=cls.root/"contract.json"
        cls.contract.write_text(json.dumps(cls.sample["contract"]),encoding="utf-8")
        cls.cfg=Namespace(source=cls.src,contract=cls.contract,out=cls.root/"proof",timeout=10000)
        cls.verdict=verifier.run(cls.cfg)
        cls.d=cls.cfg.out/"application"/"O2"

    def test_entry_and_call_rejections(self):
        binary=(self.d/"program").read_bytes()
        image=Image(binary)
        base,code=image.entry("fast_main")
        offset=image.offset(base,len(code),5)
        wrapper,b=image.entry("__wrap_fast_main")
        stack=image.offset(wrapper,len(b),5)
        call=code.index(b"\xe8")
        for index,new in ((offset,0x58),(offset,0x90),(stack+7,b[7]^1),(stack+12,b[12]^1),
                          (offset+call+1,code[call+1]^1)):
            changed=binary[:index]+bytes([new])+binary[index+1:]
            with self.assertRaises(OutsideModel):
                X64(changed,z3.BitVec("x",64)).execute()

    def test_slot_and_ir_poison(self):
        source=(self.d/"program.ll").read_text(encoding="utf-8")
        self.assertIn("mul i64 3,",source)
        with self.assertRaises((OutsideModel,Refused)):
            sym.llvm(source.replace("mul i64 3,","mul nsw i64 3,"),z3.BitVec("x",64))

    def test_different_contract(self):
        bad=[dict(when="x<0",error="negative"),dict(when="x>=0",print="5*x+1")]
        _,checks,_=sym.obligations(bad,(self.d/"application.mir").read_text(encoding="utf-8"),
                        (self.d/"program.ll").read_text(encoding="utf-8"),(self.d/"program").read_bytes())
        failures=[k for k,query,expect in checks if result(query)!=expect]
        self.assertEqual(failures,["mir","llvm","x86_64"])

    def test_replay_rejects_missing_and_modified_evidence(self):
        d,pin=self.cfg.out,self.verdict["sha256"]
        for f in (self.d/"program",self.d/"application.mir",self.d/"program.ll",self.d.parent/"spec.json",
                  self.d.parent/"smt"/"mir.smt2",d/"proof.json"):
            data=f.read_bytes()
            try:
                f.write_bytes(data+b"x")
                with self.assertRaises((ValueError,Refused)):
                    verifier.replay(d,pin,10000)
            finally:
                f.write_bytes(data)
        self.assertEqual(verifier.replay(d,pin,10000),self.verdict)


if __name__=="__main__":
    unittest.main()
