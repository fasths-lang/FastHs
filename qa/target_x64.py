"""Symbolic execution of supported Linux x86-64 FastHs entries from ELF bytes.

No disassembly annotations are consumed. Unsupported bytes, untracked memory
operands, control transfers, unavailable flags and frame shapes fail closed.
"""
from dataclasses import dataclass
import struct

import z3

from target_os import OutsideModel


def check(condition,message):
    if not condition:
        raise OutsideModel(message)


def word(n,width=64):
    return z3.BitVecVal(n,width)


@dataclass
class Trace:
    events: list
    returned: object
    result: object
    obligations: list

    def emit(self,path,kind,payload=None):
        self.events.append((z3.simplify(path),kind,payload))


class Image:
    def __init__(self,image):
        self.data = image
        check(len(image)>=64 and image[:7]==b"\x7fELF\x02\x01\x01" and
              image[16:18] in (b"\x02\0",b"\x03\0") and image[18:20]==b"\x3e\0",
              "expected ELF64 x86-64 executable")
        ph,sh = struct.unpack_from("<QQ",image,32)
        phsize,phnum,shsize,shnum = struct.unpack_from("<HHHH",image,54)
        check(phsize==56 and shsize==64 and ph+phnum*phsize <= len(image) and
              sh+shnum*shsize <= len(image),"invalid header bounds")
        self.loads = []
        for i in range(phnum):
            kind,flags,off,base,_,n,m,_ = struct.unpack_from("<II6Q",image,ph+56*i)
            if kind == 1:
                check(n<=m and off+n<=len(image) and base+m<=1<<64 and
                      all(base+m<=a or a+mem<=base for a,_,_,mem,_ in self.loads),
                      "overlapping or invalid segment")
                self.loads.append((base,off,n,m,flags))
        sections = [struct.unpack_from("<II4QIIQQ",image,sh+64*i) for i in range(shnum)]
        tables = [s for s in sections if s[1]==2]
        check(len(tables)==1,"need one static symbol table")
        table = tables[0]
        check(table[6]<len(sections) and table[9]==24 and table[5]%24==0 and
              table[4]+table[5]<=len(image),"invalid symbols")
        strings = sections[table[6]]
        check(strings[1]==3 and strings[4]+strings[5] <= len(image),"bad string table")
        names = image[strings[4]:strings[4]+strings[5]]
        self.functions = {}
        for i in range(table[4],table[4]+table[5],24):
            name,info,_,index,addr,size = struct.unpack_from("<IBBHQQ",image,i)
            if not index or info & 15 != 2:
                continue
            end = names.find(b"\0",name)
            check(name<end,"invalid function symbol")
            label = names[name:end].decode("ascii")
            if label in ("fast_main","__wrap_fast_main") or label.startswith("fast_rt_"):
                check(label not in self.functions and size>0,"ambiguous function")
                self.offset(addr,size,5)
                self.functions[label]=(addr,size)
        check(len({a for a,_ in self.functions.values()})==len(self.functions),"aliased symbol")
        self.names = {a:name for name,(a,_) in self.functions.items()}

    def offset(self,address,count,flags):
        for base,off,n,_,perms in self.loads:
            if perms==flags and base<=address and count>=0 and address+count<=base+n:
                return off+address-base
        raise OutsideModel("unmapped or incorrectly protected bytes")

    def slice(self,a,n,flags):
        i = self.offset(a,n,flags)
        return self.data[i:i+n]

    def entry(self,name):
        check(name in self.functions,"missing "+name)
        addr,n = self.functions[name]
        return addr,self.slice(addr,n,5)

    def stack(self):
        start,b = self.entry("__wrap_fast_main")
        check(len(b)==21 and b[:7]==bytes.fromhex("554889e5488d25") and b[11]==0xe8 and
              b[16:]==bytes.fromhex("4889ec5dc3"),"unrecognized main stack wrapper")
        top = start+11+int.from_bytes(b[7:11],"little",signed=True)
        target = start+16+int.from_bytes(b[12:16],"little",signed=True)
        check(self.names.get(target)=="fast_main" and top%16==0,"stack alignment or entry target")
        need = (100 << 20)+(64 << 10)
        check(any(flags==6 and base+n<=top-need and top<=base+m for base,_,n,m,flags in self.loads),
              "stack outside writable zero-fill")
        return top,need


def read_concrete(term):
    term = z3.simplify(term)
    check(z3.is_bv_value(term),"symbolic address or length")
    return term.as_long()


class X64:
    # Register numbers follow ModR/M. The private stack is separate from
    # the incoming caller frame. Only balanced push/pop slots are modelled.
    saved = (3,5,12,13,14,15)
    volatile = (0,1,2,6,7,8,9,10,11)

    def __init__(self,image,x):
        self.image = Image(image)
        self.bias = z3.BitVec("elf_load_bias",64) if image[16:18]==b"\x03\0" else word(0)
        self.start,self.code = self.image.entry("fast_main")
        self.top,self.limit = self.image.stack()
        self.x = x
        self.trace = Trace([],z3.BoolVal(False),word(0,32),[])
        self.visited = set()
        self.peak = 8
        self.budget = 2048

    def execute(self):
        regs = [z3.BitVec("entry_r"+str(i),64) for i in range(16)]
        regs[4] = word(self.top-8)
        regs[7] = z3.Concat(z3.BitVec("argc_upper",32),word(1,32))
        self.initial = regs.copy()
        self.path(0,regs,[],{},z3.BoolVal(True))
        return self.trace

    def path(self,pc,regs,stack,flags,guard):
        def take(n=1,signed=False):
            nonlocal pc
            check(0 <= pc and pc+n<=len(self.code),"outside entry text")
            pc += n
            return int.from_bytes(self.code[pc-n:pc],"little",signed=signed)

        def get(r):
            check(r!=4,"untracked stack pointer operand")
            return regs[r] if width==64 else z3.Extract(31,0,regs[r])

        def put(r,v):
            check(r!=4 and z3.is_bv(v) and v.size() in (32,64),"unmodelled register write")
            regs[r]=v if v.size()==64 else z3.ZeroExt(32,v)

        def condition(cc):
            check(cc in flags,"unsupported condition or unavailable flags")
            return flags[cc]

        def setflags(a,b,value,op):
            nonlocal flags
            sign = value<0
            zero = value==0
            if op in ("sub","cmp","neg"):
                overflow = z3.And((a<0)!=(b<0),(a<0)!=sign)
                carry = z3.ULT(a,b)
            elif op in ("add","inc"):
                overflow = z3.And((a<0)==(b<0),(a<0)!=sign)
                carry = z3.ULT(value,a) if op=="add" else flags.get(2)
            else:
                overflow = carry = z3.BoolVal(False)
            base = {0:overflow,4:zero,8:sign,12:sign!=overflow,14:z3.Or(zero,sign!=overflow)}
            if carry is not None:
                base.update({2:carry,6:z3.Or(carry,zero)})
            flags = {**base,**{i+1:z3.Not(v) for i,v in base.items()}}

        def modrm():
            m = take()
            return m>>6, ((m>>3)&7)+((rex&4)<<1), (m&7)+((rex&1)<<3)

        while True:
            self.budget -= 1
            check(self.budget>0,"instruction or path limit")
            self.visited.add(pc)
            op = take()
            rex = op if 0x40<=op<=0x4f else 0
            if rex:
                op = take()
            width = 64 if rex&8 else 32
            if op==0xc3 and not rex:
                check(not stack,"unbalanced return stack")
                for reg in self.saved:
                    self.trace.obligations.append(z3.Implies(guard,regs[reg]==self.initial[reg]))
                self.trace.result = z3.If(guard,z3.Extract(31,0,regs[0]),self.trace.result)
                self.trace.returned = z3.Or(self.trace.returned,guard)
                return
            if 0x50<=op<=0x5f:
                reg=(op&7)+((rex&1)<<3)
                check(reg!=4,"explicit stack pointer save or restore")
                if op<0x58:
                    stack.append(regs[reg])
                    self.peak = max(self.peak,8*(len(stack)+1))
                    check(self.peak<=self.limit,"stack overflow")
                else:
                    check(stack,"stack underflow")
                    regs[reg] = stack.pop()
                continue
            if op==0xe8 and not rex:
                disp = take(4,True)
                dest = self.start+pc+disp
                callee = self.image.names.get(dest)
                depth = 8*(len(stack)+1)
                check(depth%16==0 and depth+8<=self.limit,"misaligned or excessive call stack")
                self.peak = max(self.peak,depth+8)
                if callee == "fast_rt_init":
                    self.trace.obligations.append(z3.Implies(guard,z3.And(
                        z3.Extract(31,0,regs[7])==1,regs[6]==self.initial[6])))
                    self.trace.emit(guard,"init")
                elif callee == "fast_rt_print_int":
                    self.trace.emit(guard,"print",regs[7])
                elif callee == "fast_rt_read_int":
                    self.trace.emit(guard,"read")
                elif callee == "fast_rt_flush":
                    self.trace.emit(guard,"flush")
                elif callee == "fast_rt_panic_str":
                    data = self.image.slice(read_concrete(regs[7]-self.bias),read_concrete(regs[6]),4)
                    self.trace.emit(guard,"error",data)
                    return
                else:
                    raise OutsideModel("unknown call target "+hex(dest))
                for r in self.volatile:
                    regs[r] = z3.FreshConst(z3.BitVecSort(64),"clobber")
                if callee == "fast_rt_read_int":
                    regs[0] = self.x
                flags = {}
                continue
            if op==0x0f:
                op = 0x100+take()
            if (0x70<=op<=0x7f or 0x180<=op<=0x18f) and not rex:
                disp = take(1 if op<0x100 else 4,True)
                check(disp>=0,"backward conditional branch")
                branch = condition(op&15)
                self.path(pc+disp,regs.copy(),stack.copy(),flags.copy(),z3.And(guard,branch))
                guard = z3.And(guard,z3.Not(branch))
                continue
            if op in (0xe9,0xeb) and not rex:
                disp = take(1 if op==0xeb else 4,True)
                check(disp>=0,"backward jump")
                pc += disp
                continue
            if 0xb8<=op<=0xbf:
                put((op&7)+((rex&1)<<3),word(take(width//8),width))
                continue
            mode,r,m = modrm()
            if op == 0x8d:
                check(width==64 and mode!=3,"unsupported lea form")
                base,index = word(0),word(0)
                if m&7==4:
                    sib = take()
                    idx = ((sib>>3)&7)+((rex&2)<<2)
                    bn = (sib&7)+((rex&1)<<3)
                    if idx!=4:
                        index = get(idx)*(1<<(sib>>6))
                    if mode==0 and bn&7==5:
                        base = word(take(4,True))
                    else:
                        base = get(bn)
                elif mode==0 and m&7==5:
                    disp = take(4,True)
                    base = self.bias+word(self.start+pc+disp)
                else:
                    base = get(m)
                disp = take(4 if mode==2 else 1,True) if mode else 0
                put(r,base+index+disp)
                continue
            check(mode==3,"unmodelled memory instruction")
            if op in (0x89,0x8b):
                put(m,get(r)) if op==0x89 else put(r,get(m))
            elif op==0xc7 and r==0:
                put(m,word(take(4,True),width))
            elif op==0x1b6:
                check(bool(rex) or m<4,"high byte register")
                put(r,z3.ZeroExt(width-8,z3.Extract(7,0,get(m))))
            elif 0x140<=op<=0x14f:
                put(r,z3.If(condition(op&15),get(m),get(r)))
            elif op==0x1af:
                put(r,get(r)*get(m))
                flags = {}
            else:
                kind = {0x01:"add",0x29:"sub",0x31:"xor",0x39:"cmp",0x85:"test",
                        0x21:"and",0x09:"or"}.get(op)
                if op in (0x81,0x83):
                    kind = {0:"add",1:"or",4:"and",5:"sub",6:"xor",7:"cmp"}.get(r)
                    a,b = get(m),word(take(1 if op==0x83 else 4,True),width)
                elif op==0xff and r==0:
                    kind,a,b = "inc",get(m),word(1,width)
                elif op==0xf7 and r==3:
                    kind,a,b = "neg",word(0,width),get(m)
                else:
                    check(kind is not None,"unknown opcode "+hex(op))
                    a,b = get(m),get(r)
                check(kind is not None,"unknown group operation")
                if kind in ("sub","cmp","neg"):
                    value = a-b
                elif kind in ("add","inc"):
                    value = a+b
                elif kind in ("and","test"):
                    value = a & b
                elif kind == "xor":
                    value = a ^ b
                else:
                    value = a | b
                setflags(a,b,value,kind)
                if kind not in ("cmp","test"):
                    put(m,value)
