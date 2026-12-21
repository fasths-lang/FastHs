"""Universal one-input process contracts for supported MIR, LLVM and linked x86-64."""
import ast
import operator
from pathlib import Path
import re
import sys

ROOT = Path(__file__).resolve().parents[1]
sys.path[:0] = [str(ROOT/"build/verify-python"),str(ROOT/"tools/z3_verify"),str(ROOT/"tools/verify")]

import z3
from ir_safety import parse_module, verify_ir_safety
from symexec import SymbolicExecutor
from mir_types import BIND, Program, literal
from target_os import OutsideModel
from target_x64 import Trace, X64, check, word


def expression(text,x):
    """Small contract language. No attribute access, calls, imports or host eval."""
    ops = {ast.Add:operator.add,ast.Sub:operator.sub,ast.Mult:operator.mul,ast.BitXor:operator.xor,
           ast.BitAnd:operator.and_,ast.BitOr:operator.or_,ast.Eq:operator.eq,ast.NotEq:operator.ne,
           ast.Lt:operator.lt,ast.LtE:operator.le,ast.Gt:operator.gt,ast.GtE:operator.ge}
    def parse(node):
        if isinstance(node,ast.Constant):
            if type(node.value) is bool:
                return z3.BoolVal(node.value)
            check(type(node.value) is int and 0<=node.value<1<<63,"constant outside i64")
            return word(node.value)
        if isinstance(node,ast.Name) and node.id=="x":
            return x
        if isinstance(node,ast.UnaryOp) and isinstance(node.op,ast.USub):
            if isinstance(node.operand,ast.Constant) and node.operand.value==1<<63:
                return word(-(1<<63))
            v = parse(node.operand)
            check(z3.is_bv(v),"cannot negate boolean")
            return -v
        if isinstance(node,ast.BoolOp):
            vs = [parse(v) for v in node.values]
            check(all(z3.is_bool(v) for v in vs),"boolean operands required")
            return (z3.And if isinstance(node.op,ast.And) else z3.Or)(*vs)
        if isinstance(node,ast.Compare) and len(node.ops)==1:
            op,a,b=type(node.ops[0]),parse(node.left),parse(node.comparators[0])
        elif isinstance(node,ast.BinOp):
            op,a,b=type(node.op),parse(node.left),parse(node.right)
        else:
            raise OutsideModel("unsupported expression")
        check(op in ops and z3.is_bv(a) and z3.is_bv(b),"unsupported integer operation")
        return ops[op](a,b)
    check(type(text) is str and 0<len(text)<=2048,"invalid expression")
    return parse(ast.parse(text,mode="eval").body)


def specification(contract,x):
    check(type(contract) is list and 1<=len(contract)<=64,"missing or oversized specification")
    cases=[]
    for row in contract:
        check(type(row) is dict and set(row) in ({"when","print"},{"when","error"}),
              "expected one print or error per case")
        guard = expression(row["when"],x)
        check(z3.is_bool(guard),"condition must be Boolean")
        if "print" in row:
            value = expression(row["print"],x)
            check(z3.is_bv(value),"expected i64 result")
            cases.append((guard,"print",value))
        else:
            check(type(row["error"]) is str,"expected literal error")
            cases.append((guard,"error",row["error"].encode("utf-8")))
    return cases


class Mir:
    def __init__(self,text,x):
        self.prog = Program(text)
        self.prog.check()
        self.x = x
        self.trace = Trace([],z3.BoolVal(False),word(0,32),[])
        self.budget = 8192

    def execute(self):
        true=z3.BoolVal(True)
        self.trace.emit(true,"init")
        results=self.function(self.prog.entry,[None],true,())
        self.trace.returned=z3.Or(*[path for path,_ in results])
        self.trace.emit(self.trace.returned,"flush")
        return self.trace

    def function(self,name,args,guard,stack):
        check(name not in stack and len(stack)<64,"recursion outside symbolic fragment")
        params,_,body=self.prog.functions[name]
        env = {k:v for (k,_),v in zip(params,args)}
        work = [(guard,env,body)]
        results=[]
        while work:
            path,env,block=work.pop()
            self.budget-=1
            check(self.budget>=0 and block,"path budget or missing transfer")
            pc,line,yes,no=block[0]
            rest=block[1:]
            def get(s):
                value=literal(s)
                if value is None:
                    return env[s]
                t,v=value
                if t=="i64":
                    return word(v)
                if t=="bool":
                    return z3.BoolVal(v)
                check(t in ("str","unit"),"unsupported literal")
                return v
            op,operand=line.split(" ",1) if " " in line else (line,None)
            if op=="return":
                results.append((path,get(operand)))
            elif op in ("panic","trap"):
                self.trace.emit(path,"error",get(operand))
            elif op=="if":
                condition=get(operand[:-2])
                for branch,cond in ((yes,condition),(no,z3.Not(condition))):
                    work.append((z3.And(path,cond),env.copy(),branch+rest))
            else:
                check(pc in self.prog.operations,"unsupported symbolic control")
                dest,ty,_,_=BIND.fullmatch(line).groups()
                check(ty in ("i64","unit","bool","str"),"unsupported symbolic type")
                kind,key,tokens=self.prog.operations[pc]
                actuals=[get(s) for s in tokens]
                if kind=="call":
                    for pred,value in self.function(key,actuals,path,stack+(name,)):
                        work.append((pred,{**env,dest:value},rest))
                    continue
                if kind=="atom":
                    value=actuals[0]
                else:
                    check(kind=="prim","unsupported symbolic instruction")
                    value=self.primitive(path,key,actuals)
                env[dest]=value
                work.append((path,env,rest))
        return results

    def primitive(self,path,op,args):
        if op=="fast.readInt":
            self.trace.emit(path,"read")
            return self.x
        if op=="fast.printInt":
            self.trace.emit(path,"print",args[0])
            return None
        if op=="fast.selectInt":
            return z3.If(*args)
        ops={"+":operator.add,"-":operator.sub,"*":operator.mul,"neg":operator.neg,
             "==":operator.eq,"/=":operator.ne,"<":operator.lt,"<=":operator.le,
             ">":operator.gt,">=":operator.ge,"fast.andI":operator.and_,
             "fast.orI":operator.or_,"fast.xorI":operator.xor}
        check(op in ops,"unsupported symbolic primitive "+op)
        return ops[op](*args)


def check_slots(fn):
    """A local slot must be private and written on each incoming path."""
    slots=set()
    for line in fn.blocks[fn.start]:
        if m:=re.fullmatch(r"(%[\w.]+) = alloca i64",line):
            slots.add(m[1])
    work=[(fn.start,frozenset())]
    seen=set()
    while work:
        label,ready=work.pop()
        if (label,ready) in seen:
            continue
        check(len(seen)<8192,"slot state budget")
        seen.add((label,ready))
        lines=fn.blocks[label]
        for line in lines:
            refs=set(re.findall(r"%[\w.]+",line)) & slots
            if m:=re.fullmatch(r"(%[\w.]+) = alloca i64",line):
                check(label==fn.start,"nonentry alloca")
                ready=ready-{m[1]}
            elif m:=re.fullmatch(r"store i64 (%[\w.]+|-?\d+), ptr (%[\w.]+)",line):
                check(m[2] in slots and m[1] not in slots,"invalid slot write")
                ready=ready|{m[2]}
            elif m:=re.fullmatch(r"%[\w.]+ = load i64, ptr (%[\w.]+)",line):
                check(m[1] in ready,"uninitialized or external slot read")
            else:
                check(not refs and not re.search(r"\b(?:load|store|alloca)\b",line),
                      "slot escape or unsupported memory operand")
        for target in re.findall(r"label %([\w.]+)",lines[-1]):
            work.append((target,ready))


def llvm(text,x):
    verify_ir_safety(text,require_main=True)
    mod=parse_module(text)
    trace=Trace([],None,None,[])
    argv=("ptr","argv",())
    def hook(kind):
        def call(args,mem,path):
            if kind=="init":
                check(len(args)==2 and args[1]==argv,"argv changed")
                trace.obligations.append(z3.Implies(path,args[0]==1))
            elif kind=="print":
                check(len(args)==1 and z3.is_bv(args[0]) and args[0].size()==64,"bad print signature")
            else:
                check(not args,"expected no arguments")
            trace.emit(path,kind,args[0] if kind=="print" else None)
            return z3.BoolVal(True), x if kind=="read" else None, mem
        return call
    models={"fast_rt_"+name:hook(kind) for name,kind in
            (("init","init"),("read_int","read"),("print_int","print"),("flush","flush"))}
    check(not set(models).intersection(mod.functions),"runtime symbol shadowed")
    traps=[]
    executor=SymbolicExecutor(mod,traps=traps,external_models=models)
    trace.returned,trace.result,cut,_=executor.call("fast_main",[word(1,32),argv])
    trace.obligations.append(z3.Not(cut))
    for name in executor.visited:
        check_slots(mod.functions[name])
        for lines in mod.functions[name].blocks.values():
            for line in lines:
                # This fragment does not justify poison flags, memory effects,
                # inline assembly, exceptional edges or implicit constraints.
                check(not re.search(r"\b(?:nsw|nuw|exact|undef|poison|asm|invoke|"
                                    r"volatile|atomicrmw|cmpxchg|fence|sdiv|udiv|srem|urem|shl|lshr|ashr)\b",line)
                      and "@llvm." not in line, "unsupported LLVM semantics "+line)
    for path,line in traps:
        m=re.fullmatch(r"(?:tail )?call void @fast_rt_panic_str\(ptr (@\.[\w.]+), i64 (\d+)\)",line)
        check(m and m[1] in mod.byte_strings,"unsupported LLVM failure")
        literal_bytes=mod.byte_strings[m[1]]
        size=int(m[2])
        check(size<=len(literal_bytes),"outside LLVM string")
        trace.emit(path,"error",literal_bytes[:size])
    return trace


def valid(trace,cases):
    """Each input must select exactly one total trace, in the specified order."""
    constraints=list(trace.obligations)
    for guard,kind,value in cases:
        expected=[("init",None),("read",None),(kind,value)]
        if kind=="print":
            expected.append(("flush",None))
        n=z3.IntVal(0)
        checks=[trace.returned==(kind=="print"),z3.Implies(trace.returned,trace.result==0)]
        for path,event,arg in trace.events:
            matches = [z3.And(n==idx,arg==v) for idx,(key,v) in enumerate(expected) if key==event]
            checks.append(z3.Implies(path,z3.Or(*matches)))
            n=n+z3.If(path,1,0)
        checks.append(n==len(expected))
        constraints.append(z3.Implies(guard,z3.And(*checks)))
    return z3.And(*constraints)


def obligations(contract,mir,ir,binary):
    x=z3.BitVec("x",64)
    cases=specification(contract,x)
    image=X64(binary,x)
    layers={"mir":Mir(mir,x).execute(),"llvm":llvm(ir,x),"x86_64":image.execute()}
    checks=[("partition",z3.Not(z3.PbEq([(cond,1) for cond,_,_ in cases],1)),"unsat")]
    checks += [("case-"+str(i),pred,"sat") for i,(pred,_,_) in enumerate(cases)]
    checks += [(name,z3.Not(valid(trace,cases)),"unsat") for name,trace in layers.items()]
    return x,checks,{"visited_offsets":sorted(image.visited),"entry_stack_bytes":image.peak,
                     "reserved_stack_bytes":image.limit,"stack_top":image.top}
