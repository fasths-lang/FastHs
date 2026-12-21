"""Independent executable semantics for the checked textual FastHs MIR fragment."""
import argparse
from collections import Counter, deque
from dataclasses import dataclass, field
from fractions import Fraction
import json
import math
import operator
from pathlib import Path
import struct
import sys

from mir_types import BIND, FP_OP, I, S, U, MAX, MIN, Program, literal, require

BINARY = {"+": operator.add, "-": operator.sub, "*": operator.mul,
          "<": operator.lt, "<=": operator.le, ">": operator.gt, ">=": operator.ge,
          "==": operator.eq, "/=": operator.ne, "fast.andI": operator.and_,
          "fast.orI": operator.or_, "fast.xorI": operator.xor}
MASK = (1 << 64)-1


class Trap(Exception):
    """A failure observable by the program."""


class Exit(Exception):
    """An explicit exit, separate from a trap and a normal return."""


class Limit(Exception):
    """An interpreter limit says nothing about program termination."""


def integer(value):
    require(type(value) is int and MIN <= value <= MAX, "expected i64")
    return value


def wrap(n):
    return (n-MIN) % (1 << 64) + MIN


def divide(x, y, width, remainder):
    if y == 0:
        raise Trap("divide by zero")
    if not remainder and (x, y) == (-(1 << (width-1)), -1):
        raise Trap("arithmetic overflow")
    q = abs(x)//abs(y) * (-1 if (x < 0) != (y < 0) else 1)
    return x-q*y if remainder else q


def wide(op, x, y=None):
    """Use unsigned residues, reinterpreting the high bit for signed operations."""
    mod = 1 << 128
    def signed(z):
        return z if z < mod//2 else z-mod
    if op == "pack":
        return ((x & MASK) << 64) | (y & MASK)
    if op in ("hi","lo"):
        return wrap(x >> 64 if op == "hi" else x)
    if op in ("sext","zext"):
        return x % mod if op == "sext" else x & MASK
    if op in ("srem","sdiv","udiv","urem"):
        if op.startswith("s"):
            x,y = signed(x),signed(y)
        return divide(x,y,128,op.endswith("rem")) % mod
    if op == "slt":
        return signed(x) < signed(y)
    if op in ("eq","ult"):
        return x == y if op == "eq" else x < y
    if op in ("shl","lshr","ashr"):
        n = y & 127
        if op == "shl":
            return (x << n) % mod
        return ((signed(x) if op == "ashr" else x) >> n) % mod
    operation = {"add":operator.add, "sub":operator.sub, "mul":operator.mul,
                 "and":operator.and_, "or":operator.or_, "xor":operator.xor}[op]
    return operation(x,y) % mod


class RawFloat(float):
    """Keep a signaling NaN's payload until the first arithmetic operation."""


def fp_bits(ty, bits):
    width = 4 if ty == "f32" else 8
    result = RawFloat(struct.unpack("<f" if width == 4 else "<d", bits.to_bytes(width, "little"))[0])
    result.bits = bits
    return result


def nearest(value, ty, negative_zero=False):
    """Round an exact fraction once, including midpoint ties and gradual underflow."""
    if not value:
        return -0.0 if negative_zero else 0.0
    width, frac, bias = (32,23,127) if ty == "f32" else (64,52,1023)
    sign = int(value < 0) << (width-1)
    p, q = abs(value.numerator), value.denominator
    e = p.bit_length()-q.bit_length()
    if p << max(-e,0) < q << max(e,0):
        e -= 1
    e = max(e, 1-bias)
    shift = frac-e
    units = round(Fraction(p << max(shift,0), q << max(-shift,0)))
    magnitude = min(((e+bias-1) << frac)+units, (2*bias+1) << frac)
    return fp_bits(ty, sign | magnitude)


def floating(ty, op, args):
    a = args[0]
    if op == "fromBits":
        return fp_bits(ty, a & (0xffffffff if ty == "f32" else MASK))
    if op == "toBits":
        if isinstance(a, RawFloat):
            return wrap(a.bits)
        return wrap(int.from_bytes(struct.pack("<f" if ty == "f32" else "<d", a), "little"))
    if op == "fromInt":
        return nearest(Fraction(a), ty)
    if op == "sqrt":
        if a < 0:
            return math.nan
        if not a or not math.isfinite(a):
            return a
        # A nonzero finite input always has a normal square root. Select
        # the nearest significand by comparing the exact square of its midpoint.
        p,q = a.as_integer_ratio()
        e = (math.frexp(a)[1]-1)//2
        shift = (23 if ty == "f32" else 52)-e
        p <<= max(2*shift,0)
        q <<= max(-2*shift,0)
        floor = math.isqrt(p//q)
        diff = 4*p - q*(2*floor+1)**2
        return math.ldexp(floor + int(diff > 0 or (diff == 0 and floor % 2)), -shift)
    if op == "truncate":
        if not MIN <= a < 1 << 63:
            raise Trap("floating-point value out of Int range")
        return int(a)
    if op == "convert":
        return nearest(Fraction(a), ty, math.copysign(1,a) < 0) if math.isfinite(a) else float(a)
    if op in ("abs", "neg"):
        if isinstance(a, RawFloat):
            sign = 1 << (31 if ty == "f32" else 63)
            return fp_bits(ty, a.bits & ~sign if op == "abs" else a.bits ^ sign)
        return abs(a) if op == "abs" else -a
    b = args[1]
    cmp = {"oeq":operator.eq, "une":operator.ne, "olt":operator.lt, "ole":operator.le,
           "ogt":operator.gt, "oge":operator.ge}
    if op in cmp:
        return cmp[op](a, b)
    negative = math.copysign(1,a) != math.copysign(1,b)
    if op == "div" and b == 0.0:
        if math.isnan(a) or a == 0.0:
            return math.nan
        return -math.inf if negative else math.inf
    fn = {"add":operator.add, "sub":operator.sub, "mul":operator.mul, "div":operator.truediv}[op]
    if not math.isfinite(a) or not math.isfinite(b):
        return fn(a,b)
    exact = fn(Fraction(a), Fraction(b))
    if op in ("add", "sub"):
        negative = math.copysign(1,a) < 0 and math.copysign(1,b if op == "add" else -b) < 0
    return nearest(exact, ty, negative)


@dataclass
class Region:
    remaining: int
    live: bool = True


@dataclass
class Header:
    capacity: int
    used: int


@dataclass
class Packed:
    layout: str
    owner: Region
    length: int
    elements: dict = field(default_factory=dict)
    start: int = 0
    stride: int = 1
    constant: bool = False
    header: Header = None

    def address(self, i, known=False):
        require(self.owner.live, "invalid or expired list")
        if not 0 <= i < self.length:
            require(not known, "violated proven range")
            raise Trap("packed list index bounds")
        return self.start+i*self.stride

    def read(self, i, known=False):
        addr = self.address(i, known)
        require(addr in self.elements, "uninitialized read")
        return self.elements[addr]

    def view(self, offset, length):
        if length <= 0:
            return Packed(self.layout, Region(0), 0)
        self.address(offset+length-1)
        start = self.address(offset)
        return Packed(self.layout, self.owner, length, self.elements, start, self.stride, self.constant)


@dataclass
class Data:
    ty: str
    tag: int
    fields: list
    owner: Region = None


def live(value):
    if isinstance(value, Packed):
        require(value.owner.live, "invalid or expired list")
    if isinstance(value, Data) and value.owner:
        require(value.owner.live, "expired data or reference")
    return value


class Machine(Program):
    def __init__(self, text, inputs=(), fuel=100000, stop=None, effects=(), pool=1 << 30, trace=None, argv=(),
                 reverse_schedule=False):
        super().__init__(text)
        self.regions = []
        self.inputs = iter(inputs)
        self.output, self.stderr = bytearray(), bytearray()
        self.effects, self.observed = list(effects), []
        self.fuel, self.stop, self.pool, self.trace = fuel, stop, pool, trace
        self.counts = Counter()
        self.location = None
        self.worker = False
        self.reverse_schedule = reverse_schedule
        self.synchronizations = Counter()
        self.argv = [b"fast_main", *(s.encode("utf-8") for s in argv)]
        self.io_depth, self.io_error = 0, None

    def allocate(self, size):
        require(self.regions and not self.worker, "allocation without owned region")
        owner = self.regions[-1]
        cost = (max(1, size)+7) & ~7
        if cost > owner.remaining:
            raise Trap("region capacity exceeded")
        owner.remaining -= cost
        return owner

    def packed(self, ty, n, capacity=None):
        if n <= 0:
            return Packed(ty, Region(0), 0)
        capacity = n if capacity is None else capacity
        require(n <= capacity, "array capacity below size")
        owner = self.allocate(24+capacity*self.size(self.list_element(ty)))
        return Packed(ty, owner, n, header=Header(capacity,n))

    def values(self, array):
        while isinstance(array, Data):
            live(array)
            require(array.tag == 1, "invalid cons cell")
            yield live(array.fields[0])
            array = array.fields[1]
        live(array)
        for i in range(array.length):
            yield live(array.read(i))

    def extend(self, ty, old, extra, hint=None):
        # Only the last prefix in this region can consume spare capacity.
        # A previous prefix remains a view of the old length after appending.
        if isinstance(old, Packed) and old.header and old.owner is self.regions[-1]:
            h, n = old.header, old.length
            if n == h.used and n+len(extra) <= h.capacity:
                old.elements.update(enumerate(extra, n))
                h.used += len(extra)
                return Packed(ty, old.owner, h.used, old.elements, header=h)
        values = list(self.values(old))
        n, total = len(values), len(values)+len(extra)
        if hint is not None:
            capacity = 2*n if n else max(hint,1)
        else:
            capacity = max(total,2*n) if isinstance(old,Packed) and old.header else total
        result = self.packed(ty, total, capacity)
        result.elements.update(enumerate(values+extra))
        return result

    def io(self, op, args, ty):
        if op == "fast.ioTryEnter":
            self.io_depth += 1
        elif op == "fast.ioTryExit":
            require(self.io_depth > 0, "unbalanced IO handler")
            self.io_depth -= 1
        elif op == "fast.ioHasErr":
            return self.io_error is not None
        elif op == "fast.ioClearErr":
            self.io_error = None
        elif op == "fast.ioRaise":
            kind, handle, loc, msg, path, _ = args
            if not self.io_depth:
                reason = b": ".join(x for x in (loc,path,msg or b"IOError") if x)
                raise Trap(reason.decode("utf-8","replace"))
            self.io_error = dict(Kind=kind, Handle=handle, Loc=loc[:127], Msg=msg[:511], File=path[:511])
        elif op == "fast.ioZero":
            return {U:None, I:0, "bool":False, S:b"", "f32":0.0, "f64":0.0}[ty]
        else:
            require(self.io_error is not None, "no raised IO error")
            return self.io_error[op[len("fast.ioErr"):]]

    def atomic(self, op, args):
        a, i = args[:2]
        if op == "new":
            if a <= 0 or a > MAX//8-1:
                raise Trap("invalid atomic array length")
            return Data("atomic", 0, [a, i, {}], self.allocate(8*(a+1)))
        n, initial, cells = live(a).fields
        if not 0 <= i < n:
            raise Trap("invalid atomic index")
        old = cells.get(i, initial)
        if op in ("store","release","exchange"):
            cells[i] = args[2]
        elif op == "add":
            cells[i] = wrap(old+args[2])
        elif op == "cas" and old == args[2]:
            cells[i] = args[3]
        return None if op in ("store","release") else old

    def primitive(self, op, args, ty):
        if op.startswith("fast.wide."):
            return wide(op[10:], *args)
        if op in ("fast.ctpop","fast.ctlz","fast.cttz"):
            u = args[0] & MASK
            if op == "fast.ctpop":
                return u.bit_count()
            if op == "fast.ctlz":
                return 64-u.bit_length()
            return (u & -u).bit_length()-1 if u else 64
        if op in ("fast.umulHigh","fast.uquot","fast.urem"):
            x,y = (v & MASK for v in args)
            return wrap(x*y >> 64 if op == "fast.umulHigh" else divide(x,y,64,op == "fast.urem"))
        if op.startswith("fast.atomic."):
            return self.atomic(op[12:], args)
        if op in BINARY:
            result = BINARY[op](*args)
            return wrap(result) if type(result) is int else result
        if op in ("fast.shrI", "fast.ashrI", "fast.shlI"):
            x, n = args
            count = n & 63
            return wrap(x << count) if op == "fast.shlI" else (x & MASK if op == "fast.shrI" else x) >> count
        if op in ("fast.ule", "fast.ult", "fast.uge", "fast.ugt"):
            return getattr(operator,op[-2:])(args[0] & MASK, args[1] & MASK)
        if op == "fast.selectInt":
            return args[1] if args[0] else args[2]
        if op == "neg":
            return wrap(-args[0])
        if op in ("quot", "rem"):
            return divide(*args,64,op == "rem")
        if fp := FP_OP.fullmatch(op):
            return floating(fp[1], fp[2], args)
        if op.startswith("fast.io"):
            return self.io(op,args,ty)
        if op == "fast.argCount":
            return len(self.argv)
        if op == "fast.argAt":
            if not 0 <= args[0] < len(self.argv):
                raise Trap("argAt: index out of bounds")
            return self.argv[args[0]]
        if op == "fast.strAppend":
            self.allocate(len(args[0])+len(args[1]))
            return args[0]+args[1]
        if op == "fast.strToChars":
            chars = args[0].decode("utf-8")
            result = self.packed(ty, len(chars), len(args[0]))
            result.elements.update(enumerate(map(ord, chars)))
            return result
        if op == "fast.strFromChars":
            chars = list(self.values(args[0]))
            require(all(0 <= x <= 0x10ffff for x in chars), "invalid Unicode scalar")
            raw = "".join(map(chr,chars)).encode("utf-8")
            if raw:
                self.allocate(len(raw))
            return raw
        if op == "fast.readInt":
            return integer(next(self.inputs, None))
        if op == "fast.printInt":
            self.output.extend((str(args[0])+"\n").encode())
            return None
        if op in ("fast.putChar","fast.putStr"):
            fd, v, _ = args
            require(fd in (1,2), "unsupported file descriptor")
            dest = self.output if fd == 1 else self.stderr
            if op == "fast.putChar":
                require(0 <= v < 128, "non-ASCII putChar")
                v = bytes([v])
            dest.extend(v)
            return None
        if op == "fast.strLen":
            return len(args[0])
        if op in ("fast.strAt","fast.strAtKnown"):
            s, i = args
            if not 0 <= i < len(s):
                require(op == "fast.strAt", "violated proven range")
                raise Trap("strAt: index out of bounds")
            return s[i]
        if op == "fast.newRef":
            return Data(ty, 0, [args[0]], self.allocate(self.size(ty[4:-1])))
        if op == "fast.readRef":
            return live(args[0].fields[0])
        if op == "fast.writeRef":
            args[0].fields[0] = args[1]
            return None
        if op.startswith("ffi.call:"):
            index = len(self.observed)
            require(index < len(self.effects), "missing external call specification")
            event = self.effects[index]
            require(isinstance(event, dict) and event.get("name") == op.split(":")[1] and
                    event.get("args") == args and all(type(a) is int for a in event["args"]),
                    "external trace mismatch")
            answer = integer(event.get("result"))
            self.observed.append(dict(name=event["name"], args=args, result=answer))
            return answer
        if op == "fast.listAlloc":
            return self.packed(ty, args[0])
        if op == "fast.listSnoc":
            return self.extend(ty, args[1], [args[2]], args[0])
        array = args[0]
        if op == "fast.listAppend":
            if isinstance(array,Packed) and not array.length:
                return args[1]
            added = list(self.values(args[1]))
            return self.extend(ty, array, added) if added else array
        if op in ("fast.listConcat","fast.listConcatN"):
            parts = self.values(array) if op == "fast.listConcat" else args
            vals = [v for part in parts for v in self.values(part)]
            result = self.packed(ty,len(vals))
            result.elements.update(enumerate(vals))
            return result
        if isinstance(array,Data):
            if op == "fast.listSpan":
                return 0
            if op == "fast.listReverse":
                vals = list(self.values(array))
                result = self.packed(ty,len(vals))
                result.elements.update(enumerate(reversed(vals)))
                return result
            if op in ("fast.listPoke","fast.packedAt"):
                raise Trap("packed list index bounds")
        require(isinstance(array, Packed), "expected packed list")
        if op == "fast.reduceInt":
            method = args[1]
            require(method in range(6), "unknown reduction")
            combine = (operator.add,min,max,operator.xor,operator.or_,operator.and_)[method]
            acc = -1 if method == 5 else 0
            for i,v in enumerate(self.values(array)):
                acc = v if method in (1,2) and not i else wrap(combine(acc,v))
            return acc
        if op == "fast.listSpan":
            return array.length*array.stride
        if op == "fast.listSlice":
            return array.view(args[1], args[2])
        if op == "fast.listReverse":
            return Packed(ty, array.owner, array.length, array.elements,
                          array.start+(array.length-1)*array.stride, -array.stride, array.constant)
        if op == "fast.listPoke":
            require(not array.constant, "immutable literal")
            array.elements[array.address(args[1])] = args[2]
            return array
        if op == "fast.packedAtForward":
            require(array.stride == 1, "violated forward layout")
        return array.read(args[1], op != "fast.packedAt")

    def channel(self, fn, captures, result):
        """Alternate at synchronization events. Blocked endpoints retain their pending event."""
        queue, batch = deque(), ()
        tasks = [self.frames(fn, [i,*captures]) for i in (0,1)]
        pending, replies = [None,None], [None,None]
        while any(tasks):
            progress = False
            for role in ((1,0) if self.reverse_schedule else (0,1)):
                if tasks[role] is None:
                    continue
                if pending[role] is None:
                    try:
                        pending[role] = tasks[role].send(replies[role])
                    except StopIteration as done:
                        tasks[role] = None
                        result.elements[role] = done.value
                        progress = True
                        continue
                op, args, ty, self.location = pending[role]
                if op.startswith("fast.atomic."):
                    reply = self.primitive(op, args, ty)
                elif op in ("fast.channelSend","fast.channelBatch"):
                    n = 1 if op == "fast.channelSend" else args[0]
                    if not 1 <= n <= 4:
                        raise Trap("channel: invalid batch size")
                    if role != 0:
                        raise Trap("channel: send outside producer")
                    reply = int(tasks[1] is not None)
                    if reply:
                        if len(queue) == 1024:
                            continue
                        queue.append(tuple(args[:1] if op == "fast.channelSend" else args[1:n+1]))
                elif op == "fast.channelReceive":
                    if role != 1:
                        raise Trap("channel: receive outside consumer")
                    if not queue and tasks[0] is not None:
                        continue
                    batch = queue.popleft() if queue else ()
                    reply = batch[0] if batch else 0
                elif op == "fast.channelReceived":
                    if role != 1:
                        raise Trap("channel: status outside consumer")
                    reply = len(batch)
                else:
                    require(op == "fast.channelLane", "unknown synchronization")
                    if role != 1 or not 1 <= args[0] < len(batch):
                        raise Trap("channel: invalid batch lane")
                    reply = batch[args[0]]
                self.synchronizations[op] += 1
                replies[role], pending[role] = reply, None
                progress = True
            if not progress:
                raise Limit("blocked channel")
        return result

    def parallel(self, key, args, ty):
        require(not self.worker, "nested parallel call")
        mode, fn = key
        workers, source, *captures = args
        mapped = mode.startswith("map") or mode == "windowSum"
        if mapped and isinstance(source, Data):
            items = list(self.values(source))
            source = self.packed(source.ty, len(items))
            source.elements.update(enumerate(items))
        count = source.length if mapped else max(0,source)
        reducing = mode.endswith("Sum")
        result = 0 if reducing else self.packed(ty, count)
        if not 1 <= workers <= 64:
            raise Trap("parallel: workers must be in 1..64")
        self.worker = mode
        try:
            if mode == "channel":
                return self.channel(fn, captures, result)
            order = range(count)
            for i in reversed(order) if self.reverse_schedule else order:
                x = source.read(i) if mapped else i
                params = [x,i,*captures] if mode == "windowSum" else [x,*captures]
                value = self.call(fn, params)
                if reducing:
                    result = wrap(result+value)
                else:
                    result.elements[i] = value
        finally:
            self.worker = False
        return result

    def call(self, name, args):
        runner = self.frames(name, args)
        try:
            next(runner)
        except StopIteration as done:
            return done.value
        raise ValueError("unexpected synchronization")

    def frames(self, name, args):
        stack = [self.frame(name,args)]
        value = None
        while stack:
            try:
                action = stack[-1].send(value)
            except StopIteration as done:
                stack.pop()
                value = done.value
                continue
            if action[0] == "call":
                stack.append(self.frame(*action[1:]))
                value = None
            else:
                value = yield action
        return value

    def frame(self, name, args):
        params, _, body = self.functions[name]
        env = {k:v for (k,_),v in zip(params,args)}

        def get(key):
            lit = literal(key)
            if not lit:
                return live(env[key])
            t, v = lit
            if t in ("f32","f64"):
                return fp_bits(t,v)
            if t.startswith("list("):
                chars = v.decode("utf-8")
                return Packed(t, Region(0), len(chars), dict(enumerate(map(ord,chars))), constant=True)
            return v

        def eval_rhs(kind, key, tokens, ty):
            vals = [get(a) for a in tokens]
            if kind == "atom":
                return vals[0]
            if kind == "prim":
                if self.worker == "channel" and key.startswith(("fast.channel","fast.atomic.")):
                    return (yield key, vals, ty, self.location)
                return self.primitive(key, vals, ty)
            if kind == "parallel":
                return self.parallel(key, vals, ty)
            if kind == "call":
                return (yield "call", key, vals)
            if kind in ("alloc","con","const_cell"):
                ly = self.layouts[key[0]]
                if ly.element and key[1] == 0:
                    return Packed(ty, Region(0), 0)
                owner = self.allocate(ly.size) if kind == "alloc" else None
                return Data(ty, key[1], vals, owner)
            obj = vals[0]
            if kind == "tag":
                return int(obj.length > 0) if isinstance(obj, Packed) else obj.tag
            tag, field = key
            if isinstance(obj, Packed):
                require(tag == 1 and obj.length, "field on wrong tag")
                return obj.read(0) if field == 0 else obj.view(1, obj.length-1)
            require(obj.tag == tag, "field on wrong tag")
            return live(obj.fields[field])

        def execute(nodes):
            for pc, line, yes, no in nodes:
                self.location = (name, pc)
                if self.trace:
                    self.trace(name, pc, env, self)
                if self.stop == pc:
                    raise Limit("breakpoint")
                if self.fuel <= 0:
                    raise Limit("fuel")
                self.fuel -= 1
                self.counts[name] += 1
                if line == "continue":
                    return ("continue", None)
                if line.startswith("return "):
                    return ("return", get(line[7:]))
                if line.startswith(("panic ", "trap ")):
                    raise Trap(get(line.split(" ",1)[1]).decode("utf-8","replace"))
                if line.startswith("exit "):
                    raise Exit(get(line[5:]))
                if line == "loop {":
                    while True:
                        flow = yield from execute(yes)
                        if flow[0] != "continue":
                            return flow
                if line.startswith(("if ", "switch ")):
                    cond = get(line.split(" ",1)[1][:-2])
                    arm = yes.get(cond,yes[None]) if isinstance(yes, dict) else yes if cond else no
                    flow = yield from execute(arm)
                    if flow:
                        return flow
                    continue
                dst, ty, _, _ = BIND.fullmatch(line).groups()
                kind, key, tokens = self.operations[pc]
                if kind == "region":
                    size = get(tokens[0])
                    require(not self.worker, "worker region")
                    if size < 0:
                        raise Trap("region capacity must be non-negative")
                    if len(self.regions) >= 256:
                        raise Trap("region nesting depth exceeded")
                    if size > (self.regions[-1].remaining if self.regions else self.pool):
                        raise Trap("region capacity exceeded")
                    self.regions.append(Region(size))
                    env.pop(dst, None)
                    try:
                        flow = yield from execute(yes)
                    finally:
                        self.regions.pop().live = False
                    if flow:
                        return flow
                    value = get(dst)
                else:
                    value = yield from eval_rhs(kind, key, tokens, ty)
                env[dst] = live(value)

        flow = yield from execute(body)
        require(flow and flow[0] == "return", "missing function return")
        return live(flow[1])

    def run(self):
        status, reason, exit_code = "returned", None, 0
        try:
            self.check()
            self.call(self.entry, [None])
            require(len(self.observed) == len(self.effects), "unused external call specification")
        except Trap as error:
            status, reason, exit_code = "trap", str(error), 1
            self.stderr.extend(reason.encode("utf-8")+b"\n")
        except Exit as error:
            status, exit_code = "exit", error.args[0]
        except (Limit, RecursionError) as error:
            status, reason, exit_code = "incomplete", str(error), None
        except ValueError as error:
            status, reason, exit_code = "unsupported", str(error), None
        return dict(status=status, reason=reason, stdout=self.output.decode("utf-8","replace"),
                    stderr=self.stderr.decode("utf-8","replace"), stdout_hex=self.output.hex(),
                    stderr_hex=self.stderr.hex(), exit_code=exit_code, effects=self.observed,
                    location=self.location, steps=dict(self.counts.most_common()),
                    synchronizations=dict(self.synchronizations))


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("dump", type=Path)
    parser.add_argument("inputs", type=int, nargs="*")
    parser.add_argument("--fuel", type=int, default=100000)
    parser.add_argument("--break-line", type=int)
    parser.add_argument("--effects", type=Path, help="ordered JSON list of external call observations")
    parser.add_argument("--check", action="store_true", help="check all bodies without execution")
    parser.add_argument("--arg", action="append", default=[], help="append a program argument")
    parser.add_argument("--reverse-schedule", action="store_true")
    args = parser.parse_args()
    try:
        effects = json.loads(args.effects.read_text(encoding="utf-8")) if args.effects else []
        require(isinstance(effects, list), "expected array of external calls")
        machine = Machine(args.dump.read_text(encoding="utf-8"), args.inputs, args.fuel, args.break_line, effects,
                          argv=args.arg, reverse_schedule=args.reverse_schedule)
        if args.check:
            machine.check()
            result = dict(status="checked", functions=len(machine.functions), layouts=len(machine.layouts))
        else:
            result = machine.run()
    except (ValueError, OSError, RecursionError) as error:
        result = dict(status="unsupported", reason=str(error))
    print(json.dumps(result))
    return {"returned": 0, "checked": 0, "trap": 1, "exit": 0}.get(result["status"], 2)


if __name__ == "__main__":
    sys.exit(main())
