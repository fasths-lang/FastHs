"""A strict executable semantics for the typed AST emitted by generate.py.

This interpreter consumes no compiler trees, generated IR, or FastPrelude code.
The grammar only generates bounded loops, valid ref accesses and small regions.
Allocation capacity, native ABI and arbitrary Haskell are outside this model.
"""
import math
import operator
import struct
from dataclasses import dataclass

MIN = -(1 << 63)
MAX = (1 << 63) - 1


def signed(n):
    return (n - MIN) % (1 << 64) + MIN


class Trap(Exception):
    """A fatal runtime error, distinct from catchable IO errors."""


class Raised(Exception):
    pass


def division(op, a, b):
    if b == 0:
        raise Trap("divide by zero")
    if a == MIN and b == -1:
        if op == "quot":
            raise Trap("arithmetic overflow")
        return 0
    q = abs(a) // abs(b)
    if (a < 0) != (b < 0):
        q = -q
    return q if op == "quot" else a - q * b


def from_bits(ty, n):
    fmt = ">f" if ty == "Float" else ">d"
    size = struct.calcsize(fmt)
    return struct.unpack(fmt, (n % (1 << (8 * size))).to_bytes(size, "big"))[0]


def to_bits(ty, x):
    fmt = ">f" if ty == "Float" else ">d"
    try:
        raw = struct.pack(fmt, x)
    except OverflowError:
        raw = struct.pack(fmt, math.copysign(math.inf, x))
    return signed(int.from_bytes(raw, "big"))


def fp_div(a, b):
    if b != 0.0 or math.isnan(a):
        return a / b if b != 0.0 else math.nan
    if a == 0.0:
        return math.nan
    return math.copysign(math.inf, a * math.copysign(1.0, b))


@dataclass(frozen=True)
class Expr:
    ty: str
    op: str
    args: tuple = ()
    value: object = None

    def walk(self):
        yield self
        for x in self.args:
            yield from x.walk()


@dataclass(frozen=True)
class Action:
    op: str
    args: tuple = ()


@dataclass(frozen=True)
class Observation:
    code: int
    stdout: str
    stderr: str


@dataclass(frozen=True)
class Program:
    family: str
    number: int
    body: tuple

    @property
    def stdin(self):
        return f"{self.number}\n"


OPS = {"+": operator.add, "-": operator.sub, "*": operator.mul,
       "/": fp_div, "<": operator.lt, "==": operator.eq, "/=": operator.ne}


def evaluate(e, env):
    op, arg, val = e.op, e.args, e.value
    if op == "literal":
        return val
    if op == "var":
        return env[val]
    if op == "if":
        return evaluate(arg[1] if evaluate(arg[0], env) else arg[2], env)
    if op == "twice":
        x = evaluate(arg[1], env)
        for _ in range(2):
            x = evaluate(arg[0], dict(env, x=x))
        return x
    if op == "fold":
        acc = evaluate(arg[3], env)
        lo, hi = (evaluate(x, env) for x in arg[1:3])
        xs = [evaluate(arg[0], dict(env, x=x)) for x in range(lo, hi + 1)]
        ys = [x for x in xs if x % 2 != 0]
        if val:
            ys.reverse()
        for y in ys:
            acc = signed(131 * acc + y)
        return acc

    # Function arguments and constructor fields are evaluated left-to-right,
    # including the argument of a function whose result ignores it.
    vs = [evaluate(x, env) for x in arg]
    if op in OPS:
        out = OPS[op](*vs)
        if e.ty == "Int":
            return signed(out)
        if e.ty == "Float":
            return from_bits("Float", to_bits("Float", out))
        return out
    if op in ("quot", "rem"):
        return division(op, *vs)
    if op == "fromBits":
        return from_bits(e.ty, vs[0])
    if op == "bits":
        # NaN payload and sign are unspecified. All other bits are observed.
        return 13 if math.isnan(vs[0]) else to_bits(arg[0].ty, vs[0])
    if op == "absent":
        return ("Absent",)
    if op == "pair":
        return ("Pair", *vs)
    if op == "match":
        obj = vs[0]
        if obj[0] == "Absent":
            return -7
        _, n, flag, delta = obj
        return signed(n + delta if flag else n - delta)
    if op == "keep":
        return vs[0]
    if op == "discard":
        return 9
    if op == "score":
        if arg[0].ty == "Bool":
            return 17 if vs[0] else -1
        return signed(3 * vs[0] - 1)
    if op == "loop":
        count, acc = vs
        for i in range(count, 0, -1):
            acc = signed(acc * 5 + i)
        return acc
    raise ValueError(f"unknown expression {op}")


def interpret(program):
    out = []

    def execute(body, scope):
        env = scope.copy()
        for action in body:
            op, arg = action.op, action.args
            if op in ("print", "mirror"):
                out.append(f"{evaluate(arg[0], env)}\n")
            elif op == "sequence":
                # (>>) evaluates both IO arguments before executing either.
                values = [evaluate(e, env) for e in arg]
                out.extend(f"{v}\n" for v in values)
            elif op == "region":
                execute(arg[0], env)
            elif op == "new":
                env[arg[0]] = [evaluate(arg[1], env)]
            elif op == "get":
                env[arg[0]] = env[arg[1]][0]
            elif op == "write":
                env[arg[0]][0] = evaluate(arg[1], env)
            elif op == "raise":
                raise Raised()
            elif op == "catch":
                try:
                    execute(arg[0], env)
                except Raised:
                    execute(arg[1], env)
            else:
                raise ValueError(f"unknown action {op}")

    try:
        execute(program.body, {"n": program.number})
    except Trap as err:
        return Observation(1, "".join(out), f"{err}\n")
    return Observation(0, "".join(out), "")
