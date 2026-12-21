"""Reader for FastHs's pre-Clang LLVM dialect and scalar bit-vector semantics.

This is private to the compiler. It assumes well-formed SSA from FastHs.
Structural checks visit all definitions. A contract additionally requires
a model for every instruction executed in the selected call graph.
"""

from dataclasses import dataclass
import operator
import re

import z3

from proof import require, Refused

NAME = r"[-a-zA-Z0-9_.$]+"
LABEL = re.compile(NAME)
HEADER = re.compile(rf"define .+ @({NAME})\(.*\).* \{{")
VALUE = rf"(?:%{NAME}|-?\d+|true|false)"
BRANCH = re.compile(rf"br i1 ({VALUE}), label %({NAME}), label %({NAME})")
JUMP = re.compile(rf"br label %({NAME})(?:, !llvm\.loop !\d+)?")
SWITCH = re.compile(rf"switch i(\d+) ({VALUE}), label %({NAME}) \[(.*)\]")
CASE = re.compile(rf" i(\d+) (-?\d+), label %({NAME})")
ASSIGN = re.compile(rf"(%{NAME}) = (.+)")


@dataclass
class Function:
    header: str
    name: str
    blocks: dict

    @property
    def start(self):
        return next(iter(self.blocks))


def functions(text):
    result = {}
    header = None
    # Only the parser sees normalized line endings. Keep the original
    # bytes for the digest and linker, including CRLF mutation fixtures.
    if "\r" in text:
        text = text.replace("\r\n", "\n").removesuffix("\r")
    for raw in text.split("\n"):
        if header is None:
            if not raw.lstrip().startswith("define "):
                continue
            match = HEADER.fullmatch(raw)
            require(match and match[1] not in result, "invalid or duplicate function " + raw)
            header, name, blocks, label, lines = raw, match[1], {}, "", []
            continue
        line = raw.partition(";")[0].strip() if ";" in raw else raw.strip()
        if not line:
            continue
        if line[-1] == ":" or line == "}":
            if lines:
                blocks[label] = lines
            else:
                require(label == "" and line != "}", "empty block in " + name)
            if line == "}":
                result[name] = Function(header, name, blocks)
                header = None
            else:
                label, lines = line[:-1], []
                require(LABEL.fullmatch(label) and label not in blocks, "invalid label " + label)
        elif line == "]":
            require(lines and any(x.startswith("switch ") for x in lines), "invalid switch")
            i = next(i for i, x in enumerate(lines) if x.startswith("switch "))
            lines[i:] = [" ".join(lines[i:]) + " ]"]
        else:
            lines.append(line)
    require(header is None and "fh_alloc" in result and "fast_main" in result,
            "missing FastHs allocator or main wrapper, or truncated IR")
    return result


def edges(term):
    """Return the complete successor list. Preserve duplicate edges."""
    if term.startswith("ret ") or term == "unreachable":
        return ()
    if match := JUMP.fullmatch(term):
        return (match[1],)
    if match := BRANCH.fullmatch(term):
        return match[2], match[3]
    if match := SWITCH.fullmatch(term):
        cases = match[4].rstrip()
        require(not CASE.sub("", cases), "unsupported switch cases")
        return (match[3], *(m[3] for m in CASE.finditer(cases)))
    raise Refused("unsupported", "unmodeled control flow " + term)


def constant(value, bits):
    if value in ("true", "false"):
        require(bits == 1, "invalid boolean width")
        return z3.BoolVal(value == "true")
    require(re.fullmatch(r"-?\d+", value), "unsupported operand " + value)
    return z3.BoolVal(bool(int(value) & 1)) if bits == 1 else z3.BitVecVal(int(value), bits)


def operand(env, value, bits):
    if not value.startswith("%"):
        return constant(value, bits)
    term = env.get(value)
    require((z3.is_bool(term) if bits == 1 else z3.is_bv(term) and term.size() == bits),
            "undefined or mistyped operand " + value)
    return term


OPS = {"add": operator.add, "sub": operator.sub, "mul": operator.mul,
       "and": operator.and_, "or": operator.or_, "xor": operator.xor,
       "shl": operator.lshift, "lshr": z3.LShR, "ashr": operator.rshift,
       "sdiv": operator.truediv, "srem": z3.SRem, "udiv": z3.UDiv, "urem": z3.URem}
CMP = {"eq": operator.eq, "ne": operator.ne, "slt": operator.lt, "sle": operator.le,
       "sgt": operator.gt, "sge": operator.ge, "ult": z3.ULT, "ule": z3.ULE,
       "ugt": z3.UGT, "uge": z3.UGE}
SHIFTS = {"shl", "lshr", "ashr"}
DIVS = {"sdiv", "srem", "udiv", "urem"}
BINARY = re.compile(rf"(\w+) i(\d+) ({VALUE}), ({VALUE})")
COMPARE = re.compile(rf"icmp (\w+) i(\d+) ({VALUE}), ({VALUE})")
SELECT = re.compile(rf"select i1 ({VALUE}), i(\d+) ({VALUE}), i\2 ({VALUE})")
CAST = re.compile(rf"(zext|sext|trunc) i(\d+) ({VALUE}) to i(\d+)")


def scalar(rhs, read):
    """Partial arithmetic is valid only after the mandatory guard proof."""
    if match := BINARY.fullmatch(rhs):
        op, bits = match[1], int(match[2])
        require(op in OPS and (bits != 1 or op in ("xor", "and", "or")), rhs)
        return OPS[op](read(match[3], bits), read(match[4], bits))
    if match := COMPARE.fullmatch(rhs):
        op, bits = match[1], int(match[2])
        require(op in CMP and (bits != 1 or op in ("eq", "ne")), rhs)
        return CMP[op](read(match[3], bits), read(match[4], bits))
    if match := SELECT.fullmatch(rhs):
        bits = int(match[2])
        return z3.If(read(match[1], 1), read(match[3], bits), read(match[4], bits))
    if match := CAST.fullmatch(rhs):
        src, dst = int(match[2]), int(match[4])
        value = read(match[3], src)
        if match[1] == "trunc":
            require(dst < src, rhs)
            low = z3.Extract(dst - 1, 0, value)
            return low == 1 if dst == 1 else low
        require(src < dst, rhs)
        if src == 1:
            value = z3.If(value, z3.BitVecVal(1, 1), z3.BitVecVal(0, 1))
        return (z3.ZeroExt if match[1] == "zext" else z3.SignExt)(dst - src, value)
    raise Refused("unsupported", "unmodeled computation " + rhs)


def bit_count(op, x):
    """Defined-at-zero LLVM semantics. Counts have the width of their input."""
    width = x.size()
    if op == "ctpop":
        return sum(z3.ZeroExt(width - 1, z3.Extract(i, i, x)) for i in range(width))
    require(op in ("cttz", "ctlz"), "unknown count intrinsic")
    count = z3.BitVecVal(width, width)
    for i in reversed(range(width)):
        bit = i if op == "cttz" else width - i - 1
        count = z3.If(z3.Extract(bit, bit, x) == 1, i, count)
    return count
