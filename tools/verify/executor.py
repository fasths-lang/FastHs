"""Exact symbolic execution of acyclic scalar FastHs exports."""

import re
import z3

from ir import (ASSIGN, BRANCH, CASE, JUMP, NAME, SWITCH, VALUE, constant,
                bit_count, operand, scalar)
from proof import require

HEADER = re.compile(rf"define (?:internal (?:fastcc )?|zeroext )?i(1|8|64|128) @{NAME}\(([^)]*)\)"
                    r"(?: inlinehint)?(?: nounwind)? \{")
ARG = re.compile(rf"i(1|8|64|128) (?:zeroext )?({VALUE})")
CALL = re.compile(rf"(?:tail )?call (?:fastcc )?i(1|8|64|128) @({NAME})\((.*)\)")
RET = re.compile(rf"ret i(1|8|64|128) ({VALUE})")
SLOT = re.compile(r"alloca i(1|8|64|128)(?:, align \d+)?")
STORE = re.compile(rf"store i(1|8|64|128) ({VALUE}), ptr (%{NAME})")
LOAD = re.compile(rf"load i(1|8|64|128), ptr (%{NAME})")
PHI = re.compile(r"phi i(1|8|64|128) (.+)")
INCOMING = re.compile(rf"\[ ({VALUE}), %({NAME}) \]")
COUNT = re.compile(rf"(?:tail )?call i64 @llvm\.(ctpop|ctlz|cttz)\.i64\(i64 ({VALUE})(, i1 false)?\)")
TRAP = re.compile(r"call void @fast_rt_(?:panic|panic_str|exit)\(.*\)")


def arguments(text):
    result = []
    for part in (text.split(", ") if text else []):
        match = ARG.fullmatch(part)
        require(match, "non-scalar argument " + part)
        result.append((int(match[1]), match[2]))
    return result


def signature(fun):
    header = HEADER.fullmatch(fun.header)
    require(header, "unsupported scalar signature " + fun.header)
    return int(header[1]), arguments(header[2])


def export_signature(fun):
    width, params = signature(fun)
    require(not fun.header.startswith("define internal ") and width in (8, 64)
            and all(w in (8, 64) for w, _ in params), "expected an Int or Bool export")
    # Bool and Word8 have the same C width. Require the actual FastHs Bool
    # conversions and a one-to-one argument list (no extra IO world token).
    body = fun.blocks[fun.start]
    args, conversions = [], []
    for i, (bits, param) in enumerate(params):
        if bits == 8:
            conversions.append(f"%ha{i} = icmp ne i8 {param}, 0")
            args.append(f"i1 %ha{i}")
        else:
            args.append(f"i64 {param}")
    result = "i1" if width == 8 else "i64"
    call = rf"%hr = call (?:fastcc )?{result} @{NAME}\({re.escape(', '.join(args))}\)"
    end = ["%cr = zext i1 %hr to i8", "ret i8 %cr"] if width == 8 else ["ret i64 %hr"]
    n = len(conversions)
    require(len(fun.blocks) == 1 and len(body) > n and body[:n] == conversions
            and re.fullmatch(call, body[n]) and body[n+1:] == end, "unsupported export " + fun.name)
    return width, params


class Executor:
    def __init__(self, functions):
        self.functions = functions
        self.remaining = 10000

    def call(self, name, args, stack=()):
        require(name in self.functions, "external call to " + name)
        require(name not in stack and len(stack) < 64, "recursive or deep call to " + name)
        fun = self.functions[name]
        result_width, params = signature(fun)
        require(len(params) == len(args), "arity mismatch " + name)
        initial = {param: arg for (_, param), arg in zip(params, args)}
        for width, param in params:
            operand(initial, param, width)
        # Each work item owns a path-local SSA environment and scalar slots.
        # A return from a callee is usable only on paths where it returned.
        todo = [(fun.start, (), initial, {}, z3.BoolVal(True))]
        returned = z3.BoolVal(False)
        result = constant("0", result_width)
        while todo:
            label, history, env, slots, path = todo.pop()
            require(label not in history, "loop in " + name)
            lines = fun.blocks[label]
            self.remaining -= len(lines)
            require(self.remaining >= 0, "contract path budget exceeded")

            def read(value, bits):
                return operand(env, value, bits)

            def push(target, condition):
                todo.append((target, history + (label,), env.copy(), slots.copy(),
                             z3.And(path, condition)))

            for line in lines[:-1]:
                if TRAP.fullmatch(line):
                    require(line == lines[-2] and lines[-1] == "unreachable",
                            "unexpected trap sequence")
                    break
                if store := STORE.fullmatch(line):
                    bits, value, addr = store.groups()
                    require(addr in slots and slots[addr][0] == bits, "nonlocal store " + line)
                    slots[addr] = bits, read(value, int(bits))
                    continue
                assignment = ASSIGN.fullmatch(line)
                require(assignment, "unsupported effect in " + name + " " + line)
                dst, rhs = assignment.groups()
                require(dst not in env and dst not in slots, "duplicate definition " + dst)
                if slot := SLOT.fullmatch(rhs):
                    slots[dst] = slot[1], None
                    continue
                if load := LOAD.fullmatch(rhs):
                    bits, addr = load.groups()
                    require(addr in slots and slots[addr][0] == bits and slots[addr][1] is not None,
                            "nonlocal or uninitialized load " + rhs)
                    value = slots[addr][1]
                elif phi := PHI.fullmatch(rhs):
                    parts = re.split(r"(?<=\]), (?=\[)", phi[2])
                    incoming = [INCOMING.fullmatch(x) for x in parts]
                    require(history and all(incoming), rhs)
                    chosen = [m[1] for m in incoming if m[2] == history[-1]]
                    require(len(chosen) == 1, "incomplete phi " + rhs)
                    value = read(chosen[0], int(phi[1]))
                elif intrinsic := COUNT.fullmatch(rhs):
                    op, arg, defined = intrinsic.groups()
                    require((op == "ctpop") == (defined is None)
                            and f"llvm.{op}.i64" not in self.functions, rhs)
                    value = bit_count(op, read(arg, 64))
                elif callee := CALL.fullmatch(rhs):
                    actuals = [read(v, bits) for bits, v in arguments(callee[3])]
                    ok, value = self.call(callee[2], actuals, stack + (name,))
                    path = z3.And(path, ok)
                else:
                    value = scalar(rhs, read)
                env[dst] = value
            term = lines[-1]
            if ret := RET.fullmatch(term):
                require(int(ret[1]) == result_width, "wrong result width in " + name)
                result = z3.If(path, read(ret[2], result_width), result)
                returned = z3.Or(returned, path)
            elif jump := JUMP.fullmatch(term):
                push(jump[1], True)
            elif branch := BRANCH.fullmatch(term):
                condition = read(branch[1], 1)
                push(branch[2], condition)
                push(branch[3], z3.Not(condition))
            elif switch := SWITCH.fullmatch(term):
                bits = int(switch[1])
                key, other = read(switch[2], bits), z3.BoolVal(True)
                for case in CASE.finditer(switch[4]):
                    require(int(case[1]) == bits, term)
                    test = key == constant(case[2], bits)
                    push(case[3], test)
                    other = z3.And(other, z3.Not(test))
                push(switch[3], other)
            else:
                require(term == "unreachable", "unsupported terminator " + term)
        return returned, result
