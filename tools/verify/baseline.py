"""Mandatory checks over FastHs LLVM, including programs without user contracts."""

from collections import defaultdict
import re

import z3

from ir import (ASSIGN, BINARY, BRANCH, COMPARE, DIVS, SHIFTS, VALUE, constant,
                edges, operand, scalar)
from proof import require


def allocator(proof, fun):
    # The only pointer operations here are reads of the region bounds, the
    # advance and the commit. Check the actual SSA calculation between them.
    start = fun.blocks[fun.start]
    require(fun.header == "define internal ptr @fh_alloc(i64 %size) alwaysinline {"
            and len(fun.blocks) == 3 and start[:2] == [
                "%p = load ptr, ptr @fast_rt_cur_ptr", "%end = load ptr, ptr @fast_rt_cur_end"]
            and fun.blocks.get("fast") == [
                "%next = getelementptr inbounds i8, ptr %p, i64 %req",
                "store ptr %next, ptr @fast_rt_cur_ptr", "ret ptr %p"]
            and fun.blocks.get("slow") == [
                "%r = call ptr @fast_rt_alloc(i64 %size)", "ret ptr %r"],
            "unrecognized allocator protocol")
    size, p, end = z3.BitVecs("size cursor end", 64)
    env = {"%size": size}
    casts = {"ptrtoint ptr %p to i64": p, "ptrtoint ptr %end to i64": end}
    for line in start[2:-1]:
        match = ASSIGN.fullmatch(line)
        require(match and match[1] not in env, "allocator instruction " + line)
        dst, rhs = match.groups()
        env[dst] = casts[rhs] if rhs in casts else scalar(rhs, lambda v, b: operand(env, v, b))
    branch = BRANCH.fullmatch(start[-1])
    require(branch and branch.groups()[1:] == ("fast", "slow"), "allocator branch")
    fast, req = operand(env, branch[1], 1), operand(env, "%req", 64)
    # Prove rounding and the guard separately. With p <= end the unsigned
    # difference is exact, so req <= end - p also excludes cursor wraparound.
    expected = z3.If(size == 0, 8, ((size - 1) | 7) + 1)
    inputs = dict(size=size, cursor=p, end=end)
    bad = z3.Or(req != expected, req == 0, (req & 7) != 0, z3.ULT(req, size))
    proof.check("allocator rounding", z3.And(size >= 0, bad), entry=fun.name, inputs=inputs)
    fits = z3.And(size >= 0, z3.ULE(req, end - p))
    proof.check("allocator bounds", z3.And(z3.ULE(p, end), fast != fits),
                entry=fun.name, inputs=inputs)
    proof.check("allocator fast path reachable", z3.And(size == 8, p == 8, end == 16, fast),
                entry=fun.name, witness=True)


PARTIAL = re.compile(r"\b(?:shl|lshr|ashr|sdiv|srem|udiv|urem)\b ")
VECTOR = re.compile(rf"(\w+) <(\d+) x i64> ({VALUE}|<[^>]+>), ({VALUE}|<[^>]+>)")
REGION = re.compile(r"(?:tail )?call void @fast_rt_region_(enter|exit)\((.*)\)")


def guard_failure(op, x, y):
    if op in SHIFTS:
        return z3.UGE(y, y.size())
    if op in ("sdiv", "srem"):
        return z3.Or(y == 0, z3.And(x == -(1 << (x.size()-1)), y == -1))
    return y == 0


def vector_lanes(value, width):
    require(value.startswith("<") and value.endswith(">"), "unknown vector shift count")
    lanes = value[1:-1].split(", ")
    require(len(lanes) == width and all(re.fullmatch(r"i64 -?\d+", x) for x in lanes),
            "unmodeled vector literal")
    return [int(x[4:]) for x in lanes]


def check_site(proof, fun, label, rhs, defs, pred, constants):
    # Scalar shifts and vector shift masks use a fresh arbitrary input per
    # distinct mask. One proof covers identical obligations across all lanes.
    match = VECTOR.fullmatch(rhs)
    if match:
        op, lanes, _, count = match.groups()
        require(op in SHIFTS and int(lanes) in (2, 4, 8), rhs)
        masked = count.startswith("%")
        if masked:
            mask = VECTOR.fullmatch(defs.get(count, ""))
            require(mask and mask[1] == "and" and mask[2] == lanes, "missing vector mask")
            count = mask[4]
        for value in vector_lanes(count, int(lanes)):
            constants.setdefault((op, masked, value, 64), (fun.name, rhs))
        return int(lanes)

    match = BINARY.fullmatch(rhs)
    require(match and match[2] in ("64", "128") and match[1] in SHIFTS | DIVS, rhs)
    op, width, dividend, divisor = match.groups()
    bits = int(width)
    if op in SHIFTS:
        if divisor.startswith("%"):
            mask = BINARY.fullmatch(defs.get(divisor, ""))
            require(mask and mask[1] == "and" and mask[2] == width
                    and re.fullmatch(r"-?\d+", mask[4]), "missing scalar shift mask " + rhs)
            constants.setdefault((op, True, int(mask[4]), bits), (fun.name, rhs))
        else:
            constants.setdefault((op, False, int(divisor), bits), (fun.name, rhs))
        return 1
    if not divisor.startswith("%") and int(divisor) not in (0, -1):
        constants.setdefault((op, False, int(divisor), bits), (fun.name, rhs))
        return 1

    # Overapproximate operands by independent values (sharing identical SSA
    # names). Only use predicates that must hold on entry to this block.
    inputs = {}

    def read(value, bits):
        if not value.startswith("%"):
            return constant(value, bits)
        if value not in inputs:
            inputs[value] = z3.BitVec(value, bits) if bits != 1 else z3.Bool(value)
        return inputs[value]

    def predicate(value, depth=0):
        expr = defs.get(value, "")
        if depth < 3 and expr.startswith(("and i1 ", "or i1 ", "xor i1 ")):
            return scalar(expr, lambda v, _: predicate(v, depth+1))
        if (cmp := COMPARE.fullmatch(expr)) and cmp[2] in ("64", "128"):
            return scalar(expr, read)
        return read(value, 1)

    path = []
    for _ in range(2):
        if len(pred[label]) != 1:
            break
        parent = pred[label][0]
        branch = BRANCH.fullmatch(fun.blocks[parent][-1])
        if branch:
            guard = predicate(branch[1])
            path.append(guard if branch[2] == label else z3.Not(guard))
        label = parent
    violation = guard_failure(op, read(dividend, bits), read(divisor, bits))
    proof.check("guarded " + rhs, z3.And(*path, violation), entry=fun.name, inputs=inputs)
    return 1


def graph(fun, transitions, stats):
    # Infer an integer depth offset from entry along a spanning tree. Check
    # every other edge against it, including loop latches and joins. Identical
    # transition equations are proved once for the entire module.
    pred, succ, effects, sites = defaultdict(list), {}, {}, []
    for label, lines in fun.blocks.items():
        succ[label] = edges(lines[-1])
        for target in succ[label]:
            require(target in fun.blocks, "unknown block " + target)
            pred[target].append(label)
        delta = floor = 0
        for line in lines[:-1]:
            if "@fast_rt_region_" in line and ("@fast_rt_region_enter(" in line or "@fast_rt_region_exit(" in line):
                call = REGION.fullmatch(line)
                require(call, line)
                delta += 1 if call[1] == "enter" else -1
                floor = min(floor, delta)
                stats["region_calls"] += 1
            # Every opcode in PARTIAL contains one of these substrings.
            # Avoid a word-boundary regex scan on unrelated instructions.
            if ("sh" in line or "div " in line or "rem " in line) and PARTIAL.search(line):
                instr = ASSIGN.fullmatch(line)
                require(instr, line)
                sites.append((label, instr[2]))
        effects[label] = delta, floor
    depth, todo = {fun.start: 0}, [fun.start]
    while todo:
        label = todo.pop()
        before = depth[label]
        delta, floor = effects[label]
        after = before + delta
        stats["blocks"] += 1
        for target in succ[label]:
            if target not in depth:
                depth[target] = after
                todo.append(target)
            transitions.setdefault((before, floor, delta, depth[target]), (fun.name, label))
            stats["edges"] += 1
        if not succ[label]:
            # A non-returning trap need not restore the incoming region.
            expected = 0 if fun.blocks[label][-1].startswith("ret ") else after
            transitions.setdefault((before, floor, delta, expected), (fun.name, label))
    return pred, sites


def mandatory(proof, functions, report):
    allocator(proof, functions["fh_alloc"])
    transitions, constants = {}, {}
    stats = report["baseline"] = dict(functions=len(functions), blocks=0, edges=0,
                                      region_calls=0, integer_sites=0, lanes=0)
    for fun in functions.values():
        pred, sites = graph(fun, transitions, stats)
        if sites:
            defs = {m[1]: m[2] for lines in fun.blocks.values() for line in lines
                    if (m := ASSIGN.fullmatch(line))}
            for label, rhs in sites:
                stats["integer_sites"] += 1
                stats["lanes"] += check_site(proof, fun, label, rhs, defs, pred, constants)

    for (before, floor, delta, expected), (name, label) in transitions.items():
        offset = z3.BitVecVal(before, 64)
        proof.check(f"region balance {label or 'entry'} ({before},{floor},{delta},{expected})",
                    z3.Or(offset + floor < 0, offset + delta != expected), entry=name)
    for (op, masked, value, bits), (name, rhs) in constants.items():
        x, y = z3.BitVecs("operand count", bits)
        count = y & value if masked else z3.BitVecVal(value, bits)
        detail = f" under mask {value}" if masked else ""
        proof.check("defined " + rhs + detail, guard_failure(op, x, count), entry=name,
                    inputs=dict(operand=x, count=y) if masked else dict(operand=x))
