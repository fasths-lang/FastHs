"""Check Clang's PTX reduction regions for the reviewed 128-thread launches.

Interpret integer addresses and predicates per thread, following forward branches
between barriers. Track input multiplicity through shuffles and FP operations.
Outside these regions the source contracts and the differential runs apply.
"""
import re

OPS = {"rmsnorm": ["add"], "softmax": ["max", "add"], "metrics": ["max", "add", "max"]}


def check(condition, message):
    if not condition:
        raise ValueError("reduction PTX: " + message)


def validate(name, body):
    scratch, = re.findall(r"\.shared\s+\.align 4 \.b8 (\w+)\[128\];", body)
    lines = [s.split("//")[0].strip() for s in body.splitlines()]
    code = [s.rstrip(";") for s in lines if s]
    labels = {s[:-1]: i for i, s in enumerate(code) if s.endswith(":")}
    barriers = [i for i, s in enumerate(code) if re.fullmatch(r"bar.sync\s+0", s)]
    check(len(barriers) == 3*len(OPS[name]), "barrier count")
    threads = range(128)
    regs = [{scratch: 0, "%tid.x": i, "%ntid.x": 128} for i in threads]
    for line in code[:barriers[0]]:
        m = re.fullmatch(r"mov.u32\s+(%r\d+), (%n?tid.x)", line)
        if m:
            for r in regs:
                r[m[1]] = r[m[2]]

    for phase, combine in enumerate(OPS[name]):
        a, b, c = barriers[phase*3:phase*3+3]
        memory = {}
        for stage, (start, end) in enumerate(((a, b), (b, c))):
            live = [start+1]*128
            accesses = []
            shifts = []
            for pc in range(start+1, end):
                line = code[pc]
                if line.endswith(":"):
                    continue
                active = [i for i in threads if live[i] <= pc]
                branch = re.fullmatch(r"@(%p\d+) bra\s+(\S+)", line)
                if branch:
                    target = labels[branch[2]]
                    check(pc < target < end, "branch escapes stage")
                    for i in active:
                        if regs[i][branch[1]]:
                            live[i] = target
                    continue
                op, operands = line.split(None, 1)
                dest, *args = operands.split(", ")
                if op == "shfl.sync.down.b32":
                    src, delta, clamp, mask = args
                    check(active == list(range(32 if stage else 128)), "partial warp")
                    if not shifts and not stage:
                        for i in active:
                            regs[i][src] = (i,)
                    check(len(shifts) < 5, "extra shuffle")
                    step = 16 >> len(shifts)
                    shifts.append(step)
                    inputs = [regs[i][src] for i in active]
                    for i in active:
                        r = regs[i]
                        check(r[delta] == step and clamp == "31" and r[mask] == -1, "shuffle mask or delta")
                        r[dest] = inputs[i+step if i%32+step < 32 else i]
                    continue
                for i in active:
                    r = regs[i]
                    def get(x):
                        return int(x) if re.fullmatch(r"-?\d+", x) else r[x]
                    x = args[0]
                    if op in ("mov.b32", "mov.u32", "mov.u64"):
                        r[dest] = get(x)
                    elif op == "mov.f32":
                        check(x == ("0f00000000" if combine == "add" else "0fFF800000"), "wrong padding")
                        r[dest] = ()
                    elif op == combine+".f32":
                        r[dest] = r[x]+r[args[1]]
                    elif op == "st.shared.f32":
                        offset = get(dest[1:-1])
                        accesses.append(("W", i, offset))
                        memory[offset] = r[x]
                    elif op == "ld.shared.f32":
                        offset = get(x[1:-1])
                        accesses.append(("R", i, offset))
                        r[dest] = memory[offset]
                    else:
                        y = args[1]
                        if op == "and.b32":
                            r[dest] = get(x) & get(y)
                        elif op == "shr.u32":
                            r[dest] = (get(x) & 0xffffffff) >> get(y)
                        elif op == "mul.wide.u32":
                            r[dest] = get(x)*get(y)
                        elif op == "add.s32":
                            r[dest] = get(x)+get(y)
                        elif op == "add.s64":
                            # An unrelated global output pointer can be scheduled
                            # before the last barrier. Never treat it as shared.
                            r[dest] = get(x)+get(y) if x in r and y in r else None
                        elif op == "setp.ne.s32":
                            r[dest] = get(x) != get(y)
                        elif op == "setp.gt.u32":
                            r[dest] = get(x) > get(y)
                        elif op == "setp.ge.u32":
                            r[dest] = get(x) >= get(y)
                        else:
                            raise ValueError("review reduction instruction "+line)
            expected = ([("R", w, 4*w) for w in range(4)]+[("W", 0, 0)] if stage else
                        [("W", 32*w, 4*w) for w in range(4)])
            check(accesses == expected and len(shifts) == 5, "shared access or omitted lane")
            if not stage:
                for w in range(4):
                    check(sorted(memory[4*w]) == list(range(32*w, 32*w+32)), "warp inputs")
            else:
                check(sorted(memory[0]) == list(threads), "missing or duplicate term")
        final = next(s for s in code[c+1:] if "ld.shared" in s)
        check(final.endswith("["+scratch+"]"), "broadcast address")
    return dict(threads=128, warps=4, reductions=OPS[name], barriers=len(barriers))


def controls(name, body):
    # Change one operand at a time. Keep instruction and barrier counts
    # intact for all but the missing barrier case.
    for pattern, replacement in (
        (r"(shr\.u32\s+%r\d+, %r\d+, )5;", r"\g<1>6;"),
        (r"(mul\.wide\.u32\s+%rd\d+, %r\d+, )4;", r"\g<1>8;"),
        (r"(mov\.b32\s+%r\d+, )-1;", r"\g<1>65535;"),
        (r"(mov\.b32\s+%r\d+, )16;", r"\g<1>8;"),
        (r"(setp\.gt\.u32\s+%p\d+, %r\d+, )31;", r"\g<1>30;"),
        (r"bar\.sync\s+0;", ""),
    ):
        at = body.index("bar.sync")
        tail, count = re.subn(pattern, replacement, body[at:], count=1)
        check(count == 1, "missing control site "+pattern)
        try:
            validate(name, body[:at]+tail)
        except (ValueError, KeyError):
            continue
        raise ValueError("missed PTX control "+name+" "+pattern)
