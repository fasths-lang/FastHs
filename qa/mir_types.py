"""Independent reader and whole-body type/definite-assignment checks for FastHs MIR."""
from dataclasses import dataclass
from functools import lru_cache
import re

MIN = -(1 << 63)
MAX = (1 << 63)-1
I, U, B, S = "i64", "unit", "bool", "str"
SCALARS = {I, U, B, S, "f32", "f64", "i128", "atomic"}
QUOTED = r'"(?:[^"\\\x00-\x1f\x7f-\xff]|\\x[0-9a-f]{2})*"'
BIND = re.compile(r"(\w+):(\S+)@(reg|slot) = (.*)")
FP_OP = re.compile(r"fast\.(f32|f64)\.(\w+)")
INT_CALC = {"+", "-", "*", "quot", "rem", "fast.andI", "fast.orI", "fast.xorI",
            "fast.shlI", "fast.shrI", "fast.ashrI", "fast.umulHigh", "fast.uquot","fast.urem"}
INT_COUNT = {"fast.ctpop","fast.cttz","fast.ctlz"}
W = "i128"
INT_CMP = {"<", "<=", ">", ">=", "==", "/=", "fast.ule", "fast.ult", "fast.uge", "fast.ugt"}
SIGNATURES = {
    **{op: ([I,I], I) for op in INT_CALC}, **{op: ([I,I], B) for op in INT_CMP},
    **{op: ([I], I) for op in INT_COUNT},
    "fast.wide.pack": ([I,I], W),
    **{"fast.wide."+op: ([W], I) for op in ("hi","lo")},
    **{"fast.wide."+op: ([I], W) for op in ("sext","zext")},
    **{"fast.wide."+op: ([W,W], B) for op in ("eq","slt","ult")},
    **{"fast.wide."+op: ([W,I], W) for op in ("shl","lshr","ashr")},
    **{"fast.wide."+op: ([W,W], W) for op in
       ("add","sub","mul","and","or","xor","sdiv","srem","udiv","urem")},
    "neg": ([I], I), "fast.selectInt": ([B,I,I], I),
    "fast.readInt": ([U], I), "fast.printInt": ([I,U], U),
    "fast.putStr": ([I,S,U], U), "fast.putChar": ([I,I,U], U),
    "fast.argAt": ([I,U], S), "fast.argCount": ([U], I), "fast.strAppend": ([S,S], S),
    "fast.ioRaise": ([I,I,S,S,S,U], U), "fast.ioHasErr": ([U], B),
    **{"fast.io"+key: ([U], U) for key in ("TryEnter", "TryExit", "ClearErr")},
    **{"fast.ioErr"+key: ([U], I if key in ("Handle","Kind") else S)
       for key in ("Handle", "Kind", "Msg", "Loc", "File")},
    "fast.strLen": ([S], I), "fast.strAt": ([S,I], I), "fast.strAtKnown": ([S,I], I),
    "fast.channelSend": ([I,U], I), "fast.channelBatch": ([I,I,I,I,I,U], I),
    "fast.channelReceive": ([U], I), "fast.channelReceived": ([U], I),
    "fast.channelLane": ([I,U], I), "fast.atomic.new": ([I,I,U], "atomic"),
    **{"fast.atomic."+s: (["atomic",I,U], I) for s in ("load","acquire")},
    **{"fast.atomic."+s: (["atomic",I,I,U], U) for s in ("store","release")},
    **{"fast.atomic."+s: (["atomic",I,I,U], I) for s in ("add","exchange")},
    "fast.atomic.cas": (["atomic",I,I,I,U], I),
}
for fp in ("f32", "f64"):
    SIGNATURES["fast."+fp+".toBits"] = ([fp], I)
    for op in ("fromBits", "fromInt"):
        SIGNATURES["fast."+fp+"."+op] = ([I], fp)
    for op in ("add", "sub", "mul", "div", "oeq", "une", "olt", "ole", "ogt", "oge"):
        SIGNATURES["fast."+fp+"."+op] = ([fp, fp], fp if op in ("add","sub","mul","div") else B)
    for op in ("abs", "neg", "sqrt", "truncate", "convert"):
        arg = ("f64" if fp == "f32" else "f32") if op == "convert" else fp
        SIGNATURES["fast."+fp+"."+op] = ([arg], I if op == "truncate" else fp)


def require(cond, reason):
    if not cond:
        raise ValueError(reason)


@lru_cache(maxsize=8192)
def literal(text):
    """Return a type and the value or bit pattern. Names have no literal."""
    if text == "()":
        return U, None
    if text in ("true", "false"):
        return B, text == "true"
    if re.fullmatch(r"-?\d+", text):
        n = int(text)
        require(MIN <= n <= MAX, "out of range Int")
        return I, n
    if m := re.fullmatch(r"(f32|f64) bits\((-?\d+)\)", text):
        width, n = int(m[1][1:]), int(m[2])
        require(-(1 << (width-1)) <= n < (1 << width), "invalid float bits")
        return m[1], n % (1 << width)
    if text.startswith('"'):
        m = re.fullmatch("("+QUOTED+r")(?::(list\(L\d+\)))?", text)
        require(m and text.isascii(), "invalid byte literal")
        raw = re.sub(r"\\x([0-9a-f]{2})", lambda x: chr(int(x[1],16)), m[1][1:-1])
        return m[2] or S, raw.encode("latin1")
    return None


def operands(text):
    if not text:
        return []
    # A string or a bit literal is a single operand even when it contains commas.
    parts = re.findall(QUOTED+r'(?::list\(L\d+\))?|[^,"]+', text)
    tokens = [p.strip() for p in parts if p.strip()]
    require(", ".join(tokens) == text, "malformed operand list")
    return tokens


def expression(text):
    if m := re.fullmatch(r"(?:prim\[([^]]+)\]|call (\w+))\((.*)\)", text):
        return ("prim" if m[1] else "call", m[1] or m[2], operands(m[3]))
    if m := re.fullmatch(r"parallel\[(\w+)\] (\w+)\((.*)\)", text):
        return "parallel", (m[1], m[2]), operands(m[3])
    if m := re.fullmatch(r"(con|alloc) (L\d+)#(\d+)\((.*)\)", text):
        return m[1], (m[2], int(m[3])), operands(m[4])
    if m := re.fullmatch(r"const_cell (L\d+)#(\d+)", text):
        return "const_cell", (m[1], int(m[2])), []
    if m := re.fullmatch(r"field\((.*), tag=(\d+), idx=(\d+)\)", text):
        return "field", (int(m[2]), int(m[3])), [m[1]]
    if m := re.fullmatch(r"(region|tag)\((.*)\)(?: \{)?", text):
        require(text.endswith(" {") == (m[1] == "region"), "bad region or tag")
        return m[1], None, [m[2]]
    return "atom", None, [text]


def parse_block(lines):
    body = []
    for pc, line in lines:
        if line in ("}", "} else {"):
            return body, line
        yes = no = None
        if line.endswith(" {"):
            yes, end = parse_block(lines)
            if end == "} else {":
                no, end = parse_block(lines)
            require(end == "}" and (no is not None) == line.startswith("if "), "malformed branch")
            if line.startswith("switch "):
                arms = {}
                current = None
                for stmt in yes:
                    match = re.fullmatch(r"case (-?\d+):|default:", stmt[1])
                    if match:
                        key = int(match[1]) if match[1] else None
                        require(None not in arms and key not in arms and
                                (key is None or MIN <= key <= MAX), "invalid case arm")
                        current = arms[key] = []
                    else:
                        require(current is not None, "instruction before switch arm")
                        current.append(stmt)
                require(None in arms, "missing default arm")
                yes = arms
        body.append((pc, line, yes, no))
    raise ValueError("unterminated MIR block")


@dataclass
class Layout:
    name: str
    ty: str
    size: int
    variants: list
    element: str = None


class Program:
    def __init__(self, text):
        self.entry = None
        self.functions, self.layouts, self.by_type = {}, {}, {}
        self.regional = set()
        lines = iter((pc, s.strip()) for pc, s in enumerate(text.splitlines(), 1) if s.strip())
        for pc, line in lines:
            if line == "=== MIR Layouts ===":
                continue
            if m := re.fullmatch(r"(L\d+) \[(boxed|val)\] \((.+), (\d+) bytes\) = (.+)", line):
                name, style, _, size, constructors = m.groups()
                require(name not in self.layouts, "bad layout")
                variants = []
                for con in constructors.split(" | "):
                    fields = re.fullmatch(r"[^()]+\((.*)\)", con)
                    require(fields, "malformed constructor")
                    variants.append(fields[1].split(", ") if fields[1] else [])
                element = None
                ty = name if style == "val" else "box("+name+")"
                if constructors.startswith("[]() | :("):
                    ty = "list("+name+")"
                    require(style == "boxed" and len(variants) == 2 and len(variants[1]) == 2
                            and variants[1][1] == ty, "invalid list shape")
                    element = variants[1][0]
                self.layouts[name] = self.by_type[ty] = Layout(name, ty, int(size), variants, element)
                continue
            if m := re.fullmatch(r"=== MIR Entry: (\w+) ===", line):
                require(self.entry is None, "multiple entries")
                self.entry = m[1]
                continue
            m = re.fullmatch(r"fn (\w+)( \[region\])?\((.*)\) -> (\S+)  \[frame=\d+ bytes\] \{", line)
            require(m and m[1] not in self.functions, f"unsupported declaration at line {pc}")
            params = []
            for arg in m[3].split(", ") if m[3] else []:
                p = re.fullmatch(r"(\w+):(\S+)@(param_val|param_ref)", arg)
                require(p and p[1] not in dict(params), "unsupported parameter")
                by_ref = p[2] in self.layouts
                require(by_ref == (p[3] == "param_ref"), "wrong parameter storage")
                params.append((p[1], p[2]))
            body, end = parse_block(lines)
            require(end == "}", "unexpected else")
            self.functions[m[1]] = params, m[4], body
            if m[2]:
                self.regional.add(m[1])
        require(self.entry in self.functions, "no entry point")

    def known(self, t):
        return t in SCALARS or t in self.by_type or (t.startswith("ref(") and t.endswith(")") and self.known(t[4:-1]))

    def size(self, t):
        if t in self.layouts:
            return self.layouts[t].size
        return {S:16, "i128":16, "bool":1, "unit":1, "f32":4}.get(t, 16 if t.startswith("list(") else 8)

    def list_element(self, ty):
        require(ty in self.by_type and self.by_type[ty].element, "expected list")
        return self.by_type[ty].element

    def region_free(self, ty, seen=()):
        if ty in self.layouts:
            require(ty not in seen, "recursive inline layout")
            return all(self.region_free(t, (*seen,ty))
                       for fields in self.layouts[ty].variants for t in fields)
        return ty in {B, U, I, "f32", "f64", "i128"}

    def has_ref(self, ty, seen=()):
        if ty not in self.by_type or ty in seen:
            return ty.startswith("ref(")
        return any(self.has_ref(t, (*seen,ty)) for fields in self.by_type[ty].variants for t in fields)

    def layout_size(self, ly, seen=()):
        require(ly.name not in seen, "recursive inline layout")
        if ly.name not in self.sizes:
            def slot(t):
                if t in self.layouts:
                    return self.layout_size(self.layouts[t], (*seen,ly.name))
                return max(8, self.size(t))
            self.sizes[ly.name] = (8 if len(ly.variants) > 1 else 0) + max(
                sum(slot(t) for t in fields) for fields in ly.variants)
        return self.sizes[ly.name]

    def check(self):
        params, result, _ = self.functions[self.entry]
        require([t for _, t in params] == [U] and result == U and self.entry not in self.regional,
                "invalid entry signature")
        self.sizes = {}
        for layout in self.layouts.values():
            require(all(self.known(t) for fields in layout.variants for t in fields), "unknown field type")
            require(self.layout_size(layout) == layout.size, "inconsistent layout size")
        self.externals, self.operations = {}, {}
        self.actions = {name: [] for name in self.functions}
        for name, (params, result, body) in self.functions.items():
            self.location = (name, 0)
            self.declared = dict(params)
            require(self.known(result) and all(self.known(t) for _, t in params), "unknown signature type")
            self.params = set(self.declared)
            after = self.check_block(body, dict(params), result, name in self.regional, False)
            require(after is None, "missing function return")
        self.check_effects()

    def check_effects(self):
        """Follow helpers under each calling mode, even inside dead branches."""
        todo = [(self.entry, None)]
        for actions in self.actions.values():
            todo.extend((key[1], key[0]) for _, kind, key in actions if kind == "parallel")
        seen = set()
        while todo:
            fn, mode = todo.pop()
            if (fn, mode) in seen:
                continue
            seen.add((fn, mode))
            for pc, kind, op in self.actions[fn]:
                self.location = (fn, pc)
                if kind == "call":
                    todo.append((op, mode))
                if kind == "prim" and op.startswith("fast.channel"):
                    require(mode == "channel", "channel primitive outside channel")
                if mode is None:
                    continue
                require(kind not in {"region","parallel","alloc","exit"}, "illegal worker operation")
                if kind == "prim":
                    pure = op in INT_CALC | INT_CMP | INT_COUNT or op.startswith("fast.wide.") or FP_OP.fullmatch(op) or op in {
                        "neg","fast.selectInt","fast.strLen","fast.strAt","fast.strAtKnown","fast.listSpan",
                        "fast.packedAt","fast.packedAtKnown","fast.packedAtForward","fast.listSlice",
                        "fast.reduceInt","fast.ioHasErr","fast.ioZero"}
                    require(pure or (mode == "channel" and op.startswith(("fast.channel","fast.atomic."))
                                     and op != "fast.atomic.new"), "worker side effect or mutable capture")

    def operand_type(self, env, key):
        lit = literal(key)
        if lit:
            if lit[0].startswith("list("):
                require(self.list_element(lit[0]) == I, "byte list must contain Int")
            return lit[0]
        require(key in env, "unknown or uninitialized operand "+key)
        return env[key]

    def check_block(self, body, env, result, region, loop, allow_return=True):
        for pc, line, yes, no in body:
            self.location = (self.location[0], pc)
            require(env is not None, "instruction after transfer")
            def ty(key):
                return self.operand_type(env, key)
            if line == "continue":
                require(loop, "continue outside loop")
                env = None
            elif line.startswith(("return ", "exit ", "panic ", "trap ")):
                op, key = line.split(" ", 1)
                self.actions[self.location[0]].append((pc, op, key))
                require(allow_return or op != "return", "return in region")
                require(ty(key) == {"return":result, "exit":I, "panic":S, "trap":S}[op],
                        "invalid "+op+" operand")
                env = None
            elif line == "loop {":
                require(yes and self.check_block(yes, env.copy(), result, region, True, allow_return) is None,
                        "loop fell through")
                env = None
            elif line.startswith(("if ", "switch ")):
                branch = line.startswith("if ")
                require(yes is not None and ty(line.split(" ",1)[1][:-2]) == (B if branch else I),
                        "bad control operand")
                arms = [yes, no] if branch else list(yes.values())
                exits = [self.check_block(arm, env.copy(), result, region, loop, allow_return) for arm in arms]
                live = [e for e in exits if e is not None]
                env = {k:v for k,v in live[0].items() if all(k in e for e in live)} if live else None
            else:
                m = BIND.fullmatch(line)
                require(m, "unsupported MIR instruction "+line)
                dst, out, storage, rhs = m.groups()
                require(self.known(out) and dst not in self.params and self.declared.setdefault(dst, out) == out,
                        "invalid destination type or name")
                require((storage == "slot") == (out in self.layouts), "invalid destination storage")
                kind, key, tokens = self.operations[pc] = expression(rhs)
                self.actions[self.location[0]].append((pc, kind, key))
                if kind == "parallel" and key[0] == "channel":
                    require(tokens[:2] == ["2","2"], "channel: invalid scope")
                types = [ty(a) for a in tokens]
                require((yes is not None) == (kind == "region"), "unexpected block")
                if kind == "region":
                    require(types == [I], "invalid region capacity")
                    require(self.region_free(out), "region result escapes")
                    inner = env.copy()
                    inner.pop(dst, None)
                    inner = self.check_block(yes, inner, result, True, False, False)
                    if inner is None:
                        env = None
                        continue
                    require(inner.get(dst) == out, "region result not initialized")
                else:
                    self.check_rhs(kind, key, types, out, region)
                env[dst] = out
        return env

    def check_rhs(self, kind, key, types, out, region):
        if kind == "atom":
            require(types == [out], "atom type mismatch")
        elif kind in ("alloc", "con", "const_cell"):
            name, tag = key
            ly = self.layouts.get(name)
            require(ly and ly.ty == out and tag < len(ly.variants) and types == ly.variants[tag],
                    "constructor signature mismatch")
            require((kind == "con") == (name == out) and (kind != "alloc" or region),
                    "constructor storage mismatch")
        elif kind in ("field", "tag"):
            ly = self.by_type.get(types[0])
            require(ly, "expected algebraic value")
            if kind == "tag":
                require(out == I, "tag result type mismatch")
            else:
                tag, idx = key
                require(tag < len(ly.variants) and idx < len(ly.variants[tag]) and ly.variants[tag][idx] == out,
                        "invalid field projection")
        elif kind in ("call", "parallel"):
            callee = key if kind == "call" else key[1]
            require(callee in self.functions and (region or callee not in self.regional), "bad call "+callee)
            params, ret, _ = self.functions[callee]
            if kind == "parallel":
                mode = key[0]
                require(self.region_free(ret) and not any(self.has_ref(t) for t in types),
                        "invalid worker capture or result")
                require(region and mode in ("range", "rangeSum", "map", "mapSum", "channel", "windowSum") and
                        len(types) >= 2 and types[0] == I and callee not in self.regional,
                        "unsupported worker or missing region")
                if mode == "windowSum":
                    require(self.list_element(types[1]) == S, "window source must contain strings")
                    types = [S,I,*types[2:]]
                else:
                    source = self.list_element(types[1]) if mode.startswith("map") else types[1]
                    require(mode.startswith("map") or source == I, "invalid range size")
                    types = [source, *types[2:]]
                if mode.endswith("Sum"):
                    require(out == I, "invalid reduction type")
                else:
                    out = self.list_element(out)
            require([t for _,t in params] == types and ret == out, "callee signature mismatch")
        else:
            self.check_prim(key, types, out, region)

    def check_prim(self, op, types, out, region):
        if op in {"fast.atomic.new","fast.strAppend","fast.strToChars","fast.strFromChars","fast.listSnoc",
                  "fast.listAppend","fast.listConcat","fast.listConcatN","fast.listReverse"}:
            require(region, "allocation outside region")
        if op in SIGNATURES:
            require((types, out) == SIGNATURES[op], "primitive type mismatch "+op)
            return
        if op.startswith("ffi.call:"):
            m = re.fullmatch(r"ffi\.call:(\w+):i64:i64", op)
            require(m and types == [I] and out == I, "unsupported external interface")
            self.externals[m[1]] = ([I], I)
            return
        if op == "fast.ioZero":
            require(types == [U] and out in {S,I,U,B,"f32","f64"}, "unsupported IO placeholder")
            return
        if op == "fast.strToChars":
            require(types == [S] and self.list_element(out) == I, "invalid character list")
            return
        if op == "fast.strFromChars":
            require(len(types) == 1 and self.list_element(types[0]) == I and out == S, "invalid characters")
            return
        if op == "fast.listSnoc":
            require(types == [I,out,self.list_element(out)], "invalid snoc operands")
            return
        if op == "fast.listConcatN":
            require(types and all(t == out for t in types) and self.list_element(out), "invalid concat operands")
            return
        if op in ("fast.newRef", "fast.readRef", "fast.writeRef"):
            require(types, "missing Ref")
            if op == "fast.newRef":
                require(region and types[1:] == [U] and out == "ref("+types[0]+")" and
                        self.region_free(types[0]), "invalid newRef")
            elif op == "fast.readRef":
                require(types == ["ref("+out+")", U], "invalid readRef")
            else:
                require(len(types) == 3 and types == ["ref("+types[1]+")", types[1], U] and out == U,
                        "invalid writeRef")
            return
        if op == "fast.listAlloc":
            require(region and types == [I] and self.list_element(out), "invalid list allocation")
            return
        require(types and types[0] in self.by_type and self.by_type[types[0]].element,
                "unsupported primitive "+op)
        array = types[0]
        elem = self.list_element(array)
        sigs = {"fast.listPoke": ([array,I,elem], array), "fast.listSlice": ([array,I,I], array),
                "fast.listSpan": ([array], I), "fast.listReverse": ([array], array),
                "fast.listAppend": ([array,array], array)}
        if elem.startswith("list("):
            sigs["fast.listConcat"] = ([array], elem)
        if elem == I:
            sigs["fast.reduceInt"] = ([array,I], I)
        for name in ("fast.packedAt", "fast.packedAtKnown", "fast.packedAtForward"):
            sigs[name] = ([array,I], elem)
        require(sigs.get(op) == (types,out), "unsupported list operation or signature "+op)
