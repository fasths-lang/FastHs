"""Reproducible typed expression generation, independent negatives and parser grammar."""
import random
from dataclasses import dataclass, replace

from model import Action, Expr, MAX, MIN, Program, signed
from render import render_expr


FAMILIES = ("integer", "branch", "adt", "lambda", "class", "tail-recursion",
            "fusion", "Float", "Double", "refs", "exception", "strict-trap")
BOUNDARIES = (MIN, MIN + 1, -4294967296, -1, 0, 1, 2, 4294967295, MAX - 1, MAX)


def lit(n):
    return Expr("Int", "literal", value=n)


def var(name):
    return Expr("Int", "var", value=name)


def integer(op, *args, value=None):
    return Expr("Int", op, args, value)


def emit(x):
    return Action("print", (x,))


def rng_for(seed, kind, index):
    # Addressable cases: changing shard count or preceding cases cannot change a test.
    return random.Random(f"FastHs-v1/{seed}/{kind}/{index}")


def salt(seed, index):
    # Distinct expression operands (not just distinct names/comments) across shards.
    return signed(6364136223846793005 * (index + 1) + 1442695040888963407 * seed)


def expression(rng, ty, depth, names):
    def sub(target):
        return expression(rng, target, depth - 1, names)

    if ty == "Bool":
        if not depth or not rng.randrange(4):
            return Expr(ty, "literal", value=bool(rng.getrandbits(1)))
        return Expr(ty, rng.choice(("<", "==", "/=")), (sub("Int"), sub("Int")))
    if ty in ("Float", "Double"):
        width = 32 if ty == "Float" else 64
        sign = 1 << (width - 1)
        inf = 0x7f800000 if width == 32 else 0x7ff0000000000000
        one = 0x3f800000 if width == 32 else 0x3ff0000000000000
        if not depth or not rng.randrange(3):
            bits = rng.choice((0, 1, one, inf - 1, inf, inf + 1, rng.randrange(sign)))
            return Expr(ty, "fromBits", (lit(signed(bits | (sign * rng.randrange(2)))),))
        return Expr(ty, rng.choice(("+", "-", "*", "/")), (sub(ty), sub(ty)))
    if ty != "Int":
        raise ValueError(ty)
    if not depth or not rng.randrange(5):
        if names and rng.randrange(2):
            return var(rng.choice(names))
        return lit(rng.choice(BOUNDARIES + (signed(rng.getrandbits(64)),)))
    op = rng.choice(("+", "-", "*", "quot", "rem", "if", "keep"))
    if op == "if":
        return integer(op, sub("Bool"), sub(ty), sub(ty))
    if op == "keep":
        return integer(op, sub(ty))
    if op in ("quot", "rem"):
        return integer(op, sub(ty), lit(rng.choice((-17, -2, 1, 2, 7, MAX))))
    return integer(op, sub(ty), sub(ty))


def program(seed, index):
    rng = rng_for(seed, "valid", index)
    size = len(FAMILIES)
    family = FAMILIES[(index + index // size) % size]
    number = rng.choice(BOUNDARIES + (rng.randrange(-100000, 100000),))
    n = var("n")
    k = lit(salt(seed, index))
    a = integer("+", n, k)
    b = expression(rng, "Int", rng.randint(2, 5), ("n",))
    flag = Expr("Bool", "<", (a, b))
    if family == "integer":
        e = integer(rng.choice(("+", "-", "*")), a, b)
    elif family == "branch":
        e = integer("if", flag, integer("-", a, b), integer("+", a, b))
    elif family == "adt":
        pair = Expr("Box Int", "pair", (a, flag, b))
        box = Expr("Box Int", "if", (flag, pair, Expr("Box Int", "absent")))
        e = integer("+", integer("match", box), integer("match", pair))
    elif family == "lambda":
        body = integer("+", var("x"), integer("*", n, expression(rng, "Int", 3, ("x", "n"))))
        e = integer("twice", body, integer("+", a, b))
    elif family == "class":
        e = integer("+", integer("score", integer("keep", a)),
                    integer("score", Expr("Bool", "keep", (flag,))))
    elif family == "tail-recursion":
        e = integer("loop", lit(rng.randint(0, 90)), integer("+", a, b))
    elif family == "fusion":
        body = integer("+", integer("*", var("x"), b), a)
        lo = rng.randint(-30, 30)
        e = integer("fold", body, lit(lo), lit(lo + rng.randint(-4, 60)), n,
                    value=bool(rng.getrandbits(1)))
    elif family in ("Float", "Double"):
        x = Expr(family, "fromBits", (a,))
        y = expression(rng, family, 3, ())
        z = Expr(family, rng.choice(("+", "-", "*", "/")), (x, y))
        # Observe floating results, comparisons and signed zero independently.
        cond = Expr("Bool", "/=", (z, z))
        e = integer("bits", z)
        return Program(family, number, (emit(e), emit(integer("bits", y)),
                                        emit(integer("if", cond, lit(1), lit(0)))))
    elif family == "refs":
        inner = (Action("new", ("cell", b)), Action("get", ("v", "cell")),
                 Action("write", ("outer", integer("+", var("v"), var("old")))),
                 emit(var("v")))
        body = (Action("new", ("outer", a)), Action("get", ("old", "outer")),
                emit(var("old")), Action("region", (inner,)),
                Action("get", ("finalValue", "outer")), emit(var("finalValue")))
        return Program(family, number, body)
    elif family == "exception":
        body = (emit(a), Action("raise"), emit(lit(999)))
        handler = (emit(integer("-", a, b)),)
        return Program(family, number, (emit(n), Action("catch", (body, handler)), emit(k)))
    else:
        # A strict argument must trap even when its callee discards it.
        number = rng.choice((-1, 0))
        trap = integer("quot", lit(MIN) if number else b, n)
        if rng.randrange(2):
            trap = integer("discard", trap)
        body = ((emit(a), emit(trap)) if index % 2 else
                (Action("sequence", (a, trap)),))
        return Program(family, number, body + (emit(lit(777)),))
    return Program(family, number, (emit(e), Action("mirror", (e,))))


@dataclass(frozen=True)
class Source:
    family: str
    text: str
    diagnostic: str = ""


def negative(seed, index):
    rng = rng_for(seed, "negative", index)
    x = expression(rng, "Int", rng.randint(1, 4), ())
    # Closed terms, with a distinct operand and a context that cannot typecheck.
    v = render_expr(integer("+", lit(salt(seed, index)), x))
    templates = (
        ("nominal", "newtype Key = Key Int", f"printInt (Key {v})", "type inference failed"),
        ("condition", "", f"printInt (if {v} then 1 else 0)", "type inference failed"),
        ("apply", "", f"printInt ({v} True)", "type inference failed"),
        ("local-signature", "", f"do {{ let {{ b :: Bool; b = {v} }}; printInt 0 }}",
         "type inference failed"),
        ("branch", "", f"printInt (if True then {v} else False)", "type inference failed"),
        ("class", "bad :: a -> Bool\nbad x = x == x",
         f"printInt (if bad {v} then 1 else 0)", "missing constraint: FastPrelude.Eq"),
        ("region-escape", "", f"do {{ xs <- withRegion 4096 (return [{v}]); printInt (length xs) }}",
         "escapes region"),
        ("ref-content", "", f"withRegion 4096 $ do {{ r <- newRef [{v}]; xs <- readRef r; printInt (length xs) }}",
         "Ref contents must be region-free"),
        ("record", "data R = R { left :: Int, right :: Bool }",
         f"printInt (left (R {{ left = {v} }}))", "missing field 'right'"),
        ("pattern", "bad x x = x", f"printInt (bad {v} 2)", "conflicting definitions for pattern variable"),
    )
    name, decl, rhs, error = templates[(index + index // len(templates)) % len(templates)]
    return Source(name, f"module Main where\nkeep z = z\n{decl}\nmain :: IO ()\nmain = {rhs}\n", error)


def syntax(seed, index):
    rng = rng_for(seed, "parser", index)

    def term(depth):
        if not depth or rng.randrange(5) == 0:
            return rng.choice(("x", "True", "'a'", "[]", str(rng.randint(0, 65535))))
        op = rng.randrange(8)
        a, b = term(depth - 1), term(depth - 1)
        return (f"(if x then {a} else {b})", f"({a} + {b})", f"({a}, {b})", f"[{a}, {b}]",
                f"(case x of {{ True -> {a}; False -> {b} }})",
                f"(let {{ t = {a} }} in {b})", f"((\\x -> {a}) {b})", f"[{a} | x <- {b}]")[op]

    n = abs(salt(seed, index)) % (1 << 63)
    rhs = f"({n}, {term(rng.randint(1, 5))})"
    family = ("layout", "explicit", "guards", "record", "comment", "class")[index // 2 % 6]
    decl = {"layout": f"f x =\n  {rhs}", "explicit": f"{{ f x = {rhs} }}",
            "guards": f"f x\n  | True = {rhs}\n  | otherwise = x",
            "record": f"data D = D {{ key :: Int }}\nf x = {rhs}",
            "comment": f"{{- generated {{- nested -}} -}}\nf x = {rhs} -- end",
            "class": f"class C a where\n  method :: a -> a\nf x = {rhs}"}[family]
    error = ""
    if index % 2:
        # Perturb a generated term at a grammar boundary. Require the diagnostic
        # associated with that production, not just an arbitrary nonzero result.
        variants = (
            (f"[{rhs} )", "expected ',', '..', or ']' in list literal (got ))"),
            (f"(if x then {rhs} )", "expected 'else' in if expression (got ))"),
            (f"(case {rhs} )", "expected 'of' in case expression (got ))"),
            (f"(let {{ q = {rhs} }} )", "expected 'in' after let block (got ))"),
            (f"(if {rhs} )", "expected 'then' in if expression (got ))"),
            (f"(x, {rhs} ]", "expected ',' or ')' in tuple (got ])"),
            (f"({rhs} :: )", "expected type (got ))"),
        )
        bad, error = variants[index // 2 % len(variants)]
        decl = decl.replace(rhs, bad)
    return Source(family + ("-bad" if error else "-ok"), "module Main where\n" + decl + "\n", error)


def smaller(tree):
    """Typed local reductions. Do not add free variables by unbinding a lambda."""
    if isinstance(tree, Expr):
        default = {"Int": lit(0), "Bool": Expr("Bool", "literal", value=False),
                   "Box Int": Expr("Box Int", "absent"),
                   "Float": Expr("Float", "fromBits", (lit(0),)),
                   "Double": Expr("Double", "fromBits", (lit(0),))}[tree.ty]
        if tree != default:
            yield default
        for child in tree.args:
            if child.ty == tree.ty and not any(e.op == "var" and e.value == "x" for e in child.walk()):
                yield child
    if isinstance(tree, tuple):
        for i, child in enumerate(tree):
            # Prints introduce no bindings. Other action dependencies are preserved.
            if len(tree) > 1 and isinstance(child, Action) and child.op == "print":
                rest = tree[:i] + tree[i + 1:]
                if rest[-1].op not in ("get", "new"):
                    yield rest
            for el in smaller(child):
                yield tree[:i] + (el,) + tree[i + 1:]
    elif isinstance(tree, (Expr, Action)):
        for args in smaller(tree.args):
            yield replace(tree, args=args)
    elif isinstance(tree, Program):
        if tree.number:
            yield replace(tree, number=0)
        for body in smaller(tree.body):
            yield replace(tree, body=body)
