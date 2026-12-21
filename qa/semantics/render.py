"""Lower the small source model to concrete syntax, independently of its evaluation."""
from model import MIN


# GHC only sees total programs in the shared fragment. Region scope is erased
# here, never used to validate allocation, strict traps or region discipline.
GHC = """import GHC.Float (castFloatToWord32, castDoubleToWord64, castWord32ToFloat, castWord64ToDouble)
import System.IO.Error (catchIOError)
import Data.IORef
readInt :: IO Int
readInt = readLn
printInt :: Int -> IO ()
printInt = print
withRegion :: Int -> IO a -> IO a
withRegion _ io = io
newRef :: a -> IO (IORef a)
newRef = newIORef
readRef :: IORef a -> IO a
readRef = readIORef
writeRef :: IORef a -> a -> IO ()
writeRef = writeIORef
f32FromBits :: Int -> Float
f32FromBits = castWord32ToFloat . fromIntegral
f64FromBits :: Int -> Double
f64FromBits = castWord64ToDouble . fromIntegral
f32ToBits :: Float -> Int
f32ToBits = fromIntegral . castFloatToWord32
f64ToBits :: Double -> Int
f64ToBits = fromIntegral . castDoubleToWord64
"""

DECLARATIONS = """keep :: a -> a
keep x = x
discard :: Int -> Int
discard _ = 9
twice :: (a -> a) -> a -> a
twice f x = f (f x)
data Box a = Absent | Pair a Bool Int
match :: Box Int -> Int
match Absent = -7
match (Pair a t b) = if t then a + b else a - b
class Score a where
  score :: a -> Int
instance Score Int where
  score x = 3 * x - 1
instance Score Bool where
  score x = if x then 17 else -1
sumLoop :: Int -> Int -> Int
sumLoop 0 acc = acc
sumLoop i acc = sumLoop (i - 1) (acc * 5 + i)
materialize :: [Int] -> [Int]
materialize xs = if length xs >= 0 then xs else []
obsF :: Float -> Int
obsF x = if x /= x then 13 else f32ToBits x
obsD :: Double -> Int
obsD x = if x /= x then 13 else f64ToBits x
main :: IO ()
"""


def render_expr(e, mirror=False):
    op, val = e.op, e.value
    if op == "literal":
        if e.ty == "Bool":
            return str(val)
        n = "((-9223372036854775807) - 1)" if val == MIN else str(val)
        return f"({n} :: Int)"
    if op == "var":
        return val
    if op == "absent":
        return "Absent"
    args = [render_expr(x, mirror) for x in e.args]
    if op == "if":
        cond, yes, no = args
        if mirror:
            cond, yes, no = f"(not {cond})", no, yes
        return f"(if {cond} then {yes} else {no})"
    if op == "twice":
        body, x = args
        fn = f"(\\x -> {body})"
        return f"({fn} ({fn} {x}))" if mirror else f"(twice {fn} {x})"
    if op == "fold":
        body, lo, hi, start = args
        xs = f"[{lo}..{hi}]"
        if mirror:
            xs = f"(materialize {xs})"
        xs = f"(map (\\x -> {body}) {xs})"
        if mirror:
            xs = f"(materialize {xs})"
        xs = f"(filter (\\x -> rem x 2 /= 0) {xs})"
        if val:
            xs = f"(reverse {xs})"
        return f"(foldl (\\acc y -> 131 * acc + y) {start} {xs})"
    if op in ("+", "-", "*", "/", "<", "==", "/="):
        return f"({args[0]} {op} {args[1]})"
    if op == "fromBits":
        op = "f32FromBits" if e.ty == "Float" else "f64FromBits"
    elif op == "bits":
        op = "obsF" if e.args[0].ty == "Float" else "obsD"
    elif op == "loop":
        op = "sumLoop"
    elif op == "pair":
        op = "Pair"
    return f"({op} {' '.join(args)})"


def render(program, ghc=False):
    def statement(action):
        op, args = action.op, action.args
        if op == "print":
            return "printInt " + render_expr(args[0])
        if op == "mirror":
            return "printInt (keep (" + render_expr(args[0], True) + " + 0))"
        if op == "sequence":
            return f"(printInt {render_expr(args[0])} >> printInt {render_expr(args[1])})"
        if op == "new":
            return f"{args[0]} <- newRef {render_expr(args[1])}"
        if op == "write":
            return f"writeRef {args[0]} {render_expr(args[1])}"
        if op == "get":
            return f"{args[0]} <- readRef {args[1]}"
        if op == "region":
            return f"withRegion 65536 ({block(args[0])})"
        if op == "raise":
            message = '"boom"' if ghc else '(strToChars "boom")'
            return f"(ioError (userError {message}) :: IO ())"
        if op == "catch":
            return f"catchIOError ({block(args[0])}) (\\_ -> {block(args[1])})"
        raise ValueError(op)

    def block(actions):
        # FastHs is strict. Explicit binds defer constructing the next IO
        # action until the previous one runs, including arguments that trap.
        lines = [statement(x) for x in actions]
        for i, action in enumerate(actions[:-1]):
            if action.op not in ("new", "get"):
                lines[i] = "_ <- " + lines[i]
        return "do { " + "; ".join(lines) + " }"

    source = "module Main where\n" + (GHC if ghc else "") + DECLARATIONS
    body = block(program.body)
    return source + f"main = withRegion 1048576 $ do {{ n <- readInt; {body} }}\n"


def ghc_compat(text):
    """Reuse the repository's port of upstream GHC cases in the shared dialect."""
    prefix = "module Main where\n"
    if not text.startswith(prefix):
        raise ValueError("unexpected upstream module")
    glue = """{-# LANGUAGE DatatypeContexts, MultiWayIf #-}
module Main where
type Str = String
strFromChars :: String -> Str
strFromChars = id
withRegion :: Int -> IO a -> IO a
withRegion _ io = io
"""
    return glue + text[len(prefix):]


def render_batch(cases):
    """Share the GHC adapter and declarations, preserving every generated RHS."""
    header = "module Main where\n" + GHC + DECLARATIONS + "main = "
    if not cases or len({i for i, _ in cases}) != len(cases):
        raise ValueError("expected distinct GHC case indices")
    declarations = ["module Main where", "import qualified System.Environment as E",
                    "import qualified System.Exit as X", GHC + DECLARATIONS,
                    "main = do", "  args <- E.getArgs", "  case args of"]
    bodies = []
    for index, case in cases:
        if type(index) is not int or index < 0 or case.family == "strict-trap":
            raise ValueError("invalid GHC batch member")
        source = render(case, ghc=True)
        if not source.startswith(header):
            raise ValueError("unexpected GHC entry declaration")
        declarations.append(f'    ["{index}"] -> run{index}')
        bodies.append(f"run{index} :: IO ()\nrun{index} = " + source[len(header):])
    declarations.append("    _ -> X.exitWith (X.ExitFailure 73)")
    return "\n".join(declarations + bodies)
