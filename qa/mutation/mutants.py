"""Single edits in production sources with an observable, named counterexample."""
from typing import NamedTuple


class Mutant(NamedTuple):
    name: str
    module: str
    old: str
    new: str
    witness: str

    def apply(self, source):
        if source.count(self.old) != 1 or self.old == self.new:
            raise ValueError(f"{self.name}: expected exactly one changed site")
        return source.replace(self.old, self.new)


def check(name, old, new):
    return Mutant(name, "MirCheck.hs", old, new,
                  f"mircheck selftest FAILED ({name}): unexpectedly accepted")


CRITICAL = (
    check("R1 boxed param",
          'else if lyBoxed (nth layouts i) then failInFun fnName (strAppend "MData references',
          'else if False then failInFun fnName (strAppend "MData references'),
    check("R2 write-to-param",
          '''SParamVal -> failInFun fnName (strConcat ["cannot write to parameter '", mvName dst, "'"])''',
          "SParamVal -> Right (Def env)"),
    check("R3 uninitialized-read",
          '''Nothing -> failInFun fnName (strConcat ["read of uninitialized variable '", mvName v, "'"])''',
          "Nothing -> Right ()"),
    check("R4 missing-return", 'Right (Def _) -> failInFun fnName "missing return or trap on some execution path"',
          "Right (Def _) -> Right ()"),
    check("R4b unreachable-stmt", 'Top -> failInFun fnName "unreachable statement after terminator"',
          "Top -> Right Top"),
    check("R5 aggregate-aliasing", "if not (isScalarMTy (mvTy dst)) &&", "if False &&"),
    check("R6 frame-limit", "if bytes > maxFrame", "if False"),
    check("R7c dup-switch-tags", "length (nubInt tags) /= length tags", "False"),
    check("R8 alloc-outside", "RAlloc layIdx tag ops ->\n      if not (ccInRegion ctx)",
          "RAlloc layIdx tag ops ->\n      if False"),
    check("R9 region-escape", "if not (isRegionFree layouts (mvTy dst))", "if False"),
    check("R10 ref param",
          'if not (isRegionFree layouts t)\n             then failInFun fnName "Ref contents must be region-free"',
          'if False\n             then failInFun fnName "Ref contents must be region-free"'),
    check("R11a transitive I/O", "walk fn (g : todo) ss", "walk fn todo ss"),
    check("R11c escaped endpoint", "Nothing -> not (channelPrim p)", "Nothing -> True"),
    check("FFI ABI", "all checkOne (zip argDs argTys) && mtyEq (mvTy dst) rt -> Right ()\n"
          "             _ -> failInFun fnName (strAppend p \" type mismatch\")\n"
          "      _ -> failInFun fnName (strAppend \"malformed FFI primitive: \" p)",
          "mtyEq (mvTy dst) rt -> Right ()\n"
          "             _ -> failInFun fnName (strAppend p \" type mismatch\")\n"
          "      _ -> failInFun fnName (strAppend \"malformed FFI primitive: \" p)"),
    check("export result", "&& matches ret (mfRet fn) &&", "&&"),
    check("safe export", "checkEffectsFor True Nothing funMap roots",
          "checkEffectsFor True Nothing funMap [entry]"),
    Mutant("TCO swap", "Mir.hs", "evalTmps ++ updateVars ++ [SContinue]",
           r"map (\(lv, op) -> SSet lv (RAtom op)) (zip loopVars ops) ++ [SContinue]",
           "TCO swap: wrong result"),
    Mutant("TRMC append", "Mir.hs", '[OVar acc, lowerAtom vmap a]',
           '[lowerAtom vmap a, OVar acc]', "TRMC append: wrong result"),
)
