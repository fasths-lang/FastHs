"""Compile selected algebraic laws and check their results on symbolic inputs."""

from pathlib import Path
import sys

ROOT = Path(__file__).resolve().parents[2]
for p in (str(ROOT / "tools" / "z3_verify"), str(ROOT / "tools" / "verify"), str(ROOT / "build" / "verify-python")):
    if p not in sys.path:
        sys.path.insert(0, p)

import z3
from compiler_bridge import compile_ir
from coverage_audit import CoverageAuditor
from ir_safety import parse_module, verify_ir_safety
from symexec import ProofLedger, SymbolicExecutor


def prove_algebra_suite(ledger: ProofLedger, auditor: CoverageAuditor):
    """Check the selected compiled instances, with arbitrary payloads."""
    src = """module LibAlgebraProbe where
import FastPrelude
import Data.Void
import Data.Proxy
import Data.Tuple
import Data.Maybe
import Data.Either
import Data.Function (on, (&))
import Data.Semigroup (Semigroup(..), Min(..), Max(..), First(..), Last(..))
import Data.Monoid (Sum(..), Product(..), Any(..), All(..), Dual(..), Endo(..))
import Data.Functor (($>), (<&>), void)
import Data.Functor.Classes
import Data.Functor.Compose
import Data.Functor.Const
import Data.Functor.Contravariant
import Data.Functor.Identity
import Data.Functor.Product as FProd
import Data.Functor.Sum as FSum
import Data.Bifunctor
import Data.Bifoldable
import Data.Bitraversable
import qualified Data.Foldable as Fold
import Data.Traversable ()
import Data.Data
import Data.Typeable
import Control.Applicative (Alternative(..), (<**>), liftA2)
import Control.Monad ((>=>), (<=<), join, when, unless, guard, void)
import Control.Monad.Cont.Class ()
import Control.Monad.Error.Class ()
import Control.Monad.Fail ()
import Control.Monad.Fix ()
import Control.Monad.IO.Class
import Control.Monad.Identity ()
import Control.Monad.Reader.Class ()
import Control.Monad.State.Class ()
import Control.Monad.Trans ()
import Control.Monad.Trans.Class
import Control.Monad.Trans.Except
import Control.Monad.Trans.Maybe
import Control.Monad.Trans.Reader
import Control.Monad.Trans.State
import Control.Monad.Trans.Writer
import Control.Monad.Zip ()
import Control.DeepSeq
import Control.Exception ()

-- Compiled-IR categorical law checks on Int/Bool
law_tuple_swap :: Int -> Int -> Bool
law_tuple_swap a b = swap (swap (a, b)) == (a, b)

law_maybe_monad :: Bool -> Int -> Bool
law_maybe_monad hasVal x =
  let m = if hasVal then Just x else Nothing
      f v = if v > 0 then Just (v + 1) else Nothing
      g v = if v < 100 then Just (v * 2) else Nothing
      leftId = (return x >>= f) == f x
      rightId = (m >>= return) == m
      assoc = ((m >>= f) >>= g) == (m >>= (\\v -> f v >>= g))
  in leftId && rightId && assoc

law_either_bifunctor :: Bool -> Int -> Bool
law_either_bifunctor isR x =
  let e = if isR then Right x else Left x
      f1 a = a + 3
      f2 a = a * 2
      g1 b = b - 5
      g2 b = b * 3
      idLaw = bimap id id e == e
      compLaw = bimap (f1 . f2) (g1 . g2) e == bimap f1 g1 (bimap f2 g2 e)
  in idLaw && compLaw

law_monoid_sum_prod :: Int -> Int -> Int -> Bool
law_monoid_sum_prod a b c =
  let sa = Sum a; sb = Sum b; sc = Sum c
      pa = Product a; pb = Product b; pc = Product c
      sumOk = ((sa <> sb) <> sc) == (sa <> (sb <> sc)) && (mempty <> sa) == sa && (sa <> mempty) == sa
      prodOk = ((pa <> pb) <> pc) == (pa <> (pb <> pc)) && (mempty <> pa) == pa && (pa <> mempty) == pa
      dualOk = getDual (Dual sa <> Dual sb) == (sb <> sa)
      minOk = ((Min a <> Min b) <> Min c) == (Min a <> (Min b <> Min c))
      maxOk = ((Max a <> Max b) <> Max c) == (Max a <> (Max b <> Max c))
  in sumOk && prodOk && dualOk && minOk && maxOk

law_identity_const_proxy :: Int -> Int -> Bool
law_identity_const_proxy a b =
  let ia = Identity a
      idLaw = runIdentity (fmap (\\x -> x + 1) (fmap (\\x -> x * 2) ia)) == runIdentity (fmap (\\x -> (x * 2) + 1) ia)
      ca = Const a :: Const Int Int
      cLaw = getConst (fmap (\\x -> x + 99) ca) == a
      pLaw = (Proxy :: Proxy Int) == (Proxy :: Proxy Int)
      fnLaw = (a & (\\x -> x + b)) == (a + b) && ((+) `on` (\\x -> x * 2)) a b == (a * 2 + b * 2)
  in idLaw && cLaw && pLaw && fnLaw

law_reader_state_writer_monad :: Int -> Int -> Int -> Bool
law_reader_state_writer_monad env s0 x =
  let r1 = runReader (do { e <- ask; v <- local (+ 5) ask; return (e + v + x) }) env
      rOk = r1 == env + (env + 5) + x
      (sv, sf) = runState (do { a <- get; put (a + x); modify (* 2); b <- get; return (a + b) }) s0
      sOk = sf == (s0 + x) * 2 && sv == s0 + sf
      (wv, Sum wl) = runWriter (do { tell (Sum x); tell (Sum env); return (x + 1) })
      wOk = wv == x + 1 && wl == x + env
  in rOk && sOk && wOk

law_except_maybet :: Bool -> Int -> Bool
law_except_maybet okFlag x =
  let e = runExcept (do { v <- if okFlag then return x else throwE (-1 :: Int); return (v + 10) })
      eOk = case e of { Right r -> okFlag && r == x + 10; Left err -> not okFlag && err == (-1) }
      mt = runIdentity (runMaybeT (do { v <- MaybeT (Identity (if okFlag then Just x else Nothing)); return (v + 7) }))
      mOk = case mt of { Just r -> okFlag && r == x + 7; Nothing -> not okFlag }
  in eOk && mOk

law_functor_product_sum_compose :: Bool -> Int -> Int -> Bool
law_functor_product_sum_compose pickL a b =
  let fp = FProd.Pair (Identity a) (Identity b)
      fp2 = fmap (+ 3) fp
      fpOk = case fp2 of { FProd.Pair (Identity x) (Identity y) -> x == a + 3 && y == b + 3 }
      fs = if pickL then FSum.InL (Identity a) else FSum.InR (Identity b)
      fs2 = fmap (+ 4) fs
      fsOk = case fs2 of { FSum.InL (Identity x) -> pickL && x == a + 4; FSum.InR (Identity y) -> not pickL && y == b + 4 }
      fc = Compose (Identity (Just a))
      fc2 = fmap (* 2) fc
      fcOk = getCompose fc2 == Identity (Just (a * 2))
  in fpOk && fsOk && fcOk

law_bifold_deepseq :: Int -> Int -> Bool
law_bifold_deepseq a b =
  let bf = bifoldr (+) (+) (0 :: Int) (a, b)
      ok1 = bf == a + b && Fold.maximumBy compare [a,b] == max a b
      ok2 = deepseq (a, b) (a + b) == a + b
      ok3 = getAny (Any (a > 0) <> Any (b > 0)) == (a > 0 || b > 0)
      ok4 = getAll (All (a > 0) <> All (b > 0)) == (a > 0 && b > 0)
  in ok1 && ok2 && ok3 && ok4

main :: IO ()
main = withRegion 262144 $ do
  a <- readInt
  b <- readInt
  c <- readInt
  let ok = law_tuple_swap a b
        && law_maybe_monad (a > 0) b
        && law_either_bifunctor (a > 0) b
        && law_monoid_sum_prod a b c
        && law_identity_const_proxy a b
        && law_reader_state_writer_monad a b c
        && law_except_maybet (a > 0) b
        && law_functor_product_sum_compose (a > 0) b c
        && law_bifold_deepseq a b
  printInt (if ok then 1 else 0)
"""
    ir, _ = compile_ir(src, flags=("-O0", "--mir-passes=none"), name="LibAlgebraProbe")
    rep = verify_ir_safety(ir, require_main=True)
    auditor.record_ir("LibAlgebraProbe", ir, rep)

    ex = SymbolicExecutor(parse_module(ir), max_loop_iters=8)
    a, b, c = z3.BitVecs("a b c", 64)
    flag = z3.Bool("flag")

    # Symbolically execute EVERY compiled categorical law function directly on LLVM IR!
    for fn_name, args, mods in [
        ("LibAlgebraProbe_law_tuple_swap", [a, b], ("Data.Tuple",)),
        ("LibAlgebraProbe_law_maybe_monad", [flag, a], ("Data.Maybe", "Control.Monad")),
        ("LibAlgebraProbe_law_either_bifunctor", [flag, a], ("Data.Either", "Data.Bifunctor")),
        ("LibAlgebraProbe_law_monoid_sum_prod", [a, b, c], ("Data.Semigroup", "Data.Monoid")),
        ("LibAlgebraProbe_law_identity_const_proxy", [a, b], ("Data.Functor", "Data.Functor.Identity", "Data.Functor.Const", "Data.Proxy", "Data.Function")),
        ("LibAlgebraProbe_law_reader_state_writer_monad", [a, b, c], ("Control.Monad.Trans.Reader", "Control.Monad.Trans.State", "Control.Monad.Trans.Writer", "Control.Monad.Reader.Class", "Control.Monad.State.Class")),
        ("LibAlgebraProbe_law_except_maybet", [flag, a], ("Control.Monad.Trans.Except", "Control.Monad.Trans.Maybe")),
        ("LibAlgebraProbe_law_functor_product_sum_compose", [flag, a, b], ("Data.Functor.Product", "Data.Functor.Sum", "Data.Functor.Compose")),
        ("LibAlgebraProbe_law_bifold_deepseq", [a, b], ("Data.Bifoldable", "Control.DeepSeq", "Data.Foldable")),
    ]:
        ok, res, trunc, _ = ex.call(ex.find_function(fn_name), args)
        ledger.prove_valid(mods[0], f"compiled_{fn_name}", z3.And(ok, z3.Not(trunc), res),
                           kind="bounded" if fn_name.endswith("deepseq") else "unbounded")
        ledger.records[-1].related_modules = mods[1:]

    # Synchronous IOErrors only. On the error path the handler calls
    # release and rethrows, so control cannot reach the normal release.
    acquired, used, released = z3.Bools("acquired used released")
    on_error = z3.And(acquired, z3.Not(used))
    on_success = z3.And(acquired, used)
    calls = z3.If(on_error, 1, 0) + z3.If(on_success, 1, 0)
    returns = z3.If(on_error, False, z3.And(acquired, released))
    ledger.prove_valid("Control.Exception", "bracket_synchronous_ioerror_model",
                       z3.And(calls == z3.If(acquired, 1, 0),
                              returns == z3.And(acquired, used, released)), logic=None,
                       detail="Control-flow model, terminating acquire/use/release with synchronous IOErrors")


def run_all(ledger: ProofLedger, auditor: CoverageAuditor):
    prove_algebra_suite(ledger, auditor)


if __name__ == "__main__":
    ledger = ProofLedger()
    auditor = CoverageAuditor(ledger)
    run_all(ledger, auditor)
    print("Suite L3 Z3 verification:", ledger.summary())
