module Main where

import Fhs.Mir
import Fhs.MirCheck
import Fhs.Spec
import Fhs.StrMap
import Fhs.Types
import Fhs.Util

-- Execute one iteration of the actual lowering of swap x y = swap y x.
-- In particular, sequential writes to x and y would give (13,13).
runMoves :: StrMap Int -> [MStmt] -> (Int, Int)
runMoves env [SContinue] = (getInt env "lp_x", getInt env "lp_y")
runMoves env (SSet v (RAtom (OVar src)) : rest) =
  runMoves (smInsert (mvName v) (getInt env (mvName src)) env) rest
runMoves _ _ = die "unsupported swap lowering"

getInt :: StrMap Int -> Str -> Int
getInt env n =
  case smLookup n env of
    Just value -> value
    Nothing -> die (strAppend "missing loop variable " n)

testTail :: IO ()
testTail = do
  let x = ("x", MInt)
      y = ("y", MInt)
      f = FFun "swap" [x, y] MInt False (FCall "swap" [AVar y, AVar x])
  case mfBody (lowerFun [] f) of
    [a, b, SLoop ss] ->
      let (u, v) = runMoves (smFromList [("x", 7), ("y", 13)]) (a : b : ss)
      in when (u /= 13 || v /= 7) (die "TCO swap: wrong result")
    _ -> die "unsupported swap loop"

-- The recursive prefix is accumulated in forward order. A non-empty base
-- list has to follow it, e.g. [1,2] ++ [3,4].
testCons :: IO ()
testCons = do
  let t = MList 0
      acc = MVar "acc" t SReg
      suffix = MVar "suffix" t SReg
      base = FAtom (AVar ("suffix", t))
      (stmts, _) = emitConsBase t acc base (smFromList [("suffix", suffix)]) 0
      values v = if mvarEq v acc then [1, 2] else if mvarEq v suffix then [3, 4] else die "bad list operand"
  case stmts of
    [SSet out (RPrim p [OVar a, OVar b]), SReturn (OVar ret)]
      | strEq p "fast.listAppend" && mvarEq out ret ->
          when (values a ++ values b /= [1, 2, 3, 4]) (die "TRMC append: wrong result")
    _ -> die "unsupported list base lowering"

main :: IO ()
main = withRegion (4 * 1024 * 1024) $ do
  let boxed = Layout "Box" [("Box", [])] True
      param t store = MVar "p" t store
      x = MVar "x" MInt SReg
      prog ls ps ss = MProg ls [MFun "entry" ps MInt False ss] "entry" []
      badBox = prog [boxed] [param (MData 0) SParamRef] [SReturn (OInt 0)]
      badRef = prog [] [param (MRef MStr) SParamVal] [SReturn (OInt 0)]
      badFfi = prog [] [] [SSet x (RPrim "ffi.call:example:i64:i64" [OBool True]), SReturn (OVar x)]
      body = [SSet x (RAtom (OInt 1)), SReturn (OVar x)]
      good = prog [] [] body
      bridge = MFun "bridge" [] MInt False [SSet x (RCall "foreignFn" []), SReturn (OVar x)]
      foreignFn = MFun "foreignFn" [] MInt False
                    [SSet x (RPrim "ffi.call:externalFn:i64:" []), SReturn (OVar x)]
      exported = MProg [] [MFun "entry" [] MInt False body, bridge, foreignFn] "entry"
                   [FExport "qa_bridge" "bridge" "i64" [] False]
  case checkMirProgram 8 good of
    Left _ -> die "exact frame budget rejected"
    Right () -> return ()
  runOneSelfTest ("R1 boxed param", checkMirProgram 65536 badBox, "MData references boxed layout")
  runOneSelfTest ("R10 ref param", checkMirProgram 65536 badRef, "Ref contents must be region-free")
  runOneSelfTest ("FFI ABI", checkMirProgram 65536 badFfi, "type mismatch")
  selfTestMirCheck
  case checkMirProgram 65536 exported of
    Left _ -> die "invalid exported function control"
    Right () -> return ()
  runOneSelfTest ("safe export", checkSafeProgram exported, "--safe rejects ffi.call:")
  testTail
  testCons
  putStrLn "mutation controls passed"
