class PairOps a where
  leftOp, rightOp :: a -> Int

instance PairOps Int where
  leftOp x = x

main = printInt 0
