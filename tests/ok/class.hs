module Classes where
import qualified ClassSupport.API as C
import ClassSupport.Instances ()

value x = C.score x

unreachable = (C.unusedMethod 1, C.score "unreachable instance")

countDown x 0 = value x
countDown x n = again x (n - 1)
again x n = countDown x n

fromSeed :: C.Seed a => a -> Int
fromSeed x = value x

class Pick a where
  (<?) :: b -> a -> b

instance Pick (Maybe b) where
  x <? _ = x

both :: (Pick a, C.Score b) => a -> b -> Int
both x y = value y <? x

main :: IO ()
main = withRegion 8192 $ do
  printInt (value 6)
  printInt (value True)
  printInt (value [[False, True], [True]])
  printInt (fromSeed (C.seed :: Int))
  printInt (if C.sameScore 2 2 then 1 else 0)
  printInt (if C.sameScore True False then 1 else 0)
  printInt (sum (map C.score [2, 3]))
  printInt (both (Just True) 4)
  printInt (again False 3)
