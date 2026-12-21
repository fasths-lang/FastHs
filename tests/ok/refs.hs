module RefsTest where

data Pair a b = Pair a b

incRef :: Ref Int -> Int -> IO ()
incRef r 0 = return ()
incRef r n = do
  v <- readRef r
  writeRef r (v + n)
  incRef r (n - 1)

main :: IO ()
main = do
  res <- withRegion 65536 $ do
    r <- newRef 0
    incRef r 10
    a <- readRef r
    rp <- newRef (Pair 3 True)
    p0 <- readRef rp
    let p1 = case p0 of Pair x b -> Pair (x + a) (not b)
    writeRef rp p1
    p2 <- readRef rp
    return (case p2 of Pair x b -> if b then -x else x)
  printInt res
