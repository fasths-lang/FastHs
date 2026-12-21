module MatchMany where

data K = KA Int | KB Int | KC | KD | KE

evalK :: [K] -> Int
evalK (KA 1 : KB y : r)      = 100 + y + evalK r
evalK (KA 2 : KC : r)        = 200 + evalK r
evalK (KA x : KD : KE : r)   = 300 + x + evalK r
evalK (KA x : KA y : r)      = 400 + x + y + evalK r
evalK (KB 0 : KC : r)        = 500 + evalK r
evalK (KB x : KB y : r)      = 600 + x * y + evalK r
evalK (KB x : KD : r)        = 700 + x + evalK r
evalK (KC : KD : KE : r)     = 800 + evalK r
evalK (KC : KD : r)          = 900 + evalK r
evalK (KC : KA x : r)        = 1000 + x + evalK r
evalK (KD : KE : r)          = 1100 + evalK r
evalK (KD : KB x : r)        = 1200 + x + evalK r
evalK (KE : KA x : KB y : r) = 1300 + x + y + evalK r
evalK (KE : KC : r)          = 1400 + evalK r
evalK (KA x : r)             = x + evalK r
evalK (_ : r)                = 1 + evalK r
evalK []                     = 0

sumList :: [Int] -> Int -> Int
sumList (0 : xs) acc = sumList xs acc
sumList (x : xs) acc = sumList xs (acc + x)
sumList []       acc = acc

main :: IO ()
main = withRegion (64 * 1024 * 1024) $ do
  let ks = [KA 1, KB 7, KA 2, KC, KA 5, KD, KE, KB 3, KB 4, KC, KD, KE, KD, KE, KE, KA 8, KB 9, KA 11, KE]
  printInt (evalK ks)
  printInt (sumList [1..1000000] 0)
