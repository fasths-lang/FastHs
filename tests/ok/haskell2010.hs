module Haskell2010Test where

infixl 6 :+:
infixl 7 :*:

data Expr
  = Val Int
  | Expr :+: Expr
  | Expr :*: Expr
  deriving (Eq, Show)

data Duo a b = a `Duo` b deriving (Eq, Show)

eval :: Expr -> Int
eval (Val n) = n
eval (a :+: b) = eval a + eval b
eval ((:*:) a b) = eval a * eval b

cmdCode :: Str -> Int
cmdCode "quit" = 0
cmdCode "run"  = 1
cmdCode "help" = 2
cmdCode _      = -1

localFixityRight :: Int
localFixityRight =
  let infixr 8 #
      x # y = x * 10 + y
  in 1 # 2 # 3

localFixityLeft :: Int
localFixityLeft =
  let infixl 8 #
      x # y = x * 10 + y
  in 1 # 2 # 3

sumUpTo :: Int -> Int
sumUpTo n =
  let go :: Int -> Int -> Int
      go 0 acc = acc
      go k acc = go (k - 1) (acc + k)
      a :: Int
      (a, _) = (go n 0, True)
  in a

main :: IO ()
main = do
  -- String patterns work even outside withRegion
  printInt (cmdCode "quit" + cmdCode "run" * 10 + cmdCode "help" * 100 + cmdCode "other")
  -- Local fixities and local type signatures
  printInt localFixityRight
  printInt localFixityLeft
  printInt (sumUpTo 10)
  -- Octal integer literals and Haskell 2010 char/string escapes
  printInt (0o755 + 0O10)
  printInt (ord '\o101' + ord '\^A' + ord '\NUL' + ord '\SOH' + ord '\SO' + ord '\SP' + ord '\DEL' + ord '\065')
  -- Infix data constructors inside region
  withRegion 65536 $ do
    let e = Val 2 :+: Val 3 :*: Val 4
        d = 10 `Duo` True
    printInt (eval e)
    putStrLn (show e)
    putStrLn (show d)
    putStrLn (show (e == (Val 2 :+: (Val 3 :*: Val 4))))
    printInt (case d of { x `Duo` True -> x; _ -> 0 })
