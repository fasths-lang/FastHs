module ExtensionsTest where

data Config = Config { host :: Str, port :: Int, tls :: Bool } deriving (Eq, Show)
data Empty

elimEmpty :: Empty -> Int
elimEmpty e = case e of {}

-- LambdaCase
describe :: Maybe Int -> Str
describe = \case
  Nothing -> "none"
  Just 0  -> "zero"
  Just n  -> strAppend "val=" (showInt n)

-- MultiWayIf (with boolean and pattern guards)
classify :: Maybe Int -> Int -> Str
classify m k =
  if | Just x <- m, x > 10 -> strAppend "big:" (showInt x)
     | Just x <- m, x > 0  -> strAppend "pos:" (showInt x)
     | k < 0               -> "neg-k"
     | otherwise           -> "other"

-- NamedFieldPuns & RecordWildCards (pattern + construction + let pattern)
fmtConfig :: Config -> Str
fmtConfig Config { host, .. } =
  strConcat [host, ":", showInt port, if tls then "/tls" else "/plain"]

makeConfig :: Str -> Int -> Config
makeConfig host port =
  let tls = port == 443
  in Config { host, .. }

main :: IO ()
main = withRegion (1024 * 1024) $ do
  -- LambdaCase
  putStrLn (describe Nothing)
  putStrLn (describe (Just 0))
  putStrLn (describe (Just 7))

  -- MultiWayIf
  putStrLn (classify (Just 20) 0)
  putStrLn (classify (Just 3) 0)
  putStrLn (classify Nothing (-1))
  putStrLn (classify Nothing 5)

  -- TupleSections
  print ((1,) True)
  print ((,2) "a")
  print ((1,,3) "mid")
  print ((,,) (10 :: Int) True 'x')

  -- NamedFieldPuns & RecordWildCards
  let c1 = makeConfig "example.com" 443
      Config { .. } = c1
  putStrLn (fmtConfig c1)
  print (host, port, tls)

  -- NumericUnderscores & BinaryLiterals
  print (1_000_000 + 0x00_FF + 0b1010_0101 + 0B1111 :: Int)
  print (1_2.5_0 :: Double)

  -- TypeApplications (including @_ wildcard)
  print (read @Int "99")
  putStrLn (show @Bool True)
  print (Left @Str @Int "err")
  print (Left @_ @Int "wild")
  print (fmap @Maybe @Int @Str showInt (Just 123))
  print (pure @[] @Int 55)
  print (Nothing @Int)
  let _ = elimEmpty
  putStrLn "done"
