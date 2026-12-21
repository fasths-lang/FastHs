module PatternGuardsTest where

data Entry = Entry { eKey :: Str, eVal :: Int } deriving (Eq, Show)

lookupEntry :: Str -> [Entry] -> Maybe Entry
lookupEntry _ [] = Nothing
lookupEntry k (e:es)
  | Entry { eKey = ek } <- e
  , strEq ek k = Just e
  | otherwise = lookupEntry k es

classify :: Str -> [Entry] -> Int
classify k env
  | Just Entry { eVal = v } <- lookupEntry k env
  , let doubled = v * 2
  , doubled > 20 = doubled + offset
  | Just Entry { eVal = v } <- lookupEntry k env
  , let inc = \n -> n + 1
  , inc v > 5 = inc v
  | Just Entry { eVal = v } <- lookupEntry k env = v
  | otherwise = -1
  where
    offset = 100

multiLet :: Int -> Int
multiLet n
  | let a = n + 1
        b = a * 3
  , b > 10 = b
  | let c = n + 5 = c

caseGuard :: Maybe Int -> Int
caseGuard m =
  case m of
    Just x
      | let y = x * 2
      , y > 10 -> y
      | let z = x + 1 -> z
    Nothing -> 0

letInGuard :: Int -> Int
letInGuard x
  | let t = x + 2 in t > 5 = t2
  | otherwise = 0
  where
    t2 = x * 10

main :: IO ()
main = withRegion 65536 $ do
  let env = [Entry "big" 15, Entry "mid" 6, Entry "small" 2]
  printInt (classify "big" env)
  printInt (classify "mid" env)
  printInt (classify "small" env)
  printInt (classify "missing" env)
  printInt (multiLet 5)
  printInt (multiLet 1)
  printInt (caseGuard (Just 8))
  printInt (caseGuard (Just 3))
  printInt (caseGuard Nothing)
  printInt (letInGuard 4)
  printInt (letInGuard 2)
