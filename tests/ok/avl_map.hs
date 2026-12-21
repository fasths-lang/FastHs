module AvlMapTest where

data StrMap v = Tip | Bin Int Str v (StrMap v) (StrMap v)

height :: StrMap v -> Int
height Tip             = 0
height (Bin h _ _ _ _) = h

mkBin :: Str -> v -> StrMap v -> StrMap v -> StrMap v
mkBin k v l r = Bin (1 + max (height l) (height r)) k v l r

rotL :: StrMap v -> StrMap v
rotL (Bin _ k v l (Bin _ rk rv rl rr)) = mkBin rk rv (mkBin k v l rl) rr
rotL t = t

rotR :: StrMap v -> StrMap v
rotR (Bin _ k v (Bin _ lk lv ll lr) r) = mkBin lk lv ll (mkBin k v lr r)
rotR t = t

balance :: Str -> v -> StrMap v -> StrMap v -> StrMap v
balance k v l r =
  let bf = height l - height r
  in if bf > 1
     then case l of
            Bin _ _ _ ll lr ->
              if height ll >= height lr
              then rotR (mkBin k v l r)
              else rotR (mkBin k v (rotL l) r)
            Tip -> mkBin k v l r
     else if bf < -1
          then case r of
                 Bin _ _ _ rl rr ->
                   if height rr >= height rl
                   then rotL (mkBin k v l r)
                   else rotL (mkBin k v l (rotR r))
                 Tip -> mkBin k v l r
          else mkBin k v l r

smInsert :: Str -> v -> StrMap v -> StrMap v
smInsert k v Tip = Bin 1 k v Tip Tip
smInsert k v (Bin _ kx vx l r) =
  case strCmp k kx of
    LT -> balance kx vx (smInsert k v l) r
    GT -> balance kx vx l (smInsert k v r)
    EQ -> mkBin k v l r

smLookup :: Str -> StrMap v -> Maybe v
smLookup _ Tip = Nothing
smLookup k (Bin _ kx vx l r) =
  case strCmp k kx of
    LT -> smLookup k l
    GT -> smLookup k r
    EQ -> Just vx

smSize :: StrMap v -> Int
smSize Tip             = 0
smSize (Bin _ _ _ l r) = 1 + smSize l + smSize r

smToList :: StrMap v -> [(Str, v)]
smToList t =
  let go Tip acc             = acc
      go (Bin _ k v l r) acc = go l ((k, v) : go r acc)
  in go t []

main :: IO ()
main = withRegion (4 * 1024 * 1024) $ do
  let pairs = [ ("delta", 4), ("alpha", 1), ("echo", 5), ("bravo", 2), ("charlie", 3), ("alpha", 10) ]
      m = foldl (\acc (k, v) -> smInsert k v acc) Tip pairs
  printInt (smSize m)
  printInt (case smLookup "alpha" m of { Just v -> v; Nothing -> -1 })
  printInt (case smLookup "charlie" m of { Just v -> v; Nothing -> -1 })
  printInt (case smLookup "missing" m of { Just v -> v; Nothing -> -1 })
  forM_ (smToList m) (\(k, v) -> putStrLn (strConcat [k, "=", showInt v]))
