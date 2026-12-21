module Fhs.StrMap where

data StrMap v = STip | SBin Int Str v (StrMap v) (StrMap v)

smEmpty :: StrMap v
smEmpty = STip

smHeight :: StrMap v -> Int
smHeight STip             = 0
smHeight (SBin h _ _ _ _) = h

smMkBin :: Str -> v -> StrMap v -> StrMap v -> StrMap v
smMkBin k v l r = SBin (1 + max (smHeight l) (smHeight r)) k v l r

smRotL :: StrMap v -> StrMap v
smRotL (SBin _ k v l (SBin _ rk rv rl rr)) = smMkBin rk rv (smMkBin k v l rl) rr
smRotL t = t

smRotR :: StrMap v -> StrMap v
smRotR (SBin _ k v (SBin _ lk lv ll lr) r) = smMkBin lk lv ll (smMkBin k v lr r)
smRotR t = t

smBalance :: Str -> v -> StrMap v -> StrMap v -> StrMap v
smBalance k v l r =
  let bf = smHeight l - smHeight r
  in if bf > 1
     then case l of
            SBin _ _ _ ll lr ->
              if smHeight ll >= smHeight lr
              then smRotR (smMkBin k v l r)
              else smRotR (smMkBin k v (smRotL l) r)
            STip -> smMkBin k v l r
     else if bf < -1
          then case r of
                 SBin _ _ _ rl rr ->
                   if smHeight rr >= smHeight rl
                   then smRotL (smMkBin k v l r)
                   else smRotL (smMkBin k v l (smRotR r))
                 STip -> smMkBin k v l r
          else smMkBin k v l r

smInsert :: Str -> v -> StrMap v -> StrMap v
smInsert k v STip = SBin 1 k v STip STip
smInsert k v (SBin _ kx vx l r) =
  let lk = strLen k
      lx = strLen kx
  in if lk < lx then smBalance kx vx (smInsert k v l) r
     else if lk > lx then smBalance kx vx l (smInsert k v r)
     else let c = primStrCmp k kx
          in if c < 0 then smBalance kx vx (smInsert k v l) r
             else if c > 0 then smBalance kx vx l (smInsert k v r)
             else smMkBin k v l r

smLookup :: Str -> StrMap v -> Maybe v
smLookup _ STip = Nothing
smLookup k (SBin _ kx vx l r) =
  let lk = strLen k
      lx = strLen kx
  in if lk < lx then smLookup k l
     else if lk > lx then smLookup k r
     else let c = primStrCmp k kx
          in if c < 0 then smLookup k l
             else if c > 0 then smLookup k r
             else Just vx

smMember :: Str -> StrMap v -> Bool
smMember k m =
  case smLookup k m of
    Just _  -> True
    Nothing -> False

smSize :: StrMap v -> Int
smSize STip             = 0
smSize (SBin _ _ _ l r) = 1 + smSize l + smSize r

smToList :: StrMap v -> [(Str, v)]
smToList t =
  let go STip acc             = acc
      go (SBin _ k v l r) acc = go l ((k, v) : go r acc)
  in go t []

smFromList :: [(Str, v)] -> StrMap v
smFromList xs = foldl (\m (k, v) -> smInsert k v m) STip xs

smKeys :: StrMap v -> [Str]
smKeys t =
  let go STip acc             = acc
      go (SBin _ k _ l r) acc = go l (k : go r acc)
  in go t []

smVals :: StrMap v -> [v]
smVals t =
  let go STip acc             = acc
      go (SBin _ _ v l r) acc = go l (v : go r acc)
  in go t []

smUnion :: StrMap v -> StrMap v -> StrMap v
smUnion a b = foldl (\m (k, v) -> smInsert k v m) b (smToList a)
