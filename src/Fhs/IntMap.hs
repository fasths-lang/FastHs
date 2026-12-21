module Fhs.IntMap where

data IntMap v = ITip | IBin Int Int v (IntMap v) (IntMap v)

imEmpty :: IntMap v
imEmpty = ITip

imNull :: IntMap v -> Bool
imNull ITip = True
imNull _    = False

imHeight :: IntMap v -> Int
imHeight ITip             = 0
imHeight (IBin h _ _ _ _) = h

imMkBin :: Int -> v -> IntMap v -> IntMap v -> IntMap v
imMkBin k v l r = IBin (1 + max (imHeight l) (imHeight r)) k v l r

imRotL :: IntMap v -> IntMap v
imRotL (IBin _ k v l (IBin _ rk rv rl rr)) = imMkBin rk rv (imMkBin k v l rl) rr
imRotL t = t

imRotR :: IntMap v -> IntMap v
imRotR (IBin _ k v (IBin _ lk lv ll lr) r) = imMkBin lk lv ll (imMkBin k v lr r)
imRotR t = t

imBalance :: Int -> v -> IntMap v -> IntMap v -> IntMap v
imBalance k v l r =
  let bf = imHeight l - imHeight r
  in if bf > 1
     then case l of
            IBin _ _ _ ll lr ->
              if imHeight ll >= imHeight lr
              then imRotR (imMkBin k v l r)
              else imRotR (imMkBin k v (imRotL l) r)
            ITip -> imMkBin k v l r
     else if bf < -1
          then case r of
                 IBin _ _ _ rl rr ->
                   if imHeight rr >= imHeight rl
                   then imRotL (imMkBin k v l r)
                   else imRotL (imMkBin k v l (imRotR r))
                 ITip -> imMkBin k v l r
          else imMkBin k v l r

imInsert :: Int -> v -> IntMap v -> IntMap v
imInsert k v ITip = IBin 1 k v ITip ITip
imInsert k v (IBin _ kx vx l r) =
  if k < kx
  then imBalance kx vx (imInsert k v l) r
  else if k > kx
       then imBalance kx vx l (imInsert k v r)
       else imMkBin k v l r

imLookup :: Int -> IntMap v -> Maybe v
imLookup _ ITip = Nothing
imLookup k (IBin _ kx vx l r) =
  if k < kx then imLookup k l
  else if k > kx then imLookup k r
  else Just vx

imMember :: Int -> IntMap v -> Bool
imMember k m =
  case imLookup k m of
    Just _  -> True
    Nothing -> False

imSize :: IntMap v -> Int
imSize ITip             = 0
imSize (IBin _ _ _ l r) = 1 + imSize l + imSize r

imToList :: IntMap v -> [(Int, v)]
imToList t =
  let go ITip acc             = acc
      go (IBin _ k v l r) acc = go l ((k, v) : go r acc)
  in go t []

imFromList :: [(Int, v)] -> IntMap v
imFromList xs = foldl (\m (k, v) -> imInsert k v m) ITip xs
