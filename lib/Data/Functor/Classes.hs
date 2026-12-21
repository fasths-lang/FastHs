module Data.Functor.Classes
  ( Eq1(..)
  , eq1
  , Ord1(..)
  , compare1
  , Read1(..)
  , readsPrec1
  , liftReadListDefault
  , liftReadListPrecDefault
  , Show1(..)
  , showsPrec1
  , liftShowListDefault
  , Eq2(..)
  , eq2
  , Ord2(..)
  , compare2
  , Read2(..)
  , readsPrec2
  , liftReadList2Default
  , liftReadListPrec2Default
  , Show2(..)
  , showsPrec2
  , liftShowList2Default
  , readsData
  , readsUnaryWith
  , readsBinaryWith
  , showsUnaryWith
  , showsBinaryWith
  , readsUnary
  , readsUnary1
  , readsBinary1
  , showsUnary
  , showsUnary1
  , showsBinary1
  ) where
import Text.Read

class Eq1 f where
  liftEq :: (a -> b -> Bool) -> f a -> f b -> Bool

eq1 :: (Eq1 f, Eq a) => f a -> f a -> Bool
eq1 = liftEq (==)

class Eq1 f => Ord1 f where
  liftCompare :: (a -> b -> Ordering) -> f a -> f b -> Ordering

compare1 :: (Ord1 f, Ord a) => f a -> f a -> Ordering
compare1 = liftCompare compare

class Read1 f where
  liftReadsPrec :: (Int -> ReadS a) -> ReadS [a] -> Int -> ReadS (f a)
  liftReadList :: (Int -> ReadS a) -> ReadS [a] -> ReadS [f a]
  liftReadPrec :: ReadPrec a -> ReadPrec [a] -> ReadPrec (f a)
  liftReadListPrec :: ReadPrec a -> ReadPrec [a] -> ReadPrec [f a]
  liftReadsPrec rp rl = readPrec_to_S (liftReadPrec (readS_to_Prec rp) (readS_to_Prec (\_ -> rl)))
  liftReadList rp rl = liftReadListDefault rp rl
  liftReadPrec rp rl = readS_to_Prec (liftReadsPrec (readPrec_to_S rp) (readPrec_to_S rl 0))
  liftReadListPrec rp rl = liftReadListPrecDefault rp rl

readsPrec1 :: (Read1 f, Read a) => Int -> ReadS (f a)
readsPrec1 = liftReadsPrec readsPrec readList

liftReadListDefault :: Read1 f => (Int -> ReadS a) -> ReadS [a] -> ReadS [f a]
liftReadListDefault rp rl = readParen False (readListWith (liftReadsPrec rp rl 0))

liftReadListPrecDefault :: Read1 f => ReadPrec a -> ReadPrec [a] -> ReadPrec [f a]
liftReadListPrecDefault rp rl = readS_to_Prec (\_ -> liftReadList (readPrec_to_S rp) (readPrec_to_S rl 0))

class Show1 f where
  liftShowsPrec :: (Int -> a -> ShowS) -> ([a] -> ShowS) -> Int -> f a -> ShowS
  liftShowList :: (Int -> a -> ShowS) -> ([a] -> ShowS) -> [f a] -> ShowS
  liftShowList sp sl = showListWith (liftShowsPrec sp sl 0)

showsPrec1 :: (Show1 f, Show a) => Int -> f a -> ShowS
showsPrec1 = liftShowsPrec showsPrec showList

liftShowListDefault :: Show1 f => (Int -> a -> ShowS) -> ([a] -> ShowS) -> [f a] -> ShowS
liftShowListDefault sp sl = showListWith (liftShowsPrec sp sl 0)

class Eq2 f where
  liftEq2 :: (a -> b -> Bool) -> (c -> d -> Bool) -> f a c -> f b d -> Bool

eq2 :: (Eq2 f, Eq a, Eq b) => f a b -> f a b -> Bool
eq2 = liftEq2 (==) (==)

class Eq2 f => Ord2 f where
  liftCompare2 :: (a -> b -> Ordering) -> (c -> d -> Ordering) -> f a c -> f b d -> Ordering

compare2 :: (Ord2 f, Ord a, Ord b) => f a b -> f a b -> Ordering
compare2 = liftCompare2 compare compare

class Read2 f where
  liftReadsPrec2 :: (Int -> ReadS a) -> ReadS [a] -> (Int -> ReadS b) -> ReadS [b] -> Int -> ReadS (f a b)
  liftReadList2 :: (Int -> ReadS a) -> ReadS [a] -> (Int -> ReadS b) -> ReadS [b] -> ReadS [f a b]
  liftReadPrec2 :: ReadPrec a -> ReadPrec [a] -> ReadPrec b -> ReadPrec [b] -> ReadPrec (f a b)
  liftReadListPrec2 :: ReadPrec a -> ReadPrec [a] -> ReadPrec b -> ReadPrec [b] -> ReadPrec [f a b]
  liftReadsPrec2 rp1 rl1 rp2 rl2 =
    readPrec_to_S (liftReadPrec2 (readS_to_Prec rp1) (readS_to_Prec (\_ -> rl1))
                                 (readS_to_Prec rp2) (readS_to_Prec (\_ -> rl2)))
  liftReadList2 rp1 rl1 rp2 rl2 = liftReadList2Default rp1 rl1 rp2 rl2
  liftReadPrec2 rp1 rl1 rp2 rl2 =
    readS_to_Prec (liftReadsPrec2 (readPrec_to_S rp1) (readPrec_to_S rl1 0)
                                  (readPrec_to_S rp2) (readPrec_to_S rl2 0))
  liftReadListPrec2 rp1 rl1 rp2 rl2 = liftReadListPrec2Default rp1 rl1 rp2 rl2

readsPrec2 :: (Read2 f, Read a, Read b) => Int -> ReadS (f a b)
readsPrec2 = liftReadsPrec2 readsPrec readList readsPrec readList

liftReadList2Default :: Read2 f => (Int -> ReadS a) -> ReadS [a] -> (Int -> ReadS b) -> ReadS [b] -> ReadS [f a b]
liftReadList2Default rp1 rl1 rp2 rl2 = readParen False (readListWith (liftReadsPrec2 rp1 rl1 rp2 rl2 0))

liftReadListPrec2Default :: Read2 f => ReadPrec a -> ReadPrec [a] -> ReadPrec b -> ReadPrec [b] -> ReadPrec [f a b]
liftReadListPrec2Default rp1 rl1 rp2 rl2 =
  readS_to_Prec (\_ -> liftReadList2 (readPrec_to_S rp1) (readPrec_to_S rl1 0)
                                     (readPrec_to_S rp2) (readPrec_to_S rl2 0))

class Show2 f where
  liftShowsPrec2 :: (Int -> a -> ShowS) -> ([a] -> ShowS) -> (Int -> b -> ShowS) -> ([b] -> ShowS) -> Int -> f a b -> ShowS
  liftShowList2 :: (Int -> a -> ShowS) -> ([a] -> ShowS) -> (Int -> b -> ShowS) -> ([b] -> ShowS) -> [f a b] -> ShowS
  liftShowList2 sp1 sl1 sp2 sl2 = showListWith (liftShowsPrec2 sp1 sl1 sp2 sl2 0)

showsPrec2 :: (Show2 f, Show a, Show b) => Int -> f a b -> ShowS
showsPrec2 = liftShowsPrec2 showsPrec showList showsPrec showList

liftShowList2Default :: Show2 f => (Int -> a -> ShowS) -> ([a] -> ShowS) -> (Int -> b -> ShowS) -> ([b] -> ShowS) -> [f a b] -> ShowS
liftShowList2Default sp1 sl1 sp2 sl2 = showListWith (liftShowsPrec2 sp1 sl1 sp2 sl2 0)

readListWithRest :: ReadS a -> [a] -> ReadS [a]
readListWithRest rd acc s =
  concatMap (\(_, s1) -> [(reverse acc, s1)]) (readLit "]" s) ++
  concatMap (\(_, s1) ->
    concatMap (\(x, s2) -> readListWithRest rd (x : acc) s2) (rd s1)
  ) (readLit "," s)

readListWith :: ReadS a -> ReadS [a]
readListWith rd s =
  concatMap (\(_, s1) ->
    concatMap (\(_, s2) -> [([], s2)]) (readLit "]" s1) ++
    concatMap (\(x, s2) -> readListWithRest rd [x] s2) (rd s1)
  ) (readLit "[" s)

readsData :: ReadPrec a -> Int -> ReadS a
readsData p d = readPrec_to_S (parens p) d

readsUnaryWith :: (Int -> ReadS a) -> String -> (a -> t) -> ReadPrec t
readsUnaryWith rp name cons = prec 10 $ do
  Ident s <- lexP
  if s == name then do
    x <- readS_to_Prec (\_ -> rp 11)
    return (cons x)
  else empty

readsBinaryWith :: (Int -> ReadS a) -> (Int -> ReadS b) -> String -> (a -> b -> t) -> ReadPrec t
readsBinaryWith rp1 rp2 name cons = prec 10 $ do
  Ident s <- lexP
  if s == name then do
    x <- readS_to_Prec (\_ -> rp1 11)
    y <- readS_to_Prec (\_ -> rp2 11)
    return (cons x y)
  else empty

showsUnaryWith :: (Int -> a -> ShowS) -> String -> Int -> a -> ShowS
showsUnaryWith sp name d x = showParen (d > 10) (showString name . showChar ' ' . sp 11 x)

showsBinaryWith :: (Int -> a -> ShowS) -> (Int -> b -> ShowS) -> String -> Int -> a -> b -> ShowS
showsBinaryWith sp1 sp2 name d x y =
  showParen (d > 10) (showString name . showChar ' ' . sp1 11 x . showChar ' ' . sp2 11 y)

readsUnary :: Read a => String -> (a -> t) -> Int -> ReadS t
readsUnary name cons = readsData (readsUnaryWith readsPrec name cons)

readsUnary1 :: (Read1 f, Read a) => String -> (f a -> t) -> Int -> ReadS t
readsUnary1 name cons = readsData (readsUnaryWith readsPrec1 name cons)

readsBinary1 :: (Read1 f, Read1 g, Read a) => String -> (f a -> g a -> t) -> Int -> ReadS t
readsBinary1 name cons = readsData (readsBinaryWith readsPrec1 readsPrec1 name cons)

showsUnary :: Show a => String -> Int -> a -> ShowS
showsUnary = showsUnaryWith showsPrec

showsUnary1 :: (Show1 f, Show a) => String -> Int -> f a -> ShowS
showsUnary1 = showsUnaryWith showsPrec1

showsBinary1 :: (Show1 f, Show1 g, Show a) => String -> Int -> f a -> g a -> ShowS
showsBinary1 = showsBinaryWith showsPrec1 showsPrec1

-- Standard instances

instance Eq1 Maybe where
  liftEq _  Nothing  Nothing  = True
  liftEq eq (Just x) (Just y) = eq x y
  liftEq _  _        _        = False

instance Ord1 Maybe where
  liftCompare _    Nothing  Nothing  = EQ
  liftCompare _    Nothing  (Just _) = LT
  liftCompare _    (Just _) Nothing  = GT
  liftCompare comp (Just x) (Just y) = comp x y

instance Read1 Maybe where
  liftReadsPrec rp _ = readsData (readNothing <|> readsUnaryWith rp "Just" Just)
    where
      readNothing = do
        Ident "Nothing" <- lexP
        return Nothing

instance Show1 Maybe where
  liftShowsPrec _  _ _ Nothing  = showString "Nothing"
  liftShowsPrec sp _ d (Just x) = showsUnaryWith sp "Just" d x

instance Eq1 [] where
  liftEq _  []     []     = True
  liftEq eq (x:xs) (y:ys) = eq x y && liftEq eq xs ys
  liftEq _  _      _      = False

instance Ord1 [] where
  liftCompare _    []     []     = EQ
  liftCompare _    []     (_:_)  = LT
  liftCompare _    (_:_)  []     = GT
  liftCompare comp (x:xs) (y:ys) =
    case comp x y of
      EQ -> liftCompare comp xs ys
      o  -> o

instance Read1 [] where
  liftReadsPrec _ rl _ = rl

instance Show1 [] where
  liftShowsPrec _ sl _ = sl

instance Eq2 Either where
  liftEq2 e1 _  (Left x)  (Left y)  = e1 x y
  liftEq2 _  e2 (Right x) (Right y) = e2 x y
  liftEq2 _  _  _         _         = False

instance Ord2 Either where
  liftCompare2 c1 _  (Left x)  (Left y)  = c1 x y
  liftCompare2 _  _  (Left _)  (Right _) = LT
  liftCompare2 _  _  (Right _) (Left _)  = GT
  liftCompare2 _  c2 (Right x) (Right y) = c2 x y

instance Read2 Either where
  liftReadsPrec2 rp1 _ rp2 _ =
    readsData (readsUnaryWith rp1 "Left" Left <|> readsUnaryWith rp2 "Right" Right)

instance Show2 Either where
  liftShowsPrec2 sp1 _ _   _ d (Left x)  = showsUnaryWith sp1 "Left" d x
  liftShowsPrec2 _   _ sp2 _ d (Right y) = showsUnaryWith sp2 "Right" d y

instance Eq a => Eq1 (Either a) where
  liftEq = liftEq2 (==)

instance Ord a => Ord1 (Either a) where
  liftCompare = liftCompare2 compare

instance Read a => Read1 (Either a) where
  liftReadsPrec = liftReadsPrec2 readsPrec readList

instance Show a => Show1 (Either a) where
  liftShowsPrec = liftShowsPrec2 showsPrec showList

instance Eq2 (,) where
  liftEq2 e1 e2 (x1, y1) (x2, y2) = e1 x1 x2 && e2 y1 y2

instance Ord2 (,) where
  liftCompare2 c1 c2 (x1, y1) (x2, y2) =
    case c1 x1 x2 of
      EQ -> c2 y1 y2
      o  -> o

instance Read2 (,) where
  liftReadsPrec2 rp1 _ rp2 _ _ = readParen False $ \s0 ->
    concatMap (\(_, s1) ->
      concatMap (\(x, s2) ->
        concatMap (\(_, s3) ->
          concatMap (\(y, s4) ->
            concatMap (\(_, s5) -> [((x, y), s5)]) (readLit ")" s4)
          ) (rp2 0 s3)
        ) (readLit "," s2)
      ) (rp1 0 s1)
    ) (readLit "(" s0)

instance Show2 (,) where
  liftShowsPrec2 sp1 _ sp2 _ _ (x, y) =
    showChar '(' . sp1 0 x . showChar ',' . sp2 0 y . showChar ')'

instance Eq a => Eq1 ((,) a) where
  liftEq = liftEq2 (==)

instance Ord a => Ord1 ((,) a) where
  liftCompare = liftCompare2 compare

instance Read a => Read1 ((,) a) where
  liftReadsPrec = liftReadsPrec2 readsPrec readList

instance Show a => Show1 ((,) a) where
  liftShowsPrec = liftShowsPrec2 showsPrec showList
