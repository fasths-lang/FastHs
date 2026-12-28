module FastPrelude where
import qualified Prelude()

infixl 9 !!
infixr 9 .
infixr 8 ^, ^^, **
infixl 7 *, /, `quot`, `rem`, `div`, `mod`
infixl 6 +, -
infixr 6 <>
infixr 5 ++, :|
infix  4 ==, /=, <, <=, >, >=, `elem`, `notElem`
infixl 4 <$>, <$, <*>, *>, <*
infixl 3 <|>
infixr 3 &&
infixr 2 ||
infixl 1 >>=, >>
infixr 1 =<<
infixr 0 $, $!

-- Core dialect types include Int, Float, Double, Char, Bool, Str, Ref, lists and tuples.

type String = [Char]
type FilePath = String

data World = World
newtype IO a = IO (World -> a)

data Maybe a = Nothing | Just a deriving (Eq, Ord, Show, Read)
data Either a b = Left a | Right b deriving (Eq, Ord, Show, Read)
data Ordering = LT | EQ | GT deriving (Eq, Ord, Show, Read, Enum, Bounded)
data NonEmpty a = a :| [a] deriving (Eq, Ord, Show, Read)

unIO :: IO a -> World -> a
unIO (IO f) = f

seq :: a -> b -> b
seq _ y = y

($!) :: (a -> b) -> a -> b
f $! x = f x

class IsString a where
  fromString :: String -> a
  fromStrLit :: Str -> a
  fromStrLit s = fromString (strToChars s)

instance IsString Str where
  fromString = strFromChars
  fromStrLit = _primitive "fast.strIdentity"

instance a ~ Char => IsString [a] where
  fromString s = s
  fromStrLit = _primitive "fast.strToChars"

class PutStr s where
  toStr :: s -> Str

instance PutStr Str where
  toStr s = s

instance a ~ Char => PutStr [a] where
  toStr = strFromChars

-- =========================================================================
-- Core Type Classes: Eq, Ord, Enum, Bounded, Show, Read
-- =========================================================================

class Eq a where
  (==), (/=) :: a -> a -> Bool
  x /= y = not (x == y)

class Eq a => Ord a where
  compare :: a -> a -> Ordering
  (<), (<=), (>), (>=) :: a -> a -> Bool
  -- Keep the stable comparison implementation for user-defined orderings.
  ordSortWith :: ([a] -> [a]) -> [a] -> [a]
  ordSortWith fallback xs = fallback xs
  compare x y = if x == y then EQ else if x <= y then LT else GT
  x <  y = case compare x y of { LT -> True; _ -> False }
  x <= y = case compare x y of { GT -> False; _ -> True }
  x >  y = case compare x y of { GT -> True; _ -> False }
  x >= y = case compare x y of { LT -> False; _ -> True }

max :: Ord a => a -> a -> a
max x y = if x >= y then x else y

min :: Ord a => a -> a -> a
min x y = if x <= y then x else y

class Enum a where
  fromEnum :: a -> Int
  toEnum :: Int -> a
  succ, pred :: a -> a
  succ x = let n = fromEnum x in if n == maxBound then panic "succ out of range" else toEnum (n + 1)
  pred x = let n = fromEnum x in if n == minBound then panic "pred out of range" else toEnum (n - 1)

class Bounded a where
  minBound, maxBound :: a

enumFromTo :: Enum a => a -> a -> [a]
enumFromTo lo hi =
  let start = fromEnum lo
      end   = fromEnum hi
  in if end < start then []
     else
       let n   = end - start + 1
           buf = primListAlloc n
           go i b = if i >= n then b else go (i + 1) (primListPoke b i (toEnum (start + i)))
       in go 0 buf

enumFromThenTo :: Enum a => a -> a -> a -> [a]
enumFromThenTo lo next hi =
  let start = fromEnum lo
      second = fromEnum next
      end = fromEnum hi
      step = second - start
      ascending = second >= start
      go cur acc =
        let after = cur + step
            acc1 = primListSnoc 0 acc (toEnum cur)
            more = if ascending then after > cur && after <= end else after < cur && after >= end
        in if more then go after acc1 else acc1
  in if (if ascending then start > end else start < end) then [] else go start []

type ShowS = String -> String

class Show a where
  showsPrec :: Int -> a -> ShowS
  show :: a -> String
  showList :: [a] -> ShowS
  showsPrec _ x s = show x ++ s
  show x = showsPrec 0 x []
  showList = showListDefault shows

shows :: Show a => a -> ShowS
shows = showsPrec 0

showString :: String -> ShowS
showString = (++)

showChar :: Char -> ShowS
showChar = (:)

showParen :: Bool -> ShowS -> ShowS
showParen b p = if b then showChar '(' . p . showChar ')' else p

showListWith :: (a -> ShowS) -> [a] -> ShowS
showListWith _ []     s = '[' : ']' : s
showListWith sh (x:xs) s = '[' : sh x (showl xs)
  where
    showl []     = ']' : s
    showl (y:ys) = ',' : sh y (showl ys)

showListDefault :: (a -> ShowS) -> [a] -> ShowS
showListDefault = showListWith

showNumberPrec :: Int -> Str -> ShowS
showNumberPrec p s =
  showParen (p > 6 && strLen s > 0 && strAt s 0 == '-') (showString (strToChars s))

type ReadS a = String -> [(a, String)]

newtype ReadPrec a = ReadPrec (Int -> ReadS a)

data Lexeme
  = Ident String
  | Symbol String
  | Punc String
  | Char Char
  | String String
  | Number String
  deriving (Eq, Ord, Show)

readPrec_to_S :: ReadPrec a -> Int -> ReadS a
readPrec_to_S (ReadPrec f) = f

readS_to_Prec :: (Int -> ReadS a) -> ReadPrec a
readS_to_Prec = ReadPrec

minPrec :: Int
minPrec = 0

prec :: Int -> ReadPrec a -> ReadPrec a
prec p (ReadPrec f) = ReadPrec (\q s -> if q <= p then f p s else [])

step :: ReadPrec a -> ReadPrec a
step (ReadPrec f) = ReadPrec (\p s -> f (p + 1) s)

reset :: ReadPrec a -> ReadPrec a
reset (ReadPrec f) = ReadPrec (\_ s -> f 0 s)

parens :: ReadPrec a -> ReadPrec a
parens (ReadPrec f) = ReadPrec (\p s -> f p s ++ readParenMand (f 0) s)

class Read a where
  readsPrec    :: Int -> ReadS a
  readList     :: ReadS [a]
  readPrec     :: ReadPrec a
  readListPrec :: ReadPrec [a]
  readsPrec    = readPrec_to_S readPrec
  readList     = readListDefault
  readPrec     = readS_to_Prec readsPrec
  readListPrec = readListPrecDefault

reads :: Read a => ReadS a
reads = readsPrec 0

-- =========================================================================
-- Numeric Hierarchy: Num, Real, Integral, Fractional, RealFrac, Floating, RealFloat
-- =========================================================================

class Num a where
  (+), (-), (*) :: a -> a -> a
  negate, abs, signum :: a -> a
  fromInteger :: Integer -> a
  x - y = x + negate y
  negate x = 0 - x

class (Num a, Ord a) => Real a where
  toRational :: a -> Rational

class (Real a, Enum a) => Integral a where
  quot, rem, div, mod :: a -> a -> a
  quotRem, divMod :: a -> a -> (a, a)
  toInteger :: a -> Integer
  quot x y = fst (quotRem x y)
  rem x y = snd (quotRem x y)
  div x y = fst (divMod x y)
  mod x y =
    let r = rem x y
    in if signum r == negate (signum y) && r /= 0 then r + y else r
  quotRem x y = (quot x y, rem x y)
  divMod x y =
    let (q, r) = quotRem x y
    in if signum r == negate (signum y) && r /= 0 then (q - 1, r + y) else (q, r)

toInt :: Integral a => a -> Int
toInt x = integerToInt (toInteger x)

fromIntegral :: (Integral a, Num b) => a -> b
fromIntegral x = fromInteger (toInteger x)

even :: Integral a => a -> Bool
even n = rem n 2 == 0

odd :: Integral a => a -> Bool
odd n = not (even n)

gcd :: Integral a => a -> a -> a
gcd x y =
  let go a b = if b == 0 then a else go b (rem a b)
  in go (abs x) (abs y)

lcm :: Integral a => a -> a -> a
lcm _ 0 = 0
lcm 0 _ = 0
lcm x y = abs (quot x (gcd x y) * y)

(^) :: (Num a, Integral b) => a -> b -> a
x0 ^ n0
  | n0 < 0    = panic "(^): negative exponent"
  | otherwise =
      let go b e acc =
            if e == 0 then acc
            else if rem e 2 == 0 then go (b * b) (quot e 2) acc
            else go (b * b) (quot e 2) (acc * b)
      in go x0 n0 1

(^^) :: (Fractional a, Integral b) => a -> b -> a
x ^^ n = if n >= 0 then x ^ n else recip (x ^ negate n)

subtract :: Num a => a -> a -> a
subtract x y = y - x

class Num a => Fractional a where
  (/) :: a -> a -> a
  recip :: a -> a
  fromRational :: Rational -> a
  fromDecimal :: Str -> a
  recip x = 1 / x
  fromDecimal s = fromRational (parseRatioDecimal s)

realToFrac :: (Real a, Fractional b) => a -> b
realToFrac x = fromRational (toRational x)

class (Real a, Fractional a) => RealFrac a where
  properFraction :: Integral b => a -> (b, a)
  truncate :: Integral b => a -> b
  round :: Integral b => a -> b
  ceiling :: Integral b => a -> b
  floor :: Integral b => a -> b
  truncate x = fst (properFraction x)
  floor x =
    let (n, r) = properFraction x
    in if r < 0 then n - 1 else n
  ceiling x =
    let (n, r) = properFraction x
    in if r > 0 then n + 1 else n
  round x =
    let (n, r) = properFraction x
        m = if r < 0 then n - 1 else n + 1
        absR = abs r
    in if absR < 0.5 then n
       else if absR > 0.5 then m
       else if even n then n else m

class Fractional a => Floating a where
  pi :: a
  exp, log, sqrt :: a -> a
  (**), logBase :: a -> a -> a
  sin, cos, tan :: a -> a
  asin, acos, atan :: a -> a
  sinh, cosh, tanh :: a -> a
  asinh, acosh, atanh :: a -> a
  x ** y = exp (log x * y)
  logBase b x = log x / log b
  tan x = sin x / cos x
  tanh x = sinh x / cosh x

class (RealFrac a, Floating a) => RealFloat a where
  floatRadix :: a -> Integer
  floatDigits :: a -> Int
  floatRange :: a -> (Int, Int)
  decodeFloat :: a -> (Integer, Int)
  encodeFloat :: Integer -> Int -> a
  exponent :: a -> Int
  significand :: a -> a
  scaleFloat :: Int -> a -> a
  isNaN :: a -> Bool
  isInfinite :: a -> Bool
  isDenormalized :: a -> Bool
  isNegativeZero :: a -> Bool
  isIEEE :: a -> Bool
  atan2 :: a -> a -> a
  exponent x =
    let (m, n) = decodeFloat x
    in if m == 0 then 0 else n + floatDigits x
  significand x =
    let (m, _) = decodeFloat x
    in encodeFloat m (negate (floatDigits x))
  scaleFloat 0 x = x
  scaleFloat k x
    | isNaN x || isInfinite x || x == 0 = x
    | otherwise =
        let (l, u) = floatRange x
            d      = floatDigits x
            maxK   = u - l + d + 2
        in if k > maxK then x * (1 / 0)
           else if k < negate maxK then x * 0
           else let (m, n) = decodeFloat x
                in encodeFloat m (n + k)
  atan2 y x
    | x > 0            = atan (y / x)
    | x == 0 && y > 0  = pi / 2
    | x < 0  && y > 0  = pi + atan (y / x)
    | (x <= 0 && y < 0) || (x < 0 && isNegativeZero y) || (isNegativeZero x && isNegativeZero y) =
        negate (atan2 (negate y) x)
    | y == 0 && (x < 0 || isNegativeZero x) = pi
    | x == 0 && y == 0 = y
    | otherwise        = x + y

-- =========================================================================
-- Higher-Kinded Type Classes: Functor, Applicative, Monad
-- =========================================================================

class Functor f where
  fmap :: (a -> b) -> f a -> f b
  (<$) :: a -> f b -> f a
  x <$ fb = fmap (\_ -> x) fb

(<$>) :: Functor f => (a -> b) -> f a -> f b
(<$>) = fmap

class Functor f => Applicative f where
  pure :: a -> f a
  liftA2 :: (a -> b -> c) -> f a -> f b -> f c
  (<*>) :: f (a -> b) -> f a -> f b
  (*>) :: f a -> f b -> f b
  (<*) :: f a -> f b -> f a
  (<*>) = liftA2 id
  liftA2 f x = (<*>) (fmap f x)
  (*>) = liftA2 (\_ y -> y)
  (<*) = liftA2 (\x _ -> x)

class Applicative m => Monad m where
  (>>=) :: m a -> (a -> m b) -> m b
  (>>) :: m a -> m b -> m b
  return :: a -> m a
  listMapM :: (a -> m b) -> [a] -> m [b]
  listMapM f xs0 =
    let go []     acc = return (reverse acc)
        go (x:xs) acc = f x >>= (\y -> go xs (y : acc))
    in go xs0 []
  m >> k = m >>= (\_ -> k)
  return = pure

(=<<) :: Monad m => (a -> m b) -> m a -> m b
f =<< m = m >>= f

class Monad m => MonadFail m where
  fail :: String -> m a

class Applicative f => Alternative f where
  empty :: f a
  (<|>) :: f a -> f a -> f a
  some :: f a -> f [a]
  many :: f a -> f [a]
  some v = liftA2 (:) v (many v)
  many v = some v <|> pure []

class (Alternative m, Monad m) => MonadPlus m where
  mzero :: m a
  mplus :: m a -> m a -> m a
  mzero = empty
  mplus = (<|>)

class Semigroup a where
  (<>) :: a -> a -> a
  sconcat :: NonEmpty a -> a
  stimes :: Integral b => b -> a -> a
  sconcat (a :| as) =
    let go x []     = x
        go x (y:ys) = x <> go y ys
    in go a as
  stimes n0 x0 =
    if n0 <= 0 then panic "stimes: positive multiplier expected"
    else
      let go x n
            | n == 1    = x
            | even n    = go (x <> x) (quot n 2)
            | otherwise = x <> go (x <> x) (quot n 2)
      in go x0 n0

class Semigroup a => Monoid a where
  mempty :: a
  mappend :: a -> a -> a
  mconcat :: [a] -> a
  mappend = (<>)
  mconcat = foldr mappend mempty

class Foldable t where
  fold :: Monoid m => t m -> m
  foldMap :: Monoid m => (a -> m) -> t a -> m
  foldr :: (a -> b -> b) -> b -> t a -> b
  foldr' :: (a -> b -> b) -> b -> t a -> b
  foldl :: (b -> a -> b) -> b -> t a -> b
  foldl' :: (b -> a -> b) -> b -> t a -> b
  foldr1 :: (a -> a -> a) -> t a -> a
  foldl1 :: (a -> a -> a) -> t a -> a
  toList :: t a -> [a]
  null :: t a -> Bool
  length :: t a -> Int
  elem :: Eq a => a -> t a -> Bool
  maximum :: Ord a => t a -> a
  minimum :: Ord a => t a -> a
  sum :: Num a => t a -> a
  product :: Num a => t a -> a
  fold = foldMap id
  foldMap f = foldr (\x acc -> mappend (f x) acc) mempty
  foldr f z t = listFoldr f z (toList t)
  foldr' = foldr
  foldl f z t = listFoldl f z (toList t)
  foldl' = foldl
  foldr1 f t = listFoldr1 f (toList t)
  foldl1 f t = listFoldl1 f (toList t)
  toList = foldMap (\x -> [x])
  null t = listNull (toList t)
  length t = listLength (toList t)
  elem x t = listElem x (toList t)
  maximum t = listMaximum (toList t)
  minimum t = listMinimum (toList t)
  sum t = listSum (toList t)
  product t = listProduct (toList t)

class (Functor t, Foldable t) => Traversable t where
  traverse :: Applicative f => (a -> f b) -> t a -> f (t b)
  sequenceA :: Applicative f => t (f a) -> f (t a)
  mapM :: Monad m => (a -> m b) -> t a -> m (t b)
  sequence :: Monad m => t (m a) -> m (t a)
  traverse f = sequenceA . fmap f
  sequenceA = traverse id
  mapM = traverse
  sequence = sequenceA

instance Functor IO where
  fmap f ma = IO (\w -> let a = unIO ma w in if primIoHasErr w then primIoZero w else f a)

instance Applicative IO where
  pure x = IO (\_ -> x)
  liftA2 f ma mb = IO (\w ->
    let a = unIO ma w
    in if primIoHasErr w then primIoZero w
       else let b = unIO mb w
            in if primIoHasErr w then primIoZero w else f a b)
  mf <*> ma = IO (\w ->
    let f = unIO mf w
    in if primIoHasErr w then primIoZero w
       else let a = unIO ma w
            in if primIoHasErr w then primIoZero w else f a)

instance Monad IO where
  m >>= k = IO (\w -> let a = unIO m w in if primIoHasErr w then primIoZero w else unIO (k a) w)
  m >> k = IO (\w -> let _ = unIO m w in if primIoHasErr w then primIoZero w else unIO k w)
  return x = IO (\_ -> x)
  -- Keep the recursive edge inside a single worker. A callback through
  -- (>>=) can retain a new native frame per element on Win64 at -O0.
  listMapM f xs0 = IO (\w ->
    let go []     acc = reverse acc
        go (x:xs) acc =
          let y = unIO (f x) w
          in if primIoHasErr w then primIoZero w else go xs (y : acc)
    in go xs0 [])

instance MonadFail IO where
  fail msg = ioError (userError msg)

instance Semigroup a => Semigroup (IO a) where
  (<>) = liftA2 (<>)

instance Monoid a => Monoid (IO a) where
  mempty = pure mempty

instance Functor Maybe where
  fmap _ Nothing  = Nothing
  fmap f (Just x) = Just (f x)

instance Applicative Maybe where
  pure = Just
  liftA2 f (Just x) (Just y) = Just (f x y)
  liftA2 _ _        _        = Nothing

instance Monad Maybe where
  Nothing >>= _ = Nothing
  Just x  >>= f = f x
  listMapM f xs =
    let go [] acc = Just (reverse acc)
        go (x:rest) acc = case f x of
          Nothing -> Nothing
          Just y -> go rest (y:acc)
    in go xs []

instance MonadFail Maybe where
  fail _ = Nothing

instance Alternative Maybe where
  empty = Nothing
  Nothing <|> r = r
  l       <|> _ = l

instance MonadPlus Maybe

instance Semigroup a => Semigroup (Maybe a) where
  Nothing <> b       = b
  a       <> Nothing = a
  Just a  <> Just b  = Just (a <> b)

instance Semigroup a => Monoid (Maybe a) where
  mempty = Nothing

instance Foldable Maybe where
  foldMap _ Nothing  = mempty
  foldMap f (Just x) = f x
  foldr _ z Nothing  = z
  foldr f z (Just x) = f x z
  foldl _ z Nothing  = z
  foldl f z (Just x) = f z x
  null Nothing  = True
  null (Just _) = False
  length Nothing  = 0
  length (Just _) = 1
  toList Nothing  = []
  toList (Just x) = [x]

instance Traversable Maybe where
  traverse _ Nothing  = pure Nothing
  traverse f (Just x) = fmap Just (f x)

instance Functor (Either e) where
  fmap _ (Left e)  = Left e
  fmap f (Right x) = Right (f x)

instance Applicative (Either e) where
  pure = Right
  liftA2 _ (Left e)  _         = Left e
  liftA2 _ _         (Left e)  = Left e
  liftA2 f (Right x) (Right y) = Right (f x y)

instance Monad (Either e) where
  Left e  >>= _ = Left e
  Right x >>= f = f x
  listMapM f xs =
    let go [] acc = Right (reverse acc)
        go (x:rest) acc = case f x of
          Left e -> Left e
          Right y -> go rest (y:acc)
    in go xs []

instance Semigroup (Either a b) where
  Left _ <> b = b
  a      <> _ = a

instance Foldable (Either e) where
  foldMap _ (Left _)  = mempty
  foldMap f (Right y) = f y
  foldr _ z (Left _)  = z
  foldr f z (Right y) = f y z
  null (Left _)  = True
  null (Right _) = False
  length (Left _)  = 0
  length (Right _) = 1
  toList (Left _)  = []
  toList (Right y) = [y]

instance Traversable (Either e) where
  traverse _ (Left x)  = pure (Left x)
  traverse f (Right y) = fmap Right (f y)

instance Functor [] where
  fmap = map

instance Applicative [] where
  pure x = [x]
  liftA2 f xs ys = concatMap (\x -> map (\y -> f x y) ys) xs

instance Monad [] where
  xs >>= f = concatMap f xs

instance MonadFail [] where
  fail _ = []

instance Alternative [] where
  empty = []
  (<|>) = (++)

instance MonadPlus []

instance Semigroup [a] where
  (<>) = (++)

instance Monoid [a] where
  mempty = []
  mconcat = concat

instance Foldable [] where
  foldMap f xs = listFoldr (\x acc -> mappend (f x) acc) mempty xs
  foldr = listFoldr
  foldr' = listFoldr
  foldl = listFoldl
  foldl' = listFoldl
  foldr1 = listFoldr1
  foldl1 = listFoldl1
  toList xs = xs
  null = listNull
  length = listLength
  elem = listElem
  maximum = listMaximum
  minimum = listMinimum
  sum = listSum
  product = listProduct

instance Traversable [] where
  traverse _ []     = pure []
  traverse f (x:xs) = liftA2 (:) (f x) (traverse f xs)
  mapM = listMapM

instance Functor NonEmpty where
  fmap f (a :| as) = f a :| map f as

instance Applicative NonEmpty where
  pure a = a :| []
  (f :| fs) <*> (a :| as) =
    case concatMap (\g -> map g (a : as)) (f : fs) of
      (y:ys) -> y :| ys
      []     -> panic "NonEmpty.<*>: impossible"

instance Monad NonEmpty where
  (a :| as) >>= f =
    let (b :| bs) = f a
        rest = concatMap (\x -> let (y :| ys) = f x in y : ys) as
    in b :| (bs ++ rest)

instance Semigroup (NonEmpty a) where
  (a :| as) <> (b :| bs) = a :| (as ++ (b : bs))

instance Foldable NonEmpty where
  foldMap f (a :| as) = mappend (f a) (foldMap f as)
  foldr f z (a :| as) = f a (listFoldr f z as)
  foldl f z (a :| as) = listFoldl f (f z a) as
  toList (a :| as) = a : as
  null _ = False
  length (_ :| as) = 1 + listLength as

instance Traversable NonEmpty where
  traverse f (a :| as) = liftA2 (:|) (f a) (traverse f as)

instance Functor ((,) e) where
  fmap f (e, a) = (e, f a)

instance Foldable ((,) e) where
  foldMap f (_, y) = f y
  foldr f z (_, y) = f y z
  foldl f z (_, y) = f z y
  null _ = False
  length _ = 1
  toList (_, y) = [y]

instance Traversable ((,) e) where
  traverse f (e, y) = fmap (\b -> (e, b)) (f y)

instance Functor ((->) r) where
  fmap f g = \r -> f (g r)

instance Applicative ((->) r) where
  pure x = \_ -> x
  liftA2 f g h = \r -> f (g r) (h r)
  f <*> g = \r -> f r (g r)

instance Monad ((->) r) where
  f >>= k = \r -> k (f r) r

instance Semigroup b => Semigroup (a -> b) where
  (f <> g) x = f x <> g x

instance Monoid b => Monoid (a -> b) where
  mempty _ = mempty

instance Semigroup () where
  _ <> _ = ()

instance Monoid () where
  mempty = ()

instance Semigroup Ordering where
  LT <> _ = LT
  EQ <> y = y
  GT <> _ = GT

instance Monoid Ordering where
  mempty = EQ

instance (Semigroup a, Semigroup b) => Semigroup (a, b) where
  (a1, b1) <> (a2, b2) = (a1 <> a2, b1 <> b2)

instance (Monoid a, Monoid b) => Monoid (a, b) where
  mempty = (mempty, mempty)

instance (Semigroup a, Semigroup b, Semigroup c) => Semigroup (a, b, c) where
  (a1, b1, c1) <> (a2, b2, c2) = (a1 <> a2, b1 <> b2, c1 <> c2)

instance (Monoid a, Monoid b, Monoid c) => Monoid (a, b, c) where
  mempty = (mempty, mempty, mempty)

instance Semigroup Str where
  (<>) = strAppend

instance Monoid Str where
  mempty = ""
  mconcat = strConcat

instance Functor ReadPrec where
  fmap g (ReadPrec f) = ReadPrec (\p s -> map (\(x, r) -> (g x, r)) (f p s))

instance Applicative ReadPrec where
  pure x = ReadPrec (\_ s -> [(x, s)])
  liftA2 g (ReadPrec fa) (ReadPrec fb) =
    ReadPrec (\p s ->
      concatMap (\(a, s1) ->
        map (\(b, s2) -> (g a b, s2)) (fb p s1)) (fa p s))

instance Monad ReadPrec where
  ReadPrec fa >>= k =
    ReadPrec (\p s ->
      concatMap (\(a, s1) -> readPrec_to_S (k a) p s1) (fa p s))

instance MonadFail ReadPrec where
  fail _ = ReadPrec (\_ _ -> [])

instance Alternative ReadPrec where
  empty = ReadPrec (\_ _ -> [])
  ReadPrec f <|> ReadPrec g = ReadPrec (\p s -> f p s ++ g p s)

instance MonadPlus ReadPrec

mapM_ :: (Foldable t, Monad m) => (a -> m b) -> t a -> m ()
mapM_ f t =
  let go []     = return ()
      go (x:xs) = f x >> go xs
  in go (toList t)

forM_ :: (Foldable t, Monad m) => t a -> (a -> m b) -> m ()
forM_ xs f = mapM_ f xs

forM :: (Traversable t, Monad m) => t a -> (a -> m b) -> m (t b)
forM xs f = mapM f xs

sequence_ :: (Foldable t, Monad m) => t (m a) -> m ()
sequence_ = mapM_ id

void :: Functor f => f a -> f ()
void = fmap (\_ -> ())

when :: Applicative f => Bool -> f () -> f ()
when True  act = act
when False _   = pure ()

unless :: Applicative f => Bool -> f () -> f ()
unless True  _   = pure ()
unless False act = act

-- =========================================================================
-- Primitive & Built-in Type Instances
-- =========================================================================

primQuotInt :: Int -> Int -> Int
primQuotInt = _primitive "quot"

primRemInt :: Int -> Int -> Int
primRemInt = _primitive "rem"

instance Eq Int where
  (==) = _primitive "=="
  (/=) = _primitive "/="

instance Ord Int where
  ordSortWith fallback xs = packedSortInt fallback xs
  (<)  = _primitive "<"
  (<=) = _primitive "<="
  (>)  = _primitive ">"
  (>=) = _primitive ">="

instance Bounded Int where
  minBound = -9223372036854775808
  maxBound = 9223372036854775807

instance Enum Int where
  fromEnum = _primitive "fast.intIdentity"
  toEnum = _primitive "fast.intIdentity"

instance Num Int where
  (+) = _primitive "+"
  (-) = _primitive "-"
  (*) = _primitive "*"
  negate = _primitive "neg"
  abs x = if x < 0 then negate x else x
  signum x = if x < 0 then -1 else if x > 0 then 1 else 0
  fromInteger = integerToInt

instance Real Int where
  toRational x = Ratio (fromInt x) (Integer False (singleLimb 1))

instance Integral Int where
  quot = _primitive "quot"
  rem = _primitive "rem"
  toInteger = fromInt

instance Show Int where
  showsPrec p x = showNumberPrec p (showInt x)

-- Distinct Char type
ord :: Char -> Int
ord = _primitive "fast.intIdentity"

primChr :: Int -> Char
primChr = _primitive "fast.intIdentity"

chr :: Int -> Char
chr n = if n < 0 || n > 1114111 then panic "chr: out of range" else primChr n

instance Eq Char where
  (==) = _primitive "=="
  (/=) = _primitive "/="

instance Ord Char where
  (<)  = _primitive "<"
  (<=) = _primitive "<="
  (>)  = _primitive ">"
  (>=) = _primitive ">="
  compare a b = if a < b then LT else if a > b then GT else EQ

instance Enum Char where
  fromEnum = ord
  toEnum = chr

instance Bounded Char where
  minBound = '\0'
  maxBound = primChr 1114111

showLitChar :: Char -> ShowS
showLitChar c s =
  let code = ord c
  in if c == '\\' then '\\' : '\\' : s
     else if c == '\n' then '\\' : 'n' : s
     else if c == '\r' then '\\' : 'r' : s
     else if c == '\t' then '\\' : 't' : s
     else if c == '\0' then '\\' : 'N' : 'U' : 'L' : s
     else if code >= 32 && code <= 126 then c : s
     else '\\' : strToChars (showInt code) ++ s

showLitString :: String -> ShowS
showLitString [] s = s
showLitString (c:cs) s =
  if c == '"' then '\\' : '"' : showLitString cs s
  else showLitChar c (showLitString cs s)

instance Show Char where
  showsPrec _ '\'' s = '\'' : '\\' : '\'' : '\'' : s
  showsPrec _ c    s = '\'' : showLitChar c ('\'' : s)
  showList cs s = '"' : showLitString cs ('"' : s)

primIntToFloat :: Int -> Float
primIntToFloat = _primitive "fast.f32.fromInt"

primIntToDouble :: Int -> Double
primIntToDouble = _primitive "fast.f64.fromInt"

-- Float & Double instances
instance Eq Float where
  (==) = _primitive "fast.f32.oeq"
  (/=) = _primitive "fast.f32.une"

instance Ord Float where
  (<)  = _primitive "fast.f32.olt"
  (<=) = _primitive "fast.f32.ole"
  (>)  = _primitive "fast.f32.ogt"
  (>=) = _primitive "fast.f32.oge"

instance Num Float where
  (+) = _primitive "fast.f32.add"
  (-) = _primitive "fast.f32.sub"
  (*) = _primitive "fast.f32.mul"
  negate = _primitive "fast.f32.neg"
  abs = _primitive "fast.f32.abs"
  signum x = if x < 0.0 then -1.0 else if x > 0.0 then 1.0 else x
  fromInteger = integerToFloat

instance Real Float where
  toRational = floatToRational

instance Fractional Float where
  (/) = _primitive "fast.f32.div"
  fromRational = ratioToFloat
  fromDecimal = _primitive "fast.f32.parse"

instance RealFrac Float where
  properFraction x =
    let n = truncateFloat x
    in (fromIntegral n, x - primIntToFloat n)

instance Show Float where
  showsPrec p x = showNumberPrec p (showFloat x)

instance Eq Double where
  (==) = _primitive "fast.f64.oeq"
  (/=) = _primitive "fast.f64.une"

instance Ord Double where
  (<)  = _primitive "fast.f64.olt"
  (<=) = _primitive "fast.f64.ole"
  (>)  = _primitive "fast.f64.ogt"
  (>=) = _primitive "fast.f64.oge"

instance Num Double where
  (+) = _primitive "fast.f64.add"
  (-) = _primitive "fast.f64.sub"
  (*) = _primitive "fast.f64.mul"
  negate = _primitive "fast.f64.neg"
  abs = _primitive "fast.f64.abs"
  signum x = if x < 0.0 then -1.0 else if x > 0.0 then 1.0 else x
  fromInteger = integerToDouble

instance Real Double where
  toRational = doubleToRational

instance Fractional Double where
  (/) = _primitive "fast.f64.div"
  fromRational = ratioToDouble
  fromDecimal = _primitive "fast.f64.parse"

instance RealFrac Double where
  properFraction x =
    let n = truncateDouble x
    in (fromIntegral n, x - primIntToDouble n)

instance Show Double where
  showsPrec p x = showNumberPrec p (showDouble x)

-- Pure IEEE-754 Floating implementation (hardware sqrt + bitcast range reduction, zero libm)
primSqrtFloat :: Float -> Float
primSqrtFloat = _primitive "fast.f32.sqrt"

primSqrtDouble :: Double -> Double
primSqrtDouble = _primitive "fast.f64.sqrt"

f64ToBits :: Double -> Int
f64ToBits = _primitive "fast.f64.toBits"

f64FromBits :: Int -> Double
f64FromBits = _primitive "fast.f64.fromBits"

f32ToBits :: Float -> Int
f32ToBits = _primitive "fast.f32.toBits"

f32FromBits :: Int -> Float
f32FromBits = _primitive "fast.f32.fromBits"

roundDoubleNearest :: Double -> Int
roundDoubleNearest x =
  if x >= 0.0 then truncateDouble (x + 0.5)
  else truncateDouble (x - 0.5)

expDouble :: Double -> Double
expDouble x =
  if x /= x then x
  else if x > 709.782712893384 then 1.0 / 0.0
  else if x < -745.1332191019412 then 0.0
  else
    let k = roundDoubleNearest (x * 1.44269504088896340736)
        kf = primIntToDouble k
        r = (x - kf * 0.69314718036912381649) - kf * 1.90821492927058770002e-10
        p = 1.0 + r * (1.0 + r * (0.5 + r * (1.66666666666666657415e-1
          + r * (4.16666666666666643537e-2 + r * (8.33333333333333321769e-3
          + r * (1.38888888888888894193e-3 + r * (1.98412698412698412698e-4
          + r * (2.48015873015873015873e-5 + r * (2.75573192239858906526e-6
          + r * (2.75573192239858906526e-7 + r * (2.50521083854417187750e-8
          + r * 2.08767569878680989792e-9)))))))))))
    -- The top finite binade can round k to 1024. Do the exact factor
    -- of two first, so the reconstructed scale never encodes infinity.
    in if k == 1024 then (p * 2.0) * f64FromBits (shlI 2046 52)
       else if k >= -1022 then p * f64FromBits (shlI (k + 1023) 52)
       else (p * f64FromBits (shlI (k + 1535) 52)) * f64FromBits (shlI 511 52)

logDouble :: Double -> Double
logDouble x =
  if x /= x || x < 0.0 then 0.0 / 0.0
  else if x == 0.0 then -1.0 / 0.0
  else if x == 1.0 / 0.0 then x
  else
    let (x1, bias) = if x < 2.2250738585072014e-308 then (x * 18014398509481984.0, -54) else (x, 0)
        bits = f64ToBits x1
        e0 = andI (shrI bits 52) 2047 - 1023 + bias
        mBits = orI (andI bits 4503599627370495) 4607182418800017408
        m0 = f64FromBits mBits
        (m, e) = if m0 > 1.4142135623730951 then (m0 * 0.5, e0 + 1) else (m0, e0)
        u = (m - 1.0) / (m + 1.0)
        u2 = u * u
        series = 2.0 * u * (1.0 + u2 * (3.33333333333333333333e-1
          + u2 * (0.2 + u2 * (1.42857142857142857143e-1
          + u2 * (1.11111111111111111111e-1 + u2 * (9.09090909090909090909e-2
          + u2 * (7.69230769230769230769e-2 + u2 * (6.66666666666666666667e-2
          + u2 * (5.88235294117647058824e-2 + u2 * (5.26315789473684210526e-2
          + u2 * 4.76190476190476190476e-2))))))))))
        ef = primIntToDouble e
    in ef * 0.69314718036912381649 + (series + ef * 1.90821492927058770002e-10)

sinKernel :: Double -> Double
sinKernel r =
  let r2 = r * r
  in r * (1.0 + r2 * (-1.66666666666666657415e-1
       + r2 * (8.33333333333333321769e-3
       + r2 * (-1.98412698412698412698e-4
       + r2 * (2.75573192239858906526e-6
       + r2 * (-2.50521083854417187750e-8
       + r2 * (1.60590438368216145994e-10
       + r2 * (-7.64716373181981647590e-13
       + r2 * 2.81145725434552076320e-15))))))))

cosKernel :: Double -> Double
cosKernel r =
  let r2 = r * r
  in 1.0 + r2 * (-0.5
       + r2 * (4.16666666666666643537e-2
       + r2 * (-1.38888888888888894193e-3
       + r2 * (2.48015873015873015873e-5
       + r2 * (-2.75573192239858906526e-7
       + r2 * (2.08767569878680989792e-9
       + r2 * (-1.14707455977297247139e-11
       + r2 * 4.77947733238738529744e-14)))))))

reducePiOver2 :: Double -> (Int, Double)
reducePiOver2 x =
  let q = roundDoubleNearest (x * 0.63661977236758134308)
      qf = primIntToDouble q
      r = ((x - qf * 1.57079632673412561417) - qf * 6.07710050650619224932e-11) - qf * 2.02226624879595063154e-21
  in (andI q 3, r)

sinDouble :: Double -> Double
sinDouble x =
  if x /= x || x == 1.0 / 0.0 || x == -1.0 / 0.0 then 0.0 / 0.0
  else
    let (quad, r) = reducePiOver2 x
    in if quad == 0 then sinKernel r
       else if quad == 1 then cosKernel r
       else if quad == 2 then negate (sinKernel r)
       else negate (cosKernel r)

cosDouble :: Double -> Double
cosDouble x =
  if x /= x || x == 1.0 / 0.0 || x == -1.0 / 0.0 then 0.0 / 0.0
  else
    let (quad, r) = reducePiOver2 x
    in if quad == 0 then cosKernel r
       else if quad == 1 then negate (sinKernel r)
       else if quad == 2 then negate (cosKernel r)
       else sinKernel r

atanSmall :: Double -> Double
atanSmall u =
  let u2 = u * u
  in u * (1.0 + u2 * (-3.33333333333333333333e-1
       + u2 * (0.2
       + u2 * (-1.42857142857142857143e-1
       + u2 * (1.11111111111111111111e-1
       + u2 * (-9.09090909090909090909e-2
       + u2 * (7.69230769230769230769e-2
       + u2 * (-6.66666666666666666667e-2
       + u2 * (5.88235294117647058824e-2
       + u2 * (-5.26315789473684210526e-2
       + u2 * (4.76190476190476190476e-2
       + u2 * (-4.34782608695652173913e-2))))))))))))

atanDouble :: Double -> Double
atanDouble x =
  if x /= x then x
  else if x < 0.0 then negate (atanDouble (negate x))
  else if x > 1.0 then 1.57079632679489661923 - atanDouble (1.0 / x)
  else if x > 0.2679491924311227 then
    let t = (x * 1.73205080756887729353 - 1.0) / (1.73205080756887729353 + x)
    in 0.52359877559829887308 + atanSmall t
  else atanSmall x

asinDouble :: Double -> Double
asinDouble x =
  if x /= x || x < -1.0 || x > 1.0 then 0.0 / 0.0
  else if x == 1.0 then 1.57079632679489661923
  else if x == -1.0 then -1.57079632679489661923
  else atanDouble (x / primSqrtDouble (1.0 - x * x))

acosDouble :: Double -> Double
acosDouble x =
  if x /= x || x < -1.0 || x > 1.0 then 0.0 / 0.0
  else if x == -1.0 then 3.14159265358979323846
  else 2.0 * atanDouble (primSqrtDouble ((1.0 - x) / (1.0 + x)))

sinhDouble :: Double -> Double
sinhDouble x =
  if abs x < 1.0e-4 then x * (1.0 + x * x / 6.0)
  else let e = expDouble x in (e - 1.0 / e) * 0.5

coshDouble :: Double -> Double
coshDouble x =
  let e = expDouble (abs x)
  in (e + 1.0 / e) * 0.5

tanhDouble :: Double -> Double
tanhDouble x =
  if x /= x then x
  else if x > 20.0 then 1.0
  else if x < -20.0 then -1.0
  else if abs x < 1.0e-4 then x - x * x * x / 3.0
  else let e2 = expDouble (2.0 * x) in (e2 - 1.0) / (e2 + 1.0)

-- Recover the rounding error of 1+x for a nonnegative increment.
logPositiveIncrement :: Double -> Double
logPositiveIncrement x =
  let y = 1.0+x
  in if y == 1.0 then x
     else if isInfinite y then y
     else logDouble y - ((y-1.0)-x)/y

asinhDouble :: Double -> Double
asinhDouble x =
  let ax = abs x
      r = if ax > 1.0e8 then logDouble ax + 0.69314718055994530942
          else logPositiveIncrement (ax+ax*ax/(1.0+primSqrtDouble (ax*ax+1.0)))
  in if x == 0.0 then x else if x < 0.0 then negate r else r

acoshDouble :: Double -> Double
acoshDouble x =
  if x < 1.0 then 0.0 / 0.0
  else if x > 1.0e8 then logDouble x + 0.69314718055994530942
  else logPositiveIncrement ((x-1.0) + primSqrtDouble ((x-1.0)*(x+1.0)))

atanhDouble :: Double -> Double
atanhDouble x =
  if x < -1.0 || x > 1.0 then 0.0 / 0.0
  else if x == 0.0 then x
  else let r = 0.5*logPositiveIncrement (2.0*abs x/(1.0-abs x))
       in if x < 0.0 then negate r else r

powDouble :: Double -> Double -> Double
powDouble x y =
  if y == 0.0 then 1.0
  else if x == 0.0 then (if y > 0.0 then 0.0 else 1.0 / 0.0)
  else if x < 0.0 then
    let yi = truncateDouble y
    in if primIntToDouble yi == y then
         let mag = expDouble (y * logDouble (negate x))
         in if rem yi 2 == 0 then mag else negate mag
       else 0.0 / 0.0
  else expDouble (y * logDouble x)

instance Floating Double where
  pi = 3.14159265358979323846
  exp = expDouble
  log = logDouble
  sqrt = primSqrtDouble
  (**) = powDouble
  sin = sinDouble
  cos = cosDouble
  tan x = sinDouble x / cosDouble x
  asin = asinDouble
  acos = acosDouble
  atan = atanDouble
  sinh = sinhDouble
  cosh = coshDouble
  tanh = tanhDouble
  asinh = asinhDouble
  acosh = acoshDouble
  atanh = atanhDouble

instance Floating Float where
  pi = 3.14159265358979323846
  exp x = doubleToFloat (expDouble (floatToDouble x))
  log x = doubleToFloat (logDouble (floatToDouble x))
  sqrt = primSqrtFloat
  x ** y = doubleToFloat (powDouble (floatToDouble x) (floatToDouble y))
  sin x = doubleToFloat (sinDouble (floatToDouble x))
  cos x = doubleToFloat (cosDouble (floatToDouble x))
  tan x = doubleToFloat (sinDouble (floatToDouble x) / cosDouble (floatToDouble x))
  asin x = doubleToFloat (asinDouble (floatToDouble x))
  acos x = doubleToFloat (acosDouble (floatToDouble x))
  atan x = doubleToFloat (atanDouble (floatToDouble x))
  sinh x = doubleToFloat (sinhDouble (floatToDouble x))
  cosh x = doubleToFloat (coshDouble (floatToDouble x))
  tanh x = doubleToFloat (tanhDouble (floatToDouble x))
  asinh x = doubleToFloat (asinhDouble (floatToDouble x))
  acosh x = doubleToFloat (acoshDouble (floatToDouble x))
  atanh x = doubleToFloat (atanhDouble (floatToDouble x))

-- =========================================================================
-- Arbitrary-Precision Integer & Exact Ratio / Rational (Region-Allocated)
-- =========================================================================

data Integer = Integer Bool [Int]

limbBase :: Int
limbBase = 1000000000

singleLimb :: Int -> [Int]
singleLimb d = primListPoke (primListAlloc 1) 0 d

trimPacked :: [Int] -> Int -> [Int]
trimPacked buf n0 =
  let go i =
        if i <= 0 then []
        else if primPackedAt buf (i - 1) == 0 then go (i - 1)
        else if i == n0 then buf
        else primListSlice buf 0 i
  in go n0

normLimbs :: [Int] -> [Int]
normLimbs xs =
  let n = abs (primListSpan xs)
  in if n /= 0 then trimPacked xs n
     else reverse (dropWhile (== 0) (reverse xs))

mkInteger :: Bool -> [Int] -> Integer
mkInteger neg ls =
  let ls' = normLimbs ls
  in if null ls' then Integer False [] else Integer neg ls'

fromInt :: Int -> Integer
fromInt 0 = Integer False []
fromInt n
  | n > 0 =
      if n < limbBase then Integer False (singleLimb n)
      else
        let q1 = quot n limbBase
            r0 = rem n limbBase
        in if q1 < limbBase then
             let b = primListAlloc 2
             in Integer False (primListPoke (primListPoke b 0 r0) 1 q1)
           else
             let q2 = quot q1 limbBase
                 r1 = rem q1 limbBase
                 b = primListAlloc 3
             in Integer False (primListPoke (primListPoke (primListPoke b 0 r0) 1 r1) 2 q2)
  | otherwise =
      let q1 = quot n limbBase
          r0 = negate (rem n limbBase)
      in if q1 == 0 then Integer True (singleLimb r0)
         else
           let q2 = quot q1 limbBase
               r1 = negate (rem q1 limbBase)
           in if q2 == 0 then
                let b = primListAlloc 2
                in Integer True (primListPoke (primListPoke b 0 r0) 1 r1)
              else
                let r2 = negate q2
                    b = primListAlloc 3
                in Integer True (primListPoke (primListPoke (primListPoke b 0 r0) 1 r1) 2 r2)

integerToInt :: Integer -> Int
integerToInt (Integer neg ls) =
  let n = abs (primListSpan ls)
      go i acc = if i < 0 then acc else go (i - 1) (acc * limbBase + primPackedAt ls i)
      mag = if n /= 0 then go (n - 1) 0 else foldr (\d acc -> acc * limbBase + d) 0 ls
  in if neg then negate mag else mag

integerToDouble :: Integer -> Double
integerToDouble (Integer neg ls) =
  let n = abs (primListSpan ls)
      go i acc = if i < 0 then acc else go (i - 1) (acc * 1.0e9 + primIntToDouble (primPackedAt ls i))
      mag = if n /= 0 then go (n - 1) 0.0 else foldr (\d acc -> acc * 1.0e9 + primIntToDouble d) 0.0 ls
  in if neg then negate mag else mag

integerToFloat :: Integer -> Float
integerToFloat x = doubleToFloat (integerToDouble x)

cmpNat :: [Int] -> [Int] -> Ordering
cmpNat xs ys =
  let lx = abs (primListSpan xs)
      ly = abs (primListSpan ys)
  in if lx /= ly then compare lx ly
     else
       let go i =
             if i < 0 then EQ
             else
               let a = primPackedAt xs i
                   b = primPackedAt ys i
               in if a < b then LT else if a > b then GT else go (i - 1)
       in go (lx - 1)

addNat :: [Int] -> [Int] -> [Int]
addNat xs ys =
  let nx = abs (primListSpan xs)
      ny = abs (primListSpan ys)
  in if nx == 0 then ys
     else if ny == 0 then xs
     else
       let m = if nx >= ny then nx else ny
           buf0 = primListAlloc (m + 1)
           go i c b =
             if i >= m then
               if c /= 0 then primListPoke b m c else primListSlice b 0 m
             else
               let vx = if i < nx then primPackedAt xs i else 0
                   vy = if i < ny then primPackedAt ys i else 0
                   s  = vx + vy + c
               in if s >= limbBase
                  then go (i + 1) 1 (primListPoke b i (s - limbBase))
                  else go (i + 1) 0 (primListPoke b i s)
       in go 0 0 buf0

subNat :: [Int] -> [Int] -> [Int]
subNat xs ys =
  let nx = abs (primListSpan xs)
      ny = abs (primListSpan ys)
  in if ny == 0 then xs
     else if nx == 0 then []
     else
       let buf0 = primListAlloc nx
           go i brw b =
             if i >= nx then trimPacked b nx
             else
               let vx = primPackedAt xs i
                   vy = if i < ny then primPackedAt ys i else 0
                   d  = vx - vy - brw
               in if d < 0
                  then go (i + 1) 1 (primListPoke b i (d + limbBase))
                  else go (i + 1) 0 (primListPoke b i d)
       in go 0 0 buf0

mulNatSingle :: [Int] -> Int -> [Int]
mulNatSingle _  0 = []
mulNatSingle xs 1 = xs
mulNatSingle xs m =
  let nx = abs (primListSpan xs)
  in if nx == 0 then []
     else
       let buf0 = primListAlloc (nx + 1)
           go i c b =
             if i >= nx then
               if c /= 0 then primListPoke b nx c else primListSlice b 0 nx
             else
               let p = primPackedAt xs i * m + c
               in go (i + 1) (quot p limbBase) (primListPoke b i (rem p limbBase))
       in go 0 0 buf0

mulNat :: [Int] -> [Int] -> [Int]
mulNat xs ys =
  let nx = abs (primListSpan xs)
      ny = abs (primListSpan ys)
  in if nx == 0 || ny == 0 then []
     else if ny == 1 then mulNatSingle xs (primPackedAt ys 0)
     else if nx == 1 then mulNatSingle ys (primPackedAt xs 0)
     else
       let ntot = nx + ny
           zeroFill i b = if i >= ntot then b else zeroFill (i + 1) (primListPoke b i 0)
           res0 = zeroFill 0 (primListAlloc ntot)
           innerLoop xi i j c b =
             if j >= ny then
               if c == 0 then b
               else
                 let k = i + j
                     s = primPackedAt b k + c
                 in if s >= limbBase
                    then innerLoop 0 i (j + 1) 1 (primListPoke b k (s - limbBase))
                    else primListPoke b k s
             else
               let k = i + j
                   cur = primPackedAt b k + xi * primPackedAt ys j + c
               in innerLoop xi i (j + 1) (quot cur limbBase) (primListPoke b k (rem cur limbBase))
           outerLoop i b =
             if i >= nx then trimPacked b ntot
             else
               let xi = primPackedAt xs i
               in if xi == 0 then outerLoop (i + 1) b
                  else outerLoop (i + 1) (innerLoop xi i 0 0 b)
       in outerLoop 0 res0

shiftAddLimb :: [Int] -> Int -> [Int]
shiftAddLimb rCur d =
  let nr = abs (primListSpan rCur)
  in if nr == 0 then (if d == 0 then [] else singleLimb d)
     else
       let buf0 = primListPoke (primListAlloc (nr + 1)) 0 d
           go i b = if i >= nr then b else go (i + 1) (primListPoke b (i + 1) (primPackedAt rCur i))
       in go 0 buf0

-- The normalization factor also fits in one limb. Dividing it out
-- directly avoids re-entering long division with a pending return.
divModLimb :: [Int] -> Int -> ([Int], [Int])
divModLimb num d =
  let n = abs (primListSpan num)
      go i r b =
        if i < 0 then (trimPacked b n, if r == 0 then [] else singleLimb r)
        else
          let cur = r * limbBase + primPackedAt num i
          in go (i - 1) (rem cur d) (primListPoke b i (quot cur d))
  in go (n - 1) 0 (primListAlloc n)

divModNat :: [Int] -> [Int] -> ([Int], [Int])
divModNat num den =
  let nd = abs (primListSpan den)
      nn = abs (primListSpan num)
  in if nd == 0 then panic "Integer: divide by zero"
     else if nn == 0 then ([], [])
     else if nd == 1 then divModLimb num (primPackedAt den 0)
     else case cmpNat num den of
       LT -> ([], num)
       EQ -> (singleLimb 1, [])
       GT ->
         let scale = quot limbBase (primPackedAt den (nd - 1) + 1)
             numS  = if scale == 1 then num else mulNatSingle num scale
             denS  = if scale == 1 then den else mulNatSingle den scale
             nnS   = abs (primListSpan numS)
             ndS   = abs (primListSpan denS)
             dTop  = primPackedAt denS (ndS - 1)
             qbuf0 = primListAlloc nnS
             refineDown q r =
               let prod = mulNatSingle denS q
               in case cmpNat prod r of
                    GT -> refineDown (q - 1) r
                    _  -> (q, subNat r prod)
             divStep r1 =
               let nr = abs (primListSpan r1)
               in if nr < ndS then (0, r1)
                  else
                    let top2 =
                          if nr > ndS then primPackedAt r1 (nr - 1) * limbBase + primPackedAt r1 (nr - 2)
                          else primPackedAt r1 (nr - 1)
                        qEst0 = quot top2 dTop
                        qEst = if qEst0 >= limbBase then limbBase - 1 else qEst0
                    in refineDown qEst r1
             step i rCur qb =
               if i < 0 then
                 let rFin = if scale == 1 || null rCur then rCur else fst (divModLimb rCur scale)
                 in (trimPacked qb nnS, rFin)
               else
                 let r1 = shiftAddLimb rCur (primPackedAt numS i)
                     (q, r2) = divStep r1
                 in step (i - 1) r2 (primListPoke qb i q)
         in step (nnS - 1) [] qbuf0

addInteger :: Integer -> Integer -> Integer
addInteger (Integer s1 a) (Integer s2 b) =
  if s1 == s2 then mkInteger s1 (addNat a b)
  else case cmpNat a b of
    EQ -> Integer False []
    GT -> mkInteger s1 (subNat a b)
    LT -> mkInteger s2 (subNat b a)

negInteger :: Integer -> Integer
negInteger (Integer _ []) = Integer False []
negInteger (Integer s ls) = Integer (not s) ls

pokeLimb9 :: Str -> Int -> Int -> Str
pokeLimb9 buf off val =
  let go k v b =
        if k < 0 then b
        else go (k - 1) (quot v 10) (primStrPoke b (off + k) (chr (ord '0' + rem v 10)))
  in go 8 val buf

showInteger :: Integer -> Str
showInteger (Integer _ []) = "0"
showInteger (Integer neg ls) =
  let n = abs (primListSpan ls)
  in if n == 0 then "0"
     else
       let hStr = showInt (primPackedAt ls (n - 1))
           hl   = strLen hStr
           sOff = if neg then 1 else 0
           tot  = sOff + hl + (n - 1) * 9
           b0   = primStrAlloc tot
           b1   = if neg then primStrPoke b0 0 '-' else b0
           b2   = primStrCopy b1 sOff hStr
           go i pos b =
             if i < 0 then b
             else go (i - 1) (pos + 9) (pokeLimb9 b pos (primPackedAt ls i))
       in go (n - 2) (sOff + hl) b2

parseNatDigits :: Str -> Int -> Int -> [Int]
parseNatDigits s start end =
  let len = end - start
  in if len <= 0 then []
     else
       let nLimbs = quot (len + 8) 9
           chunkVal a b =
             let go i acc = if i >= b then acc else go (i + 1) (acc * 10 + (ord (strAt s i) - ord '0'))
             in go a 0
           go idx pos buf =
             if pos <= start then trimPacked buf nLimbs
             else
               let lo = if pos - 9 < start then start else pos - 9
               in go (idx + 1) lo (primListPoke buf idx (chunkVal lo pos))
       in go 0 end (primListAlloc nLimbs)

parseRadixInteger :: Int -> Str -> Int -> Int -> Integer
parseRadixInteger base s start end =
  let bInt = fromInt base
      dval c =
        if isDigit c then ord c - ord '0'
        else if c >= 'a' && c <= 'f' then 10 + (ord c - ord 'a')
        else 10 + (ord c - ord 'A')
      go i acc =
        if i >= end then acc
        else go (i + 1) (acc * bInt + fromInt (dval (strAt s i)))
  in go start (Integer False [])

integerFromStr :: Str -> Integer
integerFromStr s =
  let n = strLen s
      (isNeg, i0) = if n > 0 && strAt s 0 == '-' then (True, 1) else (False, 0)
      mag =
        if i0 + 1 < n && strAt s i0 == '0' then
          let b = strAt s (i0 + 1)
          in if b == 'x' || b == 'X' then parseRadixInteger 16 s (i0 + 2) n
             else if b == 'o' || b == 'O' then parseRadixInteger 8 s (i0 + 2) n
             else if b == 'b' || b == 'B' then parseRadixInteger 2 s (i0 + 2) n
             else mkInteger False (parseNatDigits s i0 n)
        else mkInteger False (parseNatDigits s i0 n)
  in if isNeg then negInteger mag else mag

readIntegerRaw :: Bool -> ReadS Integer
readIntegerRaw isNeg s0 =
  let s1 = skipSpacesChars s0
      mDigits = if isNeg then
                  case s1 of { ('-':rs) -> Just rs; _ -> Nothing }
                else Just s1
  in case mDigits of
       Just (c:cs) | isDigit c ->
         let (ds, rest) = span isDigit (c:cs)
             s = strFromChars ds
             ls = parseNatDigits s 0 (strLen s)
         in [(mkInteger isNeg ls, rest)]
       _ -> []

instance Eq Integer where
  Integer s1 a == Integer s2 b = s1 == s2 && a == b

instance Ord Integer where
  compare (Integer s1 a) (Integer s2 b)
    | s1 && not s2 = LT
    | not s1 && s2 = GT
    | s1           = cmpNat b a
    | otherwise    = cmpNat a b

instance Show Integer where
  showsPrec p x = showNumberPrec p (showInteger x)

instance Read Integer where
  readsPrec d s =
    readParen False (readIntegerRaw False) s ++
    readParen (d > 6) (readIntegerRaw True) s

instance Enum Integer where
  fromEnum = integerToInt
  toEnum = fromInt
  succ x = x + 1
  pred x = x - 1

instance Num Integer where
  (+) = addInteger
  x - y = addInteger x (negInteger y)
  Integer s1 a * Integer s2 b = mkInteger (s1 /= s2) (mulNat a b)
  negate = negInteger
  abs (Integer _ ls) = mkInteger False ls
  signum (Integer _ []) = Integer False []
  signum (Integer True _) = Integer True (singleLimb 1)
  signum (Integer False _) = Integer False (singleLimb 1)
  fromInteger x = x

instance Real Integer where
  toRational x = Ratio x (Integer False (singleLimb 1))

instance Integral Integer where
  quotRem (Integer s1 a) (Integer s2 b) =
    let (q, r) = divModNat a b
    in (mkInteger (s1 /= s2) q, mkInteger s1 r)
  toInteger x = x

-- Exact Ratio & Rational
infixl 7 %

data Ratio a = Ratio a a

type Rational = Ratio Integer

reduce :: Integral a => a -> a -> Ratio a
reduce _ 0 = panic "Data.Ratio.%: zero denominator"
reduce x y =
  let (x1, y1) = if y < 0 then (negate x, negate y) else (x, y)
      g = gcd x1 y1
  in Ratio (quot x1 g) (quot y1 g)

(%) :: Integral a => a -> a -> Ratio a
(%) = reduce

numerator :: Ratio a -> a
numerator (Ratio n _) = n

denominator :: Ratio a -> a
denominator (Ratio _ d) = d

instance Eq a => Eq (Ratio a) where
  Ratio n1 d1 == Ratio n2 d2 = n1 == n2 && d1 == d2

instance Integral a => Ord (Ratio a) where
  compare (Ratio n1 d1) (Ratio n2 d2) = compare (n1 * d2) (n2 * d1)

instance Show a => Show (Ratio a) where
  showsPrec p (Ratio n d) =
    showParen (p > 7) (showsPrec 8 n . showString " % " . showsPrec 8 d)

instance Integral a => Num (Ratio a) where
  Ratio n1 d1 + Ratio n2 d2 = reduce (n1 * d2 + n2 * d1) (d1 * d2)
  Ratio n1 d1 - Ratio n2 d2 = reduce (n1 * d2 - n2 * d1) (d1 * d2)
  Ratio n1 d1 * Ratio n2 d2 = reduce (n1 * n2) (d1 * d2)
  negate (Ratio n d) = Ratio (negate n) d
  abs (Ratio n d) = Ratio (abs n) d
  signum (Ratio n _) = Ratio (signum n) 1
  fromInteger n = Ratio (fromInteger n) 1

instance Integral a => Real (Ratio a) where
  toRational (Ratio n d) =
    if d == 0 || (n == 0 && d < 0) then Ratio (toInteger n) (toInteger d)
    else reduce (toInteger n) (toInteger d)

parseRatioDecimal :: Integral a => Str -> Ratio a
parseRatioDecimal s0 =
  let s = skipSpaces s0
      n = strLen s
      (isNeg, i0) = if n > 0 && strAt s 0 == '-' then (True, 1)
                    else if n > 0 && strAt s 0 == '+' then (False, 1)
                    else (False, 0)
      readDigits i acc cnt =
        if i < n && isDigit (strAt s i)
        then readDigits (i + 1) (acc * 10 + fromInt (ord (strAt s i) - ord '0')) (cnt + 1)
        else (i, acc, cnt)
      (i1, intPart, _) = readDigits i0 (Integer False []) 0
      (i2, mant, fracDigits) =
        if i1 < n && strAt s i1 == '.'
        then readDigits (i1 + 1) intPart 0
        else (i1, intPart, 0)
      expPart =
        if i2 < n && (strAt s i2 == 'e' || strAt s i2 == 'E') then
          let (eNeg, j0) = if i2 + 1 < n && strAt s (i2 + 1) == '-' then (True, i2 + 2)
                           else if i2 + 1 < n && strAt s (i2 + 1) == '+' then (False, i2 + 2)
                           else (False, i2 + 1)
              scanE j acc = if j < n && isDigit (strAt s j) then scanE (j + 1) (acc * 10 + (ord (strAt s j) - ord '0')) else acc
              ev = scanE j0 0
          in if eNeg then negate ev else ev
        else 0
      netExp = expPart - fracDigits
      signedMant = if isNeg then negate mant else mant
      r = if netExp >= 0 then reduce (signedMant * (10 ^ netExp)) (Integer False (singleLimb 1))
          else reduce signedMant (10 ^ negate netExp)
  in Ratio (fromInteger (numerator r)) (fromInteger (denominator r))

instance Integral a => Fractional (Ratio a) where
  Ratio n1 d1 / Ratio n2 d2 = reduce (n1 * d2) (d1 * n2)
  recip (Ratio n d) = reduce d n
  fromRational (Ratio n d) =
    if d == 0 || (n == 0 && d < 0) then Ratio (fromInteger n) (fromInteger d)
    else reduce (fromInteger n) (fromInteger d)
  fromDecimal = parseRatioDecimal

instance Integral a => RealFrac (Ratio a) where
  properFraction (Ratio n d) =
    let (q, r) = quotRem n d
    in (fromIntegral q, Ratio r d)

-- Exact IEEE-754 <-> Rational & RealFloat instances
scaleDoublePow2 :: Double -> Int -> Double
scaleDoublePow2 x k
  | k == 0 || x == 0.0 || x /= x || isInfinite x = x
  | k > 2100  = x * (1.0 / 0.0)
  | k < -2100 = x * 0.0
  | k > 1023  = scaleDoublePow2 (x * f64FromBits (shlI 2046 52)) (k - 1023)
  | k < -1022 = scaleDoublePow2 (x * f64FromBits (shlI 1 52)) (k + 1022)
  | otherwise = x * f64FromBits (shlI (k + 1023) 52)

decodeDoubleParts :: Double -> (Integer, Int)
decodeDoubleParts x =
  let bits = f64ToBits x
      neg  = shrI bits 63 /= 0
      rawE = andI (shrI bits 52) 2047
      frac = andI bits 4503599627370495
  in if rawE == 0 && frac == 0 then (Integer False [], 0)
     else if rawE == 2047 then
       let m = orI frac 4503599627370496
       in (if neg then negate (fromInt m) else fromInt m, 972)
     else if rawE == 0 then
       -- Subnormal: normalize mantissa to 53 bits
       let norm m e = if andI m 4503599627370496 /= 0 then (m, e) else norm (shlI m 1) (e - 1)
           (m, e) = norm frac (-1074)
       in (if neg then negate (fromInt m) else fromInt m, e)
     else
       let m = orI frac 4503599627370496
       in (if neg then negate (fromInt m) else fromInt m, rawE - 1075)

decodeFloatParts :: Float -> (Integer, Int)
decodeFloatParts x =
  let bits = f32ToBits x
      neg  = andI (shrI bits 31) 1 /= 0
      rawE = andI (shrI bits 23) 255
      frac = andI bits 8388607
  in if rawE == 0 && frac == 0 then (Integer False [], 0)
     else if rawE == 255 then
       let m = orI frac 8388608
       in (if neg then negate (fromInt m) else fromInt m, 105)
     else if rawE == 0 then
       let norm m e = if andI m 8388608 /= 0 then (m, e) else norm (shlI m 1) (e - 1)
           (m, e) = norm frac (-149)
       in (if neg then negate (fromInt m) else fromInt m, e)
     else
       let m = orI frac 8388608
       in (if neg then negate (fromInt m) else fromInt m, rawE - 150)

encodeDoubleParts :: Integer -> Int -> Double
encodeDoubleParts m e = scaleDoublePow2 (integerToDouble m) e

doubleToRational :: Double -> Rational
doubleToRational x
  | isNaN x          = Ratio (Integer False []) (Integer False [])
  | isInfinite x     = Ratio (if x < 0.0 then Integer True (singleLimb 1) else Integer False (singleLimb 1)) (Integer False [])
  | isNegativeZero x = Ratio (Integer False []) (Integer True (singleLimb 1))
  | otherwise =
      let (m, e) = decodeDoubleParts x
      in if e >= 0 then Ratio (m * (2 ^ e)) (Integer False (singleLimb 1))
         else reduce m (2 ^ negate e)

floatToRational :: Float -> Rational
floatToRational x
  | isNaN x          = Ratio (Integer False []) (Integer False [])
  | isInfinite x     = Ratio (if x < 0.0 then Integer True (singleLimb 1) else Integer False (singleLimb 1)) (Integer False [])
  | isNegativeZero x = Ratio (Integer False []) (Integer True (singleLimb 1))
  | otherwise =
      let (m, e) = decodeFloatParts x
      in if e >= 0 then Ratio (m * (2 ^ e)) (Integer False (singleLimb 1))
         else reduce m (2 ^ negate e)

ratioToDouble :: Rational -> Double
ratioToDouble (Ratio n d)
  | d == 0    = if n == 0 then 0.0 / 0.0 else if n > 0 then 1.0 / 0.0 else (-1.0) / 0.0
  | n == 0    = if d < 0 then negate 0.0 else 0.0
  | otherwise = integerToDouble n / integerToDouble d

ratioToFloat :: Rational -> Float
ratioToFloat r = doubleToFloat (ratioToDouble r)

instance Enum Double where
  fromEnum = truncate
  toEnum = fromIntegral
  succ x = x + 1.0
  pred x = x - 1.0

instance Enum Float where
  fromEnum = truncate
  toEnum = fromIntegral
  succ x = x + 1.0
  pred x = x - 1.0

instance RealFloat Double where
  floatRadix _ = 2
  floatDigits _ = 53
  floatRange _ = (-1021, 1024)
  decodeFloat = decodeDoubleParts
  encodeFloat = encodeDoubleParts
  isNaN x = x /= x
  isInfinite x =
    let bits = f64ToBits x
    in andI (shrI bits 52) 2047 == 2047 && andI bits 4503599627370495 == 0
  isDenormalized x =
    let bits = f64ToBits x
    in andI (shrI bits 52) 2047 == 0 && andI bits 4503599627370495 /= 0
  isNegativeZero x = f64ToBits x == -9223372036854775808
  isIEEE _ = True

instance RealFloat Float where
  floatRadix _ = 2
  floatDigits _ = 24
  floatRange _ = (-125, 128)
  decodeFloat = decodeFloatParts
  encodeFloat m e = doubleToFloat (encodeDoubleParts m e)
  isNaN x = x /= x
  isInfinite x =
    let bits = f32ToBits x
    in andI (shrI bits 23) 255 == 255 && andI bits 8388607 == 0
  isDenormalized x =
    let bits = f32ToBits x
    in andI (shrI bits 23) 255 == 0 && andI bits 8388607 /= 0
  isNegativeZero x = f32ToBits x == 2147483648
  isIEEE _ = True

-- Str and list instances
instance Eq Str where
  (==) = strEq

instance Ord Str where
  compare = strCmp
  a <  b = primStrCmp a b < 0
  a <= b = primStrCmp a b <= 0
  a >  b = primStrCmp a b > 0
  a >= b = primStrCmp a b >= 0

instance Show Str where
  showsPrec _ s rest =
    let hex n = chr (if n < 10 then ord '0' + n else ord 'a' + n - 10)
        escape '"'  = "\\\""
        escape '\\' = "\\\\"
        escape '\n' = "\\n"
        escape '\r' = "\\r"
        escape '\t' = "\\t"
        escape '\0' = "\\NUL"
        escape c =
          let code = ord c
          in if code >= 32 && code <= 126 then strFromChars [c]
             else if code < 256 then strFromChars ['\\', 'x', hex (quot code 16), hex (rem code 16), '\\', '&']
             else strConcat ["\\", showInt code, "\\&"]
    in strToChars (strConcat ("\"" : map escape (strToChars s) ++ ["\""])) ++ rest

-- A derived comparison resumes at the first unchecked field. Keeping
-- the parent and the field index preserves left-to-right short circuiting
-- even when an ordinary field follows a recursive one.
data DerivedEqTask a = CheckFields Int a a | CheckChildren [a] [a]

derivedEq :: (Int -> a -> a -> [DerivedEqTask a] -> Maybe [DerivedEqTask a]) -> a -> a -> Bool
derivedEq step x y =
  let walk [] = True
      walk (job:rest) = case job of
        CheckFields i a b ->
          case step i a b rest of
            Nothing -> False
            Just jobs -> walk jobs
        CheckChildren xs ys -> case xs of
          [] -> if null ys then walk rest else False
          a:as -> case ys of
            [] -> False
            b:bs ->
              let more = if null as && null bs then rest else CheckChildren as bs : rest
              in case step 0 a b more of
                   Nothing -> False
                   Just jobs -> walk jobs
  in walk [CheckFields 0 x y]

instance Eq a => Eq [a] where
  (==) xs ys =
    let nx = abs (primListSpan xs)
        ny = abs (primListSpan ys)
        eqLinked []     []     = True
        eqLinked (a:as) (b:bs) = if a == b then eqLinked as bs else False
        eqLinked _      _      = False
    in if nx /= 0 && ny /= 0 then
         if nx /= ny then False
         else let go i = if i == nx then True
                         else if primPackedAt xs i == primPackedAt ys i then go (i + 1)
                         else False
              in go 0
       else eqLinked xs ys

instance Ord a => Ord [a] where
  compare [] [] = EQ
  compare [] _ = LT
  compare _ [] = GT
  compare (x:xs) (y:ys) = case compare x y of { EQ -> compare xs ys; order -> order }

instance Show a => Show [a] where
  showsPrec _ = showList

-- =========================================================================
-- Read Combinators & Built-in Read Instances
-- =========================================================================

skipSpaces :: Str -> Str
skipSpaces s =
  let n = strLen s
      go i = if i < n && isSpace (strAt s i) then go (i + 1) else i
      k = go 0
  in if k == 0 then s else strSlice s k (n - k)

skipSpacesChars :: String -> String
skipSpacesChars (c:cs) | isSpace c = skipSpacesChars cs
skipSpacesChars cs = cs

matchStrPrefix :: Str -> String -> Maybe String
matchStrPrefix tok cs0 =
  let n = strLen tok
      go i cs =
        if i >= n then Just cs
        else case cs of
               (c:rs) | c == strAt tok i -> go (i + 1) rs
               _ -> Nothing
  in go 0 cs0

readLit :: Str -> ReadS ()
readLit tok s0 =
  case matchStrPrefix tok (skipSpacesChars s0) of
    Just rest -> [((), rest)]
    Nothing   -> []

isReadSymChar :: Char -> Bool
isReadSymChar c =
  c == '!' || c == '#' || c == '$' || c == '%' || c == '&' || c == '*' ||
  c == '+' || c == '.' || c == '/' || c == '<' || c == '=' || c == '>' ||
  c == '?' || c == '@' || c == '\\' || c == '^' || c == '|' || c == '-' ||
  c == '~' || c == ':'

isReadPuncChar :: Char -> Bool
isReadPuncChar c =
  c == '(' || c == ')' || c == '[' || c == ']' || c == ',' || c == '{' || c == '}' || c == ';'

readConTok :: Str -> ReadS ()
readConTok tok s0 =
  let s = skipSpacesChars s0
  in if listNull s || strLen tok == 0 then []
     else if isReadSymChar (strAt tok 0) then
       let (hd, tl) = span isReadSymChar s
       in if strEq (strFromChars hd) tok then [((), tl)] else []
     else
       let isIdChar c = isAlphaNum c || c == '_' || c == '\''
           (hd, tl) = span isIdChar s
       in if strEq (strFromChars hd) tok then [((), tl)] else []

readFieldTok :: Str -> ReadS ()
readFieldTok tok s0 =
  if strLen tok > 0 && isReadSymChar (strAt tok 0) then
    concatMap (\(_, s1) ->
      concatMap (\(_, s2) ->
        readLit ")" s2
      ) (readConTok tok s1)
    ) (readLit "(" s0)
  else readConTok tok s0

readParenMand :: ReadS a -> ReadS a
readParenMand g s =
  concatMap (\(_, s1) ->
    concatMap (\(x, s2) ->
      concatMap (\(_, s3) -> [(x, s3)]) (readLit ")" s2)
    ) (readParenOpt g s1)
  ) (readLit "(" s)

readParenOpt :: ReadS a -> ReadS a
readParenOpt g s = g s ++ readParenMand g s

readParen :: Bool -> ReadS a -> ReadS a
readParen b g s = if b then readParenMand g s else readParenOpt g s

readMaybe :: Read a => String -> Maybe a
readMaybe s =
  let go [] = Nothing
      go ((x, rest) : xs) =
        if listNull (skipSpacesChars rest) then Just x else go xs
  in go (readsPrec 0 s)

read :: Read a => String -> a
read s =
  case readMaybe s of
    Just x  -> x
    Nothing -> panic (strAppend "read: no parse: " (strFromChars s))

readIntUnsigned :: Bool -> ReadS Int
readIntUnsigned isNeg s0 =
  let s1 = skipSpacesChars s0
      mDigits = if isNeg then
                  case s1 of { ('-':rs) -> Just rs; _ -> Nothing }
                else Just s1
      go (c:cs) acc | isDigit c = go cs (acc * 10 - (ord c - ord '0'))
      go cs     acc             = (acc, cs)
  in case mDigits of
       Just (c:cs) | isDigit c ->
         let (negVal, rest) = go (c:cs) 0
             val = if isNeg then negVal else negate negVal
         in [(val, rest)]
       _ -> []

instance Read Int where
  readsPrec d s =
    readParen False (readIntUnsigned False) s ++
    readParen (d > 6) (readIntUnsigned True) s

readFloatDigits :: String -> String -> [(Str, String)]
readFloatDigits pfx s2 =
  case s2 of
    (c:_) | isDigit c ->
      let (d1, r1) = span isDigit s2
          (frac, r2) =
            case r1 of
              ('.':c2:rs2) | isDigit c2 ->
                let (d2, r2') = span isDigit (c2:rs2)
                in ('.' : d2, r2')
              _ -> ([], r1)
          (expP, r3) =
            case r2 of
              (ec:rs2) | ec == 'e' || ec == 'E' ->
                let (sgn, rs3) = case rs2 of
                                   (sc:rs3') | sc == '+' || sc == '-' -> ([sc], rs3')
                                   _ -> ([], rs2)
                    (d3, r3') = span isDigit rs3
                in if listNull d3 then ([], r2) else (ec : sgn ++ d3, r3')
              _ -> ([], r2)
      in [(strFromChars (pfx ++ d1 ++ frac ++ expP), r3)]
    _ -> []

readFloatSlice :: Bool -> ReadS Str
readFloatSlice isNeg s0 =
  let s1 = skipSpacesChars s0
      (pfx, s2) =
        if isNeg then
          case s1 of { ('-':rs) -> (['-'], rs); _ -> ([], []) }
        else ([], s1)
  in if not isNeg then
       case readConTok "NaN" s2 of
         ((_, r):_) -> [("NaN", r)]
         [] -> case readConTok "Infinity" s2 of
                 ((_, r):_) -> [("Infinity", r)]
                 [] -> readFloatDigits pfx s2
     else
       case readConTok "Infinity" s2 of
         ((_, r):_) -> [("-Infinity", r)]
         [] -> readFloatDigits pfx s2

instance Read Double where
  readsPrec d s =
    readParen False (\s1 -> map (\(t, r) -> (fromDecimal t, r)) (readFloatSlice False s1)) s ++
    readParen (d > 6) (\s1 -> map (\(t, r) -> (fromDecimal t, r)) (readFloatSlice True s1)) s

instance Read Float where
  readsPrec d s =
    readParen False (\s1 -> map (\(t, r) -> (fromDecimal t, r)) (readFloatSlice False s1)) s ++
    readParen (d > 6) (\s1 -> map (\(t, r) -> (fromDecimal t, r)) (readFloatSlice True s1)) s

readHexDigitVal :: Char -> Int
readHexDigitVal c =
  if c >= '0' && c <= '9' then ord c - ord '0'
  else if c >= 'a' && c <= 'f' then ord c - ord 'a' + 10
  else if c >= 'A' && c <= 'F' then ord c - ord 'A' + 10
  else -1

readEscapeChars :: String -> Maybe (Maybe Char, String)
readEscapeChars [] = Nothing
readEscapeChars (c:cs) =
  if c == 'n' then Just (Just '\n', cs)
  else if c == 'r' then Just (Just '\r', cs)
  else if c == 't' then Just (Just '\t', cs)
  else if c == 'a' then Just (Just '\a', cs)
  else if c == 'b' then Just (Just '\b', cs)
  else if c == 'f' then Just (Just '\f', cs)
  else if c == 'v' then Just (Just '\v', cs)
  else if c == '\\' then Just (Just '\\', cs)
  else if c == '\'' then Just (Just '\'', cs)
  else if c == '"' then Just (Just '"', cs)
  else if c == '&' then Just (Nothing, cs)
  else if c == 'x' then
    let go (h:hs) acc cnt | readHexDigitVal h >= 0 = go hs (acc * 16 + readHexDigitVal h) (cnt + 1)
        go hs     acc cnt                          = (acc, cnt, hs)
        (val, cnt, rest) = go cs 0 0
    in if cnt > 0 && val <= 1114111 then Just (Just (chr val), rest) else Nothing
  else if c == 'o' then
    let go (h:hs) acc cnt | h >= '0' && h <= '7' = go hs (acc * 8 + (ord h - ord '0')) (cnt + 1)
        go hs     acc cnt                        = (acc, cnt, hs)
        (val, cnt, rest) = go cs 0 0
    in if cnt > 0 && val <= 1114111 then Just (Just (chr val), rest) else Nothing
  else if isDigit c then
    let go (h:hs) acc | isDigit h = go hs (acc * 10 + (ord h - ord '0'))
        go hs     acc             = (acc, hs)
        (val, rest) = go (c:cs) 0
    in if val <= 1114111 then Just (Just (chr val), rest) else Nothing
  else case (c, cs) of
    ('N', 'U':'L':rest) -> Just (Just '\0', rest)
    _ -> Nothing

readCharRaw :: ReadS Char
readCharRaw s0 =
  case skipSpacesChars s0 of
    ('\'':'\\':rs) ->
      case readEscapeChars rs of
        Just (Just ch, '\'':rest) -> [(ch, rest)]
        _ -> []
    ('\'':ch:'\'':rest) | ch /= '\'' -> [(ch, rest)]
    _ -> []

readStringRaw :: ReadS String
readStringRaw s0 =
  let go []     _   = []
      go (c:cs) acc =
        if c == '"' then [(reverse acc, cs)]
        else if c == '\\' then
          case readEscapeChars cs of
            Just (Just ch, rest) -> go rest (ch : acc)
            Just (Nothing, rest) -> go rest acc
            Nothing -> []
        else go cs (c : acc)
  in case skipSpacesChars s0 of
       ('"':rs) -> go rs []
       _        -> []

readStrRaw :: ReadS Str
readStrRaw s = map (\(cs, r) -> (strFromChars cs, r)) (readStringRaw s)

instance Read Char where
  readsPrec _ = readParen False readCharRaw
  readList = readParen False readStringRaw

instance Read Str where
  readsPrec _ = readParen False readStrRaw

readListRest :: Read a => [a] -> ReadS [a]
readListRest acc s =
  concatMap (\(_, s1) -> [(reverse acc, s1)]) (readLit "]" s) ++
  concatMap (\(_, s1) ->
    concatMap (\(x, s2) -> readListRest (x : acc) s2) (readsPrec 0 s1)
  ) (readLit "," s)

readListRaw :: Read a => ReadS [a]
readListRaw s =
  concatMap (\(_, s1) ->
    concatMap (\(_, s2) -> [([], s2)]) (readLit "]" s1) ++
    concatMap (\(x, s2) -> readListRest [x] s2) (readsPrec 0 s1)
  ) (readLit "[" s)

readListDefault :: Read a => ReadS [a]
readListDefault = readParen False readListRaw

readListPrecDefault :: Read a => ReadPrec [a]
readListPrecDefault = readS_to_Prec (\_ -> readListDefault)

lexChars :: ReadS Lexeme
lexChars s0 =
  case skipSpacesChars s0 of
    [] -> []
    s@(c:cs) ->
      if isReadPuncChar c then [(Punc [c], cs)]
      else if c == '\'' then map (\(ch, r) -> (Char ch, r)) (readCharRaw s)
      else if c == '"'  then map (\(st, r) -> (String st, r)) (readStringRaw s)
      else if isAlpha c || c == '_' then
        let (hd, tl) = span (\ch -> isAlphaNum ch || ch == '_' || ch == '\'') s
        in [(Ident hd, tl)]
      else if isDigit c then
        map (\(num, r) -> (Number (strToChars num), r)) (readFloatSlice False s)
      else if isReadSymChar c then
        let (hd, tl) = span isReadSymChar s
        in [(Symbol hd, tl)]
      else []

lexP :: ReadPrec Lexeme
lexP = readS_to_Prec (\_ -> lexChars)

instance Read a => Read [a] where
  readsPrec _ = readList

-- =========================================================================
-- Low-level Conversions & Bitwise Primitives
-- =========================================================================

floatToDouble :: Float -> Double
floatToDouble = _primitive "fast.f64.convert"

doubleToFloat :: Double -> Float
doubleToFloat = _primitive "fast.f32.convert"

truncateFloat :: Float -> Int
truncateFloat = _primitive "fast.f32.truncate"

truncateDouble :: Double -> Int
truncateDouble = _primitive "fast.f64.truncate"

andI :: Int -> Int -> Int
andI = _primitive "fast.andI"

orI :: Int -> Int -> Int
orI = _primitive "fast.orI"

xorI :: Int -> Int -> Int
xorI = _primitive "fast.xorI"

shlI :: Int -> Int -> Int
shlI = _primitive "fast.shlI"

shrI :: Int -> Int -> Int
shrI = _primitive "fast.shrI"

ashrI :: Int -> Int -> Int
ashrI = _primitive "fast.ashrI"

uquotI :: Int -> Int -> Int
uquotI = _primitive "fast.uquot"

primWidePack :: Int -> Int -> Bits128
primWidePack = _primitive "fast.wide.pack"

primWideHi :: Bits128 -> Int
primWideHi = _primitive "fast.wide.hi"

primWideLo :: Bits128 -> Int
primWideLo = _primitive "fast.wide.lo"

primWideAdd :: Bits128 -> Bits128 -> Bits128
primWideAdd = _primitive "fast.wide.add"

primWideSub :: Bits128 -> Bits128 -> Bits128
primWideSub = _primitive "fast.wide.sub"

primWideMul :: Bits128 -> Bits128 -> Bits128
primWideMul = _primitive "fast.wide.mul"

primWideAnd :: Bits128 -> Bits128 -> Bits128
primWideAnd = _primitive "fast.wide.and"

primWideOr :: Bits128 -> Bits128 -> Bits128
primWideOr = _primitive "fast.wide.or"

primWideXor :: Bits128 -> Bits128 -> Bits128
primWideXor = _primitive "fast.wide.xor"

primWideEq :: Bits128 -> Bits128 -> Bool
primWideEq = _primitive "fast.wide.eq"

primWideUlt :: Bits128 -> Bits128 -> Bool
primWideUlt = _primitive "fast.wide.ult"

primWideSlt :: Bits128 -> Bits128 -> Bool
primWideSlt = _primitive "fast.wide.slt"

primWideShl :: Bits128 -> Int -> Bits128
primWideShl = _primitive "fast.wide.shl"

primWideLshr :: Bits128 -> Int -> Bits128
primWideLshr = _primitive "fast.wide.lshr"

primWideAshr :: Bits128 -> Int -> Bits128
primWideAshr = _primitive "fast.wide.ashr"

primWideUdiv :: Bits128 -> Bits128 -> Bits128
primWideUdiv = _primitive "fast.wide.udiv"

primWideUrem :: Bits128 -> Bits128 -> Bits128
primWideUrem = _primitive "fast.wide.urem"

primWideSdiv :: Bits128 -> Bits128 -> Bits128
primWideSdiv = _primitive "fast.wide.sdiv"

primWideSrem :: Bits128 -> Bits128 -> Bits128
primWideSrem = _primitive "fast.wide.srem"

primUMulHigh :: Int -> Int -> Int
primUMulHigh = _primitive "fast.umulHigh"

uremI :: Int -> Int -> Int
uremI = _primitive "fast.urem"

ultI :: Int -> Int -> Bool
ultI = _primitive "fast.ult"

uleI :: Int -> Int -> Bool
uleI = _primitive "fast.ule"

ugtI :: Int -> Int -> Bool
ugtI = _primitive "fast.ugt"

ugeI :: Int -> Int -> Bool
ugeI = _primitive "fast.uge"

-- =========================================================================
-- Bool, Functions, Tuples, Maybe, Either Combinators
-- =========================================================================

(&&) :: Bool -> Bool -> Bool
True  && y = y
False && _ = False

(||) :: Bool -> Bool -> Bool
True  || _ = True
False || y = y

not :: Bool -> Bool
not True  = False
not False = True

otherwise :: Bool
otherwise = True

id :: a -> a
id x = x

const :: a -> b -> a
const x _ = x

(.) :: (b -> c) -> (a -> b) -> a -> c
(f . g) x = f (g x)

flip :: (a -> b -> c) -> b -> a -> c
flip f x y = f y x

($) :: (a -> b) -> a -> b
f $ x = f x

fst :: (a, b) -> a
fst (x, _) = x

snd :: (a, b) -> b
snd (_, y) = y

curry :: ((a, b) -> c) -> a -> b -> c
curry f x y = f (x, y)

uncurry :: (a -> b -> c) -> (a, b) -> c
uncurry f (x, y) = f x y

maybe :: b -> (a -> b) -> Maybe a -> b
maybe z _ Nothing  = z
maybe _ f (Just x) = f x

either :: (a -> c) -> (b -> c) -> Either a b -> c
either f _ (Left x)  = f x
either _ g (Right y) = g y

until :: (a -> Bool) -> (a -> a) -> a -> a
until p f x = if p x then x else until p f (f x)

error :: PutStr s => s -> a
error s = panic (toStr s)

undefined :: a
undefined = panic "Prelude.undefined"

-- =========================================================================
-- Char Predicates & Strings
-- =========================================================================

isDigit :: Char -> Bool
isDigit c = c >= '0' && c <= '9'

isUpper :: Char -> Bool
isUpper c = c >= 'A' && c <= 'Z'

isLower :: Char -> Bool
isLower c = c >= 'a' && c <= 'z'

isAlpha :: Char -> Bool
isAlpha c = isUpper c || isLower c

isAlphaNum :: Char -> Bool
isAlphaNum c = isAlpha c || isDigit c

isSpace :: Char -> Bool
isSpace c = c == ' ' || c == '\t' || c == '\n' || c == '\r' || c == '\v' || c == '\f'

strLen :: Str -> Int
strLen = _primitive "fast.strLen"

primMask32 :: Str -> Int -> Int -> Int -> Int
primMask32 = _primitive "fast.mask32"

primTrailingZeros :: Int -> Int
primTrailingZeros = _primitive "fast.cttz"

primLeadingZeros :: Int -> Int
primLeadingZeros = _primitive "fast.ctlz"

primPopCount :: Int -> Int
primPopCount = _primitive "fast.ctpop"

strAt :: Str -> Int -> Char
strAt = _primitive "fast.strAt"

strSlice :: Str -> Int -> Int -> Str
strSlice = _primitive "fast.strSlice"

strEq :: Str -> Str -> Bool
strEq = _primitive "fast.strEq"

primStrCmp :: Str -> Str -> Int
primStrCmp = _primitive "fast.strCmp"

strCmp :: Str -> Str -> Ordering
strCmp a b =
  let c = primStrCmp a b
  in if c < 0 then LT else if c > 0 then GT else EQ

strAppend :: Str -> Str -> Str
strAppend = _primitive "fast.strAppend"

showInt :: Int -> Str
showInt = _primitive "fast.showInt"

primStrAlloc :: Int -> Str
primStrAlloc = _primitive "fast.strAlloc"

primStrPoke :: Str -> Int -> Char -> Str
primStrPoke = _primitive "fast.strPoke"

primStrCopy :: Str -> Int -> Str -> Str
primStrCopy = _primitive "fast.strCopy"

strFromChars :: [Char] -> Str
strFromChars = _primitive "fast.strFromChars"

strToChars :: Str -> [Char]
strToChars = _primitive "fast.strToChars"

strConcat :: [Str] -> Str
strConcat ss =
  let tot = foldl (\acc s -> acc + strLen s) 0 ss
      s0  = primStrAlloc tot
      go []     _   buf = buf
      go (x:xs) off buf = go xs (off + strLen x) (primStrCopy buf off x)
  in go ss 0 s0

strNull :: Str -> Bool
strNull s = strLen s == 0

lines :: Str -> [Str]
lines s =
  let n = strLen s
      go i start acc =
        if i >= n then
          if start < n then reverse (strSlice s start (n - start) : acc)
          else reverse acc
        else if strAt s i == '\n' then
          go (i + 1) (i + 1) (strSlice s start (i - start) : acc)
        else go (i + 1) start acc
  in if n == 0 then [] else go 0 0 []

unlines :: [Str] -> Str
unlines [] = ""
unlines ss =
  let tot = foldl (\acc s -> acc + strLen s + 1) 0 ss
      buf0 = primStrAlloc tot
      go []     _   b = b
      go (x:xs) off b =
        let off1 = off + strLen x
        in go xs (off1 + 1) (primStrPoke (primStrCopy b off x) off1 '\n')
  in go ss 0 buf0

words :: Str -> [Str]
words s =
  let n = strLen s
      skipSp i = if i < n && isSpace (strAt s i) then skipSp (i + 1) else i
      scanWd i = if i < n && not (isSpace (strAt s i)) then scanWd (i + 1) else i
      go i acc =
        let a = skipSp i
        in if a >= n then acc
           else let b = scanWd a in go b (snoc acc (strSlice s a (b - a)))
  in go 0 []

unwords :: [Str] -> Str
unwords []  = ""
unwords [w] = w
unwords ws  =
  let n = abs (primListSpan ws)
  in if n /= 0 then
       let tot = foldl (\acc s -> acc + strLen s) (n - 1) ws
           buf0 = primStrAlloc tot
           go i off b =
             if i >= n then b
             else
               let w = primPackedAt ws i
                   (b1, off1) = if i == 0 then (b, off) else (primStrPoke b off ' ', off + 1)
               in go (i + 1) (off1 + strLen w) (primStrCopy b1 off1 w)
       in go 0 0 buf0
     else
       let cnt = length ws
           tot = foldl (\acc s -> acc + strLen s) (cnt - 1) ws
           buf0 = primStrAlloc tot
           go _ []     _   b = b
           go first (w:rs) off b =
             let (b1, off1) = if first then (b, off) else (primStrPoke b off ' ', off + 1)
             in go False rs (off1 + strLen w) (primStrCopy b1 off1 w)
       in go True ws 0 buf0

-- =========================================================================
-- Tail-Recursive List Operations
-- =========================================================================

primListSnoc :: Int -> [a] -> a -> [a]
primListSnoc = _primitive "fast.listSnoc"

snoc :: [a] -> a -> [a]
snoc xs x = primListSnoc 0 xs x

primListSpan :: [a] -> Int
primListSpan = _primitive "fast.listSpan"

reverse :: [a] -> [a]
reverse = _primitive "fast.listReverse"

primPackedAt :: [a] -> Int -> a
primPackedAt = _primitive "fast.packedAt"

primListAppend :: [a] -> [a] -> [a]
primListAppend = _primitive "fast.listAppend"

primListSlice :: [a] -> Int -> Int -> [a]
primListSlice = _primitive "fast.listSlice"

primListAlloc :: Int -> [a]
primListAlloc = _primitive "fast.listAlloc"

primListPoke :: [a] -> Int -> a -> [a]
primListPoke = _primitive "fast.listPoke"

map :: (a -> b) -> [a] -> [b]
map f xs =
  let n = abs (primListSpan xs)
  in if n /= 0 then
       let buf = primListAlloc n
           go i b = if i == n then b else go (i + 1) (primListPoke b i (f (primPackedAt xs i)))
       in go 0 buf
     else foldl (\acc x -> snoc acc (f x)) [] xs

filter :: (a -> Bool) -> [a] -> [a]
filter p xs =
  let n = abs (primListSpan xs)
  in if n /= 0 then
       let buf = primListAlloc n
           go i j b =
             if i == n then primListSlice b 0 j
             else let x = primPackedAt xs i
                  in if p x then go (i + 1) (j + 1) (primListPoke b j x)
                     else go (i + 1) j b
       in go 0 0 buf
     else foldl (\acc x -> if p x then snoc acc x else acc) [] xs

-- The accepted-prefix length j is always <= i. An unconditional store
-- is in bounds, and rejected values are overwritten or cut off by slice.
filterIntPacked :: (Int -> Bool) -> [Int] -> [Int]
filterIntPacked p xs =
  let n = abs (primListSpan xs)
      go i j buf =
        if i == n then primListSlice buf 0 j
        else let x = primPackedAt xs i
                 keep = if p x then 1 else 0
             in go (i+1) (j+keep) (primListPoke buf j x)
  in if n == 0 then listFoldl (\acc x -> if p x then snoc acc x else acc) [] xs
     else go 0 0 (primListAlloc n)

filterMap :: (a -> Bool) -> (a -> b) -> [a] -> [b]
filterMap p f xs =
  let n = abs (primListSpan xs)
  in if n /= 0 then
       let buf = primListAlloc n
           go i j b =
             if i == n then primListSlice b 0 j
             else let x = primPackedAt xs i
                  in if p x then go (i + 1) (j + 1) (primListPoke b j (f x))
                     else go (i + 1) j b
       in go 0 0 buf
     else foldl (\acc x -> if p x then snoc acc (f x) else acc) [] xs

mapFilter :: (a -> b) -> (b -> Bool) -> [a] -> [b]
mapFilter f p xs =
  let n = abs (primListSpan xs)
  in if n /= 0 then
       let buf = primListAlloc n
           go i j b =
             if i == n then primListSlice b 0 j
             else let y = f (primPackedAt xs i)
                  in if p y then go (i + 1) (j + 1) (primListPoke b j y)
                     else go (i + 1) j b
       in go 0 0 buf
     else foldl (\acc x -> let y = f x in if p y then snoc acc y else acc) [] xs

mapRangeInt :: (Int -> b) -> Int -> Int -> [b]
mapRangeInt f lo hi =
  if hi < lo then []
  else
    let n = hi - lo + 1
        buf = primListAlloc n
        go i b = if i >= n then b else go (i + 1) (primListPoke b i (f (lo + i)))
    in go 0 buf

filterRangeInt :: (Int -> Bool) -> Int -> Int -> [Int]
filterRangeInt p lo hi =
  if hi < lo then []
  else
    let n = hi - lo + 1
        buf = primListAlloc n
        go i j b =
          if i >= n then primListSlice b 0 j
          else let x = lo + i
               in if p x then go (i + 1) (j + 1) (primListPoke b j x)
                  else go (i + 1) j b
    in go 0 0 buf

filterMapRangeInt :: (Int -> Bool) -> (Int -> b) -> Int -> Int -> [b]
filterMapRangeInt p f lo hi =
  if hi < lo then []
  else
    let n = hi - lo + 1
        buf = primListAlloc n
        go i j b =
          if i >= n then primListSlice b 0 j
          else let x = lo + i
               in if p x then go (i + 1) (j + 1) (primListPoke b j (f x))
                  else go (i + 1) j b
    in go 0 0 buf

mapFilterRangeInt :: (Int -> b) -> (b -> Bool) -> Int -> Int -> [b]
mapFilterRangeInt f p lo hi =
  if hi < lo then []
  else
    let n = hi - lo + 1
        buf = primListAlloc n
        go i j b =
          if i >= n then primListSlice b 0 j
          else let y = f (lo + i)
               in if p y then go (i + 1) (j + 1) (primListPoke b j y)
                  else go (i + 1) j b
    in go 0 0 buf

listFoldl :: (b -> a -> b) -> b -> [a] -> b
listFoldl f z xs =
  let packed ys n i acc = if i == n then acc
                          else packed ys n (i + 1) (f acc (primPackedAt ys i))
      go acc ys = let n = abs (primListSpan ys)
                  in if n /= 0 then packed ys n 0 acc
                     else case ys of { [] -> acc; (a:as) -> go (f acc a) as }
  in go z xs

listFoldr :: (a -> b -> b) -> b -> [a] -> b
listFoldr f z xs =
  let n = abs (primListSpan xs)
  in if n /= 0 then
       let go i acc = if i < 0 then acc else go (i - 1) (f (primPackedAt xs i) acc)
       in go (n - 1) z
     else listFoldl (\acc x -> f x acc) z (reverse xs)

-- Specializer targets. A strict producer can be interleaved only after
-- the callback-order check in Fhs.Spec. Preserve both input directions.
foldlZipWith :: (d -> c -> d) -> d -> (a -> b -> c) -> [a] -> [b] -> d
foldlZipWith step z f xs ys =
  let n = min (abs (primListSpan xs)) (abs (primListSpan ys))
      packed i acc = if i == n then acc
                     else packed (i+1) (step acc (f (primPackedAt xs i) (primPackedAt ys i)))
      go [] _ acc = acc
      go _ [] acc = acc
      go (a:as) (b:bs) acc = go as bs (step acc (f a b))
  in if n == 0 then go xs ys z else packed 0 z

foldlScanl :: (d -> b -> d) -> d -> (b -> a -> b) -> b -> [a] -> d
foldlScanl step z f seed xs =
  let n = abs (primListSpan xs)
      packed i prev acc = if i == n then acc
                          else let next = f prev (primPackedAt xs i)
                               in packed (i+1) next (step acc next)
      go [] _ acc = acc
      go (a:as) prev acc = let next = f prev a in go as next (step acc next)
      start = step z seed
  in if n == 0 then go xs seed start else packed 0 seed start

foldlTakeWhile :: (b -> a -> b) -> b -> (a -> Bool) -> [a] -> b
foldlTakeWhile step z p xs =
  let n = abs (primListSpan xs)
      packed i acc = if i == n then acc
                     else let a = primPackedAt xs i
                          in if p a then packed (i+1) (step acc a) else acc
      go [] acc = acc
      go (a:as) acc = if p a then go as (step acc a) else acc
  in if n == 0 then go xs z else packed 0 z

-- Only total Int consumers. The projection still runs exactly once per
-- element and in input order, even when the second consumer is length.
sumProductMap :: (a -> Int) -> [a] -> (Int, Int)
sumProductMap f xs = listFoldl (\(s,p) a -> let x = f a in (s+x,p*x)) (0,1) xs

sumLengthMap :: (a -> Int) -> [a] -> (Int, Int)
sumLengthMap f xs = listFoldl (\(s,n) a -> (s+f a,n+1)) (0,0) xs

-- Specialization combines two independent, total scalar folds on one
-- shared producer. Each step consumes the same already evaluated value.
sharedFoldStep :: (b -> a -> b) -> (c -> a -> c) -> (b,c) -> a -> (b,c)
sharedFoldStep f g (l,r) x = (f l x,g r x)

sharedFoldRightStep :: (a -> b -> b) -> (a -> c -> c) -> a -> (b,c) -> (b,c)
sharedFoldRightStep f g x (l,r) = (f x l,g x r)

countListStep :: Int -> a -> Int
countListStep n _ = n+1

foldlRangeInt :: (b -> Int -> b) -> b -> Int -> Int -> b
foldlRangeInt f z lo hi =
  if lo > hi then z
  else
    let go i acc =
          let acc1 = f acc i
          in if i == hi then acc1 else go (i + 1) acc1
    in go lo z

-- Called by specialization only when keep, post and step are total scalars.
-- Use the inclusive loop's last-element test even when hi is maxBound.
foldlMapFilterMapRangeInt :: (Int -> Int -> Int) -> Int -> (Int -> Int) -> (Int -> Bool) -> (Int -> Int) -> Int -> Int -> Int
foldlMapFilterMapRangeInt step seed post keep pre lo hi =
  let advance acc i =
        let x = pre i
        in if keep x then step acc (post x) else acc
  in foldlRangeInt advance seed lo hi

foldrRangeInt :: (Int -> b -> b) -> b -> Int -> Int -> b
foldrRangeInt f z lo hi =
  if lo > hi then z
  else
    let go i acc =
          let acc1 = f i acc
          in if i == lo then acc1 else go (i - 1) acc1
    in go hi z

listFoldl1 :: (a -> a -> a) -> [a] -> a
listFoldl1 f (x:xs) = listFoldl f x xs
listFoldl1 _ []     = panic "foldl1: empty list"

listFoldr1 :: (a -> a -> a) -> [a] -> a
listFoldr1 _ []     = panic "foldr1: empty list"
listFoldr1 f xs     =
  let n = abs (primListSpan xs)
  in if n /= 0 then
       let go i acc = if i < 0 then acc else go (i - 1) (f (primPackedAt xs i) acc)
       in go (n - 2) (primPackedAt xs (n - 1))
     else
       case reverse xs of
         (lastX:revInit) -> listFoldl (\acc x -> f x acc) lastX revInit
         [] -> panic "foldr1: empty list"

scanl :: (b -> a -> b) -> b -> [a] -> [b]
scanl f z xs =
  let n = abs (primListSpan xs)
  in if n /= 0 then
       let buf0 = primListPoke (primListAlloc (n + 1)) 0 z
           go i cur b =
             if i == n then b
             else let nxt = f cur (primPackedAt xs i)
                  in go (i + 1) nxt (primListPoke b (i + 1) nxt)
       in go 0 z buf0
     else
       let go _   []     acc = reverse acc
           go cur (a:as) acc = let nxt = f cur a in go nxt as (nxt : acc)
       in go z xs [z]

scanr :: (a -> b -> b) -> b -> [a] -> [b]
scanr f z xs =
  let n = abs (primListSpan xs)
  in if n /= 0 then
       let buf0 = primListPoke (primListAlloc (n + 1)) n z
           go i cur b =
             if i < 0 then b
             else let nxt = f (primPackedAt xs i) cur
                  in go (i - 1) nxt (primListPoke b i nxt)
       in go (n - 1) z buf0
     else
       let go _   []     acc = acc
           go cur (a:as) acc = let nxt = f a cur in go nxt as (nxt : acc)
       in go z (reverse xs) [z]

listLength :: [a] -> Int
listLength xs =
  let go ys n = let k = primListSpan ys
                in if k /= 0 then n + abs k
                   else case ys of { [] -> n; (_:as) -> go as (n + 1) }
  in go xs 0

(++) :: [a] -> [a] -> [a]
(++) = primListAppend

concat :: [[a]] -> [a]
concat = _primitive "fast.listConcat"

concatMap :: (a -> [b]) -> [a] -> [b]
concatMap f xs = concat (map f xs)

zip :: [a] -> [b] -> [(a, b)]
zip xs ys =
  let nx = abs (primListSpan xs)
      ny = abs (primListSpan ys)
  in if nx /= 0 && ny /= 0 then
       let n = if nx < ny then nx else ny
           buf = primListAlloc n
           go i b = if i == n then b else go (i + 1) (primListPoke b i (primPackedAt xs i, primPackedAt ys i))
       in go 0 buf
     else
       let go []     _      acc = reverse acc
           go _      []     acc = reverse acc
           go (a:as) (b:bs) acc = go as bs ((a, b) : acc)
       in go xs ys []

zipWith :: (a -> b -> c) -> [a] -> [b] -> [c]
zipWith f xs ys =
  let nx = abs (primListSpan xs)
      ny = abs (primListSpan ys)
  in if nx /= 0 && ny /= 0 then
       let n = if nx < ny then nx else ny
           buf = primListAlloc n
           go i b = if i == n then b else go (i + 1) (primListPoke b i (f (primPackedAt xs i) (primPackedAt ys i)))
       in go 0 buf
     else
       let go []     _      acc = reverse acc
           go _      []     acc = reverse acc
           go (a:as) (b:bs) acc = go as bs (f a b : acc)
       in go xs ys []

unzip :: [(a, b)] -> ([a], [b])
unzip ps =
  let n = abs (primListSpan ps)
  in if n /= 0 then
       let ba = primListAlloc n
           bb = primListAlloc n
           go i a b =
             if i == n then (a, b)
             else let (x, y) = primPackedAt ps i
                  in go (i + 1) (primListPoke a i x) (primListPoke b i y)
       in go 0 ba bb
     else
       let go []          as bs = (reverse as, reverse bs)
           go ((a, b):xs) as bs = go xs (a : as) (b : bs)
       in go ps [] []

zip3 :: [a] -> [b] -> [c] -> [(a, b, c)]
zip3 xs ys zs =
  let go (a:as) (b:bs) (c:cs) acc = go as bs cs ((a, b, c) : acc)
      go _      _      _      acc = reverse acc
  in go xs ys zs []

zipWith3 :: (a -> b -> c -> d) -> [a] -> [b] -> [c] -> [d]
zipWith3 f xs ys zs =
  let go (a:as) (b:bs) (c:cs) acc = go as bs cs (f a b c : acc)
      go _      _      _      acc = reverse acc
  in go xs ys zs []

unzip3 :: [(a, b, c)] -> ([a], [b], [c])
unzip3 ps =
  let go []            as bs cs = (reverse as, reverse bs, reverse cs)
      go ((a, b, c):r) as bs cs = go r (a : as) (b : bs) (c : cs)
  in go ps [] [] []

listNull :: [a] -> Bool
listNull []    = True
listNull (_:_) = False

head :: [a] -> a
head (a:_) = a
head []    = panic "head: empty list"

tail :: [a] -> [a]
tail (_:as) = as
tail []     = panic "tail: empty list"

last :: [a] -> a
last xs0 =
  let go ys =
        let n = abs (primListSpan ys)
        in if n /= 0 then primPackedAt ys (n - 1)
           else case ys of
                  []     -> panic "last: empty list"
                  (a:[]) -> a
                  (_:as) -> go as
  in go xs0

init :: [a] -> [a]
init xs =
  let n = abs (primListSpan xs)
  in if n /= 0 then primListSlice xs 0 (n - 1)
     else case xs of
            []     -> panic "init: empty list"
            (a:as) ->
              let go cur ys acc =
                    let m = abs (primListSpan ys)
                    in if m /= 0 then primListAppend (snoc acc cur) (primListSlice ys 0 (m - 1))
                       else case ys of
                              []     -> acc
                              (x:rs) -> go x rs (snoc acc cur)
              in go a as []

(!!) :: [a] -> Int -> a
xs !! i0
  | i0 < 0    = panic "(!!): negative index"
  | otherwise =
      let n = abs (primListSpan xs)
      in if n /= 0 then
           if i0 < n then primPackedAt xs i0 else panic "(!!): index too large"
         else
           let go []     _ = panic "(!!): index too large"
               go (a:as) k = if k == 0 then a else go as (k - 1)
           in go xs i0

take :: Int -> [a] -> [a]
take n xs =
  let m = abs (primListSpan xs)
  in if m /= 0 then
       if n <= 0 then [] else primListSlice xs 0 (if n < m then n else m)
     else
       let go k _      acc | k <= 0 = reverse acc
           go _ []     acc          = reverse acc
           go k (a:as) acc          = go (k - 1) as (a : acc)
       in go n xs []

drop :: Int -> [a] -> [a]
drop n xs =
  let m = abs (primListSpan xs)
  in if m /= 0 then
       if n <= 0 then xs else if n >= m then [] else primListSlice xs n (m - n)
     else
       let go k ys | k <= 0 = ys
           go _ []          = []
           go k (_:as)      = go (k - 1) as
       in go n xs

splitAt :: Int -> [a] -> ([a], [a])
splitAt n xs =
  let m = abs (primListSpan xs)
  in if m /= 0 then
       let k = if n <= 0 then 0 else if n >= m then m else n
       in (primListSlice xs 0 k, primListSlice xs k (m - k))
     else
       let go k ys     acc | k <= 0 = (reverse acc, ys)
           go _ []     acc          = (reverse acc, [])
           go k (a:as) acc          = go (k - 1) as (a : acc)
       in go n xs []

span :: (a -> Bool) -> [a] -> ([a], [a])
span p xs =
  let scanPacked ys n i =
        if i == n then (ys, [])
        else if p (primPackedAt ys i) then scanPacked ys n (i + 1)
        else (primListSlice ys 0 i, primListSlice ys i (n - i))
      n0 = abs (primListSpan xs)
  in if n0 /= 0 then scanPacked xs n0 0
     else
       let go ys acc =
             let m = abs (primListSpan ys)
             in if m /= 0 then
                  let (a, b) = scanPacked ys m 0
                  in (primListAppend acc a, b)
                else case ys of
                       []     -> (acc, [])
                       (a:as) -> if p a then go as (snoc acc a) else (acc, a : as)
       in go xs []

break :: (a -> Bool) -> [a] -> ([a], [a])
break p = span (\x -> not (p x))

takeWhile :: (a -> Bool) -> [a] -> [a]
takeWhile p xs =
  let scanPacked ys n i =
        if i == n then ys
        else if p (primPackedAt ys i) then scanPacked ys n (i + 1)
        else primListSlice ys 0 i
      n0 = abs (primListSpan xs)
  in if n0 /= 0 then scanPacked xs n0 0
     else
       let go ys acc =
             let m = abs (primListSpan ys)
             in if m /= 0 then primListAppend acc (scanPacked ys m 0)
                else case ys of
                       []     -> acc
                       (a:as) -> if p a then go as (snoc acc a) else acc
       in go xs []

dropWhile :: (a -> Bool) -> [a] -> [a]
dropWhile p xs =
  let scanPacked ys n i =
        if i == n then []
        else if p (primPackedAt ys i) then scanPacked ys n (i + 1)
        else primListSlice ys i (n - i)
      go ys =
        let m = abs (primListSpan ys)
        in if m /= 0 then scanPacked ys m 0
           else case ys of
                  []     -> []
                  (a:as) -> if p a then go as else a : as
  in go xs

replicate :: Int -> a -> [a]
replicate n x =
  if n <= 0 then []
  else
    let buf = primListAlloc n
        go i b = if i == n then b else go (i + 1) (primListPoke b i x)
    in go 0 buf

listSum :: Num a => [a] -> a
listSum xs = listFoldl (+) 0 xs

listProduct :: Num a => [a] -> a
listProduct xs = listFoldl (*) 1 xs

primReduceInt :: [Int] -> Int -> Int
primReduceInt = _primitive "fast.reduceInt"

-- Preserve the linked and empty-list paths, including the foldl1 error.
packedSumInt :: [Int] -> Int
packedSumInt xs = if primListSpan xs == 0 then listFoldl (+) 0 xs else primReduceInt xs 0

packedMinInt :: [Int] -> Int
packedMinInt xs = if primListSpan xs == 0 then listFoldl1 min xs else primReduceInt xs 1

packedMaxInt :: [Int] -> Int
packedMaxInt xs = if primListSpan xs == 0 then listFoldl1 max xs else primReduceInt xs 2

-- A counting pass is profitable only on dense packed keys. A negative
-- wrapped difference denotes a span larger than maxBound. Check the width
-- before adding one or forming any offset. Never write to the input view.
packedSortInt :: ([Int] -> [Int]) -> [Int] -> [Int]
packedSortInt fallback xs =
  let n = abs (primListSpan xs)
  in if n < 256 then fallback xs
     else let lo = packedMinInt xs
              hi = packedMaxInt xs
              width = hi - lo
          in if width == 0 then xs
             else if width < 0 || width >= n || width >= 1048576 then fallback xs
             else let count i h =
                        if i == n then h
                        else let b = primPackedAt xs i - lo
                             in count (i+1) (primListPoke h b (primPackedAt h b+1))
                      counts = count 0 (replicate (width+1) 0)
                      emit b i out =
                        if b > width then out
                        else let end = i + primPackedAt counts b
                                 fill k buf = if k == end then buf
                                              else fill (k+1) (primListPoke buf k (lo+b))
                             in emit (b+1) end (fill i out)
                  in emit 0 0 (primListAlloc n)

listMaximum :: Ord a => [a] -> a
listMaximum = listFoldl1 max

listMinimum :: Ord a => [a] -> a
listMinimum = listFoldl1 min

and :: Foldable t => t Bool -> Bool
and t =
  let go []     = True
      go (b:bs) = if b then go bs else False
  in go (toList t)

or :: Foldable t => t Bool -> Bool
or t =
  let go []     = False
      go (b:bs) = if b then True else go bs
  in go (toList t)

any :: Foldable t => (a -> Bool) -> t a -> Bool
any p t =
  let xs = toList t
      n  = abs (primListSpan xs)
  in if n /= 0 then
       let go i = if i == n then False else if p (primPackedAt xs i) then True else go (i + 1)
       in go 0
     else
       let go []     = False
           go (a:as) = if p a then True else go as
       in go xs

all :: Foldable t => (a -> Bool) -> t a -> Bool
all p t =
  let xs = toList t
      n  = abs (primListSpan xs)
  in if n /= 0 then
       let go i = if i == n then True else if p (primPackedAt xs i) then go (i + 1) else False
       in go 0
     else
       let go []     = True
           go (a:as) = if p a then go as else False
       in go xs

elemBy :: (a -> a -> Bool) -> a -> [a] -> Bool
elemBy eq x xs =
  let n = abs (primListSpan xs)
  in if n /= 0 then
       let go i = if i == n then False else if eq x (primPackedAt xs i) then True else go (i + 1)
       in go 0
     else
       let go []     = False
           go (a:as) = if eq x a then True else go as
       in go xs

listElem :: Eq a => a -> [a] -> Bool
listElem = elemBy (==)

notElem :: (Foldable t, Eq a) => a -> t a -> Bool
notElem x xs = not (elem x xs)

lookupBy :: (k -> k -> Bool) -> k -> [(k, v)] -> Maybe v
lookupBy _  _ []          = Nothing
lookupBy eq k ((a, v):xs) = if eq k a then Just v else lookupBy eq k xs

lookup :: Eq a => a -> [(a, b)] -> Maybe b
lookup = lookupBy (==)

-- =========================================================================
-- IO Primitives, Regions & Mutable Refs
-- =========================================================================

primPrintInt :: Int -> World -> ()
primPrintInt = _primitive "fast.printInt"

printInt :: Int -> IO ()
printInt n = IO (\w -> primPrintInt n w)

printFloat :: Float -> IO ()
printFloat = _primitive "fast.f32.print"

printDouble :: Double -> IO ()
printDouble = _primitive "fast.f64.print"

readFloat :: IO Float
readFloat = _primitive "fast.f32.read"

readDouble :: IO Double
readDouble = _primitive "fast.f64.read"

showFloat :: Float -> Str
showFloat = _primitive "fast.f32.show"

showDouble :: Double -> Str
showDouble = _primitive "fast.f64.show"

primReadInt :: World -> Int
primReadInt = _primitive "fast.readInt"

readInt :: IO Int
readInt = IO (\w -> primReadInt w)

primPutStr :: Int -> Str -> World -> ()
primPutStr = _primitive "fast.putStr"

primPutInt :: Int -> Int -> World -> ()
primPutInt = _primitive "fast.putInt"

primPutChar :: Int -> Char -> World -> ()
primPutChar = _primitive "fast.putChar"

primFlush :: World -> ()
primFlush = _primitive "fast.flush"

primOpenOut :: Str -> World -> Int
primOpenOut = _primitive "fast.openOut"

primClose :: Int -> World -> ()
primClose = _primitive "fast.close"

primFileExists :: Str -> World -> Bool
primFileExists = _primitive "fast.fileExists"

primReadFile :: Str -> World -> Str
primReadFile = _primitive "fast.readFile"

primArgCount :: World -> Int
primArgCount = _primitive "fast.argCount"

primArgAt :: Int -> World -> Str
primArgAt = _primitive "fast.argAt"

primEnvHas :: Str -> World -> Bool
primEnvHas = _primitive "fast.envHas"

primEnvGet :: Str -> World -> Str
primEnvGet = _primitive "fast.envGet"

primProcReset :: World -> ()
primProcReset = _primitive "fast.procReset"

primProcArg :: Str -> World -> ()
primProcArg = _primitive "fast.procArg"

primProcRun :: World -> Int
primProcRun = _primitive "fast.procRun"

primExit :: Int -> World -> a
primExit = _primitive "fast.exit"

panic :: Str -> a
panic = _primitive "fast.panic"

putInt :: Int -> IO ()
putInt n = IO (\w -> primPutInt 1 n w)

putStr :: PutStr s => s -> IO ()
putStr s = IO (\w -> primPutStr 1 (toStr s) w)

putStrLn :: PutStr s => s -> IO ()
putStrLn s = IO (\w -> let _ = primPutStr 1 (toStr s) w in primPutChar 1 '\n' w)

print :: Show a => a -> IO ()
print x = putStrLn (show x)

ePutStr :: PutStr s => s -> IO ()
ePutStr s = IO (\w -> primPutStr 2 (toStr s) w)

ePutStrLn :: PutStr s => s -> IO ()
ePutStrLn s = IO (\w -> let _ = primPutStr 2 (toStr s) w in primPutChar 2 '\n' w)

putChar :: Char -> IO ()
putChar c = IO (\w -> primPutChar 1 c w)

hPutStr :: PutStr s => Int -> s -> IO ()
hPutStr fd s = IO (\w -> primPutStr fd (toStr s) w)

hPutStrLn :: PutStr s => Int -> s -> IO ()
hPutStrLn fd s = IO (\w -> let _ = primPutStr fd (toStr s) w in primPutChar fd '\n' w)

hPutInt :: Int -> Int -> IO ()
hPutInt fd n = IO (\w -> primPutInt fd n w)

hClose :: Int -> IO ()
hClose fd = IO (\w -> primClose fd w)

openOut :: Str -> IO Int
openOut path = IO (\w -> primOpenOut path w)

fileExists :: Str -> IO Bool
fileExists path = IO (\w -> primFileExists path w)

readFile :: (PutStr p, IsString s) => p -> IO s
readFile path = IO (\w -> fromStrLit (primReadFile (toStr path) w))

writeFile :: (PutStr p, PutStr s) => p -> s -> IO ()
writeFile path content = do
  fd <- openOut (toStr path)
  hPutStr fd (toStr content)
  hClose fd

getArgs :: IO [Str]
getArgs = IO (\w ->
  let n = primArgCount w
      go i acc = if i < 1 then acc else go (i - 1) (primArgAt i w : acc)
  in go (n - 1) [])

getEnv :: Str -> IO (Maybe Str)
getEnv name = IO (\w ->
  if primEnvHas name w
  then Just (primEnvGet name w)
  else Nothing)

system :: [Str] -> IO Int
system args =
  IO (\w ->
    let _ = primProcReset w
    in let feed []     = ()
           feed (a:as) = let _ = primProcArg a w in feed as
       in let _ = feed args
          in primProcRun w)

exitWith :: Int -> IO a
exitWith code = IO (\w -> primExit code w)

primWithRegion :: Int -> (World -> a) -> World -> a
primWithRegion = _primitive "fast.withRegion"

withRegion :: Int -> IO a -> IO a
withRegion cap (IO f) = IO (\w -> primWithRegion cap f w)

primNewRef :: a -> World -> Ref a
primNewRef = _primitive "fast.newRef"

primReadRef :: Ref a -> World -> a
primReadRef = _primitive "fast.readRef"

primWriteRef :: Ref a -> a -> World -> ()
primWriteRef = _primitive "fast.writeRef"

newRef :: a -> IO (Ref a)
newRef x = IO (\w -> primNewRef x w)

readRef :: Ref a -> IO a
readRef r = IO (\w -> primReadRef r w)

writeRef :: Ref a -> a -> IO ()
writeRef r x = IO (\w -> primWriteRef r x w)

-- =========================================================================
-- Extended Handle I/O, Structured IOError, Errno & Raw FFI Memory Primitives
-- =========================================================================

primOpenMode :: Str -> Int -> World -> Int
primOpenMode = _primitive "fast.openMode"

primHFlush :: Int -> World -> ()
primHFlush = _primitive "fast.hFlush"

primHGetChar :: Int -> World -> Int
primHGetChar = _primitive "fast.hGetChar"

primHLookAhead :: Int -> World -> Int
primHLookAhead = _primitive "fast.hLookAhead"

primHGetLine :: Int -> World -> Str
primHGetLine = _primitive "fast.hGetLine"

primHGetContents :: Int -> World -> Str
primHGetContents = _primitive "fast.hGetContents"

primHIsEOF :: Int -> World -> Bool
primHIsEOF = _primitive "fast.hIsEOF"

primHSeek :: Int -> Int -> Int -> World -> Int
primHSeek = _primitive "fast.hSeek"

primHTell :: Int -> World -> Int
primHTell = _primitive "fast.hTell"

primHFileSize :: Int -> World -> Int
primHFileSize = _primitive "fast.hFileSize"

primHIsSeekable :: Int -> World -> Bool
primHIsSeekable = _primitive "fast.hIsSeekable"

primHIsOpen :: Int -> World -> Bool
primHIsOpen = _primitive "fast.hIsOpen"

primHIsReadable :: Int -> World -> Bool
primHIsReadable = _primitive "fast.hIsReadable"

primHIsWritable :: Int -> World -> Bool
primHIsWritable = _primitive "fast.hIsWritable"

primHSetBuf :: Int -> Int -> Int -> World -> ()
primHSetBuf = _primitive "fast.hSetBuf"

primHGetBuf :: Int -> World -> Int
primHGetBuf = _primitive "fast.hGetBuf"

primGetErrno :: World -> Int
primGetErrno = _primitive "fast.getErrno"

primSetErrno :: Int -> World -> ()
primSetErrno = _primitive "fast.setErrno"

primIoTryEnter :: World -> ()
primIoTryEnter = _primitive "fast.ioTryEnter"

primIoTryExit :: World -> ()
primIoTryExit = _primitive "fast.ioTryExit"

primIoHasErr :: World -> Bool
primIoHasErr = _primitive "fast.ioHasErr"

primIoClearErr :: World -> ()
primIoClearErr = _primitive "fast.ioClearErr"

primIoRaise :: Int -> Int -> Str -> Str -> Str -> World -> ()
primIoRaise = _primitive "fast.ioRaise"

primIoErrKind :: World -> Int
primIoErrKind = _primitive "fast.ioErrKind"

primIoErrHandle :: World -> Int
primIoErrHandle = _primitive "fast.ioErrHandle"

primIoErrLoc :: World -> Str
primIoErrLoc = _primitive "fast.ioErrLoc"

primIoErrMsg :: World -> Str
primIoErrMsg = _primitive "fast.ioErrMsg"

primIoErrFile :: World -> Str
primIoErrFile = _primitive "fast.ioErrFile"

primIoZero :: World -> a
primIoZero = _primitive "fast.ioZero"

primZeroVal :: () -> a
primZeroVal = _primitive "fast.zeroVal"

primRefToAddr :: Ref a -> Int
primRefToAddr = _primitive "fast.refToAddr"

primAddrToRef :: Int -> Ref a
primAddrToRef = _primitive "fast.addrToRef"

-- Raw FFI Memory Primitives
primPeekI8 :: Int -> World -> Int
primPeekI8 = _primitive "fast.peekI8"

primPeekI16 :: Int -> World -> Int
primPeekI16 = _primitive "fast.peekI16"

primPeekI32 :: Int -> World -> Int
primPeekI32 = _primitive "fast.peekI32"

primPeekI64 :: Int -> World -> Int
primPeekI64 = _primitive "fast.peekI64"

primPeekU8 :: Int -> World -> Int
primPeekU8 = _primitive "fast.peekU8"

primPeekU16 :: Int -> World -> Int
primPeekU16 = _primitive "fast.peekU16"

primPeekU32 :: Int -> World -> Int
primPeekU32 = _primitive "fast.peekU32"

primPeekF32 :: Int -> World -> Float
primPeekF32 = _primitive "fast.peekF32"

primPeekF64 :: Int -> World -> Double
primPeekF64 = _primitive "fast.peekF64"

primPokeI8 :: Int -> Int -> World -> ()
primPokeI8 = _primitive "fast.pokeI8"

primPokeI16 :: Int -> Int -> World -> ()
primPokeI16 = _primitive "fast.pokeI16"

primPokeI32 :: Int -> Int -> World -> ()
primPokeI32 = _primitive "fast.pokeI32"

primPokeI64 :: Int -> Int -> World -> ()
primPokeI64 = _primitive "fast.pokeI64"

primPokeF32 :: Int -> Float -> World -> ()
primPokeF32 = _primitive "fast.pokeF32"

primPokeF64 :: Int -> Double -> World -> ()
primPokeF64 = _primitive "fast.pokeF64"

primAllocaBytes :: Int -> World -> Int
primAllocaBytes = _primitive "fast.allocaBytes"

primCopyMem :: Int -> Int -> Int -> World -> ()
primCopyMem = _primitive "fast.copyMem"

primMoveMem :: Int -> Int -> Int -> World -> ()
primMoveMem = _primitive "fast.moveMem"

primFillMem :: Int -> Int -> Int -> World -> ()
primFillMem = _primitive "fast.fillMem"

primCstrLen :: Int -> World -> Int
primCstrLen = _primitive "fast.cstrLen"

data IOErrorType
  = UserErrorType
  | DoesNotExistType
  | AlreadyExistsType
  | AlreadyInUseType
  | FullErrorType
  | EOFErrorType
  | IllegalOperationType
  | PermissionErrorType
  deriving (Eq, Ord, Enum, Bounded, Show)

data IOError = IOError IOErrorType Str Str (Maybe Int) (Maybe Str)
  deriving (Eq)

instance Show IOError where
  showsPrec _ (IOError _ loc msg _ mfile) =
    let locP = if strNull loc then id else showString (strToChars loc) . showString ": "
        fileP = case mfile of { Just f | not (strNull f) -> showString (strToChars f) . showString ": "; _ -> id }
    in locP . fileP . showString (strToChars msg)

userError :: String -> IOError
userError s = IOError UserErrorType "user error" (strFromChars s) Nothing Nothing

ioError :: IOError -> IO a
ioError (IOError ty loc msg mh mf) = IO (\w ->
  let k = fromEnum ty
      h = case mh of { Just fd -> fd; Nothing -> -1 }
      f = case mf of { Just fp -> fp; Nothing -> "" }
      _ = primIoRaise k h loc msg f w
  in primIoZero w)

readPendingIOError :: World -> IOError
readPendingIOError w =
  let ty = toEnum (primIoErrKind w)
      h  = primIoErrHandle w
      mh = if h < 0 then Nothing else Just h
      loc = primIoErrLoc w
      msg = primIoErrMsg w
      f   = primIoErrFile w
      mf  = if strNull f then Nothing else Just f
  in IOError ty loc msg mh mf

catchIOError :: IO a -> (IOError -> IO a) -> IO a
catchIOError (IO act) handler = IO (\w ->
  let _ = primIoTryEnter w
      res = act w
      _ = primIoTryExit w
  in if primIoHasErr w then
       let err = readPendingIOError w
           _ = primIoClearErr w
       in unIO (handler err) w
     else res)

tryIOError :: IO a -> IO (Either IOError a)
tryIOError act = catchIOError (fmap Right act) (\e -> return (Left e))
