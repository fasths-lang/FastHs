module HktMonadTest where
import Control.Monad

-- Higher-kinded data type
data Compose f g a = Compose (f (g a)) deriving (Eq, Show)

instance (Functor f, Functor g) => Functor (Compose f g) where
  fmap h (Compose fga) = Compose (fmap (fmap h) fga)

-- Nominal function-wrapping newtypes (zero runtime closures!)
newtype Reader r a = Reader (r -> a)

runReader :: Reader r a -> r -> a
runReader (Reader f) r = f r

ask :: Reader r r
ask = Reader id

instance Functor (Reader r) where
  fmap f (Reader g) = Reader (\r -> f (g r))

instance Applicative (Reader r) where
  pure x = Reader (\_ -> x)
  liftA2 f (Reader g) (Reader h) = Reader (\r -> f (g r) (h r))
  Reader gf <*> Reader ga = Reader (\r -> gf r (ga r))

instance Monad (Reader r) where
  Reader g >>= k = Reader (\r -> runReader (k (g r)) r)

newtype State s a = State (s -> (a, s))

runState :: State s a -> s -> (a, s)
runState (State f) s = f s

get :: State s s
get = State (\s -> (s, s))

put :: s -> State s ()
put s = State (\_ -> ((), s))

modify :: (s -> s) -> State s ()
modify f = State (\s -> ((), f s))

instance Functor (State s) where
  fmap f (State g) = State (\s -> let (a, s') = g s in (f a, s'))

instance Applicative (State s) where
  pure x = State (\s -> (x, s))
  liftA2 f (State g) (State h) = State (\s ->
    let (a, s1) = g s
        (b, s2) = h s1
    in (f a b, s2))
  State gf <*> State ga = State (\s ->
    let (f, s1) = gf s
        (a, s2) = ga s1
    in (f a, s2))

instance Monad (State s) where
  State g >>= k = State (\s -> let (a, s1) = g s in runState (k a) s1)

-- Multi-parameter type classes + flexible contexts & instances
class Convert a b where
  convert :: a -> b

instance Convert Int Str where
  convert = showInt

instance Convert Bool Int where
  convert True  = 1
  convert False = 0

instance Convert a b => Convert [a] [b] where
  convert = map convert

instance Convert (Maybe Int) Str where
  convert Nothing  = "none"
  convert (Just n) = strAppend "some:" (showInt n)

convertVia :: (Convert a b, Convert b c) => (b -> b) -> a -> c
convertVia tag x = convert (tag (convert x))

-- Generic do-notation over Maybe, Either, [], State, Reader
safeDiv :: Int -> Int -> Maybe Int
safeDiv _ 0 = Nothing
safeDiv a b = Just (quot a b)

maybeDo :: Int -> Int -> Maybe Int
maybeDo a b = do
  x <- safeDiv a b
  y <- safeDiv 100 x
  return (x + y)

maybeRefutable :: Maybe (Maybe Int) -> Maybe Int
maybeRefutable m = do
  Just x <- m
  return (x * 2)

listDo :: [Int]
listDo = do
  x <- [1, 2, 3]
  y <- [10, 20]
  return (x + y)

listRefutable :: [Maybe Int] -> [Int]
listRefutable ms = do
  Just x <- ms
  return (x * 10)

eitherDo :: Int -> Either Str Int
eitherDo n = do
  x <- if n > 0 then Right n else Left "non-positive"
  y <- if x < 10 then Right (x * 3) else Left "too large"
  return (x + y)

stateProg :: State Int Int
stateProg = do
  a <- get
  modify (+ 5)
  b <- get
  put (b * 2)
  c <- get
  return (a + b + c)

readerProg :: Reader Int Int
readerProg = (+) <$> ((* 2) <$> ask) <*> ((+ 3) <$> ask)

main :: IO ()
main = withRegion (1024 * 1024) $ do
  -- HKT Compose
  let c1 = Compose (Just [1, 2, 3])
  print (fmap (+ 10) c1)
  -- Functor / Applicative / Monad on Maybe, Either, [], (->), (,)
  print (liftA2 (+) (Just 3) (Just 4))
  print (Just 1 *> Just 2, Just 1 <* Just 2)
  print (maybeDo 20 4, maybeDo 20 0)
  print (maybeRefutable (Just (Just 7)), maybeRefutable (Just Nothing))
  print listDo
  print (listRefutable [Just 1, Nothing, Just 3])
  print (eitherDo 4, eitherDo 0, eitherDo 20)
  print (fmap (+ 1) ("tag", 41))
  print (((+) <$> (* 3) <*> (+ 1)) (10 :: Int))
  -- State & Reader nominal newtype monads + Applicative (<*>)
  print (runState stateProg 3)
  print (runReader readerProg 10)
  -- IO Applicative (<*>)
  ioSum <- pure (+) <*> pure (15 :: Int) <*> pure 27
  print ioSum
  -- Control.Monad combinators
  print (join (Just (Just (9 :: Int))), join (Just (Nothing :: Maybe Int)))
  print (filterM (\x -> [True, False]) [1, 2 :: Int])
  print (foldM (\acc x -> if x == 0 then Nothing else Just (acc + quot 12 x)) 0 [1, 2, 3 :: Int])
  print (replicateM 3 (State (\s -> (s, s + 1))) `runState` 10)
  print ((safeDiv 100 >=> safeDiv 50) 2)
  -- MPTC + flexible instances
  putStrLn (convert (42 :: Int) :: Str)
  print (convert [True, False, True] :: [Int])
  putStrLn (convertVia (id :: Int -> Int) True :: Str)
  putStrLn (convert (Just (7 :: Int)) :: Str)
  putStrLn (convert (Nothing :: Maybe Int) :: Str)
