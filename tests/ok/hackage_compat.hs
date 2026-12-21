{-# LANGUAGE CPP #-}
module HackageCompatTest where
import Prelude hiding (concat)
import qualified Control.Applicative as A
import Control.Monad (MonadPlus(..), guard)
import qualified Control.Monad.Fail as Fail
import Control.Monad.IO.Class (MonadIO(..))
import Data.Bifunctor (bimap, first, second)
import qualified Data.ByteString.Char8 as BS
import Data.Data (Data)
import qualified Data.Foldable as F
import Data.Functor.Classes (Eq1(..), Show1(..), eq1, showsPrec1)
import Data.Functor.Contravariant (Contravariant(..), Predicate(..))
import Data.Functor.Identity (Identity(..))
import Data.List.NonEmpty (NonEmpty(..))
import qualified Data.Monoid as Mon
import qualified Data.Semigroup as Semi
import Data.String (IsString(..))
import qualified Data.Text as T
import qualified Data.Traversable as Trav
import Data.Typeable (Typeable)
import qualified Text.Read as R

#define VER_NUM 42
#if MIN_VERSION_base(4,13,0) && defined(VER_NUM)
#define BASE_OK 1
#else
#define BASE_OK 0
#endif

-- Functional dependency stream class
class Monad m => MiniStream s m t | s -> t where
  muncons :: s -> m (Maybe (t, s))

instance Monad m => MiniStream [tok] m tok where
  muncons []     = return Nothing
  muncons (t:ts) = return (Just (t, ts))

-- Type equality constraint + IsString
newtype BoxStr a = BoxStr { unBoxStr :: [a] } deriving (Eq, Ord, Show)

instance a ~ Char => IsString (BoxStr a) where
  fromString = BoxStr

-- Rank-2 CPS newtype (ParsecT pattern) + marker deriving
newtype CPS s m a = CPS
  { unCPS :: forall b . s -> (a -> s -> m b) -> (String -> m b) -> m b }
  deriving (Typeable)

data Tag = Tag Int deriving (Eq, Ord, Show, Data, Typeable)

instance Functor (CPS s m) where
  fmap f p = CPS (\s ok err -> unCPS p s (\a s' -> ok (f a) s') err)

instance Applicative (CPS s m) where
  pure x = CPS (\s ok _ -> ok x s)
  pf <*> pa = CPS (\s ok err -> unCPS pf s (\f s1 -> unCPS pa s1 (\a s2 -> ok (f a) s2) err) err)

instance Monad (CPS s m) where
  p >>= k = CPS (\s ok err -> unCPS p s (\a s1 -> unCPS (k a) s1 ok err) err)

instance Fail.MonadFail (CPS s m) where
  fail msg = CPS (\_ _ err -> err msg)

runCPS :: Monad m => CPS s m a -> s -> m (Either String (a, s))
runCPS p s0 = unCPS p s0 (\a s1 -> return (Right (a, s1))) (\e -> return (Left e))

satisfyC :: MiniStream s m Char => (Char -> Bool) -> CPS s m Char
satisfyC predC = CPS (\s ok err -> do
  r <- muncons s
  case r of
    Nothing -> err "eof"
    Just (c, rest) -> if predC c then ok c rest else err "unexpected")

manyC :: MiniStream s m Char => CPS s m a -> CPS s m [a]
manyC p = go []
  where
    go acc = CPS (\s ok _ ->
      unCPS p s (\a s' -> unCPS (go (a : acc)) s' ok (\_ -> ok (reverse acc) s))
                (\_ -> ok (reverse acc) s))

-- Static nullary constructor of function-bearing ADT
useOptFn :: Maybe (Int -> Int) -> Int -> Int
useOptFn Nothing x = x + 1
useOptFn (Just f) x = f x

-- ReadPrec custom instance
newtype WrapInt = WrapInt Int deriving (Eq, Show)

instance Read WrapInt where
  readPrec = R.parens $ R.prec 10 $ do
    R.Ident "WrapInt" <- R.lexP
    n <- R.readPrec
    return (WrapInt n)

main :: IO ()
main = withRegion (16 * 1024 * 1024) $ do
  print (VER_NUM :: Int, BASE_OK :: Int)
  print (unBoxStr ("ok" :: BoxStr Char))
  print (unBoxStr "infer")
  print (Tag 7 == Tag 7)
  print (useOptFn Nothing 41)
  print (F.foldMap Mon.Sum [1, 2, 3, 4 :: Int])
  print (Trav.traverse (\x -> if x > 0 then Just (x * 2) else Nothing) [1, 2, 3 :: Int])
  print (Semi.sconcat (Mon.Sum (1 :: Int) :| [Mon.Sum 2, Mon.Sum 3]))
  print (bimap (+ 1) (* 2) (10 :: Int, 20 :: Int), first not (True, 5 :: Int), second (+ 1) (Right 9 :: Either Int Int))
  print (eq1 (Identity (3 :: Int)) (Identity 3), showsPrec1 0 (Identity (3 :: Int)) "")
  print (getPredicate (contramap length (Predicate (> 2))) ("abc" :: String))
  print (read "WrapInt 99" :: WrapInt, read "(WrapInt 7)" :: WrapInt)
  let r1 = runIdentity (runCPS (manyC (satisfyC (\c -> c >= 'a' && c <= 'z'))) ("abc123" :: String))
  print r1
  print (BS.uncons (BS.pack "xy"), T.uncons (T.pack "ab"))
  liftIO (putStrLn "done")
