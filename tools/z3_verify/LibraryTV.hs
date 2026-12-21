module LibraryTV where
import FastPrelude
import Control.Applicative (liftA, liftA3)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.State (runStateT)
import qualified Data.DList as DL
import qualified Data.Traversable as T
import Foreign.Marshal.Utils (withMany)
import Data.Bits
import Data.Int (Int8, Int16, Int32, Int64)
import Data.Wide (int128, int128Words)
import Debug.Trace (traceShowId)
import Data.Aeson ((.!=), parseMaybe)
import System.FilePath (isPathSeparator)
import Foreign.Ptr (addrToPtr, ptrToAddr)
import Foreign.StablePtr (castStablePtrToPtr, castPtrToStablePtr)
import qualified Foreign.C.String as C
import qualified System.IO as S
import qualified System.IO.Error as E
import Data.Functor.Contravariant
import qualified Text.Read as R

import qualified Control.Monad.Fix as F
import qualified Control.Monad.Zip as Z
import qualified Control.Monad.Error.Class as ME
import Control.Monad.Trans.Except (runExcept)
import qualified Data.Bitraversable as B
import Data.Functor.Classes (eq1)
import Foreign.C.Types (CInt(..))
import Foreign.Marshal.Error (throwIfNeg)
import qualified Data.Text.IO as TIO
import qualified Data.Text.Lazy.IO as LIO
import qualified Data.Text as Txt
import qualified Data.Text.Lazy as L
import qualified Data.ByteString.Lazy.Char8 as BS
import qualified System.Environment as Env

mod8 :: Int -> Bool
mod8 x = fromEnum (mod (toEnum x :: Int8) (toEnum (-1))) == 0

mod16 :: Int -> Bool
mod16 x = fromEnum (mod (toEnum x :: Int16) (toEnum (-1))) == 0

mod32 :: Int -> Bool
mod32 x = fromEnum (mod (toEnum x :: Int32) (toEnum (-1))) == 0

mod64 :: Int -> Bool
mod64 x = fromEnum (mod (toEnum x :: Int64) (toEnum (-1))) == 0

mod128 :: Int -> Int -> Bool
mod128 h l = int128Words (mod (int128 h l) (int128 (-1) (-1))) == (0, 0)

cInt :: Int -> Int
cInt n = fromEnum (toEnum n :: CInt)

negative :: Int -> IO Int
negative x = throwIfNeg (\_ -> []) (return x)

badFix :: Int -> Int
badFix n = case F.mfix (\x -> Just (n + x)) of
  Nothing -> 1
  Just v -> v

zipM :: Bool -> Bool -> Int -> Int -> Int
zipM a b x y =
  case Z.mzipWith (-) (if a then Just x else Nothing) (if b then Just y else Nothing) of
    Nothing -> 17
    Just v -> v

catchM :: Bool -> Int -> Int
catchM b x =
  case runExcept (ME.catchError (if b then ME.throwError x else return 42) (\v -> return (v - 3))) of
    Left _ -> 0
    Right v -> v

biTrav :: Int -> Int -> Int
biTrav a b = case B.bitraverse (\x -> Just (x + 2)) (\y -> Just (y * 3)) (a,b) of
  Nothing -> 0
  Just (x,y) -> x - y

eqMaybe :: Int -> Int -> Bool
eqMaybe a b = eq1 (Just a) (Just b)

lazyText :: Int -> Int
lazyText n = case L.uncons (L.LazyText "x" 0 n) of
  Nothing -> -1
  Just (_, t) -> L.length t

lazyBS :: Int -> Int
lazyBS n = case BS.uncons (BS.LazyByteString "x" 0 n) of
  Nothing -> -1
  Just (_, t) -> BS.length t

textOut :: Int -> IO ()
textOut n = TIO.putStr (Txt.Text "abcd" 1 n)

lazyOut :: Int -> IO ()
lazyOut n = LIO.putStr (L.LazyText "abcd" 1 n)

prog :: IO String
prog = Env.getProgName

rot :: Int -> Int -> Int
rot = rotate

unwrap :: Int -> IO Int
unwrap n = liftIO (return n)

liftState :: Int -> Int -> Int
liftState n s = case runStateT (Control.Monad.Trans.Class.lift (Just n)) s of
  Just (a, b) -> a - b
  Nothing -> 42

path :: Char -> Bool
path c = isPathSeparator c

stable :: Int -> Int
stable n = ptrToAddr (castStablePtrToPtr (castPtrToStablePtr (addrToPtr n)))

charOk :: Char -> IO Bool
charOk = C.charIsRepresentable

traced :: Int -> Int
traced = traceShowId

stdHandle :: Bool -> Int
stdHandle b = if b then S.stdout else S.stderr

errType :: Bool -> Bool
errType b = E.isEOFErrorType (if b then E.eofErrorType else E.userErrorType)

fallback :: Bool -> Int -> Int -> Int
fallback b n d =
  case parseMaybe (\_ -> pure (if b then Just n else Nothing) .!= d) () of
    Nothing -> 0
    Just x -> x

contra :: Int -> Bool
contra x =
  let p = Predicate (> 5)
  in getPredicate (contramap (+ 3) (contramap (* 2) p)) x

app :: Bool -> Bool -> Bool -> Int -> Int -> Int -> Int
app pa pb pc a b c =
  let pick yes x = if yes then Just x else Nothing
      f x y z = x * 17 - y * 7 + z
  in case liftA3 f (liftA (+ 1) (pick pa a)) (pick pb b) (pick pc c) of
    Nothing -> -1
    Just v -> v

accL :: Int -> Int -> Int -> Bool
accL s a b =
  let (r, xs) = T.mapAccumL (\v x -> (v * 3 + x, v - x)) s [a, b]
  in case xs of
    [p, q] -> r == (s * 3 + a) * 3 + b && p == s - a && q == s * 3 + a - b
    _ -> False

accR :: Int -> Int -> Int -> Bool
accR s a b =
  let (r, xs) = T.mapAccumR (\v x -> (v * 3 + x, v - x)) s [a, b]
  in case xs of
    [p, q] -> r == (s * 3 + b) * 3 + a && q == s - b && p == s * 3 + b - a
    _ -> False

dlist :: Int -> Int -> Int -> Bool
dlist a b s =
  let ds = DL.fromList [a, b] >>= (\x -> DL.fromList [x, x + 1])
  in case DL.apply ds [s] of
    [i, j, k, l, m] -> i == a && j == a + 1 && k == b && l == b + 1 && m == s
    _ -> False

many :: Int -> Int -> Int -> Bool
many a b c =
  let wrap x k = k (x + 1)
  in case withMany wrap [a, b, c] id of
    [p, q, r] -> p == a + 1 && q == b + 1 && r == c + 1
    _ -> False

readLift :: Int -> Int
readLift n =
  case readPrec_to_S (R.lift (\s -> [(n, s)])) 0 [] of
    [(a, [])] -> a
    _ -> 0

main :: IO ()
main = withRegion 262144 $ do
  n <- readInt
  m <- unwrap n
  b <- charOk (chr n)
  printInt (if b && errType b && path (chr n) && contra n then 1 else 0)
  printInt (rot n m + stable m + traced m + stdHandle b + liftState n m + fallback b n m)
  printInt (app b b b n m n + readLift n)
  print (mod8 n && mod16 n && mod32 n && mod64 n && mod128 n m)
  printInt (cInt n + zipM b b n m + catchM b n + biTrav n m)
  printInt (lazyText n + lazyBS m)
  print (eqMaybe n m)
  textOut n
  lazyOut n
  p <- prog
  print p
  u <- negative n
  if u == 42 then printInt (badFix n) else printInt u
  print (accL n m n && accR n m n && dlist n m n && many n m n)
