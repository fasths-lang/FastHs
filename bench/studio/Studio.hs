module Main where
import Numeric.AutoDiff
import qualified Data.Media as D
import Graphics.ThreeD
import System.Time (getMonotonicNs)

get :: Maybe a -> a
get (Just x) = x
get _ = panic "invalid input"

ad :: Int -> Int -> Int -> Double
ad task n method =
  let run f =
        if method == 0 then sumDerivatives (\x -> x/(constant 1+x*x)) f n
        else if method == 1 then sumDerivativesFast (\x -> x/(constant 1+x*x)) f n
        else if method == 2 then sumQuotientDerivatives (\x -> (x,constant 1+x*x)) f n
        else if method == 3 then sumDerivatives (\x -> divideDirect x (constant 1+x*x)) f n
        else sumDerivativesFast (\x -> divideDirect x (constant 1+x*x)) f n
  in if task == 0 then run (\i -> 0.25+fromIntegral (andI i 1023)/2048)
     else run (\i -> 0.25+fromIntegral i/8388608)

onceAD :: Int -> Int -> Int -> IO ()
onceAD task n method = do
  t <- getMonotonicNs
  let out = ad task n method
  u <- getMonotonicNs
  printInt (u-t)
  printDouble out

checksum :: Str -> Int
checksum buf =
  let go i s = if i == strLen buf then s
               else go (i+1) (s+(1+andI i 255)*ord (strAt buf i))
  in go 0 0

input :: Int -> Int -> Str
input n seed =
  let go i b = if i == n then b else
        go (i+1) (primStrPoke b i (chr (andI (i*37+shrI i 4+seed) 255)))
  in go 0 (primStrAlloc n)

onceMedia :: Int -> Str -> Str -> IO ()
onceMedia task a b = withRegion 67108864 $ do
  t <- getMonotonicNs
  let out = get (if task == 2 then D.premultiplyRGBA a
                 else if task == 3 then D.overRGBA a b
                 else if task == 4 then D.mixPCM16 a b
                 else D.affineXYZ a b)
  u <- getMonotonicNs
  printInt (u-t)
  printInt (checksum out)

main :: IO ()
-- Leave room for both raw and premultiplied 32 MiB inputs and metadata.
main = withRegion (192 * 1024 * 1024) $ do
  task <- readInt
  n <- readInt
  method <- readInt
  if task < 0 || task > 5 || n <= 0 || n > 8388608 || (task == 5 && n > 2000000)
    then panic "extent"
    else if task < 2 then onceAD task n method >> onceAD task n method
    else do
      let pointAt i = V (fromIntegral (andI (7*i) 255)) (fromIntegral (andI (3*i) 511))
                        (fromIntegral (andI (11*i) 127))
          m = Affine (V 0.75 0.25 0.5) (V (-0.5) 1 0.125) (V 0.25 0.125 1.25) (V 2 4 (-1))
          dataAt seed = if task == 3 then get (D.premultiplyRGBA (input (4*n) seed))
                        else input ((if task == 4 then 2 else 4)*n) seed
          a = if task == 5 then packedXYZ (cloud n pointAt) else dataAt 29
          b = if task == 5 then matrixBytes m else if task == 2 then "" else dataAt 171
      onceMedia task a b
      onceMedia task a b
