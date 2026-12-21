module Main where
import qualified Data.Media.Buffer as B
import qualified Data.Media as D
import Graphics.ThreeD
import System.Time (getMonotonicNs)

get :: Maybe a -> a
get (Just x) = x
get _ = panic "invalid input"

input :: Int -> Int -> Str
input n seed =
  let go i b = if i == n then b else
        go (i+1) (primStrPoke b i (chr (andI (i*37+shrI i 4+seed) 255)))
  in go 0 (primStrAlloc n)

frame :: Int -> B.Buffer -> B.Source -> B.Source -> Str -> IO ()
frame task dst x y matrix = do
  t <- getMonotonicNs
  ok <- if task == 2 then B.premultiply dst x
        else if task == 3 then B.over dst x y
        else if task == 4 then B.mixPCM16 dst x y
        else if task == 6 then B.overStraight dst x y
        else if task == 7 then do
          done <- B.premultiply dst x
          if done then B.over dst (B.Current dst) y else return False
        else B.affineXYZ dst x matrix
  u <- getMonotonicNs
  if not ok then panic "buffer" else do
    total <- B.foldBytes (\s i k -> s+(1+andI i 255)*k) 0 dst
    printInt (u-t)
    printInt total

main :: IO ()
-- At 2^23 pixels there can be two raw inputs, two premultiplied
-- inputs and an aligned destination, each with up to 32 MiB of data.
main = withRegion (192 * 1024 * 1024) $ do
  task <- readInt
  n <- readInt
  method <- readInt
  if task < 2 || task > 7 || n <= 0 || n > 8388608 || (task == 5 && n > 2000000)
    then panic "extent"
    else do
      let pointAt i = V (fromIntegral (andI (7*i) 255)) (fromIntegral (andI (3*i) 511))
                        (fromIntegral (andI (11*i) 127))
          m = Affine (V 0.75 0.25 0.5) (V (-0.5) 1 0.125) (V 0.25 0.125 1.25) (V 2 4 (-1))
          dataAt seed = if task == 3 || (task >= 6 && seed == 171)
                        then get (D.premultiplyRGBA (input (4*n) seed))
                        else input ((if task == 4 then 2 else 4)*n) seed
          a = if task == 5 then packedXYZ (cloud n pointAt) else dataAt 29
          b = if task == 5 then matrixBytes m else if task == 2 then "" else dataAt 171
          x = B.Bytes a
          y = B.Bytes b
      t <- getMonotonicNs
      dst <- B.new (strLen a)
      u <- getMonotonicNs
      printInt (u-t)
      withRegion 8192 (mapM_ (\_ -> frame task dst x y b) [1..13])
