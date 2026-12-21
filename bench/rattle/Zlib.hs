-- Binary stream driver for the existing RFC 1950 implementation.
module Main where
import qualified Codec.Compression.Zlib as Z
import Data.Word (Word8)
import qualified System.IO as IO
import qualified Data.Vector as V

bytes :: Str -> [Word8]
bytes s = V.toList (V.generate (strLen s) (\i -> fromIntegral (ord (strAt s i))))

emit :: [Word8] -> IO ()
emit xs =
  let v = V.fromList xs
      n = V.length v
      go i b = if i == n then b
               else go (i+1) (primStrPoke b i (chr (fromIntegral (v V.! i))))
  in if n == 0 then return () else putStr (go 0 (primStrAlloc n))

main :: IO ()
main = withRegion 536870912 $ do
  args <- getArgs
  s <- IO.hGetContentsStr IO.stdin
  if strEq (head args) "compress" then emit (Z.compressZlib (bytes s))
  else case Z.decompressZlib (bytes s) of
    Right raw -> emit raw
    Left msg -> panic (strFromChars msg)
