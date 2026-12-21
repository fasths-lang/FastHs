module Main where
import Foreign.Ptr
import Foreign.Marshal.Alloc
newtype Alias = Alias (Ptr Int)
data Pair = Pair Int Alias

main :: IO ()
main = do
  pair <- withRegion 64 $ do
    p <- mallocBytes 8
    return (Pair 7 (Alias p))
  case pair of
    Pair n (Alias p) -> printInt (n + ptrToAddr p)
