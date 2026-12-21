-- Mix two equal-length signed PCM16LE streams. The caller supplies
-- matching sample rates and channel layouts. Redirect stdout to a new file.
module Main where
import qualified Data.Media.Buffer as B
import System.FileView (readFileView)

block :: Int
block = 65536

emit :: B.Buffer -> Str -> Str -> Int -> Effect [State,Console,FileSystem] ()
emit dst a b offset = do
  let slice src = B.Bytes (strSlice src offset (B.size dst))
  ok <- B.mixPCM16 dst (slice a) (slice b)
  if ok then B.writeTo 1 dst else panic "unaligned PCM16"

-- Only logarithmic call depth. Keep the same destination across leaves.
stream :: B.Buffer -> Str -> Str -> Int -> Int -> Effect [State,Console,FileSystem] ()
stream dst a b start count =
  if count == 0 then return ()
  else if count == 1 then withRegion 1024 (emit dst a b start)
  else let left = quot count 2
       in stream dst a b start left >> stream dst a b (start+left*block) (count-left)

mix :: Str -> Str -> Effect [State,Console,FileSystem] ()
mix a b =
  let n = strLen a
      tailSize = rem n block
  in if n /= strLen b || rem n 2 /= 0 then panic "expected equal, even byte counts"
     else do
       if n < block then return ()
       else B.withBuffer 131072 block (\dst -> stream dst a b 0 (quot n block))
       if tailSize == 0 then return ()
       else B.withBuffer 131072 tailSize (\dst -> emit dst a b (n-tailSize))

main :: Effect [Environment,State,Console,FileSystem] ()
main = withRegion 16777216 $ do
  args <- getArgs
  case args of
    [first,second] -> do
      a <- readFileView first
      b <- readFileView second
      case (a,b) of
        (Just x,Just y) -> mix x y
        _ -> panic "cannot read PCM16 inputs"
    _ -> panic "usage: mix a.pcm b.pcm > new.pcm"
