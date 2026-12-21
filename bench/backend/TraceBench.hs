module TraceBench where
import qualified System.Trace as T
import qualified System.Clock as C
import qualified System.Time as Time

-- The clock read and checksum are performed in both branches.
sample ctx enabled = do
  stamp <- Time.getMonotonicNs
  if not enabled then return (andI stamp 1) else do
    span <- T.begin C.realClock ctx T.Dispatch
    rendered <- T.finish C.realClock span T.Success
    case rendered of
      Just bytes -> return (andI stamp 1 + strLen bytes)
      Nothing -> exitWith 2

main :: IO ()
main = withRegion 1048576 $ do
  args <- getArgs
  let ctx = case T.context "00112233445566778899aabbccddeeff" "1234567812345678" of
        Just c -> c
        _ -> error "trace"
      enabled = head args == "on"
  start <- Time.getMonotonicNs
  checksum <- IO (\token ->
    let go n sum w =
          if n == 0 then sum
          else let x = unIO (withRegion 8192 (sample ctx enabled)) w
               in go (n-1) (sum+x) w
    in go 100000 0 token)
  end <- Time.getMonotonicNs
  if (checksum > 100000) /= enabled then exitWith 3 else putStrLn (show (end-start))
