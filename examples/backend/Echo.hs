-- One-byte request/response on inherited, already connected TCP sockets.
-- Clients wait for each reply. Slow writers fail explicitly in this example.
module Echo where

import qualified Network.Reactor as R
import Foreign.Marshal.Alloc (mallocBytes)
import Foreign.Ptr (ptrToAddr)

foreign import ccall "fhs_socket_io" transfer :: Int -> Int -> Int -> Int -> IO Int

must (Right v) = return v
must (Left e) = printInt e >> exitWith 1

register loop args = IO (\world ->
  let go [] _ = ()
      go (arg:rest) w =
        let fd = foldl (\n c -> n * 10 + ord c - 48) 0 (strToChars arg)
            _ = unIO (R.watch loop fd R.Readable >>= must) w
        in go rest w
  in go args world)

turn loop buf = do
  event <- R.next loop 5000 >>= must
  case event of
    R.Ready ticket _ _ _ -> do
      fd <- R.descriptor loop ticket
      n <- transfer fd 0 buf 1
      if n == 0 then do
        rc <- R.remove loop ticket
        if rc == 0 then return 1 else exitWith 2
      else if n == -11 then return 0 else if n /= 1 then exitWith 3 else do
        sent <- transfer fd 1 buf 1
        if sent == 1 then return 0 else exitWith 4
    _ -> exitWith 5

-- Amortize region entry over a bounded batch. At most one byte is
-- consumed per readiness event, even for a continuously readable socket.
batch loop ptr active =
  IO (\world ->
    let step remaining n w =
          if remaining == 0 || n == 0 then n else
          let done = unIO (turn loop (ptrToAddr ptr)) w
          in step (remaining-1) (n-done) w
    in step 64 active world)

main :: IO ()
main = withRegion 1048576 $ do
  args <- getArgs
  loop <- R.open (length args) >>= must
  register loop args
  ptr <- mallocBytes 1
  IO (\token ->
    let run n world =
          if n == 0 then ()
          else let active = unIO (withRegion 65536 (batch loop ptr n)) world
               in run active world
    in run (length args) token)
  _ <- R.close loop
  return ()
