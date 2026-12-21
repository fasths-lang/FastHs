module TraceTest where
import qualified System.Trace as T
import qualified System.Clock as C

foreign import ccall "usleep" pause :: Int -> IO Int

must (Just x) = x
must Nothing = error "context"
ok True = return ()
ok False = exitWith 1

main :: IO ()
main = withRegion 8388608 $ do
  args <- getArgs
  let fd = foldl (\n c -> n*10+ord c-48) 0 (strToChars (head args))
      parent = must (T.context "00112233445566778899aabbccddeeff" "1234567812345678")
      child = must (T.child parent "0123456789abcdef")
      other = must (T.context "ffffffffffffffffffffffffffffffff" "abcdabcdabcdabcd")
  ok (case T.context "Authorization: fake" "query" of Nothing -> True; _ -> False)
  c <- C.virtualClock 20 1000
  s <- T.begin c child T.Query
  _ <- C.setWall c 12
  _ <- C.advance c 7
  r <- T.open fd 1
  let sink = case r of Right x -> x; _ -> error "open"
  first <- T.emit sink c s T.Success
  full <- T.emit sink c s T.Success
  lost <- T.losses sink
  ok (first == 0 && full == -11 && lost == 1)
  let wait = IO (\token ->
        let go n w = case unIO (T.collect sink) w of
              Nothing -> if n == 0 then -99 else let _ = unIO (pause 1000) w in go (n-1) w
              Just status -> status
        in go 300 token)
  rc <- wait
  if length args > 1 then ok (rc < 0 && rc /= -99) else do
    ok (rc == 0)
    span <- T.begin c other T.Commit
    _ <- T.emit sink c span T.Rejected
    done <- wait
    ok (done == 0)
  left <- T.close sink
  ok (left == 0)
