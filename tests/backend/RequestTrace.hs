module RequestTrace where
import qualified System.Clock as C
import qualified System.Trace as T
import qualified Control.Concurrent.Scope as S
import qualified Database.PostgreSQL.Pool as P

foreign import ccall "usleep" pause :: Int -> IO Int
must (Right v) = return v
must (Left _) = exitWith 1
need (Just v) = return v
need Nothing = exitWith 2
ok True = return ()
ok False = exitWith 3

budget = 3000000000

-- Poll the connection outside the task. The scope owns only bounded steps.
wait db result =
  IO (\w ->
    let go r world = if r /= P.Waiting then r
          else let _ = unIO (pause 100) world
               in go (unIO (P.poll db) world) world
    in go result w)

begin ctx ident phase = do
  child <- need (T.child ctx ident)
  T.begin C.realClock child phase

send sink span = do
  rc <- T.emit sink C.realClock span T.Success
  ok (rc == 0)

start sink pool scope ctx = do
  dispatched <- begin ctx "0000000000000001" T.Dispatch
  task <- S.spawn scope budget >>= need
  send sink dispatched
  acquiring <- begin ctx "0000000000000002" T.Acquire
  db <- P.checkout pool maxBound >>= must
  send sink acquiring
  first <- P.start db "BEGIN" [] budget >>= wait db
  ok (first == P.Rows 0)
  reading <- begin ctx "0000000000000003" T.Query
  r <- S.resume task False (do
    pending <- P.start db "select $1::text" ["Authorization: private-value"] budget
    ok (pending == P.Waiting)
    return (S.Wait False))
  ok (r == S.Pending)
  return (task,db,reading,ctx)

complete sink (task,db,reading,ctx) = do
  r <- wait db P.Waiting
  ok (r == P.Rows 1)
  send sink reading
  committing <- begin ctx "0000000000000004" T.Commit
  committed <- P.commit db budget >>= wait db
  ok (committed == P.Rows 0)
  send sink committing
  done <- S.resume task False (return (S.Done 1))
  ok (done == S.Completed 1)

main :: IO ()
main = withRegion 16777216 $ do
  args <- getArgs
  pool <- P.open 2 (strToChars (head args)) >>= must
  let fd = foldl (\n c -> n*10+ord c-48) 0 (strToChars (args !! 1))
  sink <- T.open fd 16 >>= must
  a <- need (T.context "aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa" "aaaaaaaaaaaaaaaa")
  b <- need (T.context "bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb" "bbbbbbbbbbbbbbbb")
  result <- S.withScope C.realClock 2 budget (\_ -> return ()) (\scope -> do
    first <- start sink pool scope a
    second <- start sink pool scope b
    complete sink second
    complete sink first)
  _ <- need result
  IO (\world ->
    let drain n w = if n == 0 then () else
          case unIO (T.collect sink) w of
            Nothing -> let _ = unIO (pause 100) w in drain n w
            Just 0 -> drain (n-1) w
            _ -> error "export"
    in drain 8 world)
  drops <- T.losses sink
  left <- T.close sink
  end <- P.close pool
  ok (drops == 0 && left == 0 && end == 0)
