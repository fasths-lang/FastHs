module NativeTest where

import qualified System.CPU as CPU
import qualified System.Clock as C
import qualified System.Posix as P
import qualified System.Process as Proc
import qualified System.SharedMemory as M
import qualified System.DurableLog as L
import qualified Control.Concurrent.Worker as W
import qualified Network.Socket as Net
import qualified Database.SQLite as S
import qualified Database.PostgreSQL as Pg
import qualified Database.Redis as R
import Foreign.Ptr (FunPtr)
import qualified Foreign.Native as N

foreign import ccall "c_cmp" cCmp :: Int -> Int -> Int -> IO Int

foreign import ccall "&fhs_job" job :: FunPtr W.Job
foreign import ccall "fhs_pause" pause :: IO Int

check :: String -> Bool -> IO ()
check name ok =
  if ok then return () else do
    putStrLn name
    exitWith 1

failed :: Either Int a -> Bool
failed (Left _) = True
failed _ = False

must :: Either Int a -> IO a
must (Right x) = return x
must (Left e) = do
  printInt e
  exitWith 2

systemTest :: IO ()
systemTest = do
  (m,w) <- C.sample C.realClock
  c <- C.virtualClock 10 20
  _ <- C.setWall c (-10)
  step <- C.advance c 3
  overflow <- C.advance c maxBound
  now <- C.sample c
  check "clock" (m > 0 && w > 0 && step && not overflow && now == (13,-7) && C.deadline 0 (-1) == Nothing)
  diff <- N.withBytes "abcdef" (\a n -> N.withBytes "abcdeg" (\b _ -> cCmp a b n))
  same <- N.withBytes "abcdef" (\a n -> cCmp a a n)
  check "memcmp" (diff == 0 && same == 1)
  invalid <- P.mkdir "state" 512
  made <- P.mkdir "state" 448
  exists <- P.mkdir "state" 448
  wrote <- P.replaceFile "state/item" 384 "data"
  badPath <- P.unlink ("state/item" ++ [chr 0])
  removed <- P.unlink "state/item"
  missing <- P.unlink "state/item"
  check "housekeeping" (invalid == -22 && made == 0 && exists == -17 && wrote == 0 &&
                        badPath == -22 && removed == 0 && missing == -2)
  lock <- P.tryLock "test.lock" >>= must
  bad <- P.tryLock "test.lock"
  rc <- P.unlock lock
  dup <- P.unlock lock
  check "exclusive lock" (failed bad && rc == 0 && dup < 0)
  f <- P.replaceFile "settings" 384 "snapshot"
  check "atomic replace" (f == 0)
  cpu <- CPU.current
  ok <- CPU.allowed cpu
  pinned <- CPU.pin cpu
  node <- CPU.preferNode (-1)
  check "affinity" (ok == 1 && pinned == 0 && node < 0)
  -- Exercise both bindings only on explicit request.
  mem <- getEnv "FHS_TEST_MLOCK"
  if mem == Just "1" then do
    _ <- CPU.lockMemory
    _ <- CPU.unlockMemory
    return ()
  else return ()
  child <- Proc.spawn "/bin/sleep" ["30"] >>= must
  status <- Proc.poll child
  timed <- Proc.waitTimeout child 1
  killed <- Proc.terminate child
  done <- Proc.wait child
  stale <- Proc.signal child 9
  check "process" (status == Proc.Running && timed == Proc.Running && killed == 0 && done == Proc.Signalled 15 && stale < 0)
  no <- Proc.spawn "/fastHs-no-such-program" []
  check "failed exec" (failed no)

daemonTest :: Bool -> Int -> IO ()
daemonTest supervise expected = do
  watcher <- P.watchShutdown >>= must
  duplicate <- P.watchShutdown
  empty <- P.pollShutdown watcher
  check "watch" (failed duplicate && empty == 0)
  failedExec <- Proc.spawnSupervised "/no/such/worker" []
  check "supervised exec" (failed failedExec)
  child <- (if supervise then Proc.spawnSupervised "/bin/sleep" ["30"]
            else Proc.spawn "sleep" ["30"]) >>= must
  if supervise then return () else do
    _ <- Proc.terminate child
    done <- Proc.waitTimeout child 3000
    check "normal spawn signal mask" (done == Proc.Signalled 15)
  ready <- P.replaceFile "ready" 384 "armed"
  check "ready" (ready == 0)
  sig <- IO (\token ->
    let go n w = case unIO (P.pollShutdown watcher) w of
          0 | n > 0 -> let _ = unIO pause w in go (n-1) w
          x -> x
    in go 10000 token)
  rc <- P.closeShutdown watcher
  stale <- P.pollShutdown watcher
  again <- P.watchShutdown >>= must
  closed <- P.closeShutdown again
  check "shutdown" (sig == expected && rc == 0 && stale == -9 && closed == 0)

workerTest :: IO ()
workerTest = do
  w <- W.start job 2 100 >>= must
  a <- W.submit w "one"
  b <- W.submit w ""
  c <- W.submit w "full"
  let awaitResult = IO (\token ->
        let get n world =
              let p = unIO (W.poll w) world
              in case p of
                   Left err | err == -11 && n > 0 ->
                     let _ = unIO pause world in get (n-1) world
                   _ -> p
        in get 5000 token)
  x <- awaitResult
  y <- awaitResult
  _ <- W.submit w "drain"
  z <- W.stop w
  check "worker" (a == 0 && b == 0 && c == -11 && x == Right (3,"one") && y == Right (-11,"") && z == 1)

producer :: String -> IO ()
producer exe = do
  q <- M.create "queue" 7 2 4 >>= must
  incompatible <- M.attach "queue" 8 2 4
  first <- M.send q "ABCD"
  second <- M.send q "EFGH"
  full <- M.send q "xxxx"
  check "queue full" (failed incompatible && first == 0 && second == 0 && full == -11)
  proc <- Proc.spawn exe ["consume"] >>= must
  done <- Proc.wait proc
  wrap <- M.send q "IJKL"
  lastMsg <- M.receive q
  closed <- M.close q
  check "queue wrap" (done == Proc.Exited 0 && wrap == 0 && lastMsg == Right "IJKL" && closed == 0)

consumer :: IO ()
consumer = do
  q <- M.attach "queue" 7 2 4 >>= must
  a <- M.receive q
  b <- M.receive q
  c <- M.receive q
  _ <- M.close q
  check "queue read" (a == Right "ABCD" && b == Right "EFGH" && c == Left (-11))

stress :: Bool -> String -> IO ()
stress writer exe = do
  ring <- (if writer then M.create else M.attach) "stream" 71 257 16 >>= must
  let send = IO (\token ->
        let go i w = if i == 100000 then True else
              case unIO (M.sendPair ring (i,-i)) w of
                0 -> go (i+1) w
                r -> if r == -11 then let _ = unIO pause w in go i w else False
        in go 0 token)
      receive = IO (\token ->
        let go i w = if i == 100000 then True else
              case unIO (M.receivePair ring) w of
                Left err -> if err == -11 then let _ = unIO pause w in go i w else False
                Right (j,k) -> if i == j && k == -i then go (i+1) w else False
        in go 0 token)
  if writer then do
    child <- Proc.spawn exe ["readStream"] >>= must
    good <- send
    status <- Proc.waitTimeout child 5000
    check "stream send" (good && status == Proc.Exited 0)
  else do
    good <- receive
    check "stream receive" good
  _ <- M.close ring
  return ()

logTest :: IO ()
logTest = do
  log <- L.open "journal" L.Strict >>= must
  a <- L.append log "first"
  b <- L.append log "second"
  short <- L.next log 1
  first <- L.next log 16
  _ <- L.rewind log
  again <- L.next log 16
  rc <- L.close log
  check "log" (a == 1 && b == 2 && failed short && first == Right "first" && first == again && rc == 0)

repair :: IO ()
repair = do
  bad <- L.open "journal" L.Strict
  log <- L.open "journal" L.RepairTornTail >>= must
  n <- L.count log
  a <- L.next log 32
  eof <- L.next log 32
  id <- L.append log "next"
  _ <- L.close log
  check "repair" (failed bad && n == 1 && a == Right "first" && eof == Right "" && id == 2)

socketTest :: Int -> IO ()
socketTest port = do
  invalid <- Net.tcpConnectTimeout "bad-ip" port 100
  check "invalid ip" (failed invalid)
  res <- Net.tcpConnectTimeout "127.0.0.1" port 2000
  case res of
    Left _ -> check "connect" False
    Right s -> do
      nb <- Net.setNonBlocking s True
      timeout <- Net.pollRead s 0
      ready <- Net.pollWrite s 1000
      sent <- Net.trySend s "PING"
      incoming <- Net.pollRead s 2000
      received <- Net.tryRecv s 4
      Net.sockClose s
      check "socket" (nb == 0 && timeout == 0 && ready == 1 && sent == 4 && incoming == 1 && received == Right "PONG")

sqliteParams :: S.Connection -> IO ()
sqliteParams db = do
  let payload = strFromChars ['a',chr 0,'b']
      insert = "insert into vals values(?,?,?,?)"
      row = [S.Int64 minBound,S.Blob payload,S.Text "text",S.Null]
  create <- S.execute db "create table vals(i integer unique,b blob,t text,d text)" []
  inserted <- S.executeTyped db insert row
  one <- S.changes db
  duplicate <- S.executeTyped db insert row
  code <- S.extendedErrcode db
  wrongCount <- S.executeTyped db insert [S.Int64 1]
  second <- S.executeTyped db insert [S.Int64 maxBound,S.Blob "",S.Text "",S.Text "last"]
  clear <- S.extendedErrcode db
  check "typed SQL" (create == 0 && inserted == 0 && one == 1 && duplicate == -19 &&
    code == 2067 && wrongCount == -21 && second == 0 && clear == 0)
  q <- S.execute db "select i,b,t,d,typeof(b),typeof(i) from vals order by i" []
  lo <- S.column db 0 20
  blob <- S.column db 1 3
  short <- S.column db 1 2
  txt <- S.column db 2 4
  nullValue <- S.column db 3 0
  btype <- S.column db 4 4
  itype <- S.column db 5 7
  q2 <- S.next db
  hi <- S.column db 0 20
  emptyBlob <- S.column db 1 0
  emptyText <- S.column db 2 0
  last <- S.column db 3 4
  check "SQL binary, NULL and empty" (q == 1 && lo == Right "-9223372036854775808" &&
    blob == Right payload && short == Left (-90) && txt == Right "text" &&
    nullValue == Left (-61) && btype == Right "blob" && itype == Right "integer" &&
    q2 == 1 && hi == Right "9223372036854775807" && emptyBlob == Right "" &&
    emptyText == Right "" && last == Right "last")
  let select = "select ?,?"
  _ <- S.executeNullable db select [Just "old",Nothing]
  _ <- S.executeNullable db select [Nothing,Just ""]
  none <- S.column db 0 16
  present <- S.column db 1 0
  badText <- S.executeNullable db select [Just [chr 0],Nothing]
  multi <- S.execute db "select 1; select 2" []
  noRows <- S.execute db "delete from vals where i=2" []
  zero <- S.changes db
  check "SQL cursor reuse" (none == Left (-61) && present == Right "" &&
    badText == -22 && multi == -21 && noRows == 0 && zero == 0)

sqliteTest :: IO ()
sqliteTest = do
  db <- S.open "db" 1000 >>= must
  sqliteParams db
  a <- S.execute db "create table t(k text primary key)" []
  b <- S.batch db "insert into t values(?)" [["abc"],["O'Brien"]]
  dup <- S.batch db "insert into t values(?)" [["bad"],["abc"]]
  nul <- S.execute db "select ?" [['a',chr 0,'b']]
  _ <- S.close db
  db2 <- S.open "db" 1000 >>= must
  c <- S.execute db2 "select k from t order by rowid" []
  val <- S.column db2 0 32
  d <- S.next db2
  val2 <- S.column db2 0 32
  e <- S.next db2
  closed <- S.close db2
  dead <- S.changes db2
  errorCode <- S.extendedErrcode db2
  check "SQL closed" (closed == 0 && dead == -9 && errorCode == -9)
  check "sqlite" (a == 0 && b == 0 && dup < 0 && nul < 0 && c == 1 && val == Right "abc" &&
                  d == 1 && val2 == Right "O'Brien" && e == 0)

pgTest :: String -> IO ()
pgTest info = do
  db <- Pg.connect info >>= must
  a <- Pg.execute db "create temp table t(k text primary key)" []
  b <- Pg.batch db "insert into t values($1)" [["a"],["b"]]
  dup <- Pg.batch db "insert into t values($1)" [["c"],["a"]]
  c <- Pg.execute db "select k from t order by k" []
  val <- Pg.cell db 1 0 10
  outside <- Pg.cell db 2 0 10
  bad <- Pg.execute db "select * from invalid_table" []
  msg <- Pg.lastError db 1024
  reset <- Pg.reconnect db
  again <- Pg.execute db "select 1" []
  _ <- Pg.close db
  check "postgres" (a == 0 && b == 0 && dup < 0 && c == 2 && val == Right "b" && failed outside &&
                    bad < 0 && not (failed msg) && reset == 0 && again == 1)

redisTest :: String -> IO ()
redisTest path = do
  db <- R.connect path 0 2000 >>= must
  ping <- R.command db ["PING"] 64
  take <- R.acquire db "lease" "one" 5000
  duplicate <- R.acquire db "lease" "two" 5000
  other <- R.renew db "lease" "two" 5000
  keep <- R.renew db "lease" "one" 5000
  wrong <- R.release db "lease" "two"
  value <- R.command db ["GET","lease"] 32
  done <- R.release db "lease" "one"
  sent <- R.publish db "hello" "world"
  let key = strFromChars ['k',chr 0,'y']
      payload = strFromChars ['a',chr 0,'b']
  set <- R.commandBytes db ["SET",key,payload] 11
  miss <- R.commandBytes db ["GET","k"] 9
  values <- R.commandBytes db ["MGET",key,"k"] 30
  small <- R.commandBytes db ["MGET",key,"k"] 29
  count <- R.commandBytes db ["HSET","hash","x",""] 9
  hash <- R.commandBytes db ["HGETALL","hash"] 28
  keys <- R.commandBytes db ["KEYS","k*"] 21
  script <- R.commandBytes db ["EVAL","return {{-7,false},ARGV[1],{}}","0",payload] 80
  err <- R.commandBytes db ["EVALSHA","0000000000000000000000000000000000000000","0"] 256
  legacy <- R.command db ["NOTACOMMAND"] 64
  bad <- R.commandBytes db [] 32
  check "binary arguments" (set == Right (R.Status "OK") && miss == Right R.Nil &&
    values == Right (R.Array [R.Bulk payload,R.Nil]) && small == Left (-90))
  check "array replies" (count == Right (R.IntegerReply 1) &&
    hash == Right (R.Array [R.Bulk "x",R.Bulk ""]) && keys == Right (R.Array [R.Bulk key]) &&
    script == Right (R.Array [R.Array [R.IntegerReply (-7),R.Nil],R.Bulk payload,R.Array []]))
  check "server error text" (legacy == Left (-121) && bad == Left (-22) &&
    case err of { Right (R.ServerError s) -> strSlice s 0 8 == "NOSCRIPT"; _ -> False })
  _ <- R.close db
  check "redis" (ping == Right "PONG" && take == Right True && duplicate == Right False &&
                 other == Right False && keep == Right True && wrong == Right False &&
                 value == Right "one" && done == Right True && sent == Right "0")

main :: IO ()
main = withRegion 16777216 $ do
  args <- getArgs
  case args of
    ["local",exe] -> do
      workerTest
      producer (strToChars exe)
      stress True (strToChars exe)
      logTest
      sqliteTest
      systemTest
    ["watch-term"] -> daemonTest False 15
    ["watch-int"] -> daemonTest False 2
    ["supervise"] -> daemonTest True 0
    ["readStream"] -> stress False ""
    ["crash"] -> do
      log <- L.open "crashlog" L.Strict >>= must
      _ <- L.append log "committed"
      exitWith 81
    ["restart"] -> do
      log <- L.open "crashlog" L.Strict >>= must
      first <- L.next log 20
      second <- L.append log "again"
      _ <- L.close log
      check "restart" (first == Right "committed" && second == 2)
    ["repair"] -> repair
    ["corrupt"] -> do
      damaged <- L.open "journal" L.RepairTornTail
      check "checksum" (failed damaged)
    ["consume"] -> consumer
    ["redis",path] -> redisTest (strToChars path)
    ["pg",info] -> pgTest (strToChars info)
    ["socket",port] -> socketTest (foldl (\n c -> n*10 + ord c - 48) 0 (strToChars port))
    _ -> exitWith 64
