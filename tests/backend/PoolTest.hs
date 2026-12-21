module PoolTest where
import qualified Database.PostgreSQL.Pool as P
import qualified System.Time as T
import qualified Network.Reactor as R

foreign import ccall "usleep" pause :: Int -> IO Int

ok name True = return ()
ok name False = putStrLn name >> exitWith 2
must (Left e) = printInt e >> exitWith 3
must (Right x) = return x

budget :: Int
budget = 2000000000

wait db result =
  IO (\w ->
    let go r world = if r /= P.Waiting then r
          else let _ = unIO (pause 100) world
               in go (unIO (P.poll db) world) world
    in go result w)

run db sql args = P.start db sql args budget >>= wait db
query db sql = run db sql []
exec db sql = do
  r <- query db sql
  ok sql (r == P.Rows 0)

clean db = do
  r <- P.reset db budget >>= wait db
  rc <- P.release db
  ok "cleanup" (r == P.Rows 0 && rc == 0)

main :: IO ()
main = withRegion 33554432 $ do
  args <- getArgs
  let info = strToChars (head args)
  pool <- P.open 2 info >>= must
  start <- T.getMonotonicNs
  (age,first) <- P.timedCheckout pool start (start+budget)
  ok "checkout timing" (age >= 0)
  a <- must first
  fd <- P.descriptor a
  writing <- P.wantsWrite a
  ok "idle connection" (fd >= 0 && writing == 0)
  loop <- R.open 1 >>= must
  ticket <- R.watch loop fd R.Readable >>= must
  watched <- R.descriptor loop ticket
  changed <- R.change loop ticket R.Both
  removed <- R.remove loop ticket
  stale <- R.descriptor loop ticket
  closed <- R.close loop
  ok "borrowed descriptor" (watched == fd && changed == 0 && removed == 0 && stale < 0 && closed == 0)
  b <- P.checkout pool (start+budget) >>= must
  full <- P.checkout pool (start+budget)
  expired <- P.checkout pool start
  ok "bounded" (case (full,expired) of (Left (-11),Left (-110)) -> True; _ -> False)
  nullable <- P.startNullable a "select $1::text is null, $2::text" [Nothing,Just ""] budget >>= wait a
  n <- P.cell a 0 0 16
  e <- P.cell a 0 1 16
  ok "null vs empty" (nullable == P.Rows 1 && n == Right "t" && e == Right "")
  exec a "create table item(id integer primary key, value text)"
  q <- run a "insert into item values(1,$1)" ["O'Brien"]
  dup <- query a "insert into item values(1,'bad')"
  ok "unique" (q == P.Rows 0 && dup == P.Server "23505")
  exec a "begin"
  _ <- query a "select * from item for update"
  exec b "begin"
  conflict <- query b "select * from item for update nowait"
  tx <- P.transaction b
  ok "lock contention" (conflict == P.Server "55P03" && tx == P.Aborted)
  exec b "rollback"
  exec a "rollback"
  exec a "begin isolation level serializable"
  exec b "begin isolation level serializable"
  _ <- query b "select * from item"
  exec a "update item set value='committed'"
  committed <- P.commit a budget >>= wait a
  ns <- P.elapsedNs a
  serial <- query b "update item set value='lost'"
  ok "serialization" (committed == P.Rows 0 && ns > 0 && serial == P.Server "40001")
  exec b "rollback"
  exec a "set statement_timeout = 20"
  interrupted <- query a "select pg_sleep(1)"
  badRelease <- P.release a
  ok "server deadline" (interrupted == P.Server "57014" && badRelease < 0)
  exec a "create temporary table private_data(n int)"
  clean a
  fresh <- P.checkout pool maxBound >>= must
  stale <- P.start a "select 1" [] budget
  _ <- query fresh "select to_regclass('private_data') is null"
  absent <- P.cell fresh 0 0 16
  ok "isolation" (stale == P.Local (-116) && absent == Right "t")
  busy <- P.start fresh "select pg_sleep(1)" [] 20000000
  second <- P.start fresh "select 2" [] budget
  r <- query b "select value from item"
  v <- P.cell b 0 0 32
  timeout <- wait fresh busy
  ok "concurrent" (second == P.Local (-16) && r == P.Rows 1 && v == Right "committed" && timeout == P.Unknown (-110))
  _ <- P.replenish pool
  c <- P.checkout pool maxBound >>= must
  exec c "begin"
  exec c "insert into item values (2,'once')"
  sent <- P.commit c budget
  dropped <- P.cancel c
  ok "commit uncertain" (sent == P.Waiting && dropped == P.Unknown (-115))
  _ <- P.replenish pool
  d <- P.checkout pool maxBound >>= must
  _ <- query d "select count(*) from item where id=2"
  count <- P.cell d 0 0 8
  ok "no replay" (count == Right "0" || count == Right "1")
  exec d "begin"
  _ <- query d "select pg_backend_pid()"
  pid <- P.cell d 0 0 16 >>= must
  _ <- run b "select pg_terminate_backend($1::integer, 1000)" [strToChars pid]
  lost <- query d "rollback"
  refused <- P.release d
  ok "failed rollback" (case lost of P.Unknown _ -> refused < 0; _ -> False)
  clean b
  _ <- P.close pool
  final <- P.transaction b
  ok "closed" (final == P.Unavailable)
