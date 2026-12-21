module SubscriptionTest where
import qualified Database.Redis.Subscription as S
import qualified Database.Redis as R

foreign import ccall "fhs_socket_poll" pollFd :: Int -> Int -> Int -> IO Int

ok True = return ()
ok False = exitWith 1
must (Right x) = return x
must (Left e) = printInt e >> exitWith 2

expect s match = do
  let step = do
        x <- S.next s
        return (if x == S.Pending then 0 else if match x then 1 else 2)
  let attempt = withRegion 16384 step
  first <- attempt
  let retry = do
        fd <- S.descriptor s
        _ <- poll fd 1500
        attempt
  second <- if first /= 0 then return first else retry
  third <- if second /= 0 then return second else retry
  ok (third == 1)

poll fd ms = pollFd fd 0 ms

main :: IO ()
main = withRegion 8388608 $ do
  args <- getArgs
  let port = foldl (\n c -> n*10+ord c-48) 0 (strToChars (head args))
  s <- S.connect "127.0.0.1" port 500 128 ["a","b"] >>= must
  if length args > 1 && args !! 1 == "disconnect" then do
    expect s (== S.Subscribed "a" 1)
    expect s (== S.Subscribed "b" 2)
    expect s (== S.Gap (-104))
    old <- S.descriptor s
    ok (old == -9)
    resumed <- S.reconnect s >>= must
    expect resumed (== S.Subscribed "a" 1)
    expect resumed (== S.Subscribed "b" 2)
    expect resumed (== S.Message "b" "fresh")
    _ <- S.close resumed
    return ()
  else if length args == 1 then do
    expect s (== S.Subscribed "a" 1)
    expect s (== S.Subscribed "b" 2)
    pub <- R.connect "127.0.0.1" port 500 >>= must
    lease <- R.acquire pub "test" "token" 3000
    count <- R.publish pub "b" ""
    expect s (== S.Message "b" "")
    ok (count == Right "1" && lease == Right True)
    _ <- R.publish pub "a" (replicate 128 'x')
    expect s (== S.Gap (-90))
    fd <- S.descriptor s
    ok (fd == -9)
    fresh <- S.reconnect s >>= must
    expect fresh (== S.Subscribed "a" 1)
    expect fresh (== S.Subscribed "b" 2)
    alive <- R.renew pub "test" "token" 3000
    _ <- R.publish pub "a" "new"
    expect fresh (== S.Message "a" "new")
    ok (alive == Right True)
    _ <- S.unsubscribe fresh
    expect fresh (\e -> case e of S.Unsubscribed _ 1 -> True; _ -> False)
    expect fresh (\e -> case e of S.Unsubscribed _ 0 -> True; _ -> False)
    _ <- R.release pub "test" "token"
    _ <- R.close pub
    _ <- S.close fresh
    return ()
  else do
    expect s (\raw -> case raw of
      S.Message "a" value -> strLen value == 2 && ord (strAt value 0) == 0 && ord (strAt value 1) == 255
      _ -> False)
    expect s (== S.Gap (-71))
