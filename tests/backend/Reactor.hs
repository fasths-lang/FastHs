module Reactor where

import qualified Network.Reactor as R

must (Right x) = return x
must (Left e) = printInt e >> exitWith 1

main :: IO ()
main = withRegion 65536 $ do
  loop <- R.open 1 >>= must
  initial <- R.next loop 0
  _ <- R.wake loop
  _ <- R.wake loop
  w <- R.next loop 10
  timeout <- R.next loop 1
  _ <- R.close loop
  closed <- R.next loop 0
  if initial == Right R.Timeout && w == Right R.Wake && timeout == Right R.Timeout && closed == Left (-9)
    then return () else exitWith 1
