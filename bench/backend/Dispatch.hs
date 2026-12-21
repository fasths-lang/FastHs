-- Dynamic lookup on a table of 64 endpoints with a literal and a capture.
module Dispatch where

import qualified Network.HTTP.Route as R
import qualified Network.HTTP as H
import qualified System.Time as T

entry i = R.Spec (show i) "POST" ("/reports" ++ show i ++ "/{page}") 64 [] [] [[]] [(200,[])]

look routes n =
  let id = show (rem n 64)
      path = "/reports" ++ id ++ "/42?sort=name"
      req = H.HttpRequest "POST" path "HTTP/1.1" [] ""
  in case R.select routes req of
    Right (R.Spec op _ _ _ _ _ _ _,[("page","42")]) -> if op == id then 1 else 0
    _ -> 0

main :: IO ()
main = withRegion 67108864 $ do
  let table = case R.compile (map entry [0..63]) of Just t -> t; _ -> error "table"
  start <- T.getMonotonicNs
  checks <- IO (\world ->
    let run n total w = if n == 0 then total else
          let ok = unIO (withRegion 1048576 (return (look table n))) w
          in run (n-1) (total+ok) w
    in run 20000 0 world)
  end <- T.getMonotonicNs
  if checks == 20000 then putStrLn (show (end-start)) else exitWith 1
