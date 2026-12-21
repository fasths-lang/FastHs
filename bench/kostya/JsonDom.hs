module Main where

import qualified Data.Aeson as J
import qualified Data.Map as M
import Signals

coordinate :: String -> J.Object -> Double
coordinate name obj = case M.lookup name obj of
  Just (J.Number x) -> x
  _ -> error "missing coordinate"

average :: Int -> Double -> Double -> Double -> [J.Value] -> (Double, Double, Double)
average n x y z [] =
  let count = fromIntegral n :: Double
  in (x / count, y / count, z / count)
average n x y z (J.Object p : ps) =
  average (n + 1) (x + coordinate "x" p) (y + coordinate "y" p) (z + coordinate "z" p) ps
average _ _ _ _ _ = error "bad coordinate"

calc :: Str -> (Double, Double, Double)
calc s = case J.decodeValueStr s of
  Right (J.Object root) -> case M.lookup "coordinates" root of
    Just (J.Array ps) -> average 0 0.0 0.0 0.0 ps
    _ -> error "missing array"
  _ -> error "invalid input"

check :: Str -> Bool
check s = case calc s of
  (x,y,z) -> x == 2.0 && y == 0.5 && z == 0.25

main :: IO ()
main = withRegion (7 * 1024 * 1024 * 1024) $ do
  let one = check "{\"coordinates\":[{\"x\":2.0,\"y\":0.5,\"z\":0.25}]}"
      two = check "{\"coordinates\":[{\"y\":0.5,\"x\":2.0,\"z\":0.25}]}"
  if not (one && two) then panic "JSON self-test" else do
    args <- getArgs
    let path = case args of
                 [s] -> s
                 _ -> "/tmp/1.json"
    s <- readFile path
    start
    case calc s of
      (x,y,z) -> do
        stop
        putStrLn (strConcat [showDouble x, " ", showDouble y, " ", showDouble z])
