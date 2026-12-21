module Main where
import Data.Sized
import qualified Data.Matrix.Sized as M
import qualified Data.Matrix as Raw

main :: IO ()
main = withRegion 1048576 $ do
  case (M.generate 2 3 (\i j -> if i == 1 then 2.0 else 1.0),
        M.generate 3 1 (\i j -> if i == 2 then 3.0 else 1.0)) of
    (Just a,Just b) -> case (M.tryMul a b, M.tryMulNative a b, M.tryMulFast a b) of
      (Just c,Just d,Just e) -> do
        printInt (if M.at c (fin 2 1) (fin 1 0) == 10.0 then 10 else -1)
        printInt (if M.at d (fin 2 0) (fin 1 0) == Raw.at (Raw.multiplyNative (M.forget a) (M.forget b)) 0 0 then 5 else -1)
        printInt (if M.at e (fin 2 1) (fin 1 0) == Raw.at (Raw.multiplyFast (M.forget a) (M.forget b)) 1 0 then 10 else -1)
      _ -> printInt (-1)
    _ -> printInt (-1)
  case (M.generate 2 0 (\_ _ -> 3.0), M.generate 0 3 (\_ _ -> 4.0)) of
    (Just a,Just b) -> case (M.tryMulNative a b, M.tryMulFast a b) of
      (Just x, Just y) -> printInt (if M.at x (fin 2 1) (fin 3 2) == 0.0 && M.at y (fin 2 0) (fin 3 0) == 0.0 then 0 else -1)
      _ -> printInt (-1)
    _ -> printInt (-1)
  case (M.generate 9223372036854775807 0 (\_ _ -> 3.0), M.generate 0 2 (\_ _ -> 4.0)) of
    (Just a,Just b) -> case (M.tryMulNative a b, M.tryMulFast a b) of
      (Nothing, Nothing) -> printInt 9
      _ -> printInt (-1)
    _ -> printInt (-1)
