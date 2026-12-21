module Main where
import Data.Sized
import qualified Data.Matrix.Sized as M
import qualified Data.Matrix as Raw

normal :: IO ()
normal =
  case (M.generate 2 3 (\i j -> if i == 1 then 2.0 else 1.0),
        M.generate 3 1 (\i j -> if i == 2 then 3.0 else 1.0)) of
    (Just a,Just b) ->
      case M.tryMul a b of
        Just c -> do
          printInt (if M.at c (fin 2 1) (fin 1 0) == 10.0 then 10 else -1)
          printInt (if Raw.at (Raw.multiply (M.forget a) (M.forget b)) 0 0 == 5.0 then 5 else -1)
        Nothing -> printInt (-1)
    _ -> printInt (-1)

empty :: IO ()
empty =
  case (M.generate 2 0 (\_ _ -> 3.0), M.generate 0 3 (\_ _ -> 4.0)) of
    (Just a,Just b) -> case M.tryMul a b of
      Just c -> printInt (if M.at c (fin 2 1) (fin 3 2) == 0.0 then 0 else -1)
      Nothing -> printInt (-1)
    _ -> printInt (-1)

huge :: IO ()
huge =
  case (M.generate 9223372036854775807 0 (\_ _ -> 0.0), M.generate 0 2 (\_ _ -> 0.0)) of
    (Just a,Just b) -> case M.tryMul a b of
      Nothing -> printInt 9
      Just _ -> printInt (-1)
    _ -> printInt (-1)

main :: IO ()
main = withRegion 262144 $ do
  normal
  empty
  huge
