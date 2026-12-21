module EscapeTuple where

pairF :: Int -> (Int -> Int, Int)
pairF n = (\x -> x + n, 1)

main :: IO ()
main = do
  n <- readInt
  let p = pairF n
  printInt (fst p 10 + snd p)
