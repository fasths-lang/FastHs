module Main where
import FastPrelude
import System.Environment (getArgs)

data Big = Big Int Int Int Int Int Int Int Int Int Int Int Int Int Int Int Int [Int] [Int] [Int] [Int]

stepOne :: Big -> Int -> ([Int], Big)
stepOne (Big a b c d e f g h i j k l m n o p q r s t) x =
  if rem x 2 == 0
  then ([x], Big (a+x) b (c+1) d e f g h i j k l m n o p (x:q) r s t)
  else ([x,x+1], Big a (b+x) c (d+1) e f g h i j k l m n o p q (x:r) s t)

go :: [Int] -> Big -> [Int] -> ([Int], Big)
go xs big acc = case xs of
  [] -> (acc, big)
  x:rest -> let (os, b1) = stepOne big x in go rest b1 (acc ++ os)

main :: IO ()
main = withRegion 65536 $ do
  args <- getArgs
  let n = length args + 5
      b0 = Big 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 [] [] [] []
      (o1, b1) = go [1..n] b0 []
      (o2, Big a _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _) = go [1..n+1] b1 o1
  putStrLn (showInt (a + length o2))
  let Big sumEven sumOdd evenN oddN _ _ _ _ _ _ _ _ _ _ _ _ evens odds _ _ =
        foldl (\b x -> snd (stepOne b x)) b0 [1..n]
  printInt (sumEven + sumOdd + evenN + oddN + length evens + length odds)
  printInt (swap n b0 b1)

-- A sequential overwrite of either loop slot would lose an argument.
swap :: Int -> Big -> Big -> Int
swap n x y =
  if n == 0 then case x of
    Big a b _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ -> a - b
  else swap (n-1) y x
