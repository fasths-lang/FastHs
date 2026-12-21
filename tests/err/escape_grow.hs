module EscapeGrow where

go :: (Int -> Int) -> Int -> Int
go f n = if n == 0 then f 0 else go (\x -> f x + 1) (n - 1)

main :: IO ()
main = printInt (go (\x -> x) 5)
