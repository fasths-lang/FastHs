module Main where

-- Ordinary user type constructors live outside the row-label namespace.
data Clock = Clock Int
data Console = Console Int

type Timed e a = Effect [Clock, e] a
type Idle a = Effect [] a

same :: Effect [Clock, Console, Clock, Console] a -> Effect [Console, Clock] a
same x = x

extend :: Timed e a -> Effect [Clock, Console, e] a
extend x = x

variable :: Effect [e] a -> Effect e a
variable x = x

pair :: [Clock] -> Console -> Int
pair [Clock x] (Console y) = x + y
pair _ _ = 0

main :: IO ()
main = withRegion 4096 (printInt (pair [Clock 40] (Console 2)))
