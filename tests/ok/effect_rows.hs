module Main where
import qualified System.Clock as Clock

type Report e a = Effect [Console,e] a

withLogging :: Effect e a -> Report e a
withLogging action = do
  putStrLn "log"
  action

applyAll :: (a -> Effect e b) -> [a] -> Effect e [b]
applyAll f xs = mapM f xs

emit :: Int -> Effect [Console] Int
emit n = printInt n >> return (n + 1)

-- The inferred helper joins a rigid callback row and a concrete label.
inferred f n = do
  printInt n
  f n

callTwice :: (Int -> Effect e Int) -> Int -> Effect e Int
callTwice f n = f n >>= f

echoTime :: Effect [Console,Clock] ()
echoTime = do
  clock <- Clock.virtualClock 0 123
  ok <- Clock.advance clock 1
  if ok then putStrLn "clock" else putStrLn "invalid"

idle :: Effect [] Int
idle = pure 7

check :: Effect [Console,Console,FileSystem,Clock] ()
check = withRegion 65536 $ do
  value <- withLogging idle
  printInt value
  numbers <- withLogging (applyAll emit [1,2,3])
  printInt (sum numbers)
  more <- callTwice emit 4
  printInt more
  let local :: Effect e a -> Effect [Console,e] a
      local task = putStrLn "local" >> task
  _ <- local (inferred (\x -> printInt (x + 1)) 10)
  found <- fileExists "ok/effect_rows.hs"
  case found of
    True -> echoTime
    False -> putStrLn "missing"

main :: Effect [FileSystem,Clock,Console] ()
main = check
