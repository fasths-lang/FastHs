-- Behavioral ports from ghc/ghc testsuite/tests/concurrent/should_run.
-- See docs/CONCURRENCY.md for upstream sources and semantic differences.
module GhcConcurrent where

import Control.Concurrent

-- conc001: one message, published before the receiver can use it.
one :: (Int -> IO Bool) -> IO ()
one send = do
  _ <- send 11
  return ()

-- conc002: stream a line, verify each character before the newline.
writeLine :: Str -> Int -> (Int -> IO Bool) -> IO ()
writeLine s i send = do
  let c = strAt s i
  _ <- send (ord c)
  if c == '\n' then return () else writeLine s (i + 1) send

readLine :: Str -> Int -> IO (Maybe Int) -> IO Int
readLine s i receive = do
  m <- receive
  case m of
    Nothing -> panic "early EOF"
    Just c -> if c /= ord (strAt s i) then panic "wrong character"
              else if c == 10 then return i else readLine s (i + 1) receive

-- setnumcapabilities001: partition 12-queens by the first column.
-- Carry three attack masks instead of allocating partial boards.
queens :: Int -> Int -> Int -> Int
queens cols up down =
  if cols == 4095 then 1
  else
    let loop 0 acc = acc
        loop bits acc =
          let b = andI bits (negate bits)
              n = queens (orI cols b) (shlI (orI up b) 1) (shrI (orI down b) 1)
          in loop (bits - b) (acc + n)
    in loop (andI 4095 (xorI (-1) (orI cols (orI up down)))) 0

solve :: Int -> Int
solve workers =
  sum (parGenerate workers 12 (\i ->
    let b = shlI 1 i in queens b (shlI b 1) (shrI b 1)))

main :: IO ()
main = withRegion (1024 * 1024) $ do
  n <- withChannel one (\receive -> do
    m <- receive
    return (maybe 0 id m))
  putStrLn (strSlice "hello world" 0 n)
  let line = "Hello World\n" :: Str
  k <- withChannel (writeLine line 0) (readLine line 0)
  putStrLn (strSlice line 0 k)
  -- conc006: both sides compute over the same borrowed input.
  let xs = [1..10000]
      (a, b) = parPair (\_ -> sum xs) (\_ -> sum xs)
  printInt (if a == b then b else 0)
  let q = solve 8
  printInt (if q == solve 1 && q == solve 3 then q else 0)
