module Main where

import Data.Base64
import Signals
import System.Time (getMonotonicNs)

decoded :: Str -> Str
decoded text = case decodeBase64Bytes text of
  Left msg -> error msg
  Right xs -> xs

check :: Str -> Str -> Bool
check plain encoded = encodeBase64Bytes plain == encoded &&
                      decoded encoded == plain

-- Allocate a fresh result on every iteration, then release the child
-- region. Two 64-step loops per pair of batches keep call depth bounded.
repeatWork :: Int -> IO Int -> IO Int
repeatWork count action =
  let go i total = if i == 0 then return total
                   else do
                     n <- action
                     go (i-1) (total+n)
  in go count 0

main :: IO ()
main = withRegion (64 * 1024 * 1024) $ do
  if not (check "hello" "aGVsbG8=" && check "world" "d29ybGQ=") then panic "base64 self-test" else do
    let input = strFromChars (replicate 131072 'a')
        encoded = encodeBase64Bytes input
        output = decoded encoded
        scratch = 16 * 1024 * 1024
    if input /= output then panic "round trip" else do
      start
      t0 <- getMonotonicNs
      ne <- repeatWork 128 (repeatWork 64 (withRegion scratch (return (strLen (encodeBase64Bytes input)))))
      t1 <- getMonotonicNs
      nd <- repeatWork 128 (repeatWork 64 (withRegion scratch (return (strLen (decoded encoded)))))
      t2 <- getMonotonicNs
      stop
      putStrLn (strConcat ["encode aaaa... to ", strSlice encoded 0 4, "...: ", showInt ne,
                           ", ", showDouble (fromIntegral (t1-t0) / 1.0e9)])
      putStrLn (strConcat ["decode ", strSlice encoded 0 4, "... to aaaa...: ", showInt nd,
                           ", ", showDouble (fromIntegral (t2-t1) / 1.0e9)])
