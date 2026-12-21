module Main where

import Data.Base64
import Data.Hex (strToBytes)
import qualified Data.Vector as V
import Data.Word (Word8)
import Signals
import System.Time (getMonotonicNs)

decoded :: String -> [Word8]
decoded text = case decodeBase64 text of
  Left msg -> error msg
  Right xs -> xs

check :: String -> String -> Bool
check plain encoded = encodeBase64 (strToBytes plain) == encoded &&
                      decoded encoded == strToBytes plain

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
    let input = V.toList (V.replicate 131072 (97 :: Word8))
        encoded = encodeBase64 input
        output = decoded encoded
        scratch = 16 * 1024 * 1024
    if input /= output then panic "round trip" else do
      start
      t0 <- getMonotonicNs
      ne <- repeatWork 128 (repeatWork 64 (withRegion scratch (return (length (encodeBase64 input)))))
      t1 <- getMonotonicNs
      nd <- repeatWork 128 (repeatWork 64 (withRegion scratch (return (length (decoded encoded)))))
      t2 <- getMonotonicNs
      stop
      putStrLn (strConcat ["encode aaaa... to ", strFromChars (take 4 encoded), "...: ", showInt ne,
                           ", ", showDouble (fromIntegral (t1-t0) / 1.0e9)])
      putStrLn (strConcat ["decode ", strFromChars (take 4 encoded), "... to aaaa...: ", showInt nd,
                           ", ", showDouble (fromIntegral (t2-t1) / 1.0e9)])
