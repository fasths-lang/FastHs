module Main where

import qualified Data.Vector as V
import Signals

-- Ordinary run-length bytecode. Low bits select the instruction, high
-- bits hold a signed distance/count or a jump target in the new program.
-- A source bounded by the region fits comfortably in the 61-bit payload.
run :: Str -> Int
run source =
  let code = strFromChars (filter (\c -> elem c ("+-<>[]." :: String)) (strToChars source))
      n = strLen code
      end i c = if i < n && strAt code i == c then end (i+1) c else i
      pack tag arg = orI (shlI arg 3) tag
      build i pc stack buf =
        if i == n then
          if null stack then (pc,buf) else panic "unclosed loop"
        else case strAt code i of
          '[' ->
            if i+2 < n && strAt code (i+1) == '-' && strAt code (i+2) == ']'
            then build (i+3) (pc+1) stack (primListPoke buf pc 5)
            else build (i+1) (pc+1) (pc:stack) buf
          ']' -> case stack of
            [] -> panic "unmatched ]"
            j:js ->
              let startLoop = primListPoke buf j (pack 3 (pc+1))
              in build (i+1) (pc+1) js (primListPoke startLoop pc (pack 4 (j+1)))
          '.' -> build (i+1) (pc+1) stack (primListPoke buf pc 2)
          c ->
            let j = end (i+1) c
                tag = if c == '+' || c == '-' then 0 else 1
                step = if c == '+' || c == '>' then j-i else i-j
            in build j (pc+1) stack (primListPoke buf pc (pack tag step))
      (count,ops) = build 0 0 [] (primListAlloc n)
      go ip pos a b tape =
        if ip == count then b*256+a
        else let op = primPackedAt ops ip
                 arg = ashrI op 3
             in case andI op 7 of
                  0 -> go (ip+1) pos a b (primListPoke tape pos (primPackedAt tape pos + arg))
                  1 -> go (ip+1) (pos+arg) a b tape
                  2 ->
                    let v = rem (a + primPackedAt tape pos) 255
                    in go (ip+1) pos v (rem (b+v) 255) tape
                  3 -> go (if primPackedAt tape pos <= 0 then arg else ip+1) pos a b tape
                  4 -> go (if primPackedAt tape pos > 0 then arg else ip+1) pos a b tape
                  -- Loops execute only for strictly positive signed cells.
                  _ -> go (ip+1) pos a b (if primPackedAt tape pos > 0 then primListPoke tape pos 0 else tape)
  in go 0 0 0 0 (V.toList (V.replicate 30000 (0 :: Int)))

checksum :: String -> Int
checksum xs =
  let step (a,b) c = let k = (a + ord c) `rem` 255 in (k,(b+k) `rem` 255)
      (x,y) = foldl step (0,0) xs
  in 256 * y + x

main :: IO ()
main = withRegion (8 * 1024 * 1024) $ do
  let check = run "++++++++[>++++[>++>+++>+++>+<<<<-]>+>+>->>+[<]<-]>>.>---.+++++++..+++.>>.<-.<.+++.------.--------.>>+.>++."
  if check /= checksum "Hello World!\n" then panic "interpreter self-test" else do
    args <- getArgs
    case args of
      [path] -> do
        code <- readFile path
        start
        let result = run code
        stop
        putStrLn (strAppend "Output checksum: " (showInt result))
      _ -> panic "expected filename"
