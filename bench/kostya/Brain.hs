module Main where

import qualified Data.Vector as V
import Signals

-- One dispatch per instruction. Prepare bracket links inside the measured
-- section. The tape holds signed cells, with a checked 30000 cell limit.
-- Thread a fresh packed buffer through each worker. Only the new
-- version from primListPoke is ever used on the next iteration.
run :: Str -> Int
run source =
  let code = strFromChars (filter (\c -> elem c ("+-<>[]." :: String)) (strToChars source))
      n = strLen code
      brackets i stack out =
        if i == n then
          if null stack then out else panic "unclosed loop"
        else case strAt code i of
          '[' -> brackets (i+1) (i:stack) out
          ']' -> case stack of
            [] -> panic "unmatched ]"
            j:js -> brackets (i+1) js (primListPoke (primListPoke out j i) i j)
          _ -> brackets (i+1) stack out
      links = brackets 0 [] (primListAlloc n)
      go ip pos a b tape =
        if ip == n then b * 256 + a
        else case strAt code ip of
          '>' -> go (ip+1) (pos+1) a b tape
          '<' -> go (ip+1) (pos-1) a b tape
          '+' -> go (ip+1) pos a b (primListPoke tape pos (primPackedAt tape pos + 1))
          '-' -> go (ip+1) pos a b (primListPoke tape pos (primPackedAt tape pos - 1))
          '.' ->
            let next = (a + primPackedAt tape pos) `rem` 255
            in go (ip+1) pos next ((b+next) `rem` 255) tape
          op ->
            if (op == '[') == (primPackedAt tape pos <= 0)
            then go (primPackedAt links ip + 1) pos a b tape
            else go (ip+1) pos a b tape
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
