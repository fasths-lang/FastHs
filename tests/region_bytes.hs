module Main where
import System.Region (remainingRegionBytes)

expect :: Int -> IO ()
expect expected = do
  actual <- remainingRegionBytes
  if actual == expected then return () else exitWith 2

main :: IO ()
main = do
  expect 0
  n <- readInt
  if n <= 0 || n > 4096 then exitWith 6 else return ()
  let aligned = (n + 7) `quot` 8 * 8
  withRegion 4096 $ do
    expect 4096
    expect 4096
    inner <- withRegion 512 remainingRegionBytes
    if inner == 512 then return () else exitWith 3
    expect 4096
    withRegion 0 (expect 0)
    -- Keep the inline allocation live across both a read and a runtime allocation.
    p <- IO (primAllocaBytes n)
    IO (primPokeI8 (p + n - 1) 37)
    expect (4096 - aligned)
    let bytes = primStrPoke (primStrAlloc n) (n - 1) 'x'
    expect (4096 - 2 * aligned)
    byte <- IO (primPeekI8 (p + n - 1))
    if byte == 37 && strAt bytes (n - 1) == 'x' then return () else exitWith 4
    withRegion 0 (expect 0)
    expect (4096 - 2 * aligned)
  expect 0
  -- An unaligned final request fits via the slow path and exhausts the frame.
  withRegion 9 $ do
    expect 9
    q <- IO (primAllocaBytes 9)
    IO (primPokeI8 (q + 8) 17)
    expect 0
    expect 0
    lastByte <- IO (primPeekI8 (q + 8))
    if lastByte == 17 then return () else exitWith 5
  expect 0
  printInt 1
