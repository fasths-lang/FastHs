module Arithmetic where

-- A wrapping Int kernel. Each bit is observable at the C boundary.
mix :: Int -> Int -> Int
mix x y = (x + x) * 3 + (y - x)

foreign export ccall "qa_mix" mix :: Int -> Int -> Int

main :: IO ()
main = return ()
