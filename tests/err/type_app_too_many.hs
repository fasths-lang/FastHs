module TypeAppTooMany where

main :: IO ()
main = printInt (id @Int @Bool 1)
