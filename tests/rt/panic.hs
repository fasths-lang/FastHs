module PanicTest where

main :: IO ()
main = printInt (panic "custom panic boom")
