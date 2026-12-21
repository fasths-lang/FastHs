module NewtypeNominal where

newtype Legacy = Legacy Int

main :: IO ()
main = printInt (Legacy 4)
