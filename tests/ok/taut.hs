module Main where

class Taut a where
  taut :: a -> Bool

instance Taut Bool where
  taut b = b

instance Taut a => Taut (Bool -> a) where
  taut f = taut (f True) && taut (f False)

excluded :: Bool -> Bool
excluded p = p || not p

eitherTrue :: Bool -> Bool -> Bool
eitherTrue p q = p || q

implies :: Bool -> Bool -> Bool
implies p q = not p || q

transitive :: Bool -> Bool -> Bool -> Bool
transitive p q r = implies (implies p q && implies q r) (implies p r)

report :: Bool -> IO ()
report b = if b then putStrLn "True" else putStrLn "False"

main :: IO ()
main = do
  report (taut True)
  report (taut False)
  report (taut excluded)
  report (taut eitherTrue)
  report (taut transitive)
