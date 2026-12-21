module Main where
newtype Tag (x :: Maybe (Maybe Nat)) = T Int
bad :: Tag (Just (Just n)) -> Tag (Just n)
bad x = x

main :: IO ()
main = return ()
