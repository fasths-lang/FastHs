module Main where
newtype Tag (x :: Maybe (Maybe Nat)) = T Int
bad :: Tag (Just Nothing) -> Tag Nothing
bad x = x

main :: IO ()
main = return ()
