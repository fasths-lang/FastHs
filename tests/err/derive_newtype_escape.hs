newtype Name = Name Str deriving Show
main = do
  name <- withRegion 256 (return (Name (showInt 5)))
  putStrLn (show name)
