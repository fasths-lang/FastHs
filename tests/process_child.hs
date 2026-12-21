module ProcessChild where

main :: IO ()
main = withRegion 65536 $ do
  args <- getArgs
  case args of
    [] -> return ()
    (mode : xs) -> if strEq mode "exit3" then exitWith 3
                   else mapM_ (\s -> putStrLn (strConcat ["<", s, ">"])) xs
