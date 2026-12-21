module ArgsEnvTest where

main :: IO ()
main = withRegion (1024 * 1024) $ do
  args <- getArgs
  printInt (length args)
  mapM_ putStrLn args
  ev <- getEnv "FASTHS_TEST_ENV"
  case ev of
    Just v  -> putStrLn (strAppend "env=" v)
    Nothing -> putStrLn "env=MISSING"
  ev2 <- getEnv "FASTHS_TEST_UNSET_999"
  case ev2 of
    Just _  -> putStrLn "unexpected"
    Nothing -> putStrLn "unset=OK"
