module ProcessTest where

main :: IO ()
main = withRegion (1024 * 1024) $ do
  path <- getEnv "FASTHS_TEST_CHILD"
  let child = case path of { Just p -> p; Nothing -> panic "missing test child" }
  rc1 <- system ["process child", "exit3"]
  printInt rc1
  rc2 <- system [child, "echo", "", "two words", "a\\\"b", "trailing\\", "$HOME & %PATH%", "世界"]
  printInt rc2
  missing <- system ["fasths-missing-executable-92017"]
  printInt missing
