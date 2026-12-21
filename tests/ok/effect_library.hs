module Main where
import qualified Foreign.Marshal.Alloc as M
import qualified System.Environment as E

-- Keep the effect of the user action across both a region and a callback.
withBuffer :: Effect e a -> Effect [Foreign,e] a
withBuffer action = M.allocaBytes 8 (\_ -> action)

lookupValue :: Effect [Environment] (Maybe String)
lookupValue = E.lookupEnv "FASTHS_TEST_ENV"

report :: Effect [Environment,Console] ()
report = do
  result <- lookupValue
  case result of
    Just value -> putStrLn value
    Nothing -> putStrLn "missing"

main :: Effect [FileSystem,Console,Environment,Foreign] ()
main = withRegion 65536 $ do
  exists <- fileExists "ok/effect_library.hs"
  if exists then withBuffer report else putStrLn "missing source"
