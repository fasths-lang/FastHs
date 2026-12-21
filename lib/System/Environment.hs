module System.Environment
  ( getArgs
  , getProgName
  , getEnv
  , lookupEnv
  ) where
import FastPrelude hiding (getArgs, getEnv)
import qualified FastPrelude as FP

getArgs :: IO [String]
getArgs = fmap (map strToChars) FP.getArgs

getProgName :: IO String
getProgName = IO (\w ->
  if primArgCount w > 0 then strToChars (primArgAt 0 w)
  else "")

lookupEnv :: String -> IO (Maybe String)
lookupEnv name = fmap (fmap strToChars) (FP.getEnv (strFromChars name))

getEnv :: String -> IO String
getEnv name = do
  m <- lookupEnv name
  case m of
    Just v  -> return v
    Nothing -> ioError (IOError DoesNotExistType "getEnv" "does not exist" Nothing (Just (strFromChars name)))
