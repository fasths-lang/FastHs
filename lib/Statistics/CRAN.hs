-- Run with tools/cran/cran.py run. stdin is reserved for the session.
module Statistics.CRAN
  ( Handle, Argument(..), call, keep, release ) where

import FastPrelude
import qualified Data.Aeson as A
import qualified System.IO as IO

newtype Handle = Handle String
-- An empty name supplies a positional argument. Use Ref for R objects,
-- such as data frames, fitted models and plots, kept in the same session.
data Argument = Value String A.Value | Ref String Handle

argument :: Argument -> A.Value
argument (Value name x) = A.Array [A.String name,A.Bool False,x]
argument (Ref name (Handle key)) = A.Array [A.String name,A.Bool True,A.String key]

request :: [A.Value] -> IO (Either String A.Value)
request fields = do
  putStrLn ("@FastHsCRAN/1 "++A.encode (A.Array fields))
  IO.hFlush IO.stdout
  line <- IO.hGetLineStr IO.stdin
  return (case A.decodeValueStr line of
    Right (A.Array [A.Bool True,y]) -> Right y
    Right (A.Array [A.Bool False,A.String msg]) -> Left msg
    Left msg -> Left msg
    _ -> Left "invalid CRAN reply")

invoke :: String -> String -> String -> [Argument] -> IO (Either String A.Value)
invoke op pkg name args =
  request [A.String op,A.String pkg,A.String name,A.Array (map argument args)]

call :: String -> String -> [Argument] -> IO (Either String A.Value)
call = invoke "call"

keep :: String -> String -> [Argument] -> IO (Either String Handle)
keep pkg name args = do
  result <- invoke "keep" pkg name args
  return (case result of
    Right (A.String key) -> Right (Handle key)
    Left msg -> Left msg
    _ -> Left "invalid CRAN handle")

release :: Handle -> IO (Either String ())
release (Handle key) = do
  result <- request [A.String "release",A.String key]
  return (fmap (\_ -> ()) result)
