module Control.Exception
  ( Exception
  , IOException
  , catch
  , try
  , bracket
  , bracket_
  , finally
  , onException
  , ioError
  ) where

import FastPrelude
import Data.Typeable (Typeable)

class (Typeable e, Show e) => Exception e

type IOException = IOError

catch :: IO a -> (IOError -> IO a) -> IO a
catch = catchIOError

try :: IO a -> IO (Either IOError a)
try = tryIOError

bracket :: IO a -> (a -> IO b) -> (a -> IO c) -> IO c
bracket acquire release use = do
  res <- acquire
  val <- catchIOError (use res) (\e -> do { _ <- release res; ioError e })
  _ <- release res
  return val

bracket_ :: IO a -> IO b -> IO c -> IO c
bracket_ before after thing = bracket before (\_ -> after) (\_ -> thing)

finally :: IO a -> IO b -> IO a
finally act after = do
  val <- catchIOError act (\e -> do { _ <- after; ioError e })
  _ <- after
  return val

onException :: IO a -> IO b -> IO a
onException io what = catchIOError io (\e -> do { _ <- what; ioError e })
