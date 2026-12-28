module System.Posix
  ( Lock, tryLock, unlock, replaceFile, validMode, mkdir, unlink
  , Shutdown, watchShutdown, pollShutdown, closeShutdown ) where

import qualified Foreign.Native as N
import Foreign.C.String (CString)

foreign import ccall "fhs_lock" cLock :: CString -> IO Int
foreign import ccall "fhs_unlock" cUnlock :: Int -> IO Int
foreign import ccall "fhs_replace" cReplace :: CString -> Int -> Int -> Int -> IO Int

foreign import ccall "fhs_mkdir" cMkdir :: CString -> Int -> IO Int
foreign import ccall "fhs_unlink" cUnlink :: CString -> IO Int
foreign import ccall "fhs_shutdown_watch" cWatch :: IO Int
foreign import ccall "fhs_shutdown_poll" cPoll :: Int -> IO Int
foreign import ccall "fhs_shutdown_close" cClose :: Int -> IO Int

newtype Lock = Lock N.Cell
newtype Shutdown = Shutdown N.Cell

-- Block SIGINT and SIGTERM on the calling thread before starting workers.
-- The owner must poll and close on that same thread.
watchShutdown :: IO (Either Int Shutdown)
watchShutdown = cWatch >>= N.openCell Shutdown

-- Zero means no pending signal. Otherwise return its number or negative errno.
pollShutdown :: Shutdown -> IO Int
pollShutdown (Shutdown c) = N.handle c >>= cPoll

closeShutdown :: Shutdown -> IO Int
closeShutdown (Shutdown c) = N.closeCell c cClose

mkdir :: String -> Int -> IO Int
mkdir path mode =
  if validMode mode then N.withText path (\p -> cMkdir p mode) else return (-22)

unlink :: String -> IO Int
unlink path = N.withText path cUnlink

tryLock :: String -> IO (Either Int Lock)
tryLock path = do
  fd <- N.withText path cLock
  N.openCell Lock fd

unlock :: Lock -> IO Int
unlock (Lock c) = N.closeCell c cUnlock

validMode :: Int -> Bool
validMode mode = mode >= 0 && mode <= 511

-- Write, sync, rename in the same directory, then sync the directory.
replaceFile :: String -> Int -> Str -> IO Int
replaceFile path mode s =
  if not (validMode mode) then return (-22)
  else N.withText path (\p -> N.withBytes s (cReplace p mode))
