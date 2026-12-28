-- Shell-free Linux child management. Only the owner may reap or signal.
module System.Process
  ( Child, Status(..), spawn, spawnSupervised, poll, wait, waitTimeout, signal, terminate, validSignal ) where

import qualified Foreign.Native as N

foreign import ccall "fhs_spawn" cSpawn :: Int -> Int -> IO Int
foreign import ccall "fhs_spawn_supervised" cSpawnSupervised :: Int -> Int -> IO Int
foreign import ccall "fhs_wait" cWait :: Int -> Int -> IO Int
foreign import ccall "fhs_signal" cSignal :: Int -> Int -> IO Int

newtype Child = Child N.Cell
data Status = Running | Exited Int | Signalled Int | WaitError Int deriving (Eq)

spawn :: String -> [String] -> IO (Either Int Child)
spawn program args = do
  pid <- N.withArgs (program:args) cSpawn
  N.openCell Child pid

-- Explicit executable path. Linux sends SIGTERM when the creating thread dies.
spawnSupervised :: String -> [String] -> IO (Either Int Child)
spawnSupervised program args = do
  pid <- N.withArgs (program:args) cSpawnSupervised
  N.openCell Child pid

status :: Child -> Int -> IO Status
status (Child c) block = do
  pid <- N.handle c
  code <- cWait pid block
  if code == -11 then return Running else do
    if code >= 0 || code == -10 then do
      _ <- N.closeCell c (\_ -> return 0)
      return ()
    else return ()
    return (if code < 0 then WaitError code else if code >= 256 then Signalled (code-256) else Exited code)

poll :: Child -> IO Status
poll child = status child 0

wait :: Child -> IO Status
wait child = status child (-1)

validSignal :: Int -> Bool
validSignal sig = sig >= 1 && sig <= 64

signal :: Child -> Int -> IO Int
signal (Child c) sig =
  if not (validSignal sig) then return (-22) else do
    pid <- N.handle c
    cSignal pid sig

terminate :: Child -> IO Int
terminate child = signal child 15

waitTimeout :: Child -> Int -> IO Status
waitTimeout child ms =
  if ms < 0 || ms > 2147483647 then return (WaitError (-22)) else status child ms
