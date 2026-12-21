module System.Clock
  ( Clock, realClock, virtualClock, sample, advance, setWall, deadline ) where

import qualified System.Time as T

-- Both fields are nanoseconds. A wall adjustment never changes deadlines.
data Clock = Host | Virtual (Ref (Int,Int))

realClock :: Clock
realClock = Host

virtualClock :: Int -> Int -> IO Clock
virtualClock mono wall = do
  cell <- newRef (mono,wall)
  return (Virtual cell)

sample :: Clock -> IO (Int,Int)
sample Host = do
  mono <- T.getMonotonicNs
  wall <- T.getEpochNs
  return (mono,wall)
sample (Virtual cell) = readRef cell

deadline :: Int -> Int -> Maybe Int
deadline now dt = if dt < 0 || now > maxBound - dt then Nothing else Just (now+dt)

advance :: Clock -> Int -> IO Bool
advance Host _ = return False
advance (Virtual cell) dt = do
  (mono,wall) <- readRef cell
  case (deadline mono dt, deadline wall dt) of
    (Just m,Just w) -> writeRef cell (m,w) >> return True
    _ -> return False

setWall :: Clock -> Int -> IO Bool
setWall Host _ = return False
setWall (Virtual cell) wall = do
  (mono,_) <- readRef cell
  writeRef cell (mono,wall)
  return True
