-- Cooperative structured tasks. One owner, no callbacks on foreign threads.
module Control.Concurrent.Scope
  ( Scope, Task, Outcome(..), Step(..), withScope, spawn, join, cancel, resume, race, index ) where

import qualified Control.Concurrent.Atomic as A
import qualified System.Clock as C

-- A scope admits at most limit tasks over its lifetime. Never recycle a slot.
data Scope = Scope C.Clock Int Int (Ref Int) A.AtomicArray
data Task = Task Scope Int
data Step = Wait Bool | Done Int | Fail Int
data Outcome = Pending | Completed Int | Failed Int | Cancelled Bool | TimedOut Bool deriving (Eq)

index :: Task -> Int
index (Task _ i) = i

-- Each slot holds deadline, state, result and a dispatch guard. State 1
-- remembers that external work may have taken effect before cancellation.
withScope :: C.Clock -> Int -> Int -> (Int -> IO ()) -> (Scope -> IO a) -> IO (Maybe a)
withScope clock limit ns release body = do
  (now,_) <- C.sample clock
  case C.deadline now ns of
    Nothing -> return Nothing
    Just end -> if limit < 1 || limit > 1048576 then return Nothing else do
      count <- newRef 0
      slots <- A.newAtomicArray (limit*4) 0
      let scope = Scope clock limit end count slots
      answer <- body scope
      n <- readRef count
      writeRef count (-1)
      let drain i w =
            if i == n then ()
            else let _ = unIO (cancel (Task scope i)) w
                     _ = unIO (release i) w
                 in drain (i+1) w
      IO (\w -> drain 0 w)
      return (Just answer)

spawn :: Scope -> Int -> IO (Maybe Task)
spawn scope@(Scope clock limit end count slots) ns = do
  n <- readRef count
  (now,_) <- C.sample clock
  case C.deadline now ns of
    Nothing -> return Nothing
    Just t -> if n < 0 || n >= limit then return Nothing else do
      A.storeRelaxedAt slots (4*n) (min end t)
      writeRef count (n+1)
      return (Just (Task scope n))

-- A late reply never changes a terminal result. Expiry wins a tie with
-- completion. A completed external write can still require reconciliation.
join :: Task -> IO Outcome
join (Task (Scope clock _ _ _ slots) i) = do
  let pos = 4*i
  state <- A.loadRelaxedAt slots (pos+1)
  if state < 2 then do
    (now,_) <- C.sample clock
    end <- A.loadRelaxedAt slots pos
    if now < end then return Pending else do
      A.storeRelaxedAt slots (pos+1) (6+state)
      return (TimedOut (state == 1))
  else if state < 4 then do
    value <- A.loadRelaxedAt slots (pos+2)
    return (if state == 2 then Completed value else Failed value)
  else return (if state < 6 then Cancelled (state == 5) else TimedOut (state == 7))

cancel :: Task -> IO Outcome
cancel t@(Task (Scope _ _ _ _ a) i) = do
  status <- join t
  if status /= Pending then return status else do
    flag <- A.loadRelaxedAt a (4*i+1)
    A.storeRelaxedAt a (4*i+1) (4+flag)
    return (Cancelled (flag == 1))

-- Dispatch one bounded step when its input or readiness ticket is ready.
-- Declare possible side effects before crossing a native boundary.
resume :: Task -> Bool -> IO Step -> IO Outcome
resume t@(Task (Scope _ _ _ _ a) i) mutating action = do
  before <- join t
  busy <- A.loadRelaxedAt a (4*i+3)
  if before /= Pending || busy /= 0 then return before else do
    let mark = A.storeRelaxedAt a (4*i+1) 1
        finish tag n = do
          A.storeRelaxedAt a (4*i+2) n
          A.storeRelaxedAt a (4*i+1) tag
    A.storeRelaxedAt a (4*i+3) 1
    if mutating then mark else return ()
    step <- action
    case step of
      Wait True -> do
        state <- A.loadRelaxedAt a (4*i+1)
        if state == 0 then mark else return ()
      _ -> return ()
    A.storeRelaxedAt a (4*i+3) 0
    after <- join t
    if after /= Pending then return after else do
      case step of
        Wait _ -> return ()
        Done n -> finish 2 n
        Fail e -> finish 3 e
      join t

-- Poll a race. Left wins if both have already finished.
race :: Task -> Task -> IO (Maybe (Bool,Outcome))
race a b = do
  x <- join a
  y <- join b
  if x /= Pending then cancel b >> return (Just (True,x))
  else if y /= Pending then cancel a >> return (Just (False,y))
  else return Nothing
