-- Cumulative per-request admission. Refusals never debit the account.
module System.RequestBudget
  ( Cost(..), Budget, Refusal(..), begin, reserve, cancel, admit, Isolation(..), isolated ) where

import qualified System.Clock as C
import qualified System.Process as P

-- Ingress, scratch, streamed bytes, buffers, handles, queue entries, foreign bytes.
data Cost = Cost Int Int Int Int Int Int Int
data Budget = Budget C.Clock Int (Ref Int) (Ref (Int,Int)) (Ref (Int,Int)) (Ref (Int,Int)) (Ref Int)
data Refusal = Invalid | Cancelled | Expired | Input | Scratch | Output | Buffers
             | Handles | Queue | External deriving (Eq)

valid (Cost a b c d e f g) = a >= 0 && b >= 0 && c >= 0 && d >= 0 && e >= 0 && f >= 0 && g >= 0

begin :: C.Clock -> Int -> Cost -> IO (Maybe Budget)
begin clock ns cost@(Cost a b c d e f g) = do
  (now,_) <- C.sample clock
  case C.deadline now ns of
    Nothing -> return Nothing
    Just end -> if not (valid cost) then return Nothing else do
      stopped <- newRef 0
      x <- newRef (a,b)
      y <- newRef (c,d)
      z <- newRef (e,f)
      t <- newRef g
      return (Just (Budget clock end stopped x y z t))

cancel :: Budget -> IO ()
cancel (Budget _ _ stop _ _ _ _) = writeRef stop 1

reserve :: Budget -> Cost -> IO (Maybe Refusal)
reserve (Budget clock end stop x y z t) cost@(Cost a b c d e f g) = do
  (now,_) <- C.sample clock
  stopped <- readRef stop
  (i,j) <- readRef x
  (k,l) <- readRef y
  (m,n) <- readRef z
  o <- readRef t
  if stopped /= 0 then return (Just Cancelled)
  else if now >= end then return (Just Expired)
  else if not (valid cost) then return (Just Invalid)
  else if a > i then return (Just Input)
  else if b > j then return (Just Scratch)
  else if c > k then return (Just Output)
  else if d > l then return (Just Buffers)
  else if e > m then return (Just Handles)
  else if f > n then return (Just Queue)
  else if g > o then return (Just External)
  else do
    writeRef x (i-a,j-b)
    writeRef y (k-c,l-d)
    writeRef z (m-e,n-f)
    writeRef t (o-g)
    return Nothing

admit :: Budget -> Cost -> IO a -> IO (Either Refusal a)
admit b cost action = do
  refusal <- reserve b cost
  case refusal of
    Just e -> return (Left e)
    Nothing -> fmap Right action

-- Only a start error rules out external side effects. Preserve the handle
-- when a child cannot be reaped in the bounded shutdown interval.
data Isolation = NotStarted Int | Finished P.Status | Interrupted P.Status | Outstanding P.Child

isolated :: String -> [String] -> Int -> IO Isolation
isolated exe args ms =
  if ms < 1 || ms > 2147483647 then return (NotStarted (-22)) else do
    result <- P.spawn exe args
    case result of
      Left e -> return (NotStarted e)
      Right child -> do
        status <- P.waitTimeout child ms
        case status of
          P.Running -> do
            _ <- P.signal child 9
            final <- P.waitTimeout child 1000
            return (case final of
              P.Running -> Outstanding child
              P.WaitError _ -> Outstanding child
              _ -> Interrupted final)
          P.WaitError _ -> return (Outstanding child)
          _ -> return (Finished status)
