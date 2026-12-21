-- Single-owner, multiplexed libpq connections. See docs/BACKEND.md.
module Database.PostgreSQL.Pool
  ( Pool, Lease, Result(..), Transaction(..), open, replenish, checkout, timedCheckout, start, commit, poll
  , startNullable, cell, elapsedNs, transaction, descriptor, wantsWrite, cancel, reset, release, close ) where

import Foreign.C.String (CString)
import qualified Foreign.Native as N
import qualified System.Time as T

data Pool = Pool N.Cell String
data Lease = Lease N.Cell Int
data Result = Waiting | Rows Int | Server Str | Unknown Int | Local Int deriving (Eq)
data Transaction = Idle | Active | InTransaction | Aborted | Unavailable deriving (Eq)

foreign import ccall "fhs_pool_open" cOpen :: Int -> CString -> IO Int
foreign import ccall "fhs_pool_fill" cFill :: Int -> CString -> IO Int
foreign import ccall "fhs_pool_try" cTry :: Int -> Int -> IO Int
foreign import ccall "fhs_pool_start" cStart :: Int -> Int -> CString -> Int -> Int -> Int -> IO Int
foreign import ccall "fhs_pool_commit" cCommit :: Int -> Int -> Int -> IO Int
foreign import ccall "fhs_pool_poll" cPoll :: Int -> Int -> IO Int
foreign import ccall "fhs_pool_status" cStatus :: Int -> Int -> Int -> IO Int
foreign import ccall "fhs_pool_state" cState :: Int -> Int -> Int -> Int -> IO Int
foreign import ccall "fhs_pool_cell" cCell :: Int -> Int -> Int -> Int -> Int -> Int -> IO Int
foreign import ccall "fhs_pool_drop" cDrop :: Int -> Int -> IO Int
foreign import ccall "fhs_pool_return" cReturn :: Int -> Int -> IO Int
foreign import ccall "fhs_pool_close" cClose :: Int -> IO Int

open :: Int -> String -> IO (Either Int Pool)
open n info = N.withText info (cOpen n) >>= N.openCell (\c -> Pool c info)

replenish :: Pool -> IO Int
replenish (Pool c info) = do
  h <- N.handle c
  N.withText info (cFill h)

checkout :: Pool -> Int -> IO (Either Int Lease)
checkout (Pool c _) until = do
  h <- N.handle c
  rc <- cTry h until
  return (if rc > 0 then Right (Lease c rc) else Left rc)

-- Reuse the original arrival and deadline on every attempt after EAGAIN.
timedCheckout :: Pool -> Int -> Int -> IO (Int,Either Int Lease)
timedCheckout pool arrival until = do
  now <- T.getMonotonicNs
  if arrival < 0 || now < arrival then return (0,Left (-22)) else do
    result <- checkout pool until
    end <- T.getMonotonicNs
    return (end-arrival,result)

submitted :: Int -> Result
submitted code = if code == 0 then Waiting else if code == -115 then Unknown code else Local code

start :: Lease -> String -> [String] -> Int -> IO Result
start (Lease c k) sql args ns = do
  h <- N.handle c
  rc <- N.withText sql (\s -> N.withArgs args (\n p -> cStart h k s n p ns))
  return (submitted rc)

startNullable :: Lease -> String -> [Maybe String] -> Int -> IO Result
startNullable (Lease c k) sql args ns = do
  h <- N.handle c
  rc <- N.withText sql (\s -> N.withNullableArgs args (\n p -> cStart h k s n p ns))
  return (submitted rc)

commit :: Lease -> Int -> IO Result
commit (Lease c k) ns = do
  h <- N.handle c
  fmap submitted (cCommit h k ns)

poll :: Lease -> IO Result
poll (Lease c k) = do
  h <- N.handle c
  rc <- cPoll h k
  if rc == -121 then do
    state <- N.receive 5 (cState h k)
    return (case state of
      Right s -> Server s
      Left e -> Unknown e)
  else return (if rc >= 0 then Rows rc else if rc == -11 then Waiting
               else if rc == -115 || rc == -110 then Unknown rc else Local rc)

cell :: Lease -> Int -> Int -> Int -> IO (Either Int Str)
cell (Lease c k) row col cap = do
  h <- N.handle c
  N.receive cap (cCell h k row col)

transaction :: Lease -> IO Transaction
transaction (Lease c k) = do
  h <- N.handle c
  code <- cStatus h k 0
  return (case code of
    0 -> Idle
    1 -> Active
    2 -> InTransaction
    3 -> Aborted
    _ -> Unavailable)

elapsedNs :: Lease -> IO Int
elapsedNs (Lease c k) = do
  h <- N.handle c
  cStatus h k 1

descriptor :: Lease -> IO Int
descriptor (Lease c k) = do
  h <- N.handle c
  cStatus h k 2

wantsWrite :: Lease -> IO Int
wantsWrite (Lease c k) = do
  h <- N.handle c
  cStatus h k 3

cancel :: Lease -> IO Result
cancel (Lease c k) = do
  h <- N.handle c
  rc <- cDrop h k
  return (if rc == 0 then Rows 0 else submitted rc)

-- If aborted, first execute ROLLBACK. Await reset before calling release.
reset :: Lease -> Int -> IO Result
reset lease = start lease "DISCARD ALL" []

release :: Lease -> IO Int
release (Lease c k) = do
  h <- N.handle c
  cReturn h k

close :: Pool -> IO Int
close (Pool c _) = N.closeCell c cClose
