-- Linux, level-triggered. Unregister before closing a borrowed descriptor.
module Network.Reactor
  ( Loop, Ticket, Interest(..), Event(..), open, watch, change, remove, descriptor, wake, next, close ) where

import qualified Foreign.Native as N

newtype Loop = Loop N.Cell
newtype Ticket = Ticket Int deriving (Eq)
data Interest = Readable | Writable | Both
data Event = Timeout | Wake | Ready Ticket Bool Bool Bool deriving (Eq)

mask :: Interest -> Int
mask Readable = 1
mask Writable = 2
mask Both = 3

foreign import ccall "fhs_loop_open" cOpen :: Int -> IO Int
foreign import ccall "fhs_loop_ctl" cCtl :: Int -> Int -> Int -> Int -> IO Int
foreign import ccall "fhs_loop_wake" cWake :: Int -> IO Int
foreign import ccall "fhs_loop_next" cNext :: Int -> Int -> IO Int
foreign import ccall "fhs_loop_close" cClose :: Int -> IO Int

open :: Int -> IO (Either Int Loop)
open n = cOpen n >>= N.openCell Loop

watch :: Loop -> Int -> Interest -> IO (Either Int Ticket)
watch (Loop c) fd interest = do
  h <- N.handle c
  rc <- cCtl h fd (mask interest) 1
  return (if rc < 0 then Left rc else Right (Ticket rc))

change :: Loop -> Ticket -> Interest -> IO Int
change (Loop c) (Ticket t) interest = do
  h <- N.handle c
  cCtl h t (mask interest) 0

remove :: Loop -> Ticket -> IO Int
remove (Loop c) (Ticket t) = do
  h <- N.handle c
  cCtl h t 0 0

foreign import ccall "fhs_loop_fd" cFd :: Int -> Int -> IO Int

descriptor :: Loop -> Ticket -> IO Int
descriptor (Loop c) (Ticket t) = do
  h <- N.handle c
  cFd h t

wake :: Loop -> IO Int
wake (Loop c) = N.handle c >>= cWake

-- Timeout is in milliseconds. Ready reports read, write and hangup/error.
next :: Loop -> Int -> IO (Either Int Event)
next (Loop c) ms = do
  h <- N.handle c
  n <- cNext h ms
  return (if n < 0 then Left n else if n == 0 then Right Timeout else if n == 1 then Right Wake
          else Right (Ready (Ticket (shrI n 3)) (andI n 1 /= 0) (andI n 2 /= 0) (andI n 4 /= 0)))

close :: Loop -> IO Int
close (Loop c) = N.closeCell c cClose
