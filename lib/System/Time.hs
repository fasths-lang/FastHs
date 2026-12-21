{-# LANGUAGE CPP #-}
module System.Time
  ( Time
  , getTime
  , getMonotonicNs
  , getMonotonicMs
  , getEpochSeconds
  , getEpochMillis
  , getEpochNs
  , timeAction
  ) where

import FastPrelude
import Foreign.Ptr (Ptr, ptrToAddr, addrToPtr)
import Foreign.C.Types (CInt, CLong)
import Foreign.Marshal.Alloc (allocaBytes)

-- High-resolution monotonic and wall-clock time (zero malloc):
--   - Linux / macOS: POSIX clock_gettime
--   - Windows: Win32 QueryPerformanceCounter + GetSystemTimeAsFileTime (kernel32)

#ifdef mingw32_HOST_OS

foreign import ccall "QueryPerformanceCounter" cQPC :: Ptr CLong -> IO CInt
foreign import ccall "QueryPerformanceFrequency" cQPF :: Ptr CLong -> IO CInt
foreign import ccall "GetSystemTimeAsFileTime" cGetFileTime :: Ptr CLong -> IO ()

getMonotonicNs :: IO Int
getMonotonicNs =
  allocaBytes 16 $ \buf -> do
    let base = ptrToAddr buf
    ok1 <- cQPF (addrToPtr base)
    ok2 <- cQPC (addrToPtr (base + 8))
    if ok1 == 0 || ok2 == 0 then return 0
    else do
      freq <- IO (\w -> primPeekI64 base w)
      cnt  <- IO (\w -> primPeekI64 (base + 8) w)
      if freq <= 0 then return 0
      else
        let sec = cnt `quot` freq
            remTicks = cnt `rem` freq
        in return (sec * 1000000000 + (remTicks * 1000000000) `quot` freq)

readUnixTicks100Ns :: IO Int
readUnixTicks100Ns =
  allocaBytes 8 $ \buf -> do
    let base = ptrToAddr buf
    cGetFileTime (addrToPtr base)
    ft <- IO (\w -> primPeekI64 base w)
    -- 100-ns intervals between 1601-01-01 and 1970-01-01
    return (ft - 116444736000000000)

getEpochSeconds :: IO Int
getEpochSeconds = do
  t <- readUnixTicks100Ns
  return (t `quot` 10000000)

getEpochMillis :: IO Int
getEpochMillis = do
  t <- readUnixTicks100Ns
  return (t `quot` 10000)

getEpochNs :: IO Int
getEpochNs = do
  ticks <- readUnixTicks100Ns
  return (ticks * 100)

#else

primHostPlatform :: World -> Int
primHostPlatform = _primitive "fast.hostPlatform"

foreign import ccall "clock_gettime" cClockGetTime :: CInt -> Ptr CLong -> IO CInt

readClockNs :: Int -> IO Int
readClockNs clkId =
  allocaBytes 16 $ \ts -> do
    let base = ptrToAddr ts
    rc <- cClockGetTime (fromIntegral clkId) (addrToPtr base)
    if rc /= 0 then return 0
    else do
      sec  <- IO (\w -> primPeekI64 base w)
      nsec <- IO (\w -> primPeekI64 (base + 8) w)
      return (sec * 1000000000 + nsec)

getMonotonicNs :: IO Int
getMonotonicNs = do
  host <- IO primHostPlatform
  -- CLOCK_MONOTONIC: 1 on Linux, 6 on macOS
  readClockNs (if host == 1 then 6 else 1)

getEpochSeconds :: IO Int
getEpochSeconds =
  allocaBytes 16 $ \ts -> do
    let base = ptrToAddr ts
    rc <- cClockGetTime 0 (addrToPtr base)
    if rc /= 0 then return 0
    else IO (\w -> primPeekI64 base w)

getEpochMillis :: IO Int
getEpochMillis = do
  ns <- readClockNs 0
  return (ns `quot` 1000000)

getEpochNs :: IO Int
getEpochNs = readClockNs 0

#endif

-- Wall time in nanoseconds since the Unix epoch. For elapsed time or a
-- deadline use getMonotonicNs, since the wall clock can move backwards.
type Time = Int

getTime :: IO Time
getTime = getEpochNs

getMonotonicMs :: IO Double
getMonotonicMs = do
  ns <- getMonotonicNs
  return (fromIntegral ns / 1000000.0)

-- Measure elapsed wall time in milliseconds of an IO action.
timeAction :: IO a -> IO (a, Double)
timeAction act = do
  t0 <- getMonotonicNs
  res <- act
  t1 <- getMonotonicNs
  return (res, fromIntegral (t1 - t0) / 1000000.0)
