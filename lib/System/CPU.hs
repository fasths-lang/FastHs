-- Linux current-thread affinity and preferred NUMA node. Permission and
-- cpuset failures propagate as negative errno.
module System.CPU
  ( current, pin, allowed, preferNode, lockMemory, unlockMemory, validCPU ) where

foreign import ccall "fhs_cpu_current" cCurrent :: IO Int
foreign import ccall "fhs_cpu_set" cSet :: Int -> Int -> IO Int
foreign import ccall "fhs_numa" cNuma :: Int -> IO Int
foreign import ccall "fhs_mlock" cLock :: Int -> IO Int

-- Keep the raw FFI binding private like the other process operations.
current :: IO Int
current = cCurrent

validCPU :: Int -> Bool
validCPU n = n >= 0 && n < 1024

pin :: Int -> IO Int
pin n = if validCPU n then cSet n 1 else return (-22)

allowed :: Int -> IO Int
allowed n = if validCPU n then cSet n 0 else return (-22)

preferNode :: Int -> IO Int
preferNode n = if n >= 0 && n < 1024 then cNuma n else return (-22)

lockMemory :: IO Int
lockMemory = cLock 1

unlockMemory :: IO Int
unlockMemory = cLock 0
