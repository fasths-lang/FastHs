-- Observe the current owner region without allocating or reserving space.
-- The answer is zero outside a region and when no capacity remains.
module System.Region (remainingRegionBytes) where

foreign import ccall "fhs_remaining_region_bytes" remainingRegionBytes :: IO Int
