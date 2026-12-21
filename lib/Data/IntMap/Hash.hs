-- Immutable bulk-built table. The private construction pass uses linear
-- probing. No deletions or tombstones, so an empty slot terminates a probe.
module Data.IntMap.Hash
  ( Table, fromList, size, capacity, lookup, lookupGroup, findWithDefault ) where

import FastPrelude hiding (lookup)
import Data.ByteScan (mask32, trailingZeros)

data Table a = Table Int Int Str [Int] [a]

size :: Table a -> Int
size (Table n _ _ _ _) = n

capacity :: Table a -> Int
capacity (Table _ mask _ _ _) = mask + 1

-- MurmurHash3 finalizer over wrapping machine integers.
mixKey :: Int -> Int
mixKey k =
  let a = xorI k (shrI k 33) * (-49064778989728563)
      b = xorI a (shrI a 33) * (-4265267296055464877)
  in xorI b (shrI b 33)

fingerprint :: Int -> Int
fingerprint hash = 1 + andI hash 127

fromList :: [(Int, a)] -> Table a
fromList pairs =
  let needed = length pairs
      choose cap =
        if needed <= cap - quot cap 8 then cap
        else if cap >= shlI 1 58 then error "hash table too large"
        else choose (cap * 2)
      cap = choose 32
      mask = cap - 1
      zeros i buf = if i == cap + 31 then buf else zeros (i+1) (primStrPoke buf i (chr 0))
      -- The first 31 controls are mirrored to allow a single unaligned
      -- load for a group even when it wraps around the end of the table.
      mark buf i fp =
        let b = primStrPoke buf i (chr fp)
        in if i < 31 then primStrPoke b (i + cap) (chr fp) else b
      go [] n buf keys vals = Table n mask buf keys vals
      go ((k,v):rest) n buf keys vals =
        let hash = mixKey k
            fp = fingerprint hash
            find i =
              let b = ord (strAt buf i)
              in if b == 0 || (b == fp && primPackedAt keys i == k) then i
                 else find (andI (i + 1) mask)
            idx = find (andI (shrI hash 7) mask)
        in if ord (strAt buf idx) == 0 then
             go rest (n+1) (mark buf idx fp) (primListPoke keys idx k) (primListPoke vals idx v)
           else go rest n buf keys (primListPoke vals idx v)
  in go pairs 0 (zeros 0 (primStrAlloc (cap + 31))) (primListAlloc cap) (primListAlloc cap)

lookup :: Int -> Table a -> Maybe a
lookup k (Table _ mask buf keys vals) =
  let hash = mixKey k
      fp = fingerprint hash
      go i =
        let b = ord (strAt buf i)
        in if b == 0 then Nothing
           else if b == fp && primPackedAt keys i == k then Just (primPackedAt vals i)
           else go (andI (i + 1) mask)
  in go (andI (shrI hash 7) mask)

lookupGroup :: Int -> Table a -> Maybe a
lookupGroup k (Table _ mask buf keys vals) =
  let hash = mixKey k
      fp = fingerprint hash
      match start bits =
        if bits == 0 then Nothing
        else let i = andI (start + trailingZeros bits) mask
             in if primPackedAt keys i == k then Just (primPackedAt vals i)
                else match start (andI bits (bits - 1))
      go start =
        let candidates = mask32 buf start fp 255
            ends = mask32 buf start 0 255
            before = if ends == 0 then candidates else andI candidates (andI ends (0 - ends) - 1)
        in case match start before of
             Just x -> Just x
             Nothing -> if ends == 0 then go (andI (start + 32) mask) else Nothing
  in go (andI (shrI hash 7) mask)

findWithDefault :: a -> Int -> Table a -> a
findWithDefault fallback k table = case lookup k table of
  Nothing -> fallback
  Just v -> v
