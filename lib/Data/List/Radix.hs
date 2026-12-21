-- Stable signed Int ordering. Neither input slices nor shared lists are mutated.
module Data.List.Radix (sortInt, sortOn, lookupMany) where

import qualified Data.List as L
import qualified Data.Vector as V

radix :: (a -> Int) -> [a] -> [a]
radix key xs =
  let packed = V.toList (V.fromList xs)
      n = abs (primListSpan packed)
      digit shift x = andI (shrI (xorI (key x) (shlI 1 63)) shift) 255
      clear i h = if i == 256 then h else clear (i+1) (primListPoke h i 0)
      count src shift i h =
        if i == n then h
        else let b = digit shift (primPackedAt src i)
             in count src shift (i+1) (primListPoke h b (primPackedAt h b + 1))
      prefix i k h =
        if i == 256 then h
        else let next = k + primPackedAt h i
             in prefix (i+1) next (primListPoke h i k)
      scatter src shift i h dst =
        if i == n then dst
        else let x = primPackedAt src i
                 b = digit shift x
                 pos = primPackedAt h b
             in scatter src shift (i+1) (primListPoke h b (pos+1)) (primListPoke dst pos x)
      pass shift src dst spare hist =
        if shift == 64 then src
        else let h = count src shift 0 (clear 0 hist)
                 b = digit shift (primPackedAt src 0)
             in if primPackedAt h b == n then pass (shift+8) src dst spare h
                else let ordered = scatter src shift 0 (prefix 0 0 h) dst
                     in pass (shift+8) ordered spare ordered h
  in if n < 128 then L.sortBy (\x y -> compare (key x) (key y)) packed
     else pass 0 packed (primListAlloc n) (primListAlloc n) (primListAlloc 256)

sortInt :: [Int] -> [Int]
sortInt = radix id

-- Evaluate the projection once per element, including on the small-input path.
sortOn :: (a -> Int) -> [a] -> [a]
sortOn key xs = map snd (radix fst (map (\x -> (key x, x)) xs))

-- As with Prelude.lookup the first occurrence wins. Queries retain their order.
lookupMany :: [(Int, a)] -> [Int] -> [Maybe a]
lookupMany pairs keys =
  let ordered = radix fst pairs
      n = abs (primListSpan ordered)
      search key lo hi =
        if lo == hi then
          if lo == n then Nothing
          else let (k,v) = primPackedAt ordered lo in if k == key then Just v else Nothing
        else let mid = lo + quot (hi-lo) 2
             in if fst (primPackedAt ordered mid) < key then search key (mid+1) hi
                else search key lo mid
  in map (\key -> search key 0 n) keys
