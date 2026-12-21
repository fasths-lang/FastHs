module Data.Trie
  ( Trie
  , empty
  , singleton
  , null
  , size
  , insert
  , delete
  , lookup
  , member
  , fromList
  , toList
  , submap
  , prefixMatches
  , keysWithPrefix
  , longestPrefix
  , union
  , mapValues
  , DecimalTrie
  , buildDecimalTrie
  , decimalPrefixMatches
  ) where

import FastPrelude hiding (null, lookup)
import qualified Data.Map as M

-- Persistent prefix tree (Trie) indexed by Char keys, backed by Data.Map.
-- Ideal for autocomplete, IP/URL routing, dictionary lookup, and longest-prefix matching.

data Trie a = Trie (Maybe a) (M.Map Char (Trie a))

empty :: Trie a
empty = Trie Nothing M.empty

singleton :: String -> a -> Trie a
singleton k v = insert k v empty

null :: Trie a -> Bool
null (Trie Nothing cs) = M.null cs
null _                 = False

size :: Trie a -> Int
size (Trie mv cs) =
  let self = case mv of { Just _ -> 1; Nothing -> 0 }
  in foldl (\acc (_, sub) -> acc + size sub) self (M.toList cs)

insert :: String -> a -> Trie a -> Trie a
insert [] v (Trie _ cs) = Trie (Just v) cs
insert (c:rs) v (Trie mv cs) =
  let child = case M.lookup c cs of
                Just sub -> sub
                Nothing  -> empty
      child' = insert rs v child
  in Trie mv (M.insert c child' cs)

delete :: String -> Trie a -> Trie a
delete [] (Trie _ cs) = Trie Nothing cs
delete (c:rs) t@(Trie mv cs) =
  case M.lookup c cs of
    Nothing  -> t
    Just sub ->
      let sub' = delete rs sub
          cs'  = if null sub' then M.delete c cs else M.insert c sub' cs
      in Trie mv cs'

lookup :: String -> Trie a -> Maybe a
lookup [] (Trie mv _) = mv
lookup (c:rs) (Trie _ cs) =
  case M.lookup c cs of
    Nothing  -> Nothing
    Just sub -> lookup rs sub

member :: String -> Trie a -> Bool
member k t =
  case lookup k t of
    Just _  -> True
    Nothing -> False

submap :: String -> Trie a -> Trie a
submap [] t = t
submap (c:rs) (Trie _ cs) =
  case M.lookup c cs of
    Nothing  -> empty
    Just sub -> submap rs sub

collect :: String -> Trie a -> [(String, a)] -> [(String, a)]
collect revPfx (Trie mv cs) acc0 =
  let acc1 = case mv of
               Just v  -> (reverse revPfx, v) : acc0
               Nothing -> acc0
  in foldl (\acc (c, sub) -> collect (c : revPfx) sub acc) acc1 (M.toList cs)

toList :: Trie a -> [(String, a)]
toList t = reverse (collect [] t [])

fromList :: [(String, a)] -> Trie a
fromList xs = foldl (\t (k, v) -> insert k v t) empty xs

prefixMatches :: String -> Trie a -> [(String, a)]
prefixMatches pfx t =
  let sub = submap pfx t
      revPfx = reverse pfx
  in reverse (collect revPfx sub [])

keysWithPrefix :: String -> Trie a -> [String]
keysWithPrefix pfx t = map fst (prefixMatches pfx t)

longestPrefix :: String -> Trie a -> Maybe (String, a)
longestPrefix s0 t0 = go s0 [] t0 Nothing
  where
    go [] revPfx (Trie mv _) best =
      case mv of
        Just v  -> Just (reverse revPfx, v)
        Nothing -> best
    go (c:rs) revPfx (Trie mv cs) best =
      let best1 = case mv of
                    Just v  -> Just (reverse revPfx, v)
                    Nothing -> best
      in case M.lookup c cs of
           Nothing  -> best1
           Just sub -> go rs (c : revPfx) sub best1

union :: Trie a -> Trie a -> Trie a
union (Trie mv1 cs1) (Trie mv2 cs2) =
  let mv = case mv1 of { Just _ -> mv1; Nothing -> mv2 }
      cs = foldl (\m (c, sub2) ->
                    case M.lookup c m of
                      Just sub1 -> M.insert c (union sub1 sub2) m
                      Nothing   -> M.insert c sub2 m)
                 cs1 (M.toList cs2)
  in Trie mv cs

mapValues :: (a -> b) -> Trie a -> Trie b
mapValues f (Trie mv cs) =
  let mv' = case mv of { Just v -> Just (f v); Nothing -> Nothing }
      cs' = M.map (mapValues f) cs
  in Trie mv' cs'

-- Dense index for a bounded set of non-negative Int keys. Node p has
-- ten outgoing edges p*10+d. Bits 0..9 record nonempty subtrees and
-- 10..19 mark keys. Leaves need no slots. Zero has no descendants.
data DecimalTrie = DecimalTrie Int Bool [Int]

-- Build from the high keys down, so every child mask is final when
-- propagating it to its parent. Use only the latest version of this
-- private buffer. The published trie is immutable.
buildDecimalTrie :: Int -> (Int -> Bool) -> DecimalTrie
buildDecimalTrie limit present =
  if limit < 0 then error "negative decimal trie limit"
  else
    let slots = quot limit 10 + 1
        zero i buf = if i == slots then buf else zero (i+1) (primListPoke buf i 0)
        go i buf =
          if i == 0 then DecimalTrie limit (present 0) buf
          else
            let terminal = present i
            in if terminal || (i < slots && primPackedAt buf i /= 0) then
                 let parent = quot i 10
                     edge = shlI (if terminal then 1025 else 1) (rem i 10)
                     next = orI (primPackedAt buf parent) edge
                 in go (i-1) (primListPoke buf parent next)
               else go (i-1) buf
    in go limit (zero 0 (primListAlloc slots))

-- Return matches in the lexical order of their canonical decimal strings.
decimalPrefixMatches :: Int -> DecimalTrie -> [Int]
decimalPrefixMatches prefix (DecimalTrie limit hasZero nodes) =
  let descendants p acc =
        if p > quot limit 10 then acc
        else let mask = primPackedAt nodes p
                 children d rest =
                   if d < 0 then rest
                   else if andI mask (shlI 1 d) == 0 then children (d-1) rest
                   else let key = p*10+d
                            tailKeys = descendants key rest
                        in children (d-1) (if andI mask (shlI 1024 d) /= 0 then key:tailKeys else tailKeys)
             in children 9 acc
  in if prefix < 0 || prefix > limit then []
     else if prefix == 0 then (if hasZero then [0] else [])
     else let mask = primPackedAt nodes (quot prefix 10)
              rest = descendants prefix []
          in if andI mask (shlI 1024 (rem prefix 10)) /= 0 then prefix:rest else rest
