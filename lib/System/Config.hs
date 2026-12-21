-- Strict key=unsigned-integer configuration and a versioned, single-writer
-- snapshot. The caller's validation function can enforce cross-field rules.
module System.Config
  ( parseSettings, Config, create, current, publish, newer
  , Versions, prepare, active, activate ) where

import qualified Data.Vector as V
import Control.Concurrent.Atomic

-- Exactly one entry per requested key. Reject overflow before multiplying.
parseSettings :: [String] -> Str -> Maybe [(String,Int)]
parseSettings schema text =
  let number [] n = Just n
      number (c:cs) n =
        let d = ord c - 48
        in if d < 0 || d > 9 || n > quot (maxBound - d) 10 then Nothing
           else number cs (n*10+d)
      go [] keys acc = if null keys then Just (reverse acc) else Nothing
      go (line:rest) keys acc =
        case break (== '=') (strToChars line) of
          (k,'=':ds) | not (null k) && not (null ds) && elem k keys ->
            case number ds 0 of
              Just v -> go rest (filter (/= k) keys) ((k,v):acc)
              Nothing -> Nothing
          _ -> Nothing
      unique [] = True
      unique (k:ks) = not (null k) && notElem k ks && unique ks
  in if unique schema then go (lines text) schema [] else Nothing

newtype Config a = Config (Ref (Int,a))

newer :: Int -> Int -> Bool
newer old next = old >= 0 && next > old

create :: (a -> Bool) -> Int -> a -> IO (Maybe (Config a))
create valid rev x =
  if rev < 0 || not (valid x) then return Nothing else do
    ref <- newRef (rev,x)
    return (Just (Config ref))

current :: Config a -> IO (Int,a)
current (Config ref) = readRef ref

-- No partial update: the owner replaces the complete tuple in one step.
publish :: (a -> Bool) -> Config a -> Int -> a -> IO Bool
publish valid (Config ref) rev x = do
  (old,_) <- readRef ref
  if newer old rev && valid x then writeRef ref (rev,x) >> return True else return False

-- Cross-thread publication of prevalidated immutable configurations.
-- The packed table outlives all readers. CAS switches a single index.
data Versions a = Versions (V.Vector a) AtomicInt

prepare :: (a -> Bool) -> [a] -> IO (Maybe (Versions a))
prepare valid xs =
  if null xs || not (all valid xs) then return Nothing else do
    i <- newAtomicInt 0
    return (Just (Versions (V.fromList xs) i))

active :: Versions a -> IO (Int,a)
active (Versions table cursor) = do
  i <- loadAcquire cursor
  return (i,table V.! i)

activate :: Versions a -> Int -> Int -> IO Bool
activate (Versions table cursor) expected next =
  if not (newer expected next) || next >= V.length table then return False else do
    old <- compareExchange cursor expected next
    return (old == expected)
