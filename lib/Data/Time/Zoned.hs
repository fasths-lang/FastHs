-- Seconds and nanoseconds stay separate across the full civil year range.
module Data.Time.Zoned
  ( Instant, Zone, Resolution(..), instant, parts, parseUtc, formatUtc, exactMicros
  , zone, metadata, local, resolve ) where

import Data.Time.Calendar
import qualified Data.Vector as V

data Instant = Time Int Int deriving (Eq, Ord)
data Zone = Zone String String Int Int (V.Vector (Int,Int)) [Int]
data Resolution = Unique Instant | Fold Instant Instant | Gap | Outside deriving (Eq)

instant :: Int -> Int -> Maybe Instant
instant s ns =
  if s < -62135596800 || s > 253402300799 || ns < 0 || ns >= 1000000000 then Nothing
  else Just (Time s ns)

parts :: Instant -> (Int,Int)
parts (Time s n) = (s,n)

parseUtc :: String -> Maybe Instant
parseUtc text =
  let digits = take 9 (drop 20 text)
  in if length text /= 30 || text !! 10 /= 'T' || text !! 19 /= '.' || last text /= 'Z' ||
        not (all (\c -> c >= '0' && c <= '9') digits) then Nothing else
    case parseIso8601 (take 19 text) of
      Nothing -> Nothing
      Just d -> instant (utcToEpoch d) (foldl (\v c -> v*10 + ord c-48) 0 digits)

formatUtc :: Instant -> String
formatUtc (Time s ns) =
  let digits = show ns
  in take 19 (formatIso8601 (epochToUtc s)) ++ "." ++ replicate (9-length digits) '0' ++ digits ++ "Z"

exactMicros :: Instant -> Maybe Int
exactMicros (Time s ns) =
  if rem ns 1000 /= 0 then Nothing else Just (s*1000000 + quot ns 1000)

zone :: String -> String -> Int -> Int -> [(Int,Int)] -> Maybe Zone
zone name version start end rows =
  let check [] _ = True
      check ((s,off):xs) previous = if s <= previous || s >= end || off < -86400 || off > 86400
                                    then False else check xs s
      add xs (_,off) = if elem off xs then xs else off:xs
  in if null name || null version || null rows || start < -62135510400 || end > 253402214400 ||
        fst (head rows) /= start || not (check rows (start-1)) then Nothing
     else Just (Zone name version start end (V.fromList rows) (foldl add [] rows))

metadata :: Zone -> (String,String)
metadata (Zone name version _ _ _ _) = (name,version)

local :: Zone -> Instant -> Maybe (DateTime,Int)
local (Zone _ _ start end rows _) (Time utc ns) =
  let find lo hi = if hi-lo <= 1 then snd (rows V.! lo)
        else let mid = lo + quot (hi-lo) 2
             in if fst (rows V.! mid) <= utc then find mid hi else find lo mid
  in if utc < start || utc >= end then Nothing
     else Just (epochToUtc (utc + find 0 (V.length rows)),ns)

resolve :: Zone -> DateTime -> Int -> Resolution
resolve z@(Zone _ _ start end _ offsets) dt@(DateTime y _ _ _ _ _) ns =
  if y < 1 || y > 9999 || ns < 0 || ns >= 1000000000 then Outside else
  let civil = utcToEpoch dt
      possible = [Time (civil-off) ns | off <- offsets]
      hits = filter (\t -> local z t == Just (dt,ns)) possible
  in if epochToUtc civil /= dt then Outside else case hits of
    [a] -> Unique a
    [a,b] -> Fold (min a b) (max a b)
    [] -> if all (\(Time s _) -> s >= start && s < end) possible then Gap else Outside
    _ -> Outside
