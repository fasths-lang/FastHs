module Main where

import qualified Data.Aeson as J
import qualified Data.Map as M
import Data.JSON.Scan (stringEnd)
import Signals

-- Read a string boundary without interpreting braces or escaped quotes in
-- its contents. Aeson validates and decodes the actual values below.
afterString :: Str -> Int -> Int
afterString s i =
  let j = stringEnd s i
  in if j >= strLen s then panic "unterminated string"
     else case strAt s j of
       '"' -> j+1
       '\\' -> afterString s (j+2)
       _ -> panic "control byte"

space :: Str -> Int -> Int
space s i =
  if i >= strLen s then i
  else let c = strAt s i
       in if c == ' ' || c == '\n' || c == '\t' || c == '\r' then space s (i+1) else i

-- Locate the top-level array, independent of indentation or field order.
arrayStart :: Str -> Int -> Int -> Int
arrayStart s i depth =
  if i >= strLen s then panic "missing coordinates"
  else case strAt s i of
    '{' -> arrayStart s (i+1) (depth+1)
    '[' -> arrayStart s (i+1) (depth+1)
    '}' -> arrayStart s (i+1) (depth-1)
    ']' -> arrayStart s (i+1) (depth-1)
    '"' ->
      let j = afterString s (i+1)
          colon = space s j
      in if depth == 1 && strEq (strSlice s i (j-i)) "\"coordinates\"" &&
            strAt s colon == ':' then
            let k = space s (colon+1)
            in if strAt s k == '[' then k else panic "expected array"
         else arrayStart s j depth
    _ -> arrayStart s (i+1) depth

objectEnd :: Str -> Int -> Int -> Int
objectEnd s i depth =
  if i >= strLen s then panic "unterminated record"
  else case strAt s i of
    '"' -> objectEnd s (afterString s (i+1)) depth
    '{' -> objectEnd s (i+1) (depth+1)
    '}' -> if depth == 1 then i+1 else objectEnd s (i+1) (depth-1)
    _ -> objectEnd s (i+1) depth

records :: Str -> Int -> [(Int,Int)] -> (Int,[(Int,Int)])
records s startAt acc =
  let i = space s startAt
  in if strAt s i /= '{' then panic "expected coordinate"
     else let j = objectEnd s (i+1) 1
              k = space s j
              next = (i,j-i):acc
          in case strAt s k of
               ',' -> records s (k+1) next
               ']' -> (k,reverse next)
               _ -> panic "expected comma or closing bracket"

coordinate :: String -> J.Object -> Double
coordinate name obj = case M.lookup name obj of
  Just (J.Number x) -> x
  _ -> error "missing coordinate"

point :: Str -> (Int, Int) -> IO (Double,Double,Double)
point s (i,size) = withRegion (64 * 1024 + 64 * size) $
  case J.decodeValueStr (strSlice s i size) of
    Right (J.Object p) -> return (coordinate "x" p, coordinate "y" p, coordinate "z" p)
    _ -> panic "invalid record"

average :: Int -> Double -> Double -> Double -> [(Double,Double,Double)] -> (Double,Double,Double)
average n x y z [] =
  let count = fromIntegral n :: Double
  in (x / count, y / count, z / count)
average n x y z ((a,b,c):ps) = average (n+1) (x+a) (y+b) (z+c) ps

calc :: Str -> IO (Double,Double,Double)
calc s =
  let first = arrayStart s 0 0
      (lastPos,spans) = records s (first+1) []
      outer = strAppend (strSlice s 0 (first+1)) (strSlice s lastPos (strLen s-lastPos))
  in case J.decodeValueStr outer of
       Right (J.Object root) -> case M.lookup "coordinates" root of
         Just (J.Array []) -> do
           points <- mapM (point s) spans
           return (average 0 0.0 0.0 0.0 points)
         _ -> panic "invalid array"
       _ -> panic "invalid input"

check :: Str -> IO ()
check s = do
  (x,y,z) <- calc s
  if x == 2.0 && y == 0.5 && z == 0.25 then return () else panic "JSON self-test"

main :: IO ()
main = withRegion (768 * 1024 * 1024) $ do
  check "{\"coordinates\":[{\"x\":2.0,\"y\":0.5,\"z\":0.25}]}"
  check "{\"coordinates\":[{\"y\":0.5,\"x\":2.0,\"z\":0.25}]}"
  args <- getArgs
  let path = case args of
               [s] -> s
               _ -> "/tmp/1.json"
  s <- readFile path
  start
  (x,y,z) <- calc s
  stop
  putStrLn (strConcat [showDouble x, " ", showDouble y, " ", showDouble z])
