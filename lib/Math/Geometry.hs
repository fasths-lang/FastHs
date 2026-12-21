-- Cartesian plane, open vertex lists. Uses binary64 determinants, not
-- adaptive exact predicates. The boundary is included in contains.
module Math.Geometry (Point, orient, hull, signedArea, contains, centroid) where
import FastPrelude
import Data.List (sort,group)
import Numeric.Stable (finite,compensatedSum)

type Point = (Double,Double)

orient :: Point -> Point -> Point -> Double
orient (x,y) (a,b) (u,v) = (a-x)*(v-y)-(b-y)*(u-x)

valid :: Point -> Bool
valid (x,y) = finite x && finite y && abs x <= 1.0e95 && abs y <= 1.0e95

-- Andrew monotone chain. Elide duplicate and interior collinear points.
hull :: [Point] -> Maybe [Point]
hull ps =
  let push (b:a:rest) p = if orient a b p <= 0 then push (a:rest) p else p:b:a:rest
      push stack p = p:stack
      half xs = reverse (drop 1 (foldl push [] xs))
  in if not (all valid ps) then Nothing
     else let xs = map head (group (sort ps))
          in Just (if length xs <= 1 then xs else half xs ++ half (reverse xs))

edges :: [Point] -> [(Point,Point)]
edges [] = []
edges ps@(p:rest) = zip ps (rest ++ [p])

signedArea :: [Point] -> Double
signedArea [] = 0
signedArea ps@(p:_) = compensatedSum (map (\(a,b) -> orient p a b) (edges ps))/2

centroid :: [Point] -> Maybe Point
centroid [] = Nothing
centroid ps@(origin:_) =
  let a = signedArea ps
      moment f =
        let term (p,q) = ((f p-f origin)+(f q-f origin))*orient origin p q
        in f origin+compensatedSum (map term (edges ps))/(6*a)
  in if a == 0 || not (all valid ps) then Nothing
     else let p = (moment fst,moment snd) in if valid p then Just p else Nothing

contains :: [Point] -> Point -> Bool
contains ps p@(x,y) =
  let go [] inside = inside
      go ((a@(u,v),b@(s,t)):rest) inside =
        let k = orient a b p
        in if k == 0 && min u s <= x && x <= max u s && min v t <= y && y <= max v t then True
           else if (v > y) /= (t > y) && (k > 0) == (t > v) then go rest (not inside)
           else go rest inside
  in all valid ps && valid p && go (edges ps) False
