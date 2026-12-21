-- Stand-alone UTF-8 SVG. Coordinates are data values, shared by every layer.
module Graphics.Statistics
  ( Layer(..), hist, density, ecdf, qqnorm, boxplot, regression, svg ) where

import FastPrelude
import Data.ByteScan (decodeUTF8)
import Data.List (sort,group)
import qualified Statistics.Sample as S
import qualified Statistics.Distribution as D
import Numeric.Stable (finite)

data Layer = Points Str [(Double,Double)] | Lines Str [(Double,Double)]
           | Steps Str [(Double,Double)] | Bars Str [(Double,Double,Double)]
           | Whiskers Str Double S.Box

-- Compatible with hist(..., freq=FALSE) when scaled, or counts otherwise.
hist :: Str -> Bool -> Int -> Double -> Double -> [Double] -> Maybe Layer
hist name scaled n lo hi xs =
  if null xs then Nothing
  else do
    (edges,counts) <- S.histogram n lo hi xs
    let total = fromIntegral (length xs)
        bar a b k = (a,b,if scaled then fromIntegral k/total/(b-a) else fromIntegral k)
    return (Bars name (zipWith3 bar edges (tail edges) counts))

density :: Str -> Double -> [Double] -> [Double] -> Maybe Layer
density name bw xs grid = do
  ys <- S.kernelDensity bw xs grid
  if length grid < 2 || not (and (zipWith (<) grid (tail grid))) then Nothing
  else Just (Lines name (zip grid ys))

ecdf :: Str -> [Double] -> Maybe Layer
ecdf name xs =
  let n = fromIntegral (length xs)
      ys = sort xs
      go [] _ ps = reverse ps
      go (g:gs) k ps =
        let j = k+length g in go gs j ((head g,fromIntegral j/n):ps)
  in if null xs || not (all finite xs) then Nothing
     else Just (Steps name (go (group ys) 0 [(head ys,0)]))

-- R's ppoints convention changes at eleven observations.
qqnorm :: Str -> [Double] -> Maybe Layer
qqnorm name xs =
  let n = length xs
      a = if n <= 10 then 0.375 else 0.5
      p i = (fromIntegral i-a)/(fromIntegral n+1-2*a)
  in if n == 0 || not (all finite xs) then Nothing
     else do
       qs <- D.quantiles (D.Normal 0 1) (map p [1..n])
       return (Points name (zip qs (sort xs)))

boxplot :: Str -> Double -> [Double] -> Maybe Layer
boxplot name x xs =
  if finite x then fmap (Whiskers name x) (S.boxplot xs) else Nothing

regression :: Str -> [Double] -> [Double] -> Maybe Layer
regression name xs ys = do
  (a,b) <- S.lm xs ys
  let point x = (x,a+b*x)
  return (Lines name [point (minimum xs),point (maximum xs)])

label :: Layer -> Str
label (Points name _) = name
label (Lines name _) = name
label (Steps name _) = name
label (Bars name _) = name
label (Whiskers name _ _) = name

isBox :: Layer -> Bool
isBox (Whiskers _ _ _) = True
isBox _ = False

bounds :: Layer -> [(Double,Double)]
bounds (Points _ ps) = ps
bounds (Lines _ ps) = if length ps < 2 then [] else ps
bounds (Steps _ ps) = if length ps < 2 then [] else ps
bounds (Bars _ bars) =
  if all (\(a,b,_) -> a < b) bars then concatMap (\(a,b,y) -> [(a,0),(b,y)]) bars else []
bounds (Whiskers _ x (S.Box l a m b h out)) =
  if l > a || a > m || m > b || b > h then []
  else map (\y -> (x,y)) ([l,a,m,b,h]++out)

-- Validate XML 1.0 characters before escaping. User strings appear only
-- in text nodes, never in a style, element name or attribute.
validLabel :: Str -> Bool
validLabel s = case decodeUTF8 s of
  Nothing -> False
  Just cs -> all (\c -> let n = ord c in n == 9 || n == 10 || n == 13 ||
                              (n >= 32 && n /= 65534 && n /= 65535)) cs

escape :: Str -> Str
escape s =
  let encode c = case c of
        '<' -> "&lt;"
        '>' -> "&gt;"
        '&' -> "&amp;"
        _ -> strFromChars [c]
  in strConcat (map encode (strToChars s))

color :: Int -> Str
color i = case rem i 6 of
  0 -> "#137d83"
  1 -> "#d35732"
  2 -> "#5752a1"
  3 -> "#936423"
  4 -> "#2c67ad"
  _ -> "#ad4272"

-- Axis labels use short decimal strings and fall back to full precision for
-- very small or large values. Equal coordinates get a nonzero interval.
axis :: [Double] -> Maybe (Double,Double)
axis xs =
  let l = minimum xs
      h = maximum xs
      pad = if h == l then max 0.5 (abs h*0.05) else (h-l)*0.045
      a = if l == 0 && h > l then 0 else l-pad
      b = if h == 0 && h > l then 0 else h+pad
  in if all finite [a,b,b-a] && b > a then Just (a,b) else Nothing

ticks :: Int -> Double -> Double -> [Double]
ticks n a b =
  let raw = (b-a)/fromIntegral n
      power = 10 ** fromIntegral (floor (log raw/log 10) :: Int)
      r = raw/power
      step = power*(if r < 1.5 then 1 else if r < 3 then 2 else if r < 7 then 5 else 10)
      k = ceiling (a/step) :: Int
      j = floor (b/step) :: Int
  in if raw <= 0 || step <= 0 || not (finite step) || abs (a/step) > 1.0e14 ||
        abs (b/step) > 1.0e14 then [a,b]
     else map (\i -> fromIntegral i*step) [k..j]

number :: Double -> Str
number x =
  if x == 0 then "0"
  else if abs x < 1.0e-5 || abs x > 1.0e8 then showDouble x
  else let d = fromIntegral (round (x*1.0e9) :: Int)/1.0e9
       in if d == fromIntegral (round d :: Int) then showInt (round d) else showDouble d

textAt :: Int -> Int -> Str -> Str -> Str
textAt x y anchor s = strConcat ["<text x='",showInt x,"' y='",showInt y,"' text-anchor='",
                                 anchor,"'>",escape s,"</text>"]

line :: Int -> Int -> Int -> Int -> Str
line x y u v = strConcat ["<path d='M",showInt x," ",showInt y,"L",showInt u," ",showInt v,"'/>"]

rect :: Int -> Int -> Int -> Int -> Str
rect x y u v = strConcat ["<rect x='",showInt (min x u),"' y='",showInt (min y v),
                          "' width='",showInt (abs (u-x)),"' height='",showInt (abs (v-y)),"'/>"]

circle :: Int -> Int -> Str
circle x y = strConcat ["<circle cx='",showInt x,"' cy='",showInt y,"' r='3'/>"]

draw :: (Double -> Int) -> (Double -> Int) -> Int -> Layer -> Str
draw sx sy i layer =
  let c = color i
      dots ps = strConcat (map (\(x,y) -> circle (sx x) (sy y)) ps)
      pair (x,y) = strConcat [showInt (sx x)," ",showInt (sy y)]
      step (x,y) = strConcat ["H",showInt (sx x),"V",showInt (sy y)]
      curve stepped ps = strConcat ["<path fill='none' stroke-width='2.5' d='M",pair (head ps),
        strConcat (map (if stepped then step else (\p -> strAppend "L" (pair p))) (tail ps)),"'/>"]
      bar (a,b,h) = rect (sx a) (sy 0) (sx b) (sy h)
      body = case layer of
        Points _ ps -> strConcat ["<g fill-opacity='0.65' stroke='none'>",dots ps,"</g>"]
        Lines _ ps -> curve False ps
        Steps _ ps -> curve True ps
        Bars _ bars -> strConcat ["<g fill-opacity='0.72' stroke='white' stroke-width='1'>",
                                   strConcat (map bar bars),"</g>"]
        Whiskers _ v (S.Box l a m b h out) ->
          let x = sx v
              cap y = line (x-10) (sy y) (x+10) (sy y)
          in strConcat ["<g stroke-width='2'>",cap l,cap h,line x (sy l) x (sy a),
              line x (sy b) x (sy h),"<g fill-opacity='0.22'>",rect (x-20) (sy a) (x+20) (sy b),
              "</g>",line (x-20) (sy m) (x+20) (sy m),dots (map (\y -> (v,y)) out),"</g>"]
  in strConcat ["<g fill='",c,"' stroke='",c,"'><title>",escape (label layer),"</title>",body,"</g>"]

svg :: Int -> Int -> Str -> Str -> Str -> [Layer] -> Maybe Str
svg w h title xlab ylab layers =
  let ps = map bounds layers
      allPoints = concat ps
      left = 88
      right = w-32
      top = 92
      base = h-64
      labels = [title,xlab,ylab] ++ map label layers
  in if w < 360 || h < 240 || w > 1000000 || h > 1000000 || null layers ||
        any null ps || not (all validLabel labels && all (\(x,y) -> finite x && finite y) allPoints)
     then Nothing
     else do
       (xmin,xmax) <- axis (map fst allPoints)
       (b,t) <- axis (map snd allPoints)
       let boxes = all isBox layers
           padding = if boxes then (xmax-xmin)/(2*fromIntegral (length layers)) else 0
           l = xmin-padding
           r = xmax+padding
           sx x = left+round ((x-l)/(r-l)*fromIntegral (right-left))
           sy y = base-round ((y-b)/(t-b)*fromIntegral (base-top))
           xs = if boxes then map (fst . head) ps
                else ticks (min 10 (max 2 (quot (right-left) 86))) l r
           ys = ticks (min 10 (max 2 (quot (base-top) 55))) b t
           xt x = textAt (sx x) (base+22) "middle" (number x)
           yt y = textAt (left-12) (sy y+4) "end" (number y)
           legend i layer =
             let x = left+quot (i*(right-left)) (length layers)
             in strConcat ["<g fill='",color i,"'>",circle x 59,"</g>",textAt (x+10) 63 "start" (label layer)]
           combine f = strConcat (zipWith f [0..length layers-1] layers)
       if not (finite (r-l)) then Nothing
       else return (strConcat ["<svg xmlns='http://www.w3.org/2000/svg' role='img' viewBox='0 0 ",
         showInt w," ",showInt h,"' width='",showInt w,"' height='",showInt h,"'>",
         "<title>",escape title,"</title><rect width='100%' height='100%' fill='white'/>",
         "<g font-family='Segoe UI, sans-serif' font-size='13' fill='#40536a'>",
         "<g font-size='20' font-weight='600' fill='#142b41'>",textAt left 33 "start" title,"</g>",
         combine legend,"<g stroke='#e0e6eb'>",
         strConcat (map (\x -> line (sx x) base (sx x) top) xs),
         strConcat (map (\y -> line left (sy y) right (sy y)) ys),"</g>",
         "<g stroke='#94a4b5'>",line left base right base,line left top left base,"</g>",
         strConcat (map xt xs),strConcat (map yt ys),
         textAt (quot (left+right) 2) (h-14) "middle" xlab,
         "<g transform='rotate(-90)'>",textAt (negate (quot (top+base) 2)) 21 "middle" ylab,"</g>",
         combine (draw sx sy),"</g></svg>"])
