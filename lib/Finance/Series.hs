module Finance.Series (sma, ema, rsi, vwap, movingRange) where

import FastPrelude
import Numeric.Stable
import Numeric.Statistics (weightedMean)

valid :: Int -> [Double] -> Bool
valid n xs = n > 0 && n <= length xs && all finite xs

-- Full windows only. Two cursors share the original input list.
sma :: Int -> [Double] -> Maybe [Double]
sma n xs =
  if not (valid n xs) then Nothing
  else let w = fromIntegral n :: Double
           go _ [] z acc = reverse ((z/w):acc)
           go (a:old) (b:new) z acc = go old new (z-a+b) ((z/w):acc)
           go [] _ _ _ = []
           ys = go xs (drop n xs) (compensatedSum (take n xs)) []
       in if all finite ys then Just ys else Nothing

-- Seed with the mean of the first window.
ema :: Int -> [Double] -> Maybe [Double]
ema n xs =
  if not (valid n xs) then Nothing
  else let w = fromIntegral n :: Double
           alpha = 2.0/(w+1.0)
           initial = compensatedSum (take n xs) / w
           ys = scanl (\z x -> z+alpha*(x-z)) initial (drop n xs)
       in if all finite ys then Just ys else Nothing

-- Wilder smoothing on price differences. Flat windows are neutral (50).
rsi :: Int -> [Double] -> Maybe [Double]
rsi n xs =
  if not (valid n xs) || n == length xs then Nothing
  else let ds = zipWith (-) (tail xs) xs
           w = fromIntegral n :: Double
           gain x = max 0.0 x
           loss x = max 0.0 (negate x)
           seed f = compensatedSum (map f (take n ds)) / w
           step (g,l) x = (g+(gain x-g)/w,l+(loss x-l)/w)
           score (g,l) = if not (finite (g+l)) then 0.0/0.0
                         else if g+l == 0 then 50 else 100*(g/(g+l))
           ys = map score (scanl step (seed gain,seed loss) (drop n ds))
       in if all finite ys then Just ys else Nothing

-- Price and volume pairs. For accounting use Finance.Money.
vwap :: [(Double,Double)] -> Maybe Double
vwap = weightedMean

movingRange :: Int -> [Double] -> Maybe [(Double,Double)]
movingRange n xs =
  if not (valid n xs) then Nothing
  else let go 0 _ acc = reverse acc
           go k ys acc =
             let window = take n ys
             in go (k-1) (tail ys) ((minimum window,maximum window):acc)
       in Just (go (length xs-n+1) xs [])
