module Main where
import Audio.Signal
import Media.Wave
import Data.Maybe (isNothing)
import Data.Binary

check :: Bool -> IO ()
check b = if b then printInt 1 else panic "audio check"

get :: Maybe a -> a
get (Just a) = a
get _ = panic "unexpected audio failure"

main :: IO ()
main = withRegion 16777216 $ do
  let a = get (generate 48000 2 19 (\i j -> if j == 0 then 30000+i else -30000-i))
      b = get (mix a a)
      c = get (gain 2 a)
      t = get (tone 8000 1000 0.5 800)
      z = get (lowpass 200 a)
  check (sample b 0 0 == 32767 && sample b 18 1 == -32768 && strEq (bytes b) (bytes c))
  check (sample z 0 0 == negate (sample z 0 1) && sample z 0 1 < 0 && rms z < rms a &&
         abs (rms t-sqrt 0.125) < 0.0001 && isNothing (mix t a))
  check (isNothing (fromBytes 1 1 "a") && isNothing (slice 19 1 a) &&
         isNothing (lowpass 0 t) && isNothing (generate 1 3 0 (\_ _ -> 0)) &&
         isNothing (tone 8000 4100 1 0) && isNothing (resampleLinear 0 t))
  let up = get (resampleLinear 16000 (get (slice 0 4 t)))
  check (frames up == 8 && sample up 4 0 == sample t 2 0 && sample up 7 0 == sample t 3 0)
  let wav = get (encodeWave a)
      p = get (decodeWave wav)
      n = strLen wav
      junk = strConcat ["RIFF",encode 4 (putWord32LE (fromIntegral (n+2))),
                        "WAVEJUNK",encode 4 (putWord32LE 1),"x ",strSlice wav 12 (n-12)]
      bad = strConcat [strSlice wav 0 32,"xx",strSlice wav 34 (n-34)]
  check (rate p == 48000 && channels p == 2 && strEq (bytes a) (bytes p) &&
         strEq (bytes (get (decodeWave junk))) (bytes a) && isNothing (decodeWave bad) &&
         all (\k -> isNothing (decodeWave (strSlice wav 0 k))) [0..n-1])
