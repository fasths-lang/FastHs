module Main where

import qualified Graphics.Image as G
import qualified Audio.Signal as A
import qualified Media.Video as V
import Media.PNG
import Media.Bitmap
import Media.Wave

get :: Maybe a -> a
get (Just x) = x
get Nothing = panic "invalid format contract input"

byte :: Int -> Int
byte i = andI i 255

patternAt :: Int -> Int -> G.Color
patternAt x y = G.rgba (byte (19*x+3*y)) (byte (x-17*y)) (byte (201+7*x+9*y)) (byte (x+11*y))

emit :: Int -> Int -> IO ()
emit w h = do
  let img = G.generate w h patternAt
  writeFile "image.png" (encodePNG img)
  writeFile "image.bmp" (get (encodeBMP img))
  writeFile "video.y4m" (get (V.video 30000 1001 [img]))

audio :: IO ()
audio = do
  let p = get (A.generate 65536 1 65536 (\i _ -> i-32768))
      q = get (A.gain 0.5 p)
      r = get (A.resampleLinear 98304 p)
      s = get (A.generate 44100 2 257 (\i c -> (i-128)*(if c == 0 then 333 else -500)))
  writeFile "full.wav" (get (encodeWave p))
  writeFile "half.wav" (get (encodeWave q))
  writeFile "faster.wav" (get (encodeWave r))
  writeFile "stereo.wav" (get (encodeWave s))
  printInt (f64ToBits (A.rms p))

inspect :: Int -> IO ()
inspect job = do
  b <- readFile "input.bin"
  if job == 2 then case decodeWave b of
    Nothing -> printInt 0
    Just a -> do
      printInt (A.rate a)
      printInt (A.channels a)
      writeFile "decoded.bin" (A.bytes a)
  else case decodeBMP b of
    Nothing -> printInt 0
    Just im -> do
      printInt (G.width im)
      printInt (G.height im)
      writeFile "decoded.bin" (G.bytes im)

main :: IO ()
main = withRegion 268435456 $ do
  job <- readInt
  if job == 0 then audio
  else if job == 1 then do
    w <- readInt
    h <- readInt
    emit w h
  else inspect job
