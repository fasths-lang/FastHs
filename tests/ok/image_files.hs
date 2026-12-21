module Main where
import Graphics.Image
import Media.Bitmap
import Media.Video
import Media.PNG
import Data.Maybe (isNothing)

check :: Bool -> IO ()
check b = if b then printInt 1 else panic "files check"

main :: IO ()
main = withRegion 16777216 $ do
  let a = generate 3 7 (\x y -> rgba x y 246 255)
      png = encodePNG a
      black = generate 1 1 (\_ _ -> 0)
      fr = frame black
  check (case encodeBMP a of
           Nothing -> False
           Just b -> strLen b == 138 && isNothing (decodeBMP (strSlice b 0 137)) &&
                     case decodeBMP b of
                       Just out -> strEq (bytes out) (bytes a)
                       _ -> False)
  check (strLen png == 159 && ord (strAt png 0) == 137 && strEq (strSlice png 12 4) "IHDR" &&
         isNothing (decodeBMP png) && isNothing (decodeBMP ""))
  check (strLen fr == 9 && map (\i -> ord (strAt fr i)) [6..8] == [16,128,128] &&
         isNothing (video 0 1 [a]) && isNothing (video 1 1 [a,black]) &&
         case video 24 1 [a,a] of
           Nothing -> False
           Just s -> strEq (strSlice s 0 9) "YUV4MPEG2")
