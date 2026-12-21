module Main where
import Graphics.Image
import qualified Data.Media as M
import Data.Maybe (isNothing)

check :: Bool -> IO ()
check b = if b then printInt 1 else panic "image check"

main :: IO ()
main = withRegion 8388608 $ do
  let red = rgba 280 (-1) 0 255
      blue = rgba 0 0 255 0
      a = generate 2 1 (\x _ -> if x == 0 then red else blue)
      b = generate 2 1 (\_ _ -> rgba 10 20 30 255)
      p = premultiply a
  check (channels red == (255,0,0,255) && width a == 2 && height a == 1 &&
         strLen (premultipliedBytes p) == 8 && pixel (straight p) 1 0 == 0)
  check (isNothing (fromRGBA 1 2 "a") && isNothing (fromRGBA maxBound 1 "") &&
         isNothing (crop a 1 0 2 1) && isNothing (resize a 0 1))
  check (case fromRGBA 2 1 (bytes a) >>= (\s -> crop s 1 0 1 1) of
           Nothing -> False
           Just s -> pixel s 0 0 == blue)
  check (case resize a 3 3 of
           Nothing -> False
           Just s -> pixel s 1 1 == rgba 255 0 0 128 && isNothing (over (premultiply s) p))
  check (case over p (premultiply b) of
           Nothing -> False
           Just s -> let r = straight s in pixel r 0 0 == red && pixel r 1 0 == pixel b 1 0)
  check (pixel (gray a) 0 0 == rgba 77 77 77 255 &&
         pixel (blur a) 1 0 == rgba 255 0 0 64)
  check (isNothing (M.premultiplyRGBA "a") && isNothing (M.overRGBA "" "abcd") &&
         isNothing (M.mixPCM16 "abc" "abc") && isNothing (M.affineXYZ "" "bad"))
