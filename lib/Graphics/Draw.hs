-- Integer coordinates. Rectangle endpoints inclusive. Later shapes replace
-- earlier pixels. Use Graphics.Image.over to composite separate layers.
module Graphics.Draw (Shape(..), draw, render, polyline) where

import FastPrelude
import Graphics.Image

data Shape = Line Int Int Int Int Color | Disk Int Int Int Color
           | Rect Int Int Int Int Color

polyline :: Color -> [(Int,Int)] -> [Shape]
polyline _ [] = []
polyline c (p:ps) =
  let go _ [] acc = reverse acc
      go (x,y) (q@(u,v):qs) acc = go q qs (Line x y u v c:acc)
  in go p ps []

store :: Str -> Int -> Int -> Int -> Str
store = _primitive "fast.binaryWrite"

draw :: Image -> [Shape] -> Image
draw src shapes =
  let w = width src
      h = height src
      put b x y col = store b (4*(y*w+x)) 4 col
      valid x = x >= -536870912 && x <= 536870912
      line swap x y u v col buf =
        let m = if swap then h else w
            n = if swap then w else h
            d = u-x
            go i b =
              if i > min u (m-1) then b
              else let j = if d == 0 then y else y+div ((i-x)*(v-y)+quot d 2) d
                       next = if j < 0 || j >= n then b
                              else if swap then put b j i col else put b i j col
                   in go (i+1) next
        in go (max x 0) buf
      area x0 y0 x1 y1 col inside buf =
        let row i j b =
              if i > min (w-1) x1 then b
              else row (i+1) j (if inside i j then put b i j col else b)
            go j b = if j > min (h-1) y1 then b else go (j+1) (row (max 0 x0) j b)
        in go (max 0 y0) buf
      apply b shape =
        case shape of
          Line x y u v col ->
            if not (valid x && valid y && valid u && valid v) then panic "line extent"
            else if abs (v-y) > abs (u-x)
                 then if y <= v then line True y x v u col b else line True v u y x col b
                 else if x <= u then line False x y u v col b else line False u v x y col b
          Rect x y u v col -> area (min x u) (min y v) (max x u) (max y v) col (\_ _ -> True) b
          Disk x y r col ->
            if not (valid x && valid y && valid r && r >= 0) then panic "disk extent"
            else area (x-r) (y-r) (x+r) (y+r) col
                      (\i j -> (i-x)*(i-x)+(j-y)*(j-y) <= r*r) b
      dst = primStrCopy (primStrAlloc (strLen (bytes src))) 0 (bytes src)
  in case fromRGBA w h (foldl apply dst shapes) of
       Just a -> a
       Nothing -> panic "draw: internal extent"

render :: Int -> Int -> Color -> [Shape] -> Image
render w h bg = draw (generate w h (\_ _ -> bg))
