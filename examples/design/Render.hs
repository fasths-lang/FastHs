-- A three-sample grayscale filter. The interface supplies the signatures.
module Render where

data Scene = Scene Int Int Int

data Camera = Camera Int

data Linear = Linear Int Int Int

data Guides = Guides Bool

data Frame = Frame Int

scene a b c = Scene a b c

camera gain = Camera gain

trace (Scene a b c) (Camera g) = Linear (g * a) (g * b) (g * c)

guides (Scene a b c) = Guides (a == c)

-- Replace isolated noise only in a flat neighborhood.
denoise (Linear a b c) (Guides flat) =
  Linear a (if flat then a else b) c

toneMap (Linear a b c) = Frame b

frameValue (Frame x) = x
