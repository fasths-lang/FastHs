module Delivery (final) where

import Render

final :: Scene -> Camera -> Frame
final scene camera =
  let raw = trace scene camera
      aux = guides scene
      clean = denoise raw aux
  in toneMap clean
