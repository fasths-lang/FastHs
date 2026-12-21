-- Signature-only input for --repl-check. No executable implementation.
module Render (Scene, Camera, Linear, Guides, Frame, trace, guides, denoise, toneMap) where

data Scene

data Camera

data Linear

data Guides

data Frame

trace :: Scene -> Camera -> Linear

guides :: Scene -> Guides

denoise :: Linear -> Guides -> Linear

toneMap :: Linear -> Frame
