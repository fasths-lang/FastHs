module ModuleSupport.Reexport
  ( module ModuleSupport.Core
  , extra
  ) where

import ModuleSupport.Core hiding (Green)

extra :: Int
extra = 10
