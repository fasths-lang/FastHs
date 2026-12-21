module ClassSupport.Instances where
import qualified ClassSupport.API as C

instance C.Score Int where
  score n = n + 1
  unusedMethod _ = "unused Int method"

instance C.Score Bool where
  score False = 10
  score True  = 20
  sameScore x _ = x

instance C.Score a => C.Score [a] where
  score [] = 0
  score (x:xs) = C.score x + C.score xs

instance C.Score Str where
  score _ = 123456789

instance C.Seed Int where
  seed = 3
