module Routes (routes) where

import qualified Network.HTTP.Route as R

routes :: [R.Spec]
routes =
  [ R.Spec "submit" "POST" "/items/{id}" 4096 ["mode"] ["X-Key"] [[R.Field "kind" (R.Choice ["create"]) True False,R.Field "note" R.Text False True,R.Field "price" R.DecimalText True False,R.Field "when" R.UtcNanos True False],[R.Field "kind" (R.Choice ["stop"]) True False]] [(200,[R.Field "accepted" R.Boolean True False])]
  ]
