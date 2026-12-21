module Contract where
import qualified Network.HTTP.Route as R
import Network.HTTP
import Routes (routes)
import Data.Aeson (Scalar(..))

main :: IO ()
main = withRegion 1048576 $ do
  args <- getArgs
  let table = case R.compile routes of Just t -> t; _ -> error "invalid table"
      req = HttpRequest "POST" "/items/1?mode=x" "HTTP/1.1"
            [("Content-Type","application/json"),("X-Key","x")] (strToChars (head args))
  resp <- R.serve table (\_ _ -> return True) (\_ -> Just True) return
          (\b -> (200,[("accepted",Flag b)])) req
  printInt (respStatus resp)
