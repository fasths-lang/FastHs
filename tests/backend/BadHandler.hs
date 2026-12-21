module BadHandler where
import Network.HTTP
import Network.HTTP.Route
import Data.Aeson (Scalar(..))

encode :: Bool -> (Int,Record)
encode b = (200,[("success",Flag b)])

main :: IO ()
main = withRegion 1048576 $ do
  let table = case compile [] of Just t -> t; _ -> error "table"
  response <- serve table (\_ _ -> return True) (\_ -> Just True)
    (\_ -> return (42 :: Int)) encode (HttpRequest "GET" "/" "HTTP/1.1" [] "")
  printInt (respStatus response)
