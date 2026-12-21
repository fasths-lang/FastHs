module RouteTest where
import Network.HTTP
import Network.HTTP.Route
import Data.Aeson (Scalar(..),decodeRecord,encodeRecord)

spec = Spec "create" "POST" "/items/{id}" 96 ["mode"] ["X-Key"]
       [[Field "side" (Choice ["B","S"]) True False,Field "note" Text False True]]
       [(201,[Field "ok" Boolean True False])]

decode (Input _ path query _ body) =
  if lookup "mode" query == Just "fast" && lookup "side" body == Just (Literal "B")
  then lookup "id" path else Nothing
encode :: Bool -> (Int,Record)
encode b = (201,[("ok",Flag b)])

ok True = return ()
ok False = exitWith 1

main :: IO ()
main = withRegion 4194304 $ do
  n <- newRef 0
  ok (case compile [spec,spec] of Nothing -> True; _ -> False)
  let route name method pattern = Spec name method pattern 20 [] [] [[]] [(200,[])]
      fallback = route "read" "GET" "/{group}/{id}"
      duplicate = route "dup" "GET" "/{id}/{id}"
      overlap = route "bad" "POST" "/items/7"
      mixed = case compile [spec,fallback] of Just t -> t; _ -> error "mixed"
      pick m path = case select mixed (HttpRequest m path "HTTP/1.1" [] "") of
        Left code -> Left code
        Right (Spec name _ _ _ _ _ _ _,args) -> Right (name,args)
  ok (case compile [duplicate] of Nothing -> True; _ -> False)
  ok (case compile [spec,overlap] of Nothing -> True; _ -> False)
  ok (pick "GET" "/items/7?sort=asc" == Right ("read",[("id","7"),("group","items")]))
  ok (pick "POST" "/items/7" == Right ("create",[("id","7")]))
  ok (pick "POST" "/other/7" == Left 405 && pick "POST" "/items/" == Left 404)
  ok (pick "GET" (replicate 2049 'a') == Left 400)
  ok (case compile (replicate 257 spec) of Nothing -> True; _ -> False)
  -- The first segments a and c have the same bucket in a two-entry table.
  let clash = case compile [route "x" "GET" "/a/{v}",route "y" "GET" "/c/{v}"] of
        Just t -> t
        _ -> error "collision"
      find key = case select clash (HttpRequest "GET" key "HTTP/1.1" [] "") of
        Right (Spec id _ _ _ _ _ _ _,[("v","1")]) -> id
        _ -> ""
  ok (find "/a/1" == "x" && find "/c/1" == "y" && find "/e/1" == "")
  let table = case compile [spec] of Just t -> t; _ -> error "routes"
      effect x = do
        count <- readRef n
        writeRef n (count+1)
        return (x == "7")
      test allowed code method path body = do
        let req = HttpRequest method path "HTTP/1.1" [("Content-Type","application/json"),("X-key","a")] body
        resp <- serve table (\_ _ -> return allowed) decode effect encode req
        ok (respStatus resp == code && (code /= 201 || respBody resp == "{\"ok\":true}"))
      good = "{\"side\":\"B\",\"note\":null}"
      path = "/items/7?mode=fast"
  test False 403 "POST" path good
  test True 404 "POST" "/foo" good
  test True 405 "GET" path good
  test True 413 "POST" path (replicate 97 'x')
  test True 400 "POST" path "{"
  test True 400 "POST" path "{\"side\":\"B\",\"s\\u0069de\":\"S\"}"
  test True 400 "POST" "/items/7?mode=fast&mode=slow" good
  test True 422 "POST" path "{}"
  test True 422 "POST" path "{\"side\":null}"
  test True 422 "POST" path "{\"side\":\"X\"}"
  test True 422 "POST" path "{\"side\":\"B\",\"x\":0}"
  test True 201 "POST" path good
  count <- readRef n
  ok (count == 1 && not (compatible spec spec))
  ok (encodeRecord [("x",Numeric "2.0,\"y\":1")] == Nothing)
  ok (decodeRecord "{\"x\":\"\\uD83D\\uDE00\",\"y\":9007199254740993}" ==
      Right [("x",Literal "😀"),("y",Numeric "9007199254740993")])
  ok (case decodeRecord "{\"x\":\"\\uD800\"}" of Left _ -> True; _ -> False)
