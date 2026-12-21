module Main where
import qualified Data.Aeson as A
import Statistics.CRAN

ok :: Either String a -> IO a
ok (Left msg) = panic (strFromChars msg)
ok (Right x) = return x

check :: Bool -> IO ()
check b = if b then printInt 1 else panic "CRAN regression"

failed :: Either String a -> Bool
failed (Left msg) = not (null msg)
failed _ = False

vec :: [Double] -> A.Value
vec xs = A.Array (map A.Number xs)

main :: IO ()
main = withRegion 67108864 $ do
  m <- call "base" "mean" [Value "" (vec [1,2.5,4])] >>= ok
  check (m == A.Number 2.5)
  v <- call "jsonlite" "fromJSON" [Value "" (A.String "[1,2,3]")] >>= ok
  check (v == vec [1,2,3])
  words <- call "base" "paste0" [Value "" (A.String "测试"),Value "" (A.String "\nvalue")] >>= ok
  check (words == A.String "测试\nvalue")
  dataSet <- keep "base" "data.frame" [Value "x" (vec [1,2,3,4]),Value "y" (vec [3,5,7,9])] >>= ok
  formula <- keep "stats" "as.formula" [Value "" (A.String "y ~ x")] >>= ok
  model <- keep "stats" "glm" [Ref "formula" formula,Ref "data" dataSet] >>= ok
  fit <- call "stats" "coef" [Ref "" model] >>= ok
  check (case fit of
    A.Array [A.Number a,A.Number b] -> abs (a-1) < 1.0e-12 && abs (b-2) < 1.0e-12
    _ -> False)
  _ <- call "grDevices" "svg" [Value "filename" (A.String "cran.svg")] >>= ok
  _ <- call "graphics" "plot" [Value "" (vec [1,2,3]), Value "main" (A.String "R session")] >>= ok
  _ <- call "grDevices" "dev.off" [] >>= ok
  _ <- release model >>= ok
  gone <- call "stats" "coef" [Ref "" model]
  missing <- call "base" "missingExportFastHs" []
  check (failed gone && failed missing)
  _ <- release dataSet >>= ok
  _ <- release formula >>= ok
  _ <- call "base" "cat" [Value "" (A.String "package diagnostic\n")] >>= ok
  z <- call "stats" "pnorm" [Value "q" (A.Number 0)] >>= ok
  check (z == A.Number 0.5)
