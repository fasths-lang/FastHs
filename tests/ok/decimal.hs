module Main where
import qualified Data.Decimal as D
import qualified Data.FixedPoint as F
import qualified Data.ByteString as BS
import qualified Data.Binary as B
import qualified Data.UUID as U

data Price = Price
data Cash = Cash

check :: Bool -> IO ()
check b = if b then printInt 1 else panic "decimal or binary invariant"

decimal :: String -> D.Decimal
decimal s = case D.parse s of
  Just n -> n
  Nothing -> panic "bad number"

main :: IO ()
main = withRegion 4194304 $ do
  let top = "99999999999999999999999999.999999999999"
      big = decimal top
      tiny = decimal "0.000000000001"
      x = decimal "-1.25"
      y = D.fromInt64 2
  check (D.format big == top && D.parse ("1" ++ top) == Nothing && D.parse "1.0000000000000" == Nothing)
  check (D.parse "" == Nothing && D.parse ".1" == Nothing && D.parse "1." == Nothing && D.parse "1e9" == Nothing)
  check (D.fromCoefficient (D.coefficient x) == Just x && D.add big tiny == Nothing && D.subtract x y == D.parse "-3.25")
  check (D.multiply D.Down x y == D.parse "-2.5" && D.multiply D.Up big big == Nothing && D.divide D.Down big big == D.parse "1")
  check (D.divide D.Up x (D.fromInt64 0) == Nothing && D.divide D.HalfEven tiny y == D.parse "0" &&
         D.divide D.HalfEven (decimal "-0.000000000003") y == D.parse "-0.000000000002")
  check (D.quantize D.Up x y == D.parse "0" && D.quantize D.Down x y == D.parse "-2" &&
         D.quantize D.HalfEven x (decimal "0.1") == D.parse "-1.2")
  let a = F.fixed x :: F.Fixed Price
      r = F.rate y :: F.Rate Price Cash
  check (F.value a == x && F.add a a == F.times a 2 && F.difference a a == Just (F.fixed (D.fromInt64 0))
         && fmap F.value (F.convert D.TowardZero r a) == D.parse "-2.5")
  let bytes = BS.pack [0,128,255,1]
  check (BS.length bytes == 4 && BS.index bytes 2 == Just 255 && BS.unpack bytes == [0,128,255,1] &&
         fmap BS.unpack (BS.slice 1 2 bytes) == Just [128,255] && not (BS.fixedASCII 4 bytes) &&
         BS.fixedASCII 3 (BS.fromStr "abc"))
  case B.encodeFrame 333 1 (BS.toStr bytes) of
    Just f -> check (B.decodeFrame 333 1 f == Just (BS.toStr bytes) && B.decodeFrame 333 2 f == Nothing &&
                     B.decodeFrame 333 1 (strSlice f 0 13) == Nothing)
    Nothing -> check False
  check (U.decodeBinary (U.encodeBinary U.namespaceURL) == Just U.namespaceURL && U.decodeBinary "short" == Nothing)
  let raw = F.fixed (decimal "-1.2451") :: F.Fixed Cash
      fine = F.roundTo D.HalfEven F.tenThousandth raw
      units = F.roundTo D.Up F.whole raw
  case F.roundTo D.HalfEven F.hundredth raw of
    Just rounded -> check (fmap (F.value . F.unscale) (F.plus rounded rounded) == D.parse "-2.50" &&
                           fmap F.unscale fine == Just raw && fmap (F.value . F.unscale) units == D.parse "-1")
    Nothing -> check False
