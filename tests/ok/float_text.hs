module FloatText where

roundTrip :: Double -> Bool
roundTrip x = fromDecimal (showDouble x) == x

main = withRegion 1024 $ do
  printInt (if roundTrip 1.7976931348623157e308 && roundTrip 5e-324 then 1 else 0)
  printFloat (fromDecimal (showFloat 1.40129846e-45))
  printFloat (fromDecimal (showFloat 3.4028235e38))
  printDouble (1 / fromDecimal (showDouble (-0.0)))
  printDouble (fromDecimal (showDouble 1e309))
  let nan = (fromDecimal (showFloat (0 / 0)) :: Float)
  printInt (if nan /= nan then 1 else 0)
