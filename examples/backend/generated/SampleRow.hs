-- Catalog SHA-256 4a2ff84b44d879796b031dc35f677dbb7235e8bc918fffc9ea7ca78cd42ec723
-- Generated for Public.Sample in declared column order. Regenerate on DDL changes.
module SampleRow where
import qualified Database.PostgreSQL.Codec as C
import qualified Data.Decimal.Scaled as D
import qualified Data.Time.Zoned as T

import qualified Data.Time.Calendar as K

data EType = VType_Buy | VType_Sell deriving (Eq)
parseType "buy" = Just VType_Buy
parseType "sell" = Just VType_Sell
parseType _ = Nothing
emitType VType_Buy = "buy"
emitType VType_Sell = "sell"
data ScalePrice = UnitPrice
data Row = Row { colId :: C.Uuid, colType :: EType, colQty :: Int, colPrice :: D.Value ScalePrice, colTs :: T.Instant, colCivil :: C.Civil, colDay :: K.Date, colNote :: Maybe (String) } deriving (Eq)

decode :: [Maybe String] -> Either String Row
decode [c0, c1, c2, c3, c4, c5, c6, c7] = do
  v0 <- C.field "id expected uuid" C.uuid c0
  v1 <- C.field "type expected enum" parseType c1
  v2 <- C.field "qty expected integer" (C.integer (-2147483648) 2147483647) c2
  v3 <- C.field "price expected numeric(38,12)" (C.numeric 38 12) c3
  v4 <- C.field "ts expected timestamp with time zone" (C.timestamp 6) c4
  v5 <- C.field "civil expected timestamp(3) without time zone" (C.civil 3) c5
  v6 <- C.field "day expected date" C.date c6
  v7 <- C.optional "note expected text" C.text c7
  return (Row v0 v1 v2 v3 v4 v5 v6 v7)
decode _ = Left "column count"

params :: Row -> Either String [Maybe String]
params r = do
  let xs = [Just (C.uuidText (colId r)), Just (emitType (colType r)), Just (show (colQty r)), Just (D.render (colPrice r)), Just (C.timeText (colTs r)), Just (C.civilText (colCivil r)), Just (K.formatDate (colDay r)), fmap id (colNote r)]
  _ <- decode xs
  return xs
