module PgCodecTest where
import qualified Database.PostgreSQL as P
import qualified SampleRow as R

ensure True = return ()
ensure False = exitWith 7
must (Left _) = exitWith 8
must (Right v) = return v

cell db col = do
  result <- P.cell db 0 col 256
  case result of
    Right v -> return (Just (strToChars v))
    Left (-61) -> return Nothing
    Left _ -> exitWith 9

values note =
  [ Just "12345678-1234-4321-a987-123456789012", Just "buy", Just "7"
  , Just "-12345678901234567890.123456789012", Just "2025-11-02 03:15:00.000001+00"
  , Just "2025-03-09 01:00:00.123", Just "2024-02-29", note ]

roundTrip db note = do
  let expected = values note
  r <- must (R.decode expected)
  params <- must (R.params r)
  ensure (params == expected)
  n <- P.executeNullable db "insert into sample values($1,$2,$3,$4,$5,$6,$7,$8) returning *" params
  ensure (n == 1)
  actual <- mapM (cell db) [0..7]
  ensure (actual == expected)
  decoded <- must (R.decode actual)
  ensure (r == decoded)

bad i invalid message =
  let xs = values Nothing
      row = take i xs ++ [invalid] ++ drop (i+1) xs
  in ensure (case R.decode row of Left e -> e == message; Right _ -> False)

main :: IO ()
main = withRegion 33554432 $ do
  args <- getArgs
  db <- P.connect (strToChars (head args)) >>= must
  roundTrip db Nothing
  roundTrip db (Just "")
  roundTrip db (Just "O'Brien")
  bad 0 Nothing "id expected uuid"
  bad 1 (Just "secret") "type expected enum"
  bad 2 (Just "2147483648") "qty expected integer"
  bad 3 (Just "0.1234567890123") "price expected numeric(38,12)"
  bad 4 (Just "2026-01-01 00:00:00+08") "ts expected timestamp with time zone"
  bad 5 (Just "2026-01-01 00:00:00.1234") "civil expected timestamp(3) without time zone"
  bad 6 (Just "2025-02-29") "day expected date"
  bad 7 (Just [chr 0]) "note expected text"
  end <- P.close db
  ensure (end == 0)
