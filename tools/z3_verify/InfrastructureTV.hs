module InfrastructureTV where
import qualified Data.Decimal as D
import qualified Data.FixedPoint as F
import qualified Data.Binary as B
import Data.Wide (int128, int128Words)
import qualified System.Clock as Clock
import qualified System.Config as Config
import qualified System.CPU as CPU
import qualified System.Posix as Posix
import qualified System.Process as Proc
import qualified System.SharedMemory as Ring
import qualified System.DurableLog as Log
import qualified Database.PostgreSQL as Pg
import qualified Database.SQLite as SQLite
import qualified Database.Redis as Redis
import qualified Database.SQL as SQL
import qualified Foreign.Native as Native
import qualified Network.Socket as Net
import qualified Control.Concurrent.Worker as Worker

data Units = Units

decValid :: Int -> Int -> Bool
decValid hi lo = case D.fromCoefficient (int128 hi lo) of
  Just _ -> True
  Nothing -> False

decAdd :: Int -> Int -> Int -> Int -> Bool
decAdd a b c d =
  let x = int128 a b
      y = int128 c d
  in case (D.fromCoefficient x,D.fromCoefficient y) of
       (Just u,Just v) -> case D.add u v of
         Just result -> D.coefficient result == x + y
         Nothing -> False
       _ -> False

unitSum :: Int -> Int -> Int
unitSum a b =
  let x = F.fixed (D.fromInt64 a) :: F.Fixed Units
      y = F.fixed (D.fromInt64 b) :: F.Fixed Units
  in case F.add x y of
       Just t -> snd (int128Words (D.coefficient (F.value t)))
       Nothing -> 1

deadline :: Int -> Int -> Bool
deadline a b = case Clock.deadline a b of
  Just t -> t == a+b
  Nothing -> False

-- Symbolic return codes for BEGIN, two writes, COMMIT and ROLLBACK.
twoRows :: Int -> Int -> Int -> Int -> Int -> IO Int
twoRows start first second commit rollback =
  SQL.runBatch (return start) return (return commit) (return rollback) [first,second]

main :: IO ()
main = withRegion 65536 $ do
  a <- readInt
  b <- readInt
  c <- readInt
  d <- readInt
  status <- twoRows a b c d a
  printInt status
  print (decValid a b, decAdd a b c d, unitSum a b, deadline a b)
  print (B.validRange a b c, Config.newer a b, CPU.validCPU a, Posix.validMode a)
  print (Proc.validSignal a, Ring.validLayout a b, Log.validSize a, Pg.validIndex a)
  print (SQLite.validBusyTimeout a, Redis.validEndpoint a b, SQL.successful a, Native.validBuffer a)
  print (Net.validTimeout a,Worker.validCapacity a b)
