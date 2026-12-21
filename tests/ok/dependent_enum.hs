module Main where
import Data.Sized

index data Format = Textual | Binary

data Payload (f :: Format) where
  TextData :: String -> Payload 'Textual
  RawData :: Str -> Payload 'Binary

empty :: foreach (f :: Format) -> Payload f
empty Textual = TextData []
empty Binary = RawData ""

clone :: forall (f :: Format). Payload f -> Payload f
clone (TextData xs) = TextData xs
clone (RawData xs) = RawData xs

package :: foreach (f :: Format) -> (some (a :: Format) | Payload a)
package f = Pack f (empty f)

measure :: Payload 'Binary -> Int
measure (RawData s) = strLen s

size :: (some (a :: Format) | Payload a) -> Int
size (Pack f x) =
  case f of
    Textual -> 10
    Binary -> measure (clone x)

main :: IO ()
main = withRegion 65536 $ do
  printInt (size (package Textual))
  printInt (size (package Binary))
  printInt (measure (empty Binary))
  printInt (ord 'A')
