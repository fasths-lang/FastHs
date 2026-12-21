module Main where
import Data.Sized
import qualified Numeric.Sparse.Sized as S
bad :: S.CSR m n z -> Maybe (S.CSR n m z)
bad a = case S.transpose a of
  Just (Pack k t) -> Just t
  Nothing -> Nothing

main :: IO ()
main = return ()
