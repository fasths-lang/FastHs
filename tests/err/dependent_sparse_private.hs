module Main where
import qualified Numeric.Sparse as S
import qualified Data.Vector as V
bad :: S.CSR -> V.Vector Double -> Maybe (V.Vector Double)
bad a xs = S.multiplyMatched a xs

main :: IO ()
main = return ()
